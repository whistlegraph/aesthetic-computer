import Foundation

/// Turns a transcript that keeps revising itself into text that is only ever
/// appended.
///
/// A speech recognizer's partial result is a guess: the last few words change
/// as more audio arrives, and the words behind them stop changing. Typing
/// each guess into someone's prompt means taking words back out again. This
/// types a word once it has settled — it has read the same for `settle`
/// updates in a row and at least `holdBack` newer words stand after it — and
/// never before. Nothing typed is ever revised; the unsettled tail is for an
/// overlay to show, and `finish` hands over whatever is left when the take
/// ends.
///
/// Words are tracked by position. If the recognizer later rewrites a word
/// that was already typed, the typed one stands: an occasional imperfect word
/// is the price of never deleting from a field the caller does not own.
struct SquawkCommitter {
    /// Newer words that must follow a word before it can be typed.
    let holdBack: Int
    /// Consecutive updates a word must survive unchanged.
    let settle: Int

    private(set) var typedWords = 0
    private var last: [String] = []
    private var unchanged: [Int] = []

    init(holdBack: Int = 2, settle: Int = 2) {
        self.holdBack = max(0, holdBack)
        self.settle = max(1, settle)
    }

    /// Take a partial transcript; returns the text to type now ("" if none).
    mutating func partial(_ text: String) -> String {
        let words = Self.words(text)
        unchanged = words.indices.map { i in
            i < last.count && last[i] == words[i] ? (i < unchanged.count ? unchanged[i] : 0) + 1 : 0
        }
        last = words
        var ready: [String] = []
        while typedWords + ready.count < words.count - holdBack,
              unchanged[typedWords + ready.count] >= settle {
            ready.append(words[typedWords + ready.count])
        }
        return emit(ready)
    }

    /// Take the final transcript; returns everything not yet typed.
    mutating func finish(_ text: String) -> String {
        let words = Self.words(text)
        return emit(Array(words.dropFirst(typedWords)))
    }

    private mutating func emit(_ words: [String]) -> String {
        guard !words.isEmpty else { return "" }
        let lead = typedWords > 0 ? " " : ""
        typedWords += words.count
        return lead + words.joined(separator: " ")
    }

    private static func words(_ text: String) -> [String] {
        text.split(whereSeparator: { $0 == " " || $0 == "\n" || $0 == "\t" }).map(String.init)
    }
}
