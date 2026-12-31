// NCCd selects sources locally. Only the numbered text the member reviews
// can become context for a hosted question. Navigation stays on this Mac.
import Foundation
import WebKit

enum AskScope: Equatable {
    case question, recent, latest, activity, chat(String), wiki(String), code

    var readsCode: Bool { self == .activity || self == .code }
    var readsChats: Bool {
        switch self {
        case .recent, .latest, .activity, .chat: return true
        case .question, .wiki, .code: return false
        }
    }
}

struct AskSource {
    enum Target {
        case chat(String, Int64, String)     // group, timestamp and author distinguish simultaneous messages
        case wiki(String)
        case repository(String)
    }
    let target: Target
    let title: String
    let text: String
    var excerpt: String { title + "\n" + text }

    func stillAvailable(in circles: [Circle]) -> Bool {
        guard case let .chat(group, ts, author) = target else { return true }
        return circles.first { $0.conf.groupId == group }?.log.msgs.contains {
            $0.ts == ts && $0.author == author && $0.expires == nil && $0.kind == nil
        } ?? false
    }
}

struct AskReview {
    let question: String
    let scope: AskScope
    var sources = [AskSource]()
    var notes = [String]()
    var needsSignal = false
    var ready: Bool { scope == .question || !sources.isEmpty }

    func prompt() throws -> String {
        guard ready, !question.isEmpty else { throw AeselError("Choose a source or ask with just your question.") }
        if sources.isEmpty { return question }
        let lines = sources.enumerated().map { "[\($0.offset + 1)] \($0.element.excerpt)" }
        let data = try JSONSerialization.data(withJSONObject: ["question": question, "sources": lines, "coverage": notes],
                                              options: [.sortedKeys, .withoutEscapingSlashes])
        return String(decoding: data, as: UTF8.self)
    }

    static func stamp(_ ts: Int64) -> String {
        Date(timeIntervalSince1970: Double(ts) / 1000).formatted(date: .abbreviated, time: .shortened)
    }

    // Prefer matching words in a specific question, then recency. Spread a
    // catch-up across circles so the loudest chat doesn't take every slot.
    static func local(question: String, scope: AskScope, circles: [Circle],
                      page: App.Doc?, now: Date = Date(), brief: [NCCdMCP.Reply.Group]? = nil) -> AskReview {
        var result = AskReview(question: question, scope: scope)
        if scope == .question || scope == .code { return result }
        let terms = Set(question.lowercased().split { !$0.isLetter && !$0.isNumber }.filter { $0.count >= 4 }.prefix(20).map(String.init))
        func score(_ text: String) -> Int {
            let body = text.lowercased()
            return terms.filter { body.contains($0) }.count
        }
        if scope.readsChats {
            let selection: [Circle]
            if case let .chat(id) = scope { selection = circles.filter { $0.conf.groupId == id } }
            else { selection = circles }
            let days = scope == .recent ? 1 : 7
            let since = scope == .latest ? Int64.min :
                Int64(now.addingTimeInterval(-Double(days * 86400)).timeIntervalSince1970 * 1000)
            var candidates = [(msg: Msg, circle: CircleConf, rank: Int)]()
            var count = 0, partial = 0
            for c in selection {
                let group = brief?.first { $0.circle == c.conf.name }
                if c.log.hasUnreadableRecords || group?.partial == true { partial += 1 }
                // A reference must still resolve to the same text in this app.
                // A missing or locked MCP log falls back to the open ledger.
                let matches = c.log.msgs.reversed().lazy.prefix { $0.ts >= since }.filter {
                    m in
                    guard m.kind == nil, m.expires == nil,
                          !m.body.replacingOccurrences(of: "\u{FFFC}", with: "").trimmingCharacters(in: .whitespacesAndNewlines).isEmpty
                    else { return false }
                    guard let group, !group.partial else { return true }
                    return group.messages.contains { $0.timestampMs == m.ts && $0.text == String(m.body.prefix(500)) }
                }
                let latest = Array(matches.prefix(300))
                count += latest.count
                let ranked = latest.map { (msg: $0, circle: c.conf, rank: scope == .latest ? 0 : score($0.body)) }
                candidates += ranked.sorted { $0.rank > $1.rank }.prefix(selection.count == 1 ? 16 : 5)
            }
            let picked = candidates.sorted { $0.rank == $1.rank ? $0.msg.ts > $1.msg.ts : $0.rank > $1.rank }
                .prefix(16).sorted { $0.msg.ts < $1.msg.ts }
            for (m, circle, _) in picked {
                let words = m.body.replacingOccurrences(of: "\u{FFFC}", with: "").trimmingCharacters(in: .whitespacesAndNewlines)
                result.sources.append(AskSource(target: .chat(circle.groupId, m.ts, m.author),
                    title: "\(circle.title) · \(stamp(m.ts))", text: clipped(words, 420)))
            }
            let window = days == 1 ? "24 hours" : "7 days"
            if selection.isEmpty {
                result.needsSignal = true
                result.notes.append("No Signal chats are linked here.")
            }
            else if count == 0 {
                var note = scope == .latest ? "No eligible local messages." : "No eligible local messages in the last \(window)."
                if let last = selection.compactMap({ $0.log.msgs.last(where: { $0.expires == nil })?.ts }).max() {
                    note += " Latest local message \(stamp(last))."
                }
                result.notes.append(note)
            } else {
                let range = scope == .latest ? "Latest local messages, any date" : "Local chats from the last \(window)"
                result.notes.append("\(range). Excerpts may be incomplete.")
                if let latest = picked.last, now.timeIntervalSince1970 - Double(latest.msg.ts) / 1000 > 86400 {
                    result.notes.append("No selected messages from the last day.")
                }
            }
            if partial > 0 { result.notes.append("Some local chat records could not be read.") }
            if scope != .activity { return result }
        }
        if case let .wiki(id) = scope, page?.id != id {
            result.notes.append("Open the wiki page again to use it.")
            return result
        }
        if let page, !page.id.isEmpty {
            let parts = page.text.components(separatedBy: "\n\n").map { $0.trimmingCharacters(in: .whitespacesAndNewlines) }
                .filter { !$0.isEmpty }.prefix(150).map { ($0, score($0)) }
            for (text, _) in parts.sorted(by: { $0.1 > $1.1 }).prefix(scope == .activity ? 2 : 5) {
                result.sources.append(AskSource(target: .wiki(page.id), title: "Wiki · " + clipped(page.title, 96), text: clipped(text, 700)))
            }
        } else if scope == .activity { result.notes.append("No wiki page selected.") }
        return result
    }

    static func clipped(_ text: String, _ limit: Int) -> String {
        let part = text.prefix(limit)
        return String(part) + (part.endIndex < text.endIndex ? "…" : "")
    }

    // Use the signed-in Code view's own origin for this fixed, read-only call.
    // No cookies are copied out and no part of the question enters this page.
    @MainActor mutating func addRepositories(from web: WKWebView?, base: String) async {
        guard scope.readsCode else { return }
        guard let web, let origin = URL(string: base), origin.scheme == "https",
              web.url?.scheme == "https", web.url?.host == origin.host, web.url?.port == origin.port else {
            notes.append("Open Code and sign in to include repository updates.")
            return
        }
        let script = """
        if (location.origin !== expectedOrigin) return null;
        const r = await fetch('/api/v1/repos/search?sort=updated&order=desc&limit=5', {
          credentials: 'same-origin', redirect: 'error', cache: 'no-store', signal: AbortSignal.timeout(8000)
        });
        if (!r.ok) return null;
        return (await r.json()).data.map(x => ({repo:x.full_name, summary:x.description || '', date:x.updated_at || ''}));
        """
        let expected = origin.absoluteString.trimmingCharacters(in: CharacterSet(charactersIn: "/"))
        let value: Any? = await withCheckedContinuation { continuation in
            web.callAsyncJavaScript(script, arguments: ["expectedOrigin": expected], in: nil, in: .defaultClient) {
                continuation.resume(returning: try? $0.get())
            }
        }
        guard let records = value as? [[String: String]] else {
            notes.append("Repository updates unavailable. Check your Code login.")
            return
        }
        for record in records.prefix(5) {
            guard let name = record["repo"], name.range(of: #"^[\w.-]+/[\w.-]+$"#, options: .regularExpression) != nil,
                  !name.split(separator: "/").contains(where: { $0 == ".." || $0 == "." }) else { continue }
            let date = String((record["date"] ?? "").prefix(10))
            sources.append(AskSource(target: .repository(name), title: "Code · \(Self.clipped(name, 120))",
                text: "Updated \(date) " + Self.clipped(record["summary"] ?? "", 240)))
        }
        if records.isEmpty { notes.append("No repositories returned.") }
    }
}
