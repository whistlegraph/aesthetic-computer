import SwiftUI

/// The base octave's naturals from lib/note-colors.mjs, plus the upper C:
/// the clock dial and the watch-face complication paint with these.
struct Pad {
    let name: String
    let semitone: Int
    let color: Color

    static let scale: [Pad] = [
        Pad("C", 0, 255, 50, 50), Pad("D", 2, 255, 160, 0),
        Pad("E", 4, 255, 230, 0), Pad("F", 5, 50, 200, 50),
        Pad("G", 7, 50, 120, 255), Pad("A", 9, 130, 50, 200),
        Pad("B", 11, 180, 80, 255), Pad("C", 12, 255, 40, 80)
    ]

    private init(_ name: String, _ semitone: Int, _ r: Double, _ g: Double, _ b: Double) {
        self.name = name
        self.semitone = semitone
        self.color = Color(red: r / 255, green: g / 255, blue: b / 255)
    }
}

/// notepat's note colors (lib/note-colors.mjs): ROYGBIV naturals whose palette
/// turns with the octave (muted at 3, vivid at 4, dayglo at 5) and dark sharps.
/// The watch keeps the turn going past those three: octave 2 darkens the muted
/// palette and 6–8 lift dayglo toward white, so the colors evolve as the crown
/// scrolls.
enum NoteColor {
    private static let names = ["c", "c#", "d", "d#", "e", "f", "f#", "g", "g#", "a", "a#", "b"]
    private static let muted: [[Double]] = [[139, 26, 26], [180, 100, 0], [180, 150, 0], [20, 90, 20],
                                            [20, 60, 120], [50, 0, 90], [90, 30, 150]]
    private static let base: [[Double]] = [[255, 50, 50], [255, 160, 0], [255, 230, 0], [50, 200, 50],
                                           [50, 120, 255], [130, 50, 200], [180, 80, 255]]
    private static let dayglo: [[Double]] = [[255, 40, 80], [255, 180, 0], [255, 255, 50], [50, 255, 100],
                                             [50, 200, 255], [180, 50, 255], [255, 80, 255]]
    // Each semitone's natural; a sharp takes the natural below it.
    private static let natural = [0, 0, 1, 1, 2, 3, 3, 4, 4, 5, 5, 6]

    static func isSharp(_ midi: Int) -> Bool { names[midi % 12].count == 2 }

    /// "c4" on each C, so the grid says where it is; the other notes by name.
    static func label(_ midi: Int) -> String {
        midi % 12 == 0 ? "c\(midi / 12 - 1)" : names[midi % 12]
    }

    static func rgb(_ midi: Int) -> [Double] {
        let octave = midi / 12 - 1, n = natural[midi % 12]
        let rgb: [Double]
        switch octave {
        case ..<3: rgb = muted[n].map { $0 * pow(0.7, Double(3 - octave)) }
        case 3: rgb = muted[n]
        case 4: rgb = base[n]
        default:
            let lift = min(0.75, 0.2 * Double(octave - 5))
            rgb = dayglo[n].map { $0 + (255 - $0) * lift }
        }
        // notepat paints sharps black; a trace of the octave's color stays.
        return isSharp(midi) ? rgb.map { $0 * 0.22 } : rgb
    }

    static func color(_ midi: Int) -> Color { color(rgb(midi)) }

    /// The darker lip a key stands on. A sharp, nearly black, stands on a lip
    /// of its octave's color, so it still reads as a key on the black ground.
    static func lip(_ midi: Int) -> Color {
        let c = rgb(midi)
        return color(isSharp(midi) ? c.map { $0 * 1.6 } : c.map { $0 * 0.45 })
    }

    static func text(_ midi: Int) -> Color {
        if isSharp(midi) { return Color(white: 140 / 255) }
        let c = rgb(midi)
        return 0.2126 * c[0] + 0.7152 * c[1] + 0.0722 * c[2] > 150 ? Color(white: 20 / 255) : Color(white: 245 / 255)
    }

    /// notepat's held pad: 40% its own color under 60% of a neon that steps
    /// red, green, blue nine times a second (held still under Reduce Motion).
    static func lit(_ midi: Int, at date: Date, still: Bool) -> Color {
        let neon: [[Double]] = [[255, 80, 120], [80, 255, 80], [120, 80, 255]]
        // The remainder first: seconds × 9 overflows a 32-bit Int on arm64_32 watches.
        let step = still ? 0 : Int((date.timeIntervalSinceReferenceDate * 9).truncatingRemainder(dividingBy: 3))
        return color(zip(rgb(midi), neon[step]).map { min(255, $0 * 0.4 + $1 * 0.6) })
    }

    /// notepat's ghost: after a note lifts, a square shrinks to its center as
    /// it fades, 0.0065 a 120 Hz tick, so gone in about 1.3 s. Maroon on a
    /// natural, pink on a sharp.
    static let ghostSeconds = 1 / (0.0065 * 120)
    static func ghost(_ midi: Int) -> Color {
        isSharp(midi) ? color([222, 92, 126]) : color([128, 0, 0])
    }

    private static func color(_ c: [Double]) -> Color {
        Color(red: c[0] / 255, green: c[1] / 255, blue: c[2] / 255)
    }
}

/// The grid's touch: every finger is its own voice, so fingers on two notes
/// sound a chord. A finger that slides strikes each note it reaches, as
/// notepat's rollover does, and so does a finger held still while the crown
/// scrolls the grid under it. `scroll` is how many rows of four have scrolled
/// past the top.
struct NoteFingers: ViewModifier {
    let side: CGFloat  // one square cell
    let scroll: Double
    let notes: ClosedRange<Int>  // MIDI, four to a row from the top left
    let down: (_ finger: Int, _ midi: Int, _ time: Double) -> Void
    let slide: (_ finger: Int, _ from: Int, _ to: Int, _ time: Double) -> Void
    let up: (_ finger: Int, _ midi: Int) -> Void
    /// A finger that lands on a cell past the last note: its row (0 is the
    /// first past it) and column.
    let tap: (_ row: Int, _ col: Int) -> Void
    @State private var fingers: [AnyHashable: Finger] = [:]
    @State private var lastKey = 0

    private struct Finger { let key: Int; var midi: Int?; var at: CGPoint }

    private func cell(at p: CGPoint) -> (row: Int, col: Int)? {
        guard side > 0, p.x >= 0, p.y >= 0 else { return nil }
        let col = Int(p.x / side)
        let row = (scroll + Double(p.y / side)).rounded(.down)
        guard col < 4, row >= 0, row < 1000 else { return nil }
        return (Int(row), col)
    }

    private func note(at p: CGPoint) -> Int? {
        guard let cell = cell(at: p) else { return nil }
        let midi = notes.lowerBound + cell.row * 4 + cell.col
        return notes.contains(midi) ? midi : nil
    }

    private func touch(_ id: AnyHashable, at p: CGPoint, time: Double) {
        let under = note(at: p)
        guard var finger = fingers[id] else {
            lastKey = lastKey % 64 + 1  // the synth's key for this finger's voice
            fingers[id] = Finger(key: lastKey, midi: under, at: p)
            if let under { down(lastKey, under, time) }
            else if let cell = cell(at: p), cell.row >= notes.count / 4 { tap(cell.row - notes.count / 4, cell.col) }
            return
        }
        finger.at = p
        if under != finger.midi {
            switch (finger.midi, under) {
            case let (from?, to?): slide(finger.key, from, to, time)
            case let (nil, to?): down(finger.key, to, time)
            case let (from?, nil): up(finger.key, from)
            case (nil, nil): break
            }
            finger.midi = under
        }
        fingers[id] = finger
    }

    private func lift(_ id: AnyHashable) {
        guard let finger = fingers.removeValue(forKey: id), let midi = finger.midi else { return }
        up(finger.key, midi)
    }

    private func liftAll() { for id in Array(fingers.keys) { lift(id) } }

    @available(watchOS 11, *)
    private func update(_ events: SpatialEventCollection) {
        for event in events {
            if event.phase == .active { touch(event.id, at: event.location, time: event.timestamp) }
            else { lift(event.id) }
        }
    }

    func body(content: Content) -> some View {
        let surface = content.contentShape(Rectangle())
        Group {
            if #available(watchOS 11, *) {
                surface.simultaneousGesture(SpatialEventGesture()
                    .onChanged(update)
                    .onEnded { events in update(events); liftAll() })
            } else {  // one finger
                surface.simultaneousGesture(DragGesture(minimumDistance: 0)
                    .onChanged { touch(0, at: $0.location, time: 0) }
                    .onEnded { _ in liftAll() })
            }
        }
        // The crown moves the grid under still fingers: each finds its new note.
        .onChange(of: scroll) { for (id, finger) in fingers { touch(id, at: finger.at, time: 0) } }
        .onDisappear(perform: liftAll)
    }
}
