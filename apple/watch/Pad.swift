import SwiftUI

struct Pad {
    let name: String
    let semitone: Int
    let color: Color
    private let rgb: (Double, Double, Double)

    /// notepat.com's ghost: after a pad lifts, a maroon square shrinks to its
    /// center as it fades, 0.0065 a 120 Hz tick, so gone in about 1.3 s.
    static let ghostSeconds = 1 / (0.0065 * 120)
    static let ghost = Color(red: 128 / 255, green: 0, blue: 0)

    /// notepat.com's held pad: 40% its own color under 60% of a neon that
    /// steps red, green, blue nine times a second (held still under Reduce Motion).
    func lit(at date: Date, still: Bool) -> Color {
        let neon: [(Double, Double, Double)] = [(255, 80, 120), (80, 255, 80), (120, 80, 255)]
        let n = neon[still ? 0 : Int(date.timeIntervalSinceReferenceDate * 9) % 3]
        func mix(_ base: Double, _ flash: Double) -> Double { min(255, base * 0.4 + flash * 0.6) / 255 }
        return Color(red: mix(rgb.0, n.0), green: mix(rgb.1, n.1), blue: mix(rgb.2, n.2))
    }

    // The base octave from lib/note-colors.mjs, plus the upper C.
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
        self.rgb = (r, g, b)
    }
}

/// One pad of one octave in the scrolling stack.
struct PadSpot: Hashable {
    let octave: Int
    let pad: Int
    var midi: Int { 12 * (octave + 1) + Pad.scale[pad].semitone }
    var key: Int { octave * 8 + pad + 1 }  // the synth's key: 17–72 for octaves 2–8
}

/// Notepat's touch: every finger holds a pad until it lifts, so a held pad
/// sustains and fingers on two pads sound a chord. A moving finger rolls onto
/// each pad it reaches, as in notepat on the web. A finger that starts on a
/// corner tile plays nothing. The octaves stack upward and `scroll` is the
/// octave at the bottom of the window, so mid-scroll a touch finds whichever
/// octave's pad is under it.
struct PadFingers: ViewModifier {
    let side: CGFloat  // one square of the 3 × 3 window
    let scroll: Double
    let octaves: ClosedRange<Int>
    let down: (_ spot: PadSpot, _ time: Double) -> Void
    let up: (_ spot: PadSpot) -> Void
    @State private var fingers: [AnyHashable: Finger] = [:]

    private struct Finger { var spot: PadSpot?; let plays: Bool }

    private func spot(at p: CGPoint) -> PadSpot? {
        let height = 3 * side
        guard side > 0, p.x >= 0, p.y >= 0, p.y < height else { return nil }
        let octave = Int((scroll - Double(p.y / height)).rounded(.up))
        guard octaves.contains(octave) else { return nil }
        let y = p.y - CGFloat(scroll - Double(octave)) * height
        let col = Int(p.x / side), row = Int(y / side)
        guard y >= 0, col < 3, row < 3, row * 3 + col > 0 else { return nil }
        return PadSpot(octave: octave, pad: row * 3 + col - 1)
    }

    private func touch(_ id: AnyHashable, start: CGPoint, at p: CGPoint, time: Double) {
        var finger = fingers[id] ?? Finger(spot: nil, plays: spot(at: start) != nil)
        let under = finger.plays ? spot(at: p) : nil
        if under != finger.spot {
            let left = finger.spot
            // A pad already under another finger stays with that finger.
            finger.spot = under.flatMap { spot in fingers.values.contains { $0.spot == spot } ? nil : spot }
            // The new pad sounds before the old one lifts, so in slide mode the voice bends.
            if let reached = finger.spot { down(reached, time) }
            if let left { up(left) }
        }
        fingers[id] = finger
    }

    private func lift(_ id: AnyHashable) {
        if let spot = fingers.removeValue(forKey: id)?.spot { up(spot) }
    }

    private func liftAll() { for id in Array(fingers.keys) { lift(id) } }

    @available(watchOS 11, *)
    private func update(_ events: SpatialEventCollection) {
        for event in events {
            if event.phase == .active { touch(event.id, start: event.location, at: event.location, time: event.timestamp) }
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
                    .onChanged { touch(0, start: $0.startLocation, at: $0.location, time: 0) }
                    .onEnded { _ in liftAll() })
            }
        }.onDisappear(perform: liftAll)
    }
}
