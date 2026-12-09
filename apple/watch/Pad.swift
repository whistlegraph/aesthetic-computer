import SwiftUI

struct Pad {
    let name: String
    let semitone: Int
    let color: Color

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
    }
}

/// Notepat's touch: every finger holds the pad under it until it lifts, so a
/// held pad sustains and fingers on two pads sound a chord. A finger that
/// slides rolls over onto each pad it reaches, as in notepat on the web. A
/// finger that starts on the corner tile plays nothing: it swipes pages.
struct PadFingers: ViewModifier {
    let side: CGFloat  // one square of the 3 × 3 grid; cell 0 is the corner tile
    let down: (_ pad: Int, _ time: Double) -> Void
    let up: (_ pad: Int) -> Void
    @State private var fingers: [AnyHashable: Finger] = [:]

    private struct Finger { var pad: Int?; let plays: Bool }

    private func pad(at p: CGPoint) -> Int? {
        guard side > 0, p.x >= 0, p.y >= 0 else { return nil }
        let col = Int(p.x / side), row = Int(p.y / side)
        guard col < 3, row < 3, row * 3 + col > 0 else { return nil }
        return row * 3 + col - 1
    }

    private func touch(_ id: AnyHashable, start: CGPoint, at p: CGPoint, time: Double) {
        var finger = fingers[id] ?? Finger(pad: nil, plays: pad(at: start) != nil)
        let under = finger.plays ? pad(at: p) : nil
        if under != finger.pad {
            let left = finger.pad
            // A pad already under another finger stays with that finger.
            finger.pad = under.flatMap { pad in fingers.values.contains { $0.pad == pad } ? nil : pad }
            // The new pad sounds before the old one lifts, so in slide mode the voice bends.
            if let reached = finger.pad { down(reached, time) }
            if let left { up(left) }
        }
        fingers[id] = finger
    }

    private func lift(_ id: AnyHashable) {
        if let pad = fingers.removeValue(forKey: id)?.pad { up(pad) }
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
