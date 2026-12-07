import SwiftUI

func readScore(_ reader: String, _ input: String) throws -> Data {
    var error: NSError?
    guard let data = ACReadScore(reader, input, &error) else { throw error ?? CocoaError(.fileReadCorruptFile) }
    return data
}

struct WatchSong: Decodable, Identifiable {
    let id: String
    let title: String
    let notes: [Int]
    let lyrics: [String]
    let drawing: [SongStroke]?
    let inks: [[Double]]?
    let ground: [Double]?

    static func load() throws -> [Self] {
        try JSONDecoder().decode([Self].self, from: readScore("watchSongs", ""))
    }
}

struct SongStroke: Decodable {
    let path: Path

    init(from decoder: Decoder) throws {
        let lines = try decoder.singleValueContainer().decode([[[Double]]].self)
        var path = Path()
        for line in lines {
            var first = true
            for point in line where point.count == 2 {
                let p = CGPoint(x: point[0], y: point[1])
                if first { path.move(to: p); first = false }
                else { path.addLine(to: p) }
            }
        }
        self.path = path
    }
}

struct InstrumentTouch: ViewModifier {
    let down: (Double) -> Void
    var up: () -> Void = {}
    var cancel: () -> Void = {}
    var activate: (() -> Void)?
    var repeatTouch: ((Double) -> Void)?
    @State private var repeated = false
    @State private var fingers: [AnyHashable: CGPoint] = [:]
    @State private var origin: CGPoint?
    @State private var sounding = false

    private func begin(_ p: CGPoint, time: Double) {
        guard origin == nil else { return }
        down(time)
        origin = p
        sounding = true
    }

    private func move(_ p: CGPoint) {
        if let origin, sounding, hypot(p.x-origin.x, p.y-origin.y) > 18 {
            sounding = false
            cancel()
        }
    }

    private func finish(cancelled: Bool) {
        if sounding { if cancelled { cancel() } else { up() } }
        origin = nil
        sounding = false
        repeated = false
    }

    @available(watchOS 11, *)
    private func update(_ events: SpatialEventCollection) {
        for event in events where event.phase == .active {
            if let start = fingers[event.id] {
                if !repeated && sounding && hypot(event.location.x - start.x, event.location.y - start.y) > 18 {
                    sounding = false
                    cancel()
                }
            } else {
                if fingers.isEmpty { begin(event.location, time: event.timestamp) }
                else if sounding, let repeatTouch {
                    repeated = true
                    repeatTouch(event.timestamp)
                }
                fingers[event.id] = event.location
            }
        }
        for event in events where event.phase != .active {
            guard fingers.removeValue(forKey: event.id) != nil else { continue }
            if event.phase == .cancelled && sounding {
                sounding = false
                cancel()
            }
            if fingers.isEmpty { finish(cancelled: event.phase == .cancelled) }
        }
    }

    func body(content: Content) -> some View {
        let key = content.contentShape(Rectangle()).accessibilityAddTraits(.isButton)
            .accessibilityAction { if let activate { activate() } else { down(0); up() } }
        Group {
            if #available(watchOS 11, *) {
                key.simultaneousGesture(SpatialEventGesture().onChanged(update).onEnded { events in
                    update(events)
                    if !fingers.isEmpty {
                        fingers.removeAll()
                        finish(cancelled: true)
                    }
                })
            } else {
                key.simultaneousGesture(DragGesture(minimumDistance: 0)
                    .onChanged { event in begin(event.startLocation, time: 0); move(event.location) }
                    .onEnded { _ in finish(cancelled: false) })
            }
        }.onDisappear { fingers.removeAll(); finish(cancelled: true) }
    }
}

struct SongSurface: View {
    let song: WatchSong
    let instrument: Notepat
    let onError: (Error) -> Void
    @State private var next = 0
    @State private var shown = 0
    @State private var held = false
    @State private var strike = 0
    @Environment(\.accessibilityReduceMotion) private var reduceMotion

    private func color(_ components: [Double]?, fallback: Color) -> Color {
        guard let c = components, c.count == 3 else { return fallback }
        return Color(red: c[0] / 255, green: c[1] / 255, blue: c[2] / 255)
    }

    private func advance() {
        shown = next + 1
        next = shown % song.notes.count
    }

    private func playStep(_ time: Double) {
        do {
            try instrument.play(song.notes[next], held: true, touchTime: time)
            held = true
            shown = next + 1
            strike &+= 1
        } catch { onError(error) }
    }

    private func artwork(_ drawing: [SongStroke], progress: CGFloat) -> some View {
        Canvas { context, size in
            let side = min(size.width, size.height)
            guard side > 0 else { return }
            context.translateBy(x: (size.width - side) / 2, y: 0)
            context.scaleBy(x: side, y: side)
            for (i, stroke) in drawing.prefix(shown).enumerated() {
                let isDrawing = i == shown - 1 && progress < 1
                let path = isDrawing ? stroke.path.trimmedPath(from: 0, to: progress) : stroke.path
                let ink = song.inks.flatMap { $0.indices.contains(i) ? $0[i] : nil }
                let pigment = color(ink, fallback: .black)
                context.stroke(path, with: .color(pigment), style: StrokeStyle(lineWidth: 2 / side, lineCap: .round, lineJoin: .round))
                if isDrawing, let tip = path.currentPoint {
                    let radius = (2 + 3 * (1 - progress)) / side
                    context.fill(Path(ellipseIn: CGRect(x: tip.x - radius, y: tip.y - radius, width: radius * 2, height: radius * 2)), with: .color(pigment))
                }
            }
        }
    }

    var body: some View {
        let lyric = song.lyrics.indices.contains(next) ? song.lyrics[next] : Notepat.noteName(song.notes[next])
        ZStack {
            color(song.ground, fallback: Color(red: 0.90, green: 0.82, blue: 0.39))
            VStack(spacing: 0) {
                if let drawing = song.drawing {
                    if reduceMotion { artwork(drawing, progress: 1) }
                    else {
                        Color.clear.keyframeAnimator(initialValue: CGFloat(1), trigger: strike) { _, progress in
                            artwork(drawing, progress: progress)
                        } keyframes: { _ in
                            MoveKeyframe(CGFloat(0))
                            LinearKeyframe(CGFloat(1), duration: 0.20)
                        }
                    }
                }
                Text(lyric).font(.system(size: 33, weight: .heavy, design: .rounded))
                    .minimumScaleFactor(0.45).lineLimit(1)
                    .foregroundStyle(song.ground == nil ? .black : .white)
            }.padding(.bottom, 12)
        }
        .accessibilityElement(children: .ignore)
        .accessibilityLabel("\(song.title), \(lyric)")
        .modifier(InstrumentTouch(down: playStep, up: {
            guard held else { return }
            instrument.releaseHeld()
            held = false
            advance()
        }, cancel: {
            if held { instrument.releaseHeld(); held = false; shown = next }
        }, activate: {
            do { try instrument.play(song.notes[next]); strike &+= 1; advance() } catch { onError(error) }
        }, repeatTouch: playStep))
        .onDisappear { if held { instrument.releaseHeld(); held = false; shown = next } }
    }
}
