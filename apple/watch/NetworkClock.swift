import AVFAudio
import SwiftUI

struct NetworkClock: Codable, Identifiable, Hashable {
    let code: String
    let source: String
    let hits: Int
    var id: String { code }

    static func load() async throws -> [Self] {
        struct Feed: Decodable { let recent: [NetworkClock] }
        let url = URL(string: "https://aesthetic.computer/api/store-clock?recent=true&limit=20&sort=hits")!
        let (data, response) = try await URLSession.shared.data(from: url)
        guard (response as? HTTPURLResponse)?.statusCode == 200 else { throw URLError(.badServerResponse) }
        let rows = try JSONDecoder().decode(Feed.self, from: data).recent
        UserDefaults.standard.set(try JSONEncoder().encode(rows), forKey: "ac.topClocks")
        return rows
    }

    static var cached: [Self] {
        guard let data = UserDefaults.standard.data(forKey: "ac.topClocks") else { return [] }
        return (try? JSONDecoder().decode([Self].self, from: data)) ?? []
    }

    struct Event: Decodable {
        let startSec, durationSec, timelineDurationSec, frequency, velocity: Double
        let waveType: String
        let struck: Bool
        let track, tracks, midi: Int
    }
    struct Score: Decodable { let durationSec: Double; let events: [Event] }

    @MainActor private static var renders: [String: (Data, Score)] = [:]

    /// Synthesis takes a beat on the watch, so each clock renders once per launch
    /// and paging back to it, or waking the screen, starts at once.
    @MainActor func rendered() async throws -> (Data, Score) {
        if let hit = Self.renders[source] { return hit }
        let job = Task.detached(priority: .userInitiated) { try audio() }
        let result = try await withTaskCancellationHandler { try await job.value } onCancel: { job.cancel() }
        if Self.renders.count >= 4 { Self.renders.removeAll() }
        Self.renders[source] = result
        return result
    }

    func audio() throws -> (Data, Score) {
        let score = try JSONDecoder().decode(Score.self, from: readScore("watchClock", source))
        let rate = 22050
        let count = Int((score.durationSec * Double(rate)).rounded())
        guard count > 0 else { throw URLError(.cannotDecodeContentData) }
        var samples = [Float](repeating: 0, count: count)
        var noise: UInt32 = 1
        var work = 0
        for note in score.events {
            try Task.checkCancellation()
            let start = max(0, Int(note.startSec * Double(rate)))
            let length = min(count, Int(min(score.durationSec, note.durationSec) * Double(rate)))
            work += length
            guard work <= rate * 320 else { throw NSError(domain: "ACClock", code: 1,
                userInfo: [NSLocalizedDescriptionKey: "This clock needs the full AC player."]) }
            guard length > 0 else { continue }
            let delta = note.frequency / Double(rate)
            var phase = 0.0
            for i in 0..<length {
                let wave: Double
                switch note.waveType {
                case "square": wave = phase < 0.5 ? 1 : -1
                case "sawtooth": wave = 2 * phase - 1
                case "triangle": wave = 4 * abs(phase - 0.5) - 1
                case "noise-white":
                    noise = noise &* 1664525 &+ 1013904223
                    wave = Double(noise) / Double(UInt32.max) * 2 - 1
                default: wave = sin(2 * .pi * phase)
                }
                let edge = min(1, Double(i) / 64, Double(length - i - 1) / 128)
                let decay = note.struck ? exp(-4 * Double(i) / Double(length)) : 1
                samples[(start + i) % count] += Float(wave * edge * decay * note.velocity)
                phase += delta
                phase -= floor(phase)
            }
        }
        let peak = samples.reduce(Float(1)) { max($0, abs($1)) }
        let pcm = samples.map { Int16($0 * (32000 / peak)).littleEndian }
        var wav = Data()
        func tag(_ text: String) { wav.append(contentsOf: text.utf8) }
        func number<T: FixedWidthInteger>(_ value: T) {
            withUnsafeBytes(of: value.littleEndian) { wav.append(contentsOf: $0) }
        }
        tag("RIFF"); number(UInt32(36 + count * 2)); tag("WAVEfmt "); number(UInt32(16))
        number(UInt16(1)); number(UInt16(1)); number(UInt32(rate)); number(UInt32(rate * 2))
        number(UInt16(2)); number(UInt16(16)); tag("data"); number(UInt32(count * 2))
        pcm.withUnsafeBytes { wav.append(contentsOf: $0) }
        return (wav, score)
    }
}

// Upcoming notes descend through the cyan NOW line as in clock.mjs drawFlowingNotes.
private struct ClockRoll {
    struct Bar {
        let start, end: Double
        let left, width: CGFloat
        let ink: Color
        let label: Text
    }
    let bars: [Bar]
    let duration, longest: Double

    init(_ score: NetworkClock.Score) {
        duration = score.durationSec
        longest = score.events.map(\.timelineDurationSec).max() ?? 0
        let scale: [Color] = [Pad.scale[0].color, .black, Pad.scale[1].color, .black, Pad.scale[2].color,
                              Pad.scale[3].color, .black, Pad.scale[4].color, .black, Pad.scale[5].color, .black, Pad.scale[6].color]
        bars = score.events.map { e in
            Bar(start: e.startSec, end: e.startSec + e.timelineDurationSec,
                left: CGFloat(e.track) / CGFloat(e.tracks), width: 1 / CGFloat(e.tracks),
                ink: scale[e.midi % 12], label: Text(Notepat.noteName(e.midi)).font(.custom(ACDial.lettering, size: 12)))
        }
    }

    func draw(_ ctx: GraphicsContext, _ size: CGSize, position: Double) {
        let nowY = size.height / 2
        let pixels = max(40, size.height / (2 * duration))
        let window = Double(nowY / pixels)
        let phase = position.truncatingRemainder(dividingBy: duration)
        let first = Int(floor((phase - window - longest) / duration))
        let last = Int(floor((phase + window) / duration))
        for cycle in first...last {
            let t = phase - Double(cycle) * duration
            var low = 0, high = bars.count
            while low < high {
                let mid = (low + high) / 2
                if bars[mid].start < t - window - longest { low = mid + 1 } else { high = mid }
            }
            for bar in bars[low...] {
                if bar.start > t + window { break }
                guard bar.end >= t - window else { continue }
                let top = nowY + (t - bar.end) * pixels
                let bottom = nowY + (t - bar.start) * pixels
                let rect = CGRect(x: size.width * bar.left, y: top, width: size.width * bar.width, height: max(1, bottom - top))
                var layer = ctx
                layer.opacity = t >= bar.end ? 0.33 : (t >= bar.start ? 1 : 0.72)
                layer.fill(Path(rect), with: .color(bar.ink))
                if rect.height > 15 && rect.width > 25 {
                    layer.draw(bar.label.foregroundColor(.white), at: CGPoint(x: rect.minX + 3, y: rect.midY), anchor: .leading)
                }
            }
        }
        ctx.fill(Path(CGRect(x: 0, y: nowY, width: size.width, height: 1.5)), with: .color(.cyan))
    }
}

struct ClockSurface: View {
    let clock: NetworkClock?
    let feedStatus: String
    /// Screen fully on: draw motion.
    let awake: Bool
    /// Still the app on the wrist, even dimmed: keep the loop going.
    let frontmost: Bool
    @State private var playing = true
    @State private var roll: ClockRoll?
    @Environment(\.accessibilityReduceMotion) private var reduceMotion
    @State private var status = ""
    @State private var player: AVAudioPlayer?

    var body: some View {
        GeometryReader { geometry in
            let width = geometry.size.width
            ZStack {
                ACDial.promptPurple
                if let roll, let player, awake && playing {
                    TimelineView(.animation(minimumInterval: reduceMotion ? 1 : 1.0 / 30)) { _ in
                        Canvas { context, size in roll.draw(context, size, position: player.currentTime) }
                    }
                    .opacity(0.43)
                    .accessibilityHidden(true)
                }
                TimelineView(.periodic(from: .now, by: awake && !reduceMotion ? 1 : 60)) { tick in
                    VStack(spacing: 3) {
                        Canvas { ctx, size in
                            let center = CGPoint(x: size.width / 2, y: size.height / 2)
                            let radius = min(center.x, center.y) - 3
                            func point(_ turn: Double, _ length: CGFloat) -> CGPoint {
                                CGPoint(x: center.x + sin(turn * 2 * .pi) * radius * length,
                                        y: center.y - cos(turn * 2 * .pi) * radius * length)
                            }
                            func stroke(_ turn: Double, _ start: CGFloat, _ end: CGFloat, _ ink: Color, _ weight: CGFloat) {
                                var path = Path()
                                path.move(to: point(turn, start))
                                path.addLine(to: point(turn, end))
                                ctx.stroke(path, with: .color(ink), lineWidth: weight)
                            }
                            for i in 0..<60 {
                                let major = i.isMultiple(of: 5)
                                stroke(Double(i)/60, major ? 0.79 : 0.95, 1,
                                       major ? Pad.scale[(i/5)%7].color : .white.opacity(0.55), major ? 4 : 1)
                            }
                            let t = Calendar.current.dateComponents([.hour, .minute, .second], from: tick.date)
                            let minute = Double(t.minute ?? 0) + Double(t.second ?? 0) / 60
                            stroke((Double((t.hour ?? 0)%12) + minute/60)/12, -0.1, 0.52, .white, 5)
                            stroke(minute/60, -0.12, 0.77, .pink, 3)
                            if awake && !reduceMotion && tick.cadence <= .seconds {
                                stroke(Double(t.second ?? 0)/60, -0.16, 0.9, .cyan, 1)
                            }
                        }
                        .frame(height: geometry.size.height * 0.50)
                        let time = tick.date.formatted(date: .omitted, time: .shortened)
                        ACType(text: time)
                            .foregroundStyle(.white)
                            .frame(width: width * 0.86, height: geometry.size.height * 0.20)
                            .accessibilityLabel(time)
                        if let clock {
                            Text("*" + clock.code + (playing ? "  Ⅱ" : "  ▸")).font(.caption2.monospaced())
                        }
                        if !status.isEmpty || clock == nil {
                            Text(status.isEmpty ? feedStatus : status).font(.caption2).lineLimit(2)
                        }
                    }
                    .shadow(color: .black, radius: 2)
                }
            }
            .contentShape(Rectangle())
            .onTapGesture { if clock != nil { playing.toggle() } }
            .accessibilityAction(named: playing ? "Pause clock" : "Play clock") { playing.toggle() }
        }
        .ignoresSafeArea()
        .onDisappear { player?.stop() }
        .task(id: clock?.code) {
            guard let clock else { return }
            status = "Loading…"
            do {
                let (data, score) = try await clock.rendered()
                let sound = try AVAudioPlayer(data: data)
                sound.numberOfLoops = -1
                sound.prepareToPlay()
                roll = ClockRoll(score)
                player = sound
                status = ""
                transport()
            } catch {
                guard !Task.isCancelled else { return }
                status = error.localizedDescription
                playing = false
            }
        }
        .onChange(of: playing && frontmost) { transport() }
        .onChange(of: awake) { transport() }
    }

    // AC clocks run on UTC, so every device lands on the same beat. If watchOS
    // silenced the loop while the wrist was down, waking rejoins the beat.
    private func transport() {
        guard let player else { return }
        guard playing && frontmost else { player.pause(); return }
        guard !player.isPlaying else { return }
        do {
            let session = AVAudioSession.sharedInstance()
            try session.setCategory(.ambient)
            try session.setActive(true)
            player.currentTime = Date.now.timeIntervalSince1970.truncatingRemainder(dividingBy: player.duration)
            guard player.play() else { throw NSError(domain: "ACClock", code: 2, userInfo: [NSLocalizedDescriptionKey: "Audio playback could not start."]) }
        } catch {
            status = error.localizedDescription
            playing = false
        }
    }
}
