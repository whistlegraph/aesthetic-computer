import SwiftUI

@main
struct AestheticWatch: App {
    var body: some Scene { WindowGroup { NotepatWatch() } }
}

/// The watch app is notepat and nothing else. Its octaves stack upward like
/// one tall grid, and the crown scrolls a 3 × 3 window through them, showing
/// parts of two octaves mid-turn and settling on one when it stops.
private struct NotepatWatch: View {
    @Environment(\.scenePhase) private var phase
    @StateObject private var instrument = Notepat()
    // Octave 8's upper C is MIDI 120 (C9, 8.4 kHz), near the top of the synth's MIDI range.
    private let octaves = 2...8
    @State private var octave = 4.0  // where the crown settles
    @State private var scroll = 4.0  // where the window is, between settles
    @AppStorage("notepatVolume") private var volume = 0.7
    @State private var dragVolume: Double?  // volume when a corner drag began
    @State private var timingVisible = false
    @State private var longPressed = false  // so the long press's lift is not also a tap
    @State private var errorMessage: String?
    @State private var lit: Set<PadSpot> = []        // pads under a finger
    @State private var ghosts: [PadSpot: Date] = [:]  // pads lifted, and when
    @Environment(\.accessibilityReduceMotion) private var reduceMotion

    var body: some View {
        GeometryReader { geometry in
            let side = min(geometry.size.width, geometry.size.height) / 3
            let low = Int(scroll.rounded(.down))
            ZStack(alignment: .top) {
                ForEach([low, low + 1].filter(octaves.contains), id: \.self) { o in
                    block(o, side: side).offset(y: CGFloat(scroll - Double(o)) * 3 * side)
                }
            }
            .frame(width: 3 * side, height: 3 * side, alignment: .top)
            .clipped()
            .modifier(PadFingers(side: side, scroll: scroll, octaves: octaves, down: { spot, time in
                do { try instrument.press(spot.midi, key: spot.key, touchTime: time) }
                catch { errorMessage = error.localizedDescription }
                lit.insert(spot)
                ghosts[spot] = nil
            }, up: { spot in
                instrument.lift(spot.key)
                lit.remove(spot)
                let lifted = Date.now
                ghosts[spot] = lifted
                Task { @MainActor in
                    try? await Task.sleep(for: .seconds(Pad.ghostSeconds))
                    if ghosts[spot] == lifted { ghosts[spot] = nil }
                }
            }))
            .frame(maxWidth: .infinity, maxHeight: .infinity, alignment: .bottom)
        }
        .ignoresSafeArea()
        .persistentSystemOverlays(.hidden)
        .focusable()
        .digitalCrownRotation(detent: $octave, from: Double(octaves.lowerBound), through: Double(octaves.upperBound),
                              by: 1, sensitivity: .low, isContinuous: false, isHapticFeedbackEnabled: true,
                              onChange: { scroll = $0.offset },
                              onIdle: { withAnimation(.snappy(duration: 0.2)) { scroll = octave } })
        .accessibilityScrollAction { edge in
            switch edge {
            case .top: step(1)
            case .bottom: step(-1)
            default: break
            }
        }
        .onChange(of: phase == .active, initial: true) { _, ready in
            if ready { try? instrument.prepare() } else { instrument.stop() }
        }
        .onChange(of: volume, initial: true) { instrument.volume = volume }
        .alert("Playback unavailable", isPresented: Binding(get: { errorMessage != nil }, set: { if !$0 { errorMessage = nil } })) {
            Button("OK") { errorMessage = nil }
        } message: { Text(errorMessage ?? "") }
    }

    private func step(_ direction: Int) {
        octave = min(max(Double(octaves.lowerBound), octave + Double(direction)), Double(octaves.upperBound))
        withAnimation(.snappy(duration: 0.2)) { scroll = octave }
    }

    /// One octave of the stack: its corner tile and its eight pads.
    private func block(_ o: Int, side: CGFloat) -> some View {
        Grid(horizontalSpacing: 0, verticalSpacing: 0) {
            ForEach(0..<3) { row in
                GridRow {
                    ForEach(0..<3) { col in
                        let cell = row * 3 + col
                        Group {
                            if cell == 0 { cornerTile(o) }
                            else { padKey(PadSpot(octave: o, pad: cell - 1)) }
                        }
                        .frame(width: side - 1, height: side - 1)
                        .padding(0.5)
                    }
                }
            }
        }
    }

    /// Tap: slide mode. Drag up or down: volume. Long press: render timing.
    private func cornerTile(_ o: Int) -> some View {
        let lime = Color(red: 0.8, green: 1, blue: 0.16)
        return Button { if longPressed { longPressed = false } else { instrument.slide.toggle() } } label: {
            VStack(spacing: 1) {
                if timingVisible {
                    TimelineView(.periodic(from: .now, by: 0.35)) { _ in
                        let times = instrument.timing
                        if times.isEmpty { Text("tap") }
                        else {
                            Text(String(format: "%.1f", times[(times.count - 1) / 2]))
                                .font(.headline.monospacedDigit())
                            Text(String(format: "p95 %.1f", times[Int(ceil(0.95 * Double(times.count))) - 1]))
                        }
                    }
                    Text("ms")
                } else {
                    ZStack(alignment: .bottom) {  // the volume
                        Capsule().fill(lime.opacity(0.25))
                        Capsule().fill(lime).frame(height: max(4, 26 * volume))
                    }
                    .frame(width: 5, height: 26).padding(.bottom, 3)
                    Text("oct \(o)")
                    Text("slide").opacity(instrument.slide ? 1 : 0.3)
                }
            }
            .font(.system(size: 9, weight: .medium, design: .monospaced))
            .frame(maxWidth: .infinity, maxHeight: .infinity)
            .foregroundStyle(lime)
            .background(.black)
        }
        .buttonStyle(.plain)
        .simultaneousGesture(LongPressGesture(minimumDuration: 0.6).onEnded { _ in longPressed = true; timingVisible.toggle() })
        .highPriorityGesture(DragGesture(minimumDistance: 6)
            .onChanged { drag in
                let from = dragVolume ?? volume
                dragVolume = from
                volume = min(1, max(0, from - drag.translation.height / 90))
            }
            .onEnded { _ in dragVolume = nil })
        .accessibilityLabel("Octave \(o), slide \(instrument.slide ? "on" : "off")")
        .accessibilityAdjustableAction { direction in
            switch direction {
            case .increment: volume = min(1, volume + 0.1)
            case .decrement: volume = max(0, volume - 0.1)
            @unknown default: break
            }
        }
        .accessibilityAction(named: timingVisible ? "Hide render timing" : "Show render timing") { timingVisible.toggle() }
    }

    private func padFace(_ pad: Pad, held: Bool, lifted: Date?, now: Date) -> some View {
        ZStack {
            if held { pad.lit(at: now, still: reduceMotion) }
            else {
                pad.color
                if let lifted {
                    let left = max(0, 1 - now.timeIntervalSince(lifted) / Pad.ghostSeconds)
                    Pad.ghost.opacity(180 / 255 * left).scaleEffect(left)
                }
            }
        }
    }

    private func padKey(_ spot: PadSpot) -> some View {
        let pad = Pad.scale[spot.pad]
        let held = lit.contains(spot), lifted = ghosts[spot]
        return Text(pad.name).font(.system(.title3, design: .monospaced).bold())
            .foregroundStyle(spot.pad == 5 ? .white : .black)
            .frame(maxWidth: .infinity, maxHeight: .infinity)
            .background {
                // Only a held or ghosting pad redraws each frame.
                if held || lifted != nil {
                    TimelineView(.animation(minimumInterval: 1 / 30)) { frame in
                        padFace(pad, held: held, lifted: lifted, now: frame.date)
                    }
                } else { pad.color }
            }
            .accessibilityLabel(Notepat.noteName(spot.midi))
            .accessibilityAddTraits(.isButton)
            .accessibilityAction {  // no finger to hold, so a plucked note
                do { try instrument.play(spot.midi) } catch { errorMessage = error.localizedDescription }
            }
    }
}
