import SwiftUI

@main
struct AestheticWatch: App {
    var body: some Scene { WindowGroup { NotepatWatch() } }
}

/// The watch app is notepat and nothing else: one tall grid of notes, four to
/// a row so each octave is notepat's 4 × 3, running down from C2 to B8. The
/// crown scrolls it like a list, a row a detent.
private struct NotepatWatch: View {
    @Environment(\.scenePhase) private var phase
    @Environment(\.accessibilityReduceMotion) private var reduceMotion
    @StateObject private var instrument = Notepat()
    private let notes = 36...119  // C2–B8: seven octaves, three rows each
    private var rows: Int { notes.count / 4 }
    @State private var row = 6.0     // where the crown settles: C4's row at the top
    @State private var scroll = 6.0  // rows scrolled past the top, between settles
    @State private var errorMessage: String?
    @State private var held: [Int: Int] = [:]     // fingers on each note
    @State private var ghosts: [Int: Date] = [:]  // notes lifted, and when

    var body: some View {
        GeometryReader { geometry in
            let side = max(1, geometry.size.width / 4)
            let shown = geometry.size.height / side  // rows on screen, the partial one too
            let top = max(0, (Double(rows) - shown).rounded(.up))
            let first = max(0, Int(min(scroll, Double(rows)).rounded(.down)))
            let last = min(rows - 1, first + Int(shown.rounded(.up)))
            ZStack(alignment: .topLeading) {
                ForEach(Array(first...max(first, last)), id: \.self) { r in
                    rowView(r, side: side).offset(y: CGFloat(Double(r) - scroll) * side)
                }
            }
            .frame(width: geometry.size.width, height: geometry.size.height, alignment: .topLeading)
            .clipped()
            .modifier(NoteFingers(side: side, scroll: scroll, notes: notes, down: { finger, midi, time in
                do { try instrument.press(midi, key: finger, touchTime: time) }
                catch { errorMessage = error.localizedDescription }
                light(midi)
            }, slide: { finger, from, to, time in
                try? instrument.glide(to, key: finger, touchTime: time)
                unlight(from)
                light(to)
            }, up: { finger, midi in
                instrument.lift(finger)
                unlight(midi)
            }))
            .focusable()
            .digitalCrownRotation(detent: $row, from: 0, through: top, by: 1, sensitivity: .medium,
                                  isContinuous: false, isHapticFeedbackEnabled: true,
                                  onChange: { scroll = $0.offset },
                                  onIdle: { withAnimation(.snappy(duration: 0.2)) { scroll = row } })
            .accessibilityScrollAction { edge in  // an octave at a time
                switch edge {
                case .top: move(to: row - 3, top: top)
                case .bottom: move(to: row + 3, top: top)
                default: break
                }
            }
        }
        .ignoresSafeArea()
        ._statusBarHidden(true)  // no system clock over the grid
        .persistentSystemOverlays(.hidden)
        .onChange(of: phase == .active, initial: true) { _, ready in
            if ready { try? instrument.prepare() } else { instrument.stop() }
        }
        .alert("Playback unavailable", isPresented: Binding(get: { errorMessage != nil }, set: { if !$0 { errorMessage = nil } })) {
            Button("OK") { errorMessage = nil }
        } message: { Text(errorMessage ?? "") }
    }

    private func move(to target: Double, top: Double) {
        row = min(max(0, target), top)
        withAnimation(.snappy(duration: 0.2)) { scroll = row }
    }

    private func light(_ midi: Int) {
        held[midi, default: 0] += 1
        ghosts[midi] = nil
    }

    private func unlight(_ midi: Int) {
        guard let fingers = held[midi] else { return }
        if fingers > 1 { held[midi] = fingers - 1; return }
        held[midi] = nil
        let lifted = Date.now
        ghosts[midi] = lifted
        Task { @MainActor in
            try? await Task.sleep(for: .seconds(NoteColor.ghostSeconds))
            if ghosts[midi] == lifted { ghosts[midi] = nil }
        }
    }

    private func rowView(_ r: Int, side: CGFloat) -> some View {
        HStack(spacing: 0) {
            ForEach(0..<4) { col in
                noteKey(notes.lowerBound + r * 4 + col)
                    .frame(width: side - 1, height: side - 1)
                    .padding(0.5)
            }
        }
    }

    private func noteFace(_ midi: Int, held: Bool, lifted: Date?, now: Date) -> some View {
        ZStack {
            if held { NoteColor.lit(midi, at: now, still: reduceMotion) }
            else {
                NoteColor.color(midi)
                if let lifted {
                    let left = max(0, 1 - now.timeIntervalSince(lifted) / NoteColor.ghostSeconds)
                    NoteColor.ghost(midi).opacity(180 / 255 * left).scaleEffect(left)
                }
            }
        }
    }

    private func noteKey(_ midi: Int) -> some View {
        let isHeld = held[midi] != nil, lifted = ghosts[midi]
        return Text(NoteColor.label(midi))
            .font(.system(size: 13, weight: .bold, design: .monospaced))
            .foregroundStyle(NoteColor.text(midi))
            .frame(maxWidth: .infinity, maxHeight: .infinity)
            .background {
                // Only a held or ghosting note redraws each frame.
                if isHeld || lifted != nil {
                    TimelineView(.animation(minimumInterval: 1 / 30)) { frame in
                        noteFace(midi, held: isHeld, lifted: lifted, now: frame.date)
                    }
                } else { NoteColor.color(midi) }
            }
            .accessibilityLabel(Notepat.noteName(midi))
            .accessibilityAddTraits(.isButton)
            .accessibilityAction {  // no finger to hold, so a plucked note
                do { try instrument.play(midi) } catch { errorMessage = error.localizedDescription }
            }
    }
}
