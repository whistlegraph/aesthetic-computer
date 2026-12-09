import SwiftUI
import WatchKit

/// The watch app is TrackDrum. Notepat (below) is shelved: put
/// `NotepatWatch()` back in the window to play it again.
@main
struct AestheticWatch: App {
    var body: some Scene { WindowGroup { TrackDrumWatch() } }
}

/// The watch app is notepat and nothing else: one tall grid of notes, four to
/// a row so each octave is notepat's 4 × 3, running down from C2 to B8. Past
/// the last note is the instrument: AC's sine or any of the 128 General MIDI
/// programs AC OS and Menuband play, and whether a note taps the wrist. The
/// crown scrolls it all like a list, a row a detent.
private struct NotepatWatch: View {
    @Environment(\.scenePhase) private var phase
    @Environment(\.accessibilityReduceMotion) private var reduceMotion
    @StateObject private var instrument = Notepat()
    @AppStorage("program") private var program = -1  // -1 is the sine
    @AppStorage("haptics") private var haptics = true
    private let notes = 36...119  // C2–B8: seven octaves, three rows each
    private var noteRows: Int { notes.count / 4 }
    // Past the notes: the sine, the name and the haptics; the 16 families
    // four by four; then the shown family's eight programs.
    private let settingRows = 7
    @State private var family = 0  // the family whose programs show
    @State private var row = 6.0     // where the crown settles: C4's row at the top
    @State private var scroll = 6.0  // rows scrolled past the top, between settles
    @State private var errorMessage: String?
    @State private var held: [Int: Int] = [:]     // fingers on each note
    @State private var ghosts: [Int: Date] = [:]  // notes lifted, and when

    var body: some View {
        GeometryReader { geometry in
            let side = max(1, geometry.size.width / 4)
            let rows = noteRows + settingRows
            let shown = geometry.size.height / side  // rows on screen, the partial one too
            let top = max(0, (Double(rows) - shown).rounded(.up))
            let first = max(0, Int(min(scroll, Double(rows)).rounded(.down)))
            let last = min(rows - 1, first + Int(shown.rounded(.up)))
            ZStack(alignment: .topLeading) {
                ForEach(Array(first...max(first, last)), id: \.self) { r in
                    Group {
                        if r < noteRows { noteRow(r, side: side) } else { settingRow(r - noteRows, side: side) }
                    }
                    .offset(y: CGFloat(Double(r) - scroll) * side)
                }
            }
            .frame(width: geometry.size.width, height: geometry.size.height, alignment: .topLeading)
            .clipped()
            .modifier(NoteFingers(side: side, scroll: scroll, notes: notes, down: { finger, midi, time in
                do { try instrument.press(midi, key: finger, touchTime: time) }
                catch { errorMessage = error.localizedDescription }
                buzz()
                light(midi)
            }, slide: { finger, from, to, time in
                // The finger's key cuts its last note as the new one strikes.
                try? instrument.press(to, key: finger, touchTime: time)
                buzz()
                unlight(from)
                light(to)
            }, up: { finger, midi in
                instrument.lift(finger)
                unlight(midi)
            }, tap: choose))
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
        .onAppear { family = max(0, program) / 8 }
        .onChange(of: phase == .active, initial: true) { _, ready in
            if ready {
                instrument.setProgram(program)
                try? instrument.prepare()
            } else { instrument.stop() }
        }
        .alert("Playback unavailable", isPresented: Binding(get: { errorMessage != nil }, set: { if !$0 { errorMessage = nil } })) {
            Button("OK") { errorMessage = nil }
        } message: { Text(errorMessage ?? "") }
    }

    private func move(to target: Double, top: Double) {
        row = min(max(0, target), top)
        withAnimation(.snappy(duration: 0.2)) { scroll = row }
    }

    /// A light tap on the wrist, if the settings allow it.
    private func buzz() { if haptics { WKInterfaceDevice.current().play(.click) } }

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

    // MARK: Notes

    private func noteRow(_ r: Int, side: CGFloat) -> some View {
        HStack(spacing: 0) {
            ForEach(0..<4) { col in noteKey(notes.lowerBound + r * 4 + col, side: side) }
        }
    }

    private func noteKey(_ midi: Int, side: CGFloat) -> some View {
        let isHeld = held[midi] != nil, lifted = ghosts[midi]
        let size = CGSize(width: side, height: side)
        let label = Text(NoteColor.label(midi))
            .font(.system(size: 14, weight: .heavy, design: .rounded))
            .foregroundStyle(NoteColor.text(midi))
        return Group {
            // Only a held or ghosting note redraws each frame.
            if isHeld || lifted != nil {
                TimelineView(.animation(minimumInterval: 1 / 30)) { frame in
                    let left = lifted.map { max(0, 1 - frame.date.timeIntervalSince($0) / NoteColor.ghostSeconds) }
                    Candy(size: size, fill: isHeld ? NoteColor.lit(midi, at: frame.date, still: reduceMotion) : NoteColor.color(midi),
                          lip: NoteColor.lip(midi), pressed: isHeld,
                          ghost: left.map { (NoteColor.ghost(midi), $0) }) { label }
                }
            } else {
                Candy(size: size, fill: NoteColor.color(midi), lip: NoteColor.lip(midi)) { label }
            }
        }
        .accessibilityElement(children: .ignore)
        .accessibilityLabel(Notepat.noteName(midi))
        .accessibilityAddTraits(.isButton)
        .accessibilityAction {  // no finger to hold, so a plucked note
            do { try instrument.play(midi) } catch { errorMessage = error.localizedDescription }
        }
    }

    // MARK: Settings, past the last note

    private func choose(row s: Int, col: Int) {
        switch s {
        case 0 where col == 0: pick(-1)
        case 0 where col == 3:
            haptics.toggle()
            buzz()
        case 0: preview()
        case 1...4:
            family = (s - 1) * 4 + col
            buzz()
        case 5...6: pick(family * 8 + (s - 5) * 4 + col)
        default: break
        }
    }

    private func pick(_ chosen: Int) {
        program = chosen
        instrument.setProgram(chosen)
        buzz()
        preview()
    }

    /// C5 for 0.4 s in what the pads now play, on a key no finger uses.
    private func preview() {
        try? instrument.press(72, key: 100)
        Task { @MainActor in
            try? await Task.sleep(for: .seconds(0.4))
            instrument.lift(100)
        }
    }

    private func settingRow(_ s: Int, side: CGFloat) -> some View {
        let size = CGSize(width: side, height: side)
        return HStack(spacing: 0) {
            if s == 0 {
                tile(size, fill: Color(white: 0.94), lip: Color(white: 0.5), pressed: program == -1, text: "sine") { pick(-1) }
                tile(CGSize(width: side * 2, height: side), fill: Color(white: 0.2), lip: Color(white: 0.36),
                     pressed: false, text: programName, ink: .white, action: preview)
                Candy(size: size, fill: haptics ? Color(hue: 0.4, saturation: 0.45, brightness: 0.95) : Color(white: 0.3),
                      lip: haptics ? Color(hue: 0.4, saturation: 0.6, brightness: 0.5) : Color(white: 0.45), pressed: haptics) {
                    VStack(spacing: 1) {
                        Image(systemName: "hand.tap.fill").font(.system(size: 15, weight: .bold))
                        Text(haptics ? "on" : "off").font(.system(size: 10, weight: .heavy, design: .rounded))
                    }
                    .foregroundStyle(haptics ? Color(white: 0.12) : Color(white: 0.75))
                }
                .accessibilityElement(children: .ignore)
                .accessibilityLabel("Haptics")
                .accessibilityValue(haptics ? "on" : "off")
                .accessibilityAddTraits(.isButton)
                .accessibilityAction { choose(row: 0, col: 3) }
            } else if s <= 4 {
                ForEach(0..<4) { col in
                    let f = (s - 1) * 4 + col
                    tile(size, fill: Self.candy(f), lip: Self.candy(f, lip: true), pressed: f == family,
                         text: Notepat.families[f]) { choose(row: s, col: col) }
                }
            } else {
                ForEach(0..<4) { col in
                    let p = family * 8 + (s - 5) * 4 + col
                    tile(size, fill: Self.candy(family, shade: col % 2), lip: Self.candy(family, lip: true),
                         pressed: p == program, text: Notepat.programs[p]) { pick(p) }
                }
            }
        }
    }

    private var programName: String {
        program < 0 ? "sine" : Notepat.families[program / 8] + "\n" + Notepat.programs[program]
    }

    /// A family's candy: sixteen hues around the wheel, pastel; its lip deeper.
    private static func candy(_ f: Int, lip: Bool = false, shade: Int = 0) -> Color {
        let hue = Double(f) / 16
        return lip ? Color(hue: hue, saturation: 0.7, brightness: 0.5)
                   : Color(hue: hue, saturation: shade == 0 ? 0.42 : 0.55, brightness: 0.97)
    }

    private func tile(_ size: CGSize, fill: Color, lip: Color, pressed: Bool, text: String,
                      ink: Color = Color(white: 0.12), action: @escaping () -> Void) -> some View {
        Candy(size: size, fill: fill, lip: lip, pressed: pressed) {
            Text(text)
                .font(.system(size: 11, weight: pressed ? .heavy : .bold, design: .rounded))
                .multilineTextAlignment(.center)
                .lineLimit(2)
                .minimumScaleFactor(0.6)
                .foregroundStyle(ink)
                .padding(.horizontal, 3)
        }
        .accessibilityElement(children: .ignore)
        .accessibilityLabel(text.replacingOccurrences(of: "\n", with: ", "))
        .accessibilityAddTraits(pressed ? [.isButton, .isSelected] : .isButton)
        .accessibilityAction { action() }
    }
}

/// A key drawn as a soft candy button: a rounded face lit from above, with a
/// gloss along its top, standing on a darker lip. Pressed, it sinks onto the
/// lip. A ghost is notepat's: a square shrinking to the center as it fades.
private struct Candy<Label: View>: View {
    let size: CGSize  // the cell; the key sits inside it with a small gutter
    let fill: Color
    let lip: Color
    var pressed = false
    var ghost: (color: Color, left: Double)?
    let label: Label

    init(size: CGSize, fill: Color, lip: Color, pressed: Bool = false,
         ghost: (color: Color, left: Double)? = nil, @ViewBuilder label: () -> Label) {
        self.size = size
        self.fill = fill
        self.lip = lip
        self.pressed = pressed
        self.ghost = ghost
        self.label = label()
    }

    var body: some View {
        let inset: CGFloat = 1.5
        let w = size.width - 2 * inset, h = size.height - 2 * inset
        let depth = max(2, (min(w, h) * 0.08).rounded())
        let shape = RoundedRectangle(cornerRadius: min(w, h) * 0.26, style: .continuous)
        ZStack(alignment: .top) {
            shape.fill(lip).frame(width: w, height: h - depth).offset(y: depth)
            ZStack {
                fill
                if let ghost {
                    Rectangle().fill(ghost.color.opacity(180 / 255 * ghost.left)).scaleEffect(ghost.left)
                }
                LinearGradient(colors: [.white.opacity(0.26), .white.opacity(0), .black.opacity(0.14)],
                               startPoint: .top, endPoint: .bottom)
                Capsule()
                    .fill(.white.opacity(pressed ? 0.12 : 0.34))
                    .frame(width: w * 0.58, height: max(2, h * 0.12))
                    .frame(maxHeight: .infinity, alignment: .top)
                    .padding(.top, h * 0.07)
                label
            }
            .frame(width: w, height: h - depth)
            .clipShape(shape)
            .offset(y: pressed ? depth * 0.75 : 0)
        }
        .frame(width: w, height: h, alignment: .top)
        .padding(inset)
    }
}
