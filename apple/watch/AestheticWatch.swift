import SwiftUI

@main
struct AestheticWatch: App {
    var body: some Scene { WindowGroup { WatchPieces() } }
}

private enum Piece: String, CaseIterable { case notepat, song, clock }

private struct WatchPieces: View {
    @Environment(\.scenePhase) private var phase
    @StateObject private var instrument = Notepat()
    @State private var piece: Piece = .clock
    @State private var octave = 4
    // Octave 8's upper C is MIDI 120 (C9, 8.4 kHz), near the top of the synth's MIDI range.
    private let octaves = 2...8
    @State private var songs: [WatchSong] = []
    @State private var songIndex = 0
    @State private var clocks = NetworkClock.cached
    @State private var clockIndex = 0
    @State private var feedStatus = "Loading clocks…"
    @FocusState private var crownFocused: Bool
    @State private var timingVisible = false
    @State private var longPressed = false  // so the long press's lift is not also a tap
    @State private var errorMessage: String?

    private var title: String {
        switch piece {
        case .notepat: return "notepat \(octave)"
        case .song: return songs.indices.contains(songIndex) ? "song \(songs[songIndex].id)" : "song"
        case .clock: return clocks.indices.contains(clockIndex) ? "*\(clocks[clockIndex].code)" : "clock"
        }
    }

    var body: some View {
        ZStack {
            switch piece {
            case .notepat:
                GeometryReader { geometry in
                    let side = min(geometry.size.width, geometry.size.height) / 3
                    Grid(horizontalSpacing: 0, verticalSpacing: 0) {
                        ForEach(0..<3) { row in
                            GridRow {
                                ForEach(0..<3) { col in
                                    let cell = row * 3 + col
                                    Group {
                                        if cell == 0 { cornerTile }
                                        else { padKey(cell - 1) }
                                    }
                                    .frame(width: side - 1, height: side - 1)
                                    .padding(0.5)
                                }
                            }
                        }
                    }
                    .modifier(PadFingers(side: side, down: { index, time in
                        let midi = 12 * (octave + 1) + Pad.scale[index].semitone
                        do { try instrument.press(midi, key: index + 1, touchTime: time) }
                        catch { errorMessage = error.localizedDescription }
                    }, up: { instrument.lift($0 + 1) }))
                    .frame(maxWidth: .infinity, maxHeight: .infinity, alignment: .bottom)
                }.ignoresSafeArea()
            case .song:
                if songs.indices.contains(songIndex) {
                    SongSurface(song: songs[songIndex], instrument: instrument) { errorMessage = $0.localizedDescription }
                        .id(songs[songIndex].id).ignoresSafeArea()
                } else { ProgressView() }
            case .clock:
                let clock = clocks.indices.contains(clockIndex) ? clocks[clockIndex] : nil
                ClockSurface(clock: clock, feedStatus: feedStatus,
                             awake: phase == .active, frontmost: phase != .background)
                    .id(clock?.code)
            }
        }
        .frame(maxWidth: .infinity, maxHeight: .infinity)
        .overlay(alignment: .topLeading) {
            if piece == .song {
                Text(title).font(.caption2.monospaced().bold()).foregroundStyle(.white)
                    .padding(.horizontal, 5).padding(.vertical, 1)
                    .background(.black.opacity(0.82), in: Capsule())
                    .padding(.leading, 5).allowsHitTesting(false)
            }
        }
        .persistentSystemOverlays(.hidden)
        .contentShape(Rectangle())
        // Notepat's fingers slide across the pads, so there only the corner tile swipes.
        .simultaneousGesture(DragGesture(minimumDistance: 24).onEnded { if piece != .notepat { swipe($0) } })
        .accessibilityScrollAction { edge in
            switch edge {
            case .leading: turnPage(1)
            case .trailing: turnPage(-1)
            case .top: adjust(1)
            case .bottom: adjust(-1)
            }
        }
        // In Notepat the crown belongs to VolumeKnob; elsewhere it picks the clock or song.
        .focusable(piece != .notepat)
        .focused($crownFocused)
        .defaultFocus($crownFocused, true)
        .digitalCrownRotation(selection, from: 0, through: Double(max(1, choices - 1)), by: 1,
                              sensitivity: .medium, isContinuous: choices > 1,
                              isHapticFeedbackEnabled: true)
        .onAppear { crownFocused = piece != .notepat }
        .onChange(of: piece) { crownFocused = piece != .notepat }
        .onOpenURL { url in
            guard url.scheme == "aesthetic", let host = url.host, let target = Piece(rawValue: host) else { return }
            piece = target
        }
        .onChange(of: phase == .active && piece != .clock, initial: true) { _, ready in
            if ready { try? instrument.prepare() } else { instrument.stop() }
        }
        .task {
            do { songs = try await Task.detached { try WatchSong.load() }.value }
            catch { errorMessage = error.localizedDescription }
            do {
                let ranked = try await NetworkClock.load()
                let selected = clocks.indices.contains(clockIndex) ? clocks[clockIndex].code : nil
                clockIndex = ranked.firstIndex { $0.code == selected } ?? 0
                clocks = ranked
                feedStatus = "No saved clocks"
            } catch { feedStatus = "Clocks offline" }
        }
        .alert("Playback unavailable", isPresented: Binding(get: { errorMessage != nil }, set: { if !$0 { errorMessage = nil } })) {
            Button("OK") { errorMessage = nil }
        } message: { Text(errorMessage ?? "") }
    }

    private var choices: Int {
        switch piece { case .notepat: return octaves.count; case .song: return songs.count; case .clock: return clocks.count }
    }

    private var selection: Binding<Double> {
        Binding(get: {
            switch piece { case .notepat: return Double(octave - octaves.lowerBound); case .song: return Double(songIndex); case .clock: return Double(clockIndex) }
        }, set: { value in
            guard choices > 0 else { return }
            let i = min(max(0, Int(value.rounded())), choices - 1)
            switch piece { case .notepat: octave = i + octaves.lowerBound; case .song: songIndex = i; case .clock: clockIndex = i }
        })
    }

    // Left and right turn the page; up and down step the octave, clock or song.
    private func swipe(_ drag: DragGesture.Value) {
        let dx = drag.translation.width, dy = drag.translation.height
        guard max(abs(dx), abs(dy)) > 28 else { return }
        if abs(dx) > abs(dy) { turnPage(dx < 0 ? 1 : -1) }
        else { adjust(dy < 0 ? 1 : -1) }
    }

    private func turnPage(_ direction: Int) {
        let pages = Piece.allCases
        let i = pages.firstIndex(of: piece)!
        piece = pages[(i + direction + pages.count) % pages.count]
    }

    // Swipes: octaves stop at the ends, clocks and songs wrap around.
    private func adjust(_ direction: Int) {
        guard choices > 0 else { return }
        let next = Int(selection.wrappedValue) + direction
        selection.wrappedValue = Double(piece == .notepat ? min(max(0, next), choices - 1)
                                                          : (next + choices) % choices)
    }

    private var cornerTile: some View {
        Button { if longPressed { longPressed = false } else { instrument.slide.toggle() } } label: {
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
                    Color.clear.frame(height: 30)
                    Text("oct \(octave)")
                    Text("slide").opacity(instrument.slide ? 1 : 0.3)
                }
            }
            .font(.system(size: 9, weight: .medium, design: .monospaced))
            .frame(maxWidth: .infinity, maxHeight: .infinity)
            .foregroundStyle(Color(red: 0.8, green: 1, blue: 0.16))
            .background(.black)
        }
        .buttonStyle(.plain)
        .simultaneousGesture(LongPressGesture(minimumDuration: 0.6).onEnded { _ in longPressed = true; timingVisible.toggle() })
        .highPriorityGesture(DragGesture(minimumDistance: 24).onEnded(swipe))
        .overlay {  // over the clear square above "oct" and "slide"
            VolumeKnob(awake: phase == .active)
                .frame(width: 30, height: 30).offset(y: -12)
                .opacity(timingVisible ? 0 : 1)
                .allowsHitTesting(false)
                .accessibilityLabel("Volume")
        }
        .accessibilityLabel(instrument.slide ? "Slide on" : "Slide off")
        .accessibilityAction(named: timingVisible ? "Hide render timing" : "Show render timing") { timingVisible.toggle() }
    }

    private func padKey(_ index: Int) -> some View {
        let pad = Pad.scale[index]
        let midi = 12 * (octave + 1) + pad.semitone
        return Text(pad.name).font(.system(.title3, design: .monospaced).bold())
            .foregroundStyle(index == 5 ? .white : .black)
            .frame(maxWidth: .infinity, maxHeight: .infinity)
            .background(pad.color)
            .accessibilityLabel(Notepat.noteName(midi))
            .accessibilityAddTraits(.isButton)
            .accessibilityAction {  // no finger to hold, so a plucked note
                do { try instrument.play(midi) } catch { errorMessage = error.localizedDescription }
            }
    }
}
