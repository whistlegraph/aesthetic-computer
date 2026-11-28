import AppKit
import CoreVideo

/// Tiny numeric flat-map of all 128 General MIDI programs. 8 columns × 16
/// rows, one cell per program — number-only, family-colored background.
/// No scrolling, no names: a glance shows the whole instrument set.
/// Click a cell → onCommit; the popover commits the program and plays a
/// preview note in it.
///
/// Doubles as a low-resolution audio-reactive LED matrix: while the popover
/// is visible, each column shows the recent peak amplitude of one slice of
/// the live waveform, lighting cells from the bottom upward as a vintage
/// segmented meter. The grid stays clickable underneath.
///
/// Replaces the scrollable named-list because the named list ate the
/// popover's vertical real estate. The numeric map is ~224 × 224 px and
/// fits comfortably alongside the rest of the controls.
final class InstrumentListView: NSView {
    /// Set by the popover so the view can snapshot the synth's tap ring.
    weak var menuBand: MenuBandController?
    static let cols = 8
    static let rows = 16
    static let cellW: CGFloat = 28
    static let cellH: CGFloat = 14

    // MARK: - Grid layout (catalogue vs. measured timbre)

    /// Where the 128 programs sit in the grid.
    ///
    /// `.catalogue` is the original arrangement: cell *n* holds program *n*,
    /// so each row is one GM family. That ordering is the 1991 spec's
    /// numbering — cells are neighbours by catalogue number, not by sound.
    ///
    /// `.timbre` lays the same 128 cells out on measured coordinates
    /// (`GMTimbreLayout`, from `bin/gm-timbre-probe.c`): rows are brightness
    /// bands with the brightest on top, and bite increases left→right,
    /// following Wessel's Figure 1. Neighbours in the grid are then
    /// neighbours in the ear, which is the whole point of having a map.
    /// Family colours stay keyed to the program number, so in this mode the
    /// palette scatters — that scatter IS the finding.
    enum GridLayout: String { case catalogue, timbre }

    private static let layoutDefaultsKey = "instrumentGridLayout"

    /// Persisted grid layout. Escape hatch for anyone who wants the old map
    /// back: `defaults write <bundle-id> instrumentGridLayout catalogue`.
    static var gridLayout: GridLayout {
        get {
            let raw = UserDefaults.standard.string(forKey: layoutDefaultsKey) ?? ""
            return GridLayout(rawValue: raw) ?? .catalogue
        }
        set { UserDefaults.standard.set(newValue.rawValue, forKey: layoutDefaultsKey) }
    }

    /// Grid slot for a program under the active layout.
    static func slot(forProgram p: Int) -> Int {
        guard gridLayout == .timbre, p >= 0, p < GMTimbreLayout.slotForProgram.count
        else { return p }
        return GMTimbreLayout.slotForProgram[p]
    }

    /// Program drawn in a grid slot under the active layout. Inverse of
    /// `slot(forProgram:)`.
    static func program(inSlot s: Int) -> Int {
        guard gridLayout == .timbre, s >= 0, s < GMTimbreLayout.programAtSlot.count
        else { return s }
        return GMTimbreLayout.programAtSlot[s]
    }
    /// Special "instrument 0" addressable slot that lives in a full-width
    /// row ABOVE the 1-128 grid. Picking it engages MIDI passthrough mode
    /// (notes go out the virtual port instead of the internal synth).
    /// Replaces the old in-popover MIDI toggle switch with a visual peer of
    /// the patch slots, so the chooser is the single addressing surface.
    static let midiOutH: CGFloat = 18
    static let midiOutGap: CGFloat = 3
    /// Height of the radio-station strip that sits at the BOTTOM of the
    /// board, below the patch grid. Matches the MIDI-OUT row so the two
    /// full-width bands bookend the grid.
    static let stationRowH: CGFloat = midiOutH
    /// Height of the Fluoddity row below the radio strip — the evolvable
    /// particle-swarm voice plus its 🎲 (new species) and 🧬 (mutate) cells.
    static let fluodRowH: CGFloat = midiOutH

    static let preferredWidth:  CGFloat = cellW * CGFloat(cols)    // 224
    static let preferredHeight: CGFloat = midiOutH + midiOutGap    // top MIDI row
        + cellH * CGFloat(rows)                                    // patch grid
        + midiOutGap + stationRowH                                 // bottom radio row
        + midiOutGap + fluodRowH                                   // fluoddity row

    var selectedProgram: UInt8 = 0 { didSet { if selectedProgram != oldValue { needsDisplay = true } } }
    private(set) var hoveredProgram: UInt8?
    /// Visual hover is deliberately separate from `hoveredProgram`: moving
    /// the pointer should make every picker element feel clickable, while
    /// instrument preview audio remains press-and-drag only.
    private enum HoverTarget: Equatable {
        case mic
        case midiOut
        case sample
        case acPiano
        case whistle
        case program(Int)
        case radio(Int)
        case spotify
        case fluoddity
    }
    private var hoveredTarget: HoverTarget? {
        didSet {
            if hoveredTarget != oldValue {
                if let oldValue { setNeedsDisplay(hoverRect(oldValue)) }
                if let hoveredTarget { setNeedsDisplay(hoverRect(hoveredTarget)) }
            }
        }
    }
    /// Lit when the controller's `midiMode` is on. Drives the
    /// MIDI-OUT cell's filled/outlined appearance and tints the
    /// rest of the grid as deselected.
    var midiModeActive: Bool = false { didSet { if midiModeActive != oldValue { needsDisplay = true } } }
    var onCommit: ((Int) -> Void)?
    /// Fires when the user clicks the MIDI-OUT cell at the top of the
    /// grid. The popover wires this to `menuBand.toggleMIDIMode()`.
    var onMidiOutCommit: (() -> Void)?
    /// Fires when the SAMPLE cell (right end of the MIDI-OUT row) is clicked.
    /// The popover wires this to `menuBand.setSampleBackend(true)`.
    var onSampleCommit: (() -> Void)?
    /// True while the mic-sampler backend is active — fills the SAMPLE cell
    /// the same way `midiModeActive` fills MIDI OUT.
    var sampleBackendActive: Bool = false { didSet { if sampleBackendActive != oldValue { needsDisplay = true } } }
    /// Fires when the `1 PIANO cell (left of SAMPLE) is clicked. The popover
    /// wires this to `menuBand.setACPianoBackend(...)`.
    var onACPianoCommit: (() -> Void)?
    /// True while the AC grand piano backend is active — fills the cell.
    var acPianoActive: Bool = false { didSet { if acPianoActive != oldValue { needsDisplay = true } } }
    /// Fires when the `79 cell is clicked; wired to `menuBand.setWhistleBackend`.
    var onWhistleCommit: (() -> Void)?
    /// True while the AC whistle backend is active — fills the cell.
    var whistleActive: Bool = false { didSet { if whistleActive != oldValue { needsDisplay = true } } }
    /// When true, a MIC cell appears at the LEFT edge of the top row — the
    /// same mic Menu Band already uses for sampling, here routed to voice
    /// squawk. Driven by the About-window "Voice squawk" Advanced flag,
    /// so the cell is absent unless the user opted in.
    var squawkEnabled: Bool = false { didSet { if squawkEnabled != oldValue { needsDisplay = true } } }
    /// Fills the MIC cell while squawk is actively listening.
    var squawkListening: Bool = false { didSet { if squawkListening != oldValue { needsDisplay = true } } }
    /// Fires when the MIC cell is clicked — the host toggles listening.
    var onMicCommit: (() -> Void)?
    /// Fires whenever the hovered cell changes (including transitions to
    /// "no hover" → nil). Drives the controller's hover-preview note for
    /// sonic browsing.
    var onHover: ((Int?) -> Void)?
    /// Fires when an arrow key is processed. Reports the direction (0=←,
    /// 1=→, 2=↓, 3=↑) and whether the key is going down (true) or up
    /// (false). Used by the popover so the on-screen arrow-keys hint
    /// can highlight the specific direction while held.
    var onArrowKey: ((Int, Bool) -> Void)?
    /// Forwarded keyDown / keyUp for non-arrow keys. The popover wires
    /// this to `menuBand.handleLocalKey` so notepat / Ableton letter
    /// keys still play notes while the user is browsing the voice
    /// palette. Returns true when the key has been consumed as a
    /// music event.
    var onMusicKey: ((UInt16, Bool, Bool, NSEvent.ModifierFlags) -> Bool)?

    /// Radio-station chooser cells that sit in a full-width strip at the
    /// BOTTOM of the board, below the patch grid. Set by the host view;
    /// empty = no radio cells.
    var radioStations: [RadioStation] = [] { didSet { if radioStations != oldValue { needsDisplay = true } } }
    /// True while an internet station is the active CDJ Radio source.
    var radioBackendActive: Bool = false { didSet { if radioBackendActive != oldValue { needsDisplay = true } } }
    /// Which station id is currently tuned (highlighted when active).
    var selectedRadioStationID: String? { didSet { if selectedRadioStationID != oldValue { needsDisplay = true } } }
    /// Fires when the user clicks a radio-station cell.
    var onRadioCommit: ((RadioStation) -> Void)?
    /// Direct-download builds append Spotify to the same CDJ source strip.
    var spotifyEnabled: Bool = false { didSet { if spotifyEnabled != oldValue { needsDisplay = true } } }
    var spotifyActive: Bool = false { didSet { if spotifyActive != oldValue { needsDisplay = true } } }
    var onSpotifyCommit: (() -> Void)?

    /// True while the Fluoddity ecosystem backend owns melodic notes —
    /// fills the FLUODDITY cell the way `sampleBackendActive` fills SAMPLE,
    /// and starts the live trail-field strip animating inside the cell.
    var fluoddityActive: Bool = false {
        didSet { if fluoddityActive != oldValue { needsDisplay = true; updateFluodAnimTimer() } }
    }
    /// Fires when the FLUODDITY cell is clicked (host toggles the backend).
    var onFluoddityCommit: (() -> Void)?
    /// Supplies the most recent ecosystem's flow field for the live strip:
    /// FLUOD_FIELD_H rows × FLUOD_FIELD_W cols × 2 floats, row-major, or
    /// nil before any Fluoddity note has sounded.
    var fluodFieldSource: (() -> [Float]?)?
    /// Repaints the FLUODDITY cell while the backend is active so the
    /// swarm's trail field reads as a living picture, not a still.
    private var fluodAnimTimer: Timer?

    private struct CellArtwork: Hashable {
        let program: Int
        let selection: UInt8
        let layout: String
        let hovered, previewed: Bool
        let colors: [CGFloat]
    }
    private let cellArtwork = RasterArtworkCache<CellArtwork>(capacity: 384)
    var artworkCachingEnabled: Bool {
        get { cellArtwork.enabled }
        set { cellArtwork.enabled = newValue; needsDisplay = true }
    }
    var cachedCellRasterizations: Int { cellArtwork.rasterizations }

    private func hoverRect(_ target: HoverTarget) -> NSRect {
        switch target {
        case .mic: return micRect
        case .midiOut: return midiOutRect
        case .sample: return sampleRect
        case .acPiano: return acPianoRect
        case .whistle: return whistleRect
        case .program(let p): return cellRect(program: p)
        case .radio(let i): return radioStationRect(i)
        case .spotify: return spotifyRect
        case .fluoddity: return fluodMainRect
        }
    }

    private var trackingArea: NSTrackingArea?

    override var isFlipped: Bool { true }   // top-down rows, reading order
    /// Cells are clickable + drag-target — let `panel.isMovableByWindowBackground`
    /// kick in only on truly empty surfaces, not on the chooser.
    override var mouseDownCanMoveWindow: Bool { false }

    override init(frame frameRect: NSRect) {
        super.init(frame: frameRect)
        setFrameSize(NSSize(width: Self.preferredWidth, height: Self.preferredHeight))
    }
    required init?(coder: NSCoder) { fatalError() }

    override var intrinsicContentSize: NSSize {
        NSSize(width: Self.preferredWidth, height: Self.preferredHeight)
    }

    override func resetCursorRects() {
        super.resetCursorRects()
        addCursorRect(bounds, cursor: .pointingHand)
    }

    override func updateTrackingAreas() {
        super.updateTrackingAreas()
        if let ta = trackingArea { removeTrackingArea(ta) }
        removeAllToolTips()
        addToolTip(bounds, owner: self, userData: nil)
        let ta = NSTrackingArea(
            rect: bounds,
            options: [.mouseEnteredAndExited, .mouseMoved,
                      .activeAlways, .inVisibleRect],
            owner: self, userInfo: nil
        )
        addTrackingArea(ta)
        trackingArea = ta
    }

    func view(
        _ view: NSView,
        stringForToolTip tag: NSView.ToolTipTag,
        point: NSPoint,
        userData data: UnsafeMutableRawPointer?
    ) -> String {
        if isMicHit(point) {
            return "🦜 Squawk — click to toggle, tap ⌥⌘/ then Esc, or hold ⌘⌃⌥` to talk; types into the frontmost app"
        }
        if let i = radioStationIndex(at: point) {
            return "CDJ Radio · \(radioStations[i].name) — play alongside the piano"
        }
        if isSpotifyHit(point) {
            return "CDJ Radio · Spotify — juked playback through Menu Band effects"
        }
        if fluodMainRect.contains(point) {
            return "Fluoddity — every note is a particle ecosystem scanned as a wavetable; timbre drifts while you hold"
        }
        if isMidiOutHit(point) {
            return "0 MIDI OUT - route notes to the virtual MIDI port; local synth is muted"
        }
        if isACPianoHit(point) {
            return "`1 AC Grand Piano — the sampled piano from AC OS; type ` then 1"
        }
        if isWhistleHit(point) {
            return "`79 AC Whistle — a human whistle model, sine-smooth with breath; type ` then 7 9"
        }
        if let program = program(at: point) {
            return "\(program + 1) \(GeneralMIDI.programName(program)) - click to choose, drag to audition"
        }
        switch Self.gridLayout {
        case .timbre:
            return "1-128 are General MIDI voices, laid out by measured timbre — brighter up, more bite right; 0 is MIDI OUT"
        case .catalogue:
            return "1-128 are General MIDI voices in catalogue order; 0 is MIDI OUT"
        }
    }

    // MARK: - Geometry

    /// The 1-128 patch grid sits below the full-width MIDI-OUT row.
    private static var gridYOffset: CGFloat { midiOutH + midiOutGap }
    /// Total height of the 16-row patch grid.
    private static var gridHeight: CGFloat { cellH * CGFloat(rows) }
    /// Top edge (flipped coords) of the radio-station strip, which sits
    /// at the BOTTOM of the board, below the patch grid.
    private static var stationRowY: CGFloat {
        gridYOffset + gridHeight + midiOutGap
    }

    private func cellRect(program p: Int) -> NSRect {
        let s = Self.slot(forProgram: p)
        let col = s % Self.cols
        let row = s / Self.cols
        return NSRect(x: CGFloat(col) * Self.cellW,
                      y: Self.gridYOffset + CGFloat(row) * Self.cellH,
                      width: Self.cellW,
                      height: Self.cellH)
    }

    /// Each station cell spans an equal share of the full board width so
    /// the bottom strip reads as a balanced band, mirroring the full-width
    /// MIDI-OUT row at the top.
    private var stationCellWidth: CGFloat {
        let count = radioStations.count + (spotifyEnabled ? 1 : 0)
        guard count > 0 else { return 0 }
        return bounds.width / CGFloat(count)
    }

    private func radioStationRect(_ i: Int) -> NSRect {
        NSRect(x: CGFloat(i) * stationCellWidth, y: Self.stationRowY,
               width: stationCellWidth, height: Self.stationRowH)
    }

    /// Radio-cell index under a point in the bottom strip, or nil.
    private func radioStationIndex(at point: NSPoint) -> Int? {
        guard !radioStations.isEmpty else { return nil }
        guard point.y >= Self.stationRowY,
              point.y < Self.stationRowY + Self.stationRowH else { return nil }
        guard point.x >= 0, point.x < bounds.width else { return nil }
        let i = Int(point.x / stationCellWidth)
        return (i >= 0 && i < radioStations.count) ? i : nil
    }

    private var spotifyRect: NSRect {
        NSRect(x: CGFloat(radioStations.count) * stationCellWidth,
               y: Self.stationRowY, width: stationCellWidth,
               height: Self.stationRowH)
    }

    private func isSpotifyHit(_ point: NSPoint) -> Bool {
        spotifyEnabled && spotifyRect.contains(point)
    }

    /// Fluoddity row — full-width band BELOW the radio strip: the main
    /// toggle cell, then the 🎲 (new species) and 🧬 (mutate) cells carved
    /// off the right end, one grid-column wide each.
    private static var fluodRowY: CGFloat {
        stationRowY + stationRowH + midiOutGap
    }
    private var fluodMainRect: NSRect {
        NSRect(x: 0, y: Self.fluodRowY,
               width: bounds.width, height: Self.fluodRowH)
    }

    /// Render the live trail field into a tiny CGImage (one pixel per field
    /// cell, 128×16). Flow magnitude maps through a dark-indigo→white ramp;
    /// each frame auto-normalizes to its own peak so quiet ecosystems still
    /// show their form instead of a black bar.
    private func fluodFieldImage() -> CGImage? {
        guard let field = fluodFieldSource?(), field.count >= 128 * 16 * 2
        else { return nil }
        let w = 128, h = 16
        var mags = [Float](repeating: 0, count: w * h)
        var peak: Float = 1e-6
        for i in 0..<(w * h) {
            let fx = field[i * 2], fy = field[i * 2 + 1]
            let m = (fx * fx + fy * fy).squareRoot()
            mags[i] = m
            if m > peak { peak = m }
        }
        var rgba = [UInt8](repeating: 0, count: w * h * 4)
        for i in 0..<(w * h) {
            let t = (mags[i] / peak).squareRoot()   // lift faint trails
            let r: Float, g: Float, b: Float
            if t < 0.6 {                            // dark indigo → indigo
                let u = t / 0.6
                r = 24 + u * 70; g = 22 + u * 70; b = 64 + u * 166
            } else {                                // indigo → lavender-white
                let u = (t - 0.6) / 0.4
                r = 94 + u * 146; g = 92 + u * 146; b = 230 + u * 25
            }
            rgba[i * 4 + 0] = UInt8(min(255, r))
            rgba[i * 4 + 1] = UInt8(min(255, g))
            rgba[i * 4 + 2] = UInt8(min(255, b))
            rgba[i * 4 + 3] = 255
        }
        let cs = CGColorSpaceCreateDeviceRGB()
        return rgba.withUnsafeMutableBytes { buf -> CGImage? in
            guard let ctx = CGContext(
                data: buf.baseAddress, width: w, height: h,
                bitsPerComponent: 8, bytesPerRow: w * 4, space: cs,
                bitmapInfo: CGImageAlphaInfo.premultipliedLast.rawValue)
            else { return nil }
            return ctx.makeImage()
        }
    }

    /// Run a ~12 fps repaint of the FLUODDITY cell only while the backend
    /// is active and the view is in a window; idle costs nothing.
    private func updateFluodAnimTimer() {
        let want = fluoddityActive && window != nil
        if want, fluodAnimTimer == nil {
            let t = Timer.scheduledTimer(withTimeInterval: 1.0 / 12.0,
                                         repeats: true) { [weak self] _ in
                guard let self else { return }
                self.setNeedsDisplay(self.fluodMainRect)
            }
            t.tolerance = 0.03
            RunLoop.current.add(t, forMode: .eventTracking)
            fluodAnimTimer = t
        } else if !want {
            fluodAnimTimer?.invalidate()
            fluodAnimTimer = nil
        }
    }

    override func viewDidMoveToWindow() {
        super.viewDidMoveToWindow()
        updateFluodAnimTimer()
    }

    /// "0 MIDI OUT" cell — a full-width row at the TOP of the board, above
    /// the patch grid. Hit-test is exclusive of the patch grid below and
    /// the radio strip at the bottom.
    /// Width of the SAMPLE cell carved off the right end of the top row.
    private var sampleCellW: CGFloat { min(86, bounds.width * 0.32) }
    /// Custom-instrument cells between MIDI OUT and SAMPLE, labelled by the
    /// command that picks them (` then digits) — compact, the grid is 224 pt.
    private var acPianoCellW: CGFloat { 34 }
    private var whistleCellW: CGFloat { 40 }

    /// Width of the MIC cell carved off the LEFT end of the top row. Zero
    /// (absent) unless squawk is enabled, so the top row keeps its old
    /// two-cell shape for everyone else.
    private var micCellW: CGFloat { squawkEnabled ? 40 : 0 }

    /// MIC cell — sits at the far left of the top row, before MIDI OUT.
    private var micRect: NSRect {
        NSRect(x: 0, y: 0, width: micCellW, height: Self.midiOutH)
    }

    private var midiOutRect: NSRect {
        NSRect(x: micCellW, y: 0,
               width: bounds.width - micCellW - acPianoCellW - whistleCellW - sampleCellW,
               height: Self.midiOutH)
    }

    /// `79 cell — the AC whistle, between `1 and SAMPLE.
    private var whistleRect: NSRect {
        NSRect(x: bounds.width - sampleCellW - whistleCellW, y: 0,
               width: whistleCellW, height: Self.midiOutH)
    }

    private func isWhistleHit(_ point: NSPoint) -> Bool {
        whistleRect.contains(point)
    }

    /// `1 PIANO cell — the AC grand piano, between MIDI OUT and SAMPLE.
    private var acPianoRect: NSRect {
        NSRect(x: bounds.width - sampleCellW - whistleCellW - acPianoCellW, y: 0,
               width: acPianoCellW, height: Self.midiOutH)
    }

    private func isACPianoHit(_ point: NSPoint) -> Bool {
        acPianoRect.contains(point)
    }

    private func isMicHit(_ point: NSPoint) -> Bool {
        micCellW > 0 && micRect.contains(point)
    }

    /// SAMPLE cell — sits to the right of MIDI OUT on the top row.
    private var sampleRect: NSRect {
        NSRect(x: bounds.width - sampleCellW, y: 0,
               width: sampleCellW, height: Self.midiOutH)
    }

    private func isSampleHit(_ point: NSPoint) -> Bool {
        sampleRect.contains(point)
    }

    private func program(at point: NSPoint) -> Int? {
        guard bounds.contains(point) else { return nil }
        let yInGrid = point.y - Self.gridYOffset
        guard yInGrid >= 0 else { return nil }
        let col = Int(point.x / Self.cellW)
        let row = Int(yInGrid / Self.cellH)
        guard col >= 0, col < Self.cols, row >= 0, row < Self.rows else { return nil }
        let s = row * Self.cols + col
        return s < 128 ? Self.program(inSlot: s) : nil
    }

    private func isMidiOutHit(_ point: NSPoint) -> Bool {
        midiOutRect.contains(point)
    }

    private func hoverTarget(at point: NSPoint) -> HoverTarget? {
        if isMicHit(point) { return .mic }
        if isMidiOutHit(point) { return .midiOut }
        if isSampleHit(point) { return .sample }
        if isACPianoHit(point) { return .acPiano }
        if isWhistleHit(point) { return .whistle }
        if let program = program(at: point) { return .program(program) }
        if let station = radioStationIndex(at: point) { return .radio(station) }
        if isSpotifyHit(point) { return .spotify }
        if fluodMainRect.contains(point) { return .fluoddity }
        return nil
    }

    /// Hand-picked color per GM family (16 families × 8 programs each;
    /// each row of the 8-col grid is one family). RGB values mirror
    /// standard CSS named colors so the timbre→color mapping reads
    /// intuitively: pianos are ivory, brass is gold, strings firebrick,
    /// synth leads magenta, etc. Compared to the previous hue
    /// gradient, this gives every family a *meaning* — a glance at the
    /// grid tells you what kind of instrument lives there.
    static let familyPalette: [NSColor] = [
        NSColor(srgbRed: 1.00, green: 0.94, blue: 0.84, alpha: 1), // 0  Piano             — ivory
        NSColor(srgbRed: 0.28, green: 0.82, blue: 0.80, alpha: 1), // 1  Chromatic Perc.   — mediumturquoise
        NSColor(srgbRed: 0.58, green: 0.44, blue: 0.86, alpha: 1), // 2  Organ             — mediumpurple
        NSColor(srgbRed: 0.80, green: 0.52, blue: 0.25, alpha: 1), // 3  Guitar            — peru
        NSColor(srgbRed: 0.10, green: 0.10, blue: 0.44, alpha: 1), // 4  Bass              — midnightblue
        NSColor(srgbRed: 0.70, green: 0.13, blue: 0.13, alpha: 1), // 5  Strings           — firebrick
        NSColor(srgbRed: 1.00, green: 0.41, blue: 0.71, alpha: 1), // 6  Ensemble          — hotpink
        NSColor(srgbRed: 1.00, green: 0.84, blue: 0.00, alpha: 1), // 7  Brass             — gold
        NSColor(srgbRed: 0.13, green: 0.55, blue: 0.13, alpha: 1), // 8  Reed              — forestgreen
        NSColor(srgbRed: 0.53, green: 0.81, blue: 0.98, alpha: 1), // 9  Pipe              — lightskyblue
        NSColor(srgbRed: 1.00, green: 0.00, blue: 1.00, alpha: 1), // 10 Synth Lead        — magenta
        NSColor(srgbRed: 0.87, green: 0.63, blue: 0.87, alpha: 1), // 11 Synth Pad         — plum
        NSColor(srgbRed: 0.12, green: 0.56, blue: 1.00, alpha: 1), // 12 Synth Effects     — dodgerblue
        NSColor(srgbRed: 1.00, green: 0.39, blue: 0.28, alpha: 1), // 13 Ethnic            — tomato
        NSColor(srgbRed: 0.41, green: 0.41, blue: 0.41, alpha: 1), // 14 Percussive        — dimgray
        NSColor(srgbRed: 0.24, green: 0.70, blue: 0.44, alpha: 1), // 15 Sound Effects     — mediumseagreen
    ]

    /// Public color lookup for any GM program. Each family has a base
    /// hue (see `familyPalette`); each of the 8 voices inside a family
    /// gets its own shade derived from that base by walking
    /// brightness + saturation across the 8 slots. So every program
    /// (0–127) renders as a distinct, visually distinguishable color
    /// while still reading as a member of its family row.
    static func colorForProgram(_ p: Int) -> NSColor {
        let safe = max(0, min(127, p))
        let base = familyPalette[safe / 8]
        let slot = safe % 8
        // Walk brightness across slots: dimmest at slot 0, brightest at
        // slot 7. Range ±22% from the base. Saturation alternates so
        // adjacent shades never collapse to the same tonal value.
        let bDelta = (CGFloat(slot) - 3.5) / 3.5 * 0.22       // −0.22…+0.22
        let sDelta: CGFloat = (slot % 2 == 0) ? -0.10 : 0.10  // alternating
        // Convert to HSB in sRGB, shift, clamp, return.
        guard let hsb = base.usingColorSpace(.sRGB) else { return base }
        var h: CGFloat = 0, s: CGFloat = 0, b: CGFloat = 0, a: CGFloat = 0
        hsb.getHue(&h, saturation: &s, brightness: &b, alpha: &a)
        let s2 = max(0.05, min(1.0, s + sDelta))
        let b2 = max(0.10, min(1.0, b + bDelta))
        return NSColor(hue: h, saturation: s2, brightness: b2, alpha: a)
    }

    private func familyColor(forProgram p: Int) -> NSColor {
        Self.colorForProgram(p)
    }

    // MARK: - Drawing

    /// Bee-vision typography: program numbers grow toward the
    /// selected cell and shrink toward the edges of the grid. The
    /// selected cell renders biggest with a heavy weight; cells one
    /// step away render slightly smaller; faraway cells fall to the
    /// minimum size so the eye is drawn to the active voice.
    private static func numberFont(forDistance d: CGFloat, isSelected: Bool) -> NSFont {
        if isSelected {
            return NSFont.monospacedDigitSystemFont(ofSize: 13, weight: .black)
        }
        // Continuous falloff so neighbors of any direction get
        // proportional emphasis. Tuned so dist 1 ≈ 11pt, dist 4 ≈ 9pt
        // and the floor (dist 8+) stays at the original 8.5pt.
        let size = max(8.5, 12.0 - d * 0.85)
        let weight: NSFont.Weight = d <= 1.5 ? .bold : (d <= 3.0 ? .semibold : .medium)
        return NSFont.monospacedDigitSystemFont(ofSize: size, weight: weight)
    }

    override func draw(_ dirtyRect: NSRect) {
        super.draw(dirtyRect)
        // MIC cell — far left of the top row, present only when squawk is
        // enabled. Magenta so it reads distinctly from MIDI OUT (accent) and
        // SAMPLE (red); fills solid while actively listening.
        if micCellW > 0 {
            let micR = micRect
            if micR.intersects(dirtyRect) {
                let tint = NSColor.systemPink
                let hovered = hoveredTarget == .mic
                let cap = NSBezierPath(roundedRect: micR.insetBy(dx: 1.75, dy: 1.5),
                                       xRadius: 3, yRadius: 3)
                if squawkListening {
                    tint.withAlphaComponent(hovered ? 0.98 : 0.85).setFill(); cap.fill()
                    tint.setStroke(); cap.lineWidth = 1.4; cap.stroke()
                } else {
                    tint.withAlphaComponent(hovered ? 0.48 : 0.30).setFill(); cap.fill()
                    tint.withAlphaComponent(hovered ? 1.0 : 0.85).setStroke()
                    cap.lineWidth = hovered ? 1.4 : 1.0; cap.stroke()
                }
                let str = NSAttributedString(string: "🦜", attributes: [
                    .font: NSFont.systemFont(ofSize: 12, weight: .semibold),
                ])
                let size = str.size()
                str.draw(at: NSPoint(x: micR.midX - size.width / 2,
                                     y: micR.midY - size.height / 2))
            }
        }
        // MIDI OUT cell (slot 0) — full-width row at the TOP, accent-filled
        // when active, outlined when inactive. Draws first so the patch
        // grid renders below.
        let midiR = midiOutRect
        if midiR.intersects(dirtyRect) {
            let accent = NSColor.controlAccentColor
            let hovered = hoveredTarget == .midiOut
            let cap = NSBezierPath(roundedRect: midiR.insetBy(dx: 1.75, dy: 1.5),
                                   xRadius: 3, yRadius: 3)
            if midiModeActive {
                accent.withAlphaComponent(hovered ? 0.98 : 0.85).setFill()
                cap.fill()
                accent.setStroke()
                cap.lineWidth = 1.4
                cap.stroke()
            } else {
                accent.withAlphaComponent(hovered ? 0.48 : 0.30).setFill()
                cap.fill()
                accent.withAlphaComponent(hovered ? 1.0 : 0.85).setStroke()
                cap.lineWidth = hovered ? 1.4 : 1.0
                cap.stroke()
            }
            let labelText = "0  MIDI OUT"
            let labelColor: NSColor = midiModeActive ? .white : .labelColor
            let labelAttrs: [NSAttributedString.Key: Any] = [
                .font: NSFont.systemFont(ofSize: 10.5, weight: .semibold),
                .foregroundColor: labelColor,
                .kern: 0.4,
            ]
            let str = NSAttributedString(string: labelText, attributes: labelAttrs)
            let size = str.size()
            str.draw(at: NSPoint(x: midiR.midX - size.width / 2,
                                 y: midiR.midY - size.height / 2))
        }

        // SAMPLE cell — right end of the top row. Mirrors MIDI OUT: filled
        // when the sampler backend is active, outlined when inactive.
        let sampleR = sampleRect
        if sampleR.intersects(dirtyRect) {
            let tint = NSColor.systemRed
            let hovered = hoveredTarget == .sample
            let cap = NSBezierPath(roundedRect: sampleR.insetBy(dx: 1.75, dy: 1.5),
                                   xRadius: 3, yRadius: 3)
            if sampleBackendActive {
                tint.withAlphaComponent(hovered ? 0.98 : 0.85).setFill(); cap.fill()
                tint.setStroke(); cap.lineWidth = 1.4; cap.stroke()
            } else {
                tint.withAlphaComponent(hovered ? 0.48 : 0.30).setFill(); cap.fill()
                tint.withAlphaComponent(hovered ? 1.0 : 0.85).setStroke()
                cap.lineWidth = hovered ? 1.4 : 1.0; cap.stroke()
            }
            let labelColor: NSColor = sampleBackendActive ? .white : .labelColor
            let str = NSAttributedString(string: "SAMPLE", attributes: [
                .font: NSFont.systemFont(ofSize: 10.5, weight: .semibold),
                .foregroundColor: labelColor,
                .kern: 0.4,
            ])
            let size = str.size()
            str.draw(at: NSPoint(x: sampleR.midX - size.width / 2,
                                 y: sampleR.midY - size.height / 2))
        }

        // `1 PIANO cell — between MIDI OUT and SAMPLE. The AC grand piano,
        // the first custom instrument. Warm amber so it reads as a sampled
        // acoustic beside the red sampler and the accent MIDI cell.
        let pianoR = acPianoRect
        if pianoR.intersects(dirtyRect) {
            let tint = NSColor(srgbRed: 196/255, green: 132/255, blue: 40/255, alpha: 1)
            let hovered = hoveredTarget == .acPiano
            let cap = NSBezierPath(roundedRect: pianoR.insetBy(dx: 1.75, dy: 1.5),
                                   xRadius: 3, yRadius: 3)
            if acPianoActive {
                tint.withAlphaComponent(hovered ? 0.98 : 0.85).setFill(); cap.fill()
                tint.setStroke(); cap.lineWidth = 1.4; cap.stroke()
            } else {
                tint.withAlphaComponent(hovered ? 0.48 : 0.30).setFill(); cap.fill()
                tint.withAlphaComponent(hovered ? 1.0 : 0.85).setStroke()
                cap.lineWidth = hovered ? 1.4 : 1.0; cap.stroke()
            }
            let labelColor: NSColor = acPianoActive ? .white : .labelColor
            let str = NSAttributedString(string: "`1", attributes: [
                .font: NSFont.systemFont(ofSize: 10.5, weight: .semibold),
                .foregroundColor: labelColor,
                .kern: 0.4,
            ])
            let size = str.size()
            str.draw(at: NSPoint(x: pianoR.midX - size.width / 2,
                                 y: pianoR.midY - size.height / 2))
        }

        // `79 cell — the AC whistle. Sky blue: air.
        let whistleR = whistleRect
        if whistleR.intersects(dirtyRect) {
            let tint = NSColor(srgbRed: 72/255, green: 150/255, blue: 210/255, alpha: 1)
            let hovered = hoveredTarget == .whistle
            let cap = NSBezierPath(roundedRect: whistleR.insetBy(dx: 1.75, dy: 1.5),
                                   xRadius: 3, yRadius: 3)
            if whistleActive {
                tint.withAlphaComponent(hovered ? 0.98 : 0.85).setFill(); cap.fill()
                tint.setStroke(); cap.lineWidth = 1.4; cap.stroke()
            } else {
                tint.withAlphaComponent(hovered ? 0.48 : 0.30).setFill(); cap.fill()
                tint.withAlphaComponent(hovered ? 1.0 : 0.85).setStroke()
                cap.lineWidth = hovered ? 1.4 : 1.0; cap.stroke()
            }
            let labelColor: NSColor = whistleActive ? .white : .labelColor
            let str = NSAttributedString(string: "`79", attributes: [
                .font: NSFont.systemFont(ofSize: 10.5, weight: .semibold),
                .foregroundColor: labelColor,
                .kern: 0.4,
            ])
            let size = str.size()
            str.draw(at: NSPoint(x: whistleR.midX - size.width / 2,
                                 y: whistleR.midY - size.height / 2))
        }

        // Radio-station cells in the full-width strip at the BOTTOM, below
        // the patch grid. Teal (vs. the MIDI cell's accent) so the radio
        // strip reads distinctly; the tuned station fills solid while the
        // radio backend is active.
        for (i, st) in radioStations.enumerated() {
            let rr = radioStationRect(i)
            guard rr.intersects(dirtyRect) else { continue }
            let active = radioBackendActive && selectedRadioStationID == st.id
            let hovered = hoveredTarget == .radio(i)
            let teal = NSColor.systemTeal
            let cap = NSBezierPath(roundedRect: rr.insetBy(dx: 1.75, dy: 1.5),
                                   xRadius: 3, yRadius: 3)
            if active {
                teal.withAlphaComponent(hovered ? 0.98 : 0.85).setFill(); cap.fill()
                teal.setStroke(); cap.lineWidth = 1.4; cap.stroke()
            } else {
                teal.withAlphaComponent(hovered ? 0.48 : 0.30).setFill(); cap.fill()
                teal.withAlphaComponent(hovered ? 1.0 : 0.85).setStroke()
                cap.lineWidth = hovered ? 1.4 : 1.0; cap.stroke()
            }
            let attrs: [NSAttributedString.Key: Any] = [
                .font: NSFont.systemFont(ofSize: 9, weight: .semibold),
                .foregroundColor: (active ? NSColor.white : NSColor.labelColor)
                    .withAlphaComponent(active ? 1.0 : 0.8),
                .kern: 0.2,
            ]
            let str = NSAttributedString(string: st.label, attributes: attrs)
            let sz = str.size()
            str.draw(at: NSPoint(x: rr.midX - sz.width / 2, y: rr.midY - sz.height / 2))
        }

        if spotifyEnabled {
            let rr = spotifyRect
            let green = NSColor.systemGreen
            let hovered = hoveredTarget == .spotify
            let cap = NSBezierPath(
                roundedRect: rr.insetBy(dx: 1.75, dy: 1.5),
                xRadius: 3, yRadius: 3)
            if spotifyActive {
                green.withAlphaComponent(hovered ? 0.98 : 0.85).setFill(); cap.fill()
                green.setStroke(); cap.lineWidth = 1.4; cap.stroke()
            } else {
                green.withAlphaComponent(hovered ? 0.48 : 0.30).setFill(); cap.fill()
                green.withAlphaComponent(hovered ? 1.0 : 0.85).setStroke()
                cap.lineWidth = hovered ? 1.4 : 1; cap.stroke()
            }
            let attrs: [NSAttributedString.Key: Any] = [
                .font: NSFont.systemFont(ofSize: 8.2, weight: .semibold),
                .foregroundColor: (spotifyActive ? NSColor.white : NSColor.labelColor)
                    .withAlphaComponent(spotifyActive ? 1 : 0.8),
                .kern: 0.05,
            ]
            let label = NSAttributedString(string: "SPOTIFY", attributes: attrs)
            let size = label.size()
            label.draw(at: NSPoint(x: rr.midX - size.width / 2,
                                   y: rr.midY - size.height / 2))
        }

        // Fluoddity row — one full-width indigo band under the radio strip.
        // Idle it reads like SAMPLE/SPOTIFY; active, the cell becomes a live
        // picture of the most recent note's trail field — the same swarm the
        // ear is hearing, one pixel per field cell.
        if fluodMainRect.intersects(dirtyRect) {
            let rr = fluodMainRect
            let fluodTint = NSColor.systemIndigo
            let hovered = hoveredTarget == .fluoddity
            let cap = NSBezierPath(roundedRect: rr.insetBy(dx: 1.75, dy: 1.5),
                                   xRadius: 3, yRadius: 3)
            var fieldDrawn = false
            if fluoddityActive {
                fluodTint.withAlphaComponent(hovered ? 0.98 : 0.85).setFill(); cap.fill()
                if let img = fluodFieldImage(),
                   let cg = NSGraphicsContext.current?.cgContext {
                    NSGraphicsContext.current?.saveGraphicsState()
                    cap.addClip()
                    cg.interpolationQuality = .none   // crisp field cells
                    cg.draw(img, in: rr.insetBy(dx: 1.75, dy: 1.5))
                    NSGraphicsContext.current?.restoreGraphicsState()
                    fieldDrawn = true
                }
                fluodTint.setStroke(); cap.lineWidth = 1.4; cap.stroke()
            } else {
                fluodTint.withAlphaComponent(hovered ? 0.48 : 0.30).setFill(); cap.fill()
                fluodTint.withAlphaComponent(hovered ? 1.0 : 0.85).setStroke()
                cap.lineWidth = hovered ? 1.4 : 1.0; cap.stroke()
            }
            var attrs: [NSAttributedString.Key: Any] = [
                .font: NSFont.systemFont(ofSize: 10.5, weight: .semibold),
                .foregroundColor: fluoddityActive ? NSColor.white : .labelColor,
                .kern: 0.4,
            ]
            if fieldDrawn {   // keep the label legible over the living field
                let shadow = NSShadow()
                shadow.shadowColor = NSColor.black.withAlphaComponent(0.65)
                shadow.shadowBlurRadius = 2
                attrs[.shadow] = shadow
            }
            let str = NSAttributedString(string: "FLUODDITY", attributes: attrs)
            let size = str.size()
            str.draw(at: NSPoint(x: rr.midX - size.width / 2,
                                 y: rr.midY - size.height / 2))
        }

        // Ripple distance is measured in GRID space, not program-number space,
        // so the highlight radiates from where the selected cell actually is.
        let selectedSlot = Self.slot(forProgram: Int(selectedProgram))
        let selectedRow = selectedSlot / Self.cols
        let selectedCol = selectedSlot % Self.cols

        let colors = artworkColorKey(.windowBackgroundColor)
            + artworkColorKey(.labelColor) + artworkColorKey(.controlAccentColor)
        for p in 0..<128 {
            let r = cellRect(program: p)
            guard r.intersects(dirtyRect) else { continue }
            let key = CellArtwork(program: p, selection: selectedProgram,
                layout: Self.gridLayout.rawValue,
                hovered: hoveredTarget == .program(p), previewed: hoveredProgram == UInt8(p), colors: colors)
            cellArtwork.draw(key, in: r) { [self] in
            let fam = familyColor(forProgram: p)
            let slot = Self.slot(forProgram: p)
            let row = slot / Self.cols
            let col = slot % Self.cols
            let dx = CGFloat(col - selectedCol)
            let dy = CGFloat(row - selectedRow)
            let dist = sqrt(dx * dx + dy * dy)
            let isSelected = (selectedProgram == UInt8(p))
            let isHovered = hoveredTarget == .program(p)

            // Opaque base so the grid reads as a solid panel
            // sitting ON the popover's glass material rather than
            // letting the glass bleed through every cell. Window-
            // background → family-tinted overlay gives each cell
            // its rainbow-row identity without sacrificing
            // legibility against the liquid-glass behind.
            NSColor.windowBackgroundColor.setFill()
            NSBezierPath(rect: r).fill()
            if isSelected {
                // Selected cell: solid family color so the chosen
                // voice reads as the brightest cell in the grid.
                fam.withAlphaComponent(0.95).setFill()
                NSBezierPath(rect: r).fill()
            } else {
                // Family-tinted overlay at higher opacity now that
                // the cell has its own solid backdrop — chiclets
                // pop instead of fading into the glass.
                fam.withAlphaComponent(0.55).setFill()
                NSBezierPath(rect: r).fill()
                if hoveredProgram == UInt8(p) || isHovered {
                    NSColor.controlAccentColor.withAlphaComponent(0.35).setFill()
                    NSBezierPath(rect: r).fill()
                }
            }

            // Selected cells also respond on hover; their solid family fill
            // otherwise hid the passive-hover treatment used by the rest.
            if isSelected && isHovered {
                NSColor.white.withAlphaComponent(0.18).setFill()
                NSBezierPath(rect: r).fill()
            }

            // Chiclet-style keycap outline.
            let capPath = NSBezierPath(roundedRect: r.insetBy(dx: 1.75, dy: 1.5),
                                        xRadius: 2.5, yRadius: 2.5)
            // Selected cell gets a brighter ring so it reads as the
            // visual focus even without the radial pulse on top.
            let strokeAlpha: CGFloat = (isSelected || isHovered) ? 1.0 : 0.65
            fam.withAlphaComponent(strokeAlpha).setStroke()
            capPath.lineWidth = (isSelected || isHovered) ? 1.4 : 0.8
            capPath.stroke()

            // Bee-vision program number — biggest at the selected
            // cell, tapering with distance. Shadow on the selected
            // cell so the giant glyph lifts cleanly off the bg.
            let font = Self.numberFont(forDistance: dist, isSelected: isSelected)
            let textColor: NSColor
            let textAlpha: CGFloat
            if isSelected {
                textColor = .white
                textAlpha = 1.0
            } else {
                textColor = NSColor.labelColor
                // Distant cells fade toward gridroom-tone so the
                // selected one stays visually loudest.
                textAlpha = max(0.45, 0.95 - dist * 0.10)
            }
            var attrs: [NSAttributedString.Key: Any] = [
                .font: font,
                .foregroundColor: textColor.withAlphaComponent(textAlpha),
            ]
            if isSelected {
                let shadow = NSShadow()
                shadow.shadowColor = NSColor.black.withAlphaComponent(0.6)
                shadow.shadowOffset = NSSize(width: 0, height: -1)
                shadow.shadowBlurRadius = 2
                attrs[.shadow] = shadow
            }
            // Display 1-based labels (1-128) — internal program index
            // stays 0-127 for synth/MIDI compatibility. Slot 0 is the
            // virtual "MIDI OUT" address (handled by the toggle below
            // the grid); patches occupy 1-128.
            let str = NSAttributedString(string: String(p + 1), attributes: attrs)
            let size = str.size()
            str.draw(at: NSPoint(x: r.midX - size.width / 2,
                                 y: r.midY - size.height / 2))
            }
        }
    }

    // MARK: - Mouse

    // Visual hover is passive for every picker element. Audio preview stays
    // press-gated: the user has to mouseDown first; while held, dragging
    // across program cells sounds each one. mouseUp stops the sound and
    // commits the cell under the cursor.
    private var dragging = false

    override func mouseEntered(with event: NSEvent) {
        let point = convert(event.locationInWindow, from: nil)
        hoveredTarget = hoverTarget(at: point)
        if dragging { updatePreviewHover(at: point) }
    }
    override func mouseMoved(with event: NSEvent) {
        let point = convert(event.locationInWindow, from: nil)
        hoveredTarget = hoverTarget(at: point)
        if dragging { updatePreviewHover(at: point) }
    }
    override func mouseExited(with event: NSEvent) {
        hoveredTarget = nil
        if dragging, let prev = hoveredProgram {
            hoveredProgram = nil
            setNeedsDisplay(cellRect(program: Int(prev)))
            onHover?(nil)
        }
    }

    private func updatePreviewHover(at point: NSPoint) {
        let p = program(at: point).map { UInt8($0) }
        if p != hoveredProgram {
            let prev = hoveredProgram
            hoveredProgram = p
            if let prev = prev { setNeedsDisplay(cellRect(program: Int(prev))) }
            if let p = p { setNeedsDisplay(cellRect(program: Int(p))) }
            onHover?(p.map { Int($0) })
        }
    }

    override func mouseDown(with event: NSEvent) {
        // Take key focus on click so arrow-key navigation works
        // immediately after the user picks an initial cell.
        window?.makeFirstResponder(self)
        let pt = convert(event.locationInWindow, from: nil)
        hoveredTarget = hoverTarget(at: pt)
        // CDJ source cell — tune the independent deck to that station. Like
        // MIDI OUT, there's no audible preview, so it bypasses the drag path.
        if let i = radioStationIndex(at: pt) {
            onRadioCommit?(radioStations[i])
            return
        }
        if isSpotifyHit(pt) {
            onSpotifyCommit?()
            return
        }
        // MIC cell — far left of the top row. Toggles voice squawk.
        // No audible preview, so it bypasses the drag path.
        if isMicHit(pt) {
            onMicCommit?()
            return
        }
        // MIDI OUT cell — slot 0. Click toggles MIDI passthrough mode
        // via the controller. Bypasses the drag/preview path because
        // there's no audible preview to start.
        if isMidiOutHit(pt) {
            onMidiOutCommit?()
            return
        }
        // SAMPLE cell — switch to the mic-sampler backend. No audible preview.
        if isSampleHit(pt) {
            onSampleCommit?()
            return
        }
        // `1 PIANO cell — toggle the AC grand piano. No audible preview.
        if isACPianoHit(pt) {
            onACPianoCommit?()
            return
        }
        if isWhistleHit(pt) {
            onWhistleCommit?()
            return
        }
        // Fluoddity row — toggle the ecosystem backend / breed / mutate.
        // Like the other special cells there's no audible drag-preview.
        if fluodMainRect.contains(pt) {
            onFluoddityCommit?()
            return
        }
        dragging = true
        if let p = program(at: pt) {
            // Treat the press as a hover-into-this-cell so the preview note
            // and lit highlight start immediately on click.
            if hoveredProgram != UInt8(p) {
                let prev = hoveredProgram
                hoveredProgram = UInt8(p)
                if let prev = prev { setNeedsDisplay(cellRect(program: Int(prev))) }
                setNeedsDisplay(cellRect(program: p))
            }
            onHover?(p)
        }
    }

    override func mouseDragged(with event: NSEvent) {
        guard dragging else { return }
        let point = convert(event.locationInWindow, from: nil)
        hoveredTarget = hoverTarget(at: point)
        updatePreviewHover(at: point)
    }

    override func mouseUp(with event: NSEvent) {
        guard dragging else { return }
        dragging = false
        let pt = convert(event.locationInWindow, from: nil)
        hoveredTarget = hoverTarget(at: pt)
        // Release stops the preview note + clears the lit highlight, then
        // commits the cell that was under the cursor at release time. The
        // commit path will re-light the cell as the *selected* program.
        let prevHover = hoveredProgram
        hoveredProgram = nil
        if let prev = prevHover { setNeedsDisplay(cellRect(program: Int(prev))) }
        onHover?(nil)
        if let p = program(at: pt) {
            onCommit?(p)
        }
    }

    /// No-op kept for API compatibility with the popover (was needed when
    /// the list was scrollable; the numeric map shows everything at once).
    func scrollProgramIntoView(_ program: UInt8, animated: Bool = false) {}

    // MARK: - Keyboard

    override var acceptsFirstResponder: Bool { true }

    /// Arrow-key navigation across the 8 × 16 grid. Each move fires
    /// `onHover` for the new cell — same path as mouse-drag preview
    /// — so the held preview note moves with you and the chrome
    /// retints in real time. Releasing the key commits the cell that's
    /// currently selected (mirrors mouseDown→drag→mouseUp).
    override func keyDown(with event: NSEvent) {
        // Arrows walk the GRID, not the program numbering — under the timbre
        // layout "→" means "a little more bite", which is the only reading
        // that makes arrow-browsing musical.
        let cur = Self.slot(forProgram: Int(selectedProgram))
        var next = cur
        var dir = -1
        // Digit keys address slots directly: '0' picks MIDI OUT, '1'-'9'
        // pick programs 0-8 (display 1-9). Auto-repeat is suppressed so
        // a held digit doesn't re-toggle MIDI mode every tick. Multi-
        // digit entry for patches 10-128 isn't wired yet — single-digit
        // covers the common "0/1 quick toggle" case the user described.
        if !event.isARepeat,
           !event.modifierFlags.contains(.shift),
           let ch = event.charactersIgnoringModifiers, ch.count == 1,
           let digit = Int(ch), (0...9).contains(digit) {
            if digit == 0 {
                onMidiOutCommit?()
            } else {
                // onCommit's existing path turns MIDI off (if on) before
                // setting the program — same path the chooser click
                // uses, so the keyboard "1" matches "click slot 1".
                onCommit?(digit - 1)
            }
            return
        }
        switch event.keyCode {
        case 123: next = cur - 1;        dir = 0   // ←
        case 124: next = cur + 1;        dir = 1   // →
        case 125: next = cur + Self.cols; dir = 2  // ↓
        case 126: next = cur - Self.cols; dir = 3  // ↑
        default:
            // Not an arrow — forward to the music-key handler so
            // notepat letter keys still sound notes while the
            // popover holds key focus on this view. Pass auto-repeat
            // through here (the controller handles its own dedupe).
            let consumed = onMusicKey?(event.keyCode, true,
                                       event.isARepeat,
                                       event.modifierFlags) ?? false
            if !consumed { super.keyDown(with: event) }
            return
        }
        // Arrow path: ignore auto-repeat so each physical press moves
        // the selection by exactly one cell. The preview note started
        // on first-press still sustains as long as the key is held
        // (release in keyUp), satisfying "hold preview while held"
        // without bundling movement into auto-repeat.
        if event.isARepeat { return }
        next = max(0, min(127, next))
        onArrowKey?(dir, true)
        if next != cur {
            let nextProgram = Self.program(inSlot: next)
            // Update the lit cell + fire hover. The popover's onHover
            // handler already does the heavy lifting: stop the previous
            // preview note, retint chip + visualizer, start a new
            // preview note in the new program.
            selectedProgram = UInt8(nextProgram)
            onHover?(nextProgram)
        }
    }

    override func keyUp(with event: NSEvent) {
        switch event.keyCode {
        case 123, 124, 125, 126:
            let dir: Int
            switch event.keyCode {
            case 123: dir = 0
            case 124: dir = 1
            case 125: dir = 2
            default:  dir = 3
            }
            onArrowKey?(dir, false)
            // Release ends the preview and commits the currently-
            // selected cell (same mouseUp semantics).
            onHover?(nil)
            onCommit?(Int(selectedProgram))
        default:
            let consumed = onMusicKey?(event.keyCode, false, false,
                                       event.modifierFlags) ?? false
            if !consumed { super.keyUp(with: event) }
        }
    }
}
