import AppKit
import Carbon
import GameController

/// The lightest possible hover: an NSButton that reports enter/exit and shows a
/// pointing hand, and changes NOTHING about how it draws. Every other control in
/// the popover was a plain `NSButton` with no hover feedback at all — only the
/// Why-this-Keymap chip (a `HoverLinkButton`) responded to the cursor, so the
/// panel felt inert everywhere else.
///
/// This is deliberately not `HoverLinkButton`. That one paints a layer-backed
/// chip, which would restyle the system-bordered buttons (Quit / Keymap /
/// About) into something non-native. Here the subclass only *reports* hover;
/// each call site decides what to brighten — an icon's `contentTintColor`, or a
/// title's foreground color — so the buttons look exactly as they did at rest
/// and merely respond when the cursor arrives.
class HoverFeedbackButton: NSButton {
    /// Called with true on mouseEntered, false on mouseExited.
    var onHoverChange: ((Bool) -> Void)?
    private var hoverTrackingArea: NSTrackingArea?
    /// The button's own title, stashed while a hover override is painted over
    /// it, plus the override we actually painted — so on exit we can tell our
    /// own handiwork from a title the button rewrote for itself mid-hover.
    /// See `titleBrightensOnHover`.
    fileprivate var titleBeforeHover: NSAttributedString?
    fileprivate var hoverTitleShown: NSAttributedString?

    override func resetCursorRects() {
        addCursorRect(bounds, cursor: .pointingHand)
    }

    override func updateTrackingAreas() {
        super.updateTrackingAreas()
        if let ta = hoverTrackingArea { removeTrackingArea(ta) }
        let ta = NSTrackingArea(
            rect: bounds,
            options: [.mouseEnteredAndExited, .activeAlways, .inVisibleRect],
            owner: self,
            userInfo: nil
        )
        addTrackingArea(ta)
        hoverTrackingArea = ta
    }

    override func mouseEntered(with event: NSEvent) { onHoverChange?(true) }
    override func mouseExited(with event: NSEvent) { onHoverChange?(false) }

    /// Brighten an icon button's tint on hover. `idle` is restored on exit, so
    /// the resting appearance is untouched.
    func tintOnHover(idle: NSColor, hover: NSColor) {
        contentTintColor = idle
        onHoverChange = { [weak self] hovered in
            self?.contentTintColor = hovered ? hover : idle
        }
    }

    /// Brighten a titled button's text on hover, preserving every other
    /// attribute (font, alignment) of its title.
    ///
    /// The title is read LIVE on each hover, never captured at wiring time —
    /// these buttons rewrite their own titles as state changes (the shortcut
    /// buttons repaint the current key combo, the palette toggle flips
    /// Show/Hide), so a captured copy would resurrect a stale label the moment
    /// the cursor touched it.
    func titleBrightensOnHover(hoverColor: NSColor = .labelColor) {
        onHoverChange = { [weak self] hovered in
            guard let self else { return }
            guard hovered else {
                // Restore only if our own override is still what's on screen.
                // These buttons rewrite their titles from state — click the
                // shortcut button and it becomes "Press keys…" while the cursor
                // is still on it — and blindly restoring the stash would undo
                // that the instant the cursor left.
                if let stash = self.titleBeforeHover {
                    if self.attributedTitle == self.hoverTitleShown {
                        self.attributedTitle = stash
                    }
                    self.titleBeforeHover = nil
                    self.hoverTitleShown = nil
                }
                return
            }
            let current = self.attributedTitle
            self.titleBeforeHover = current
            let lifted = NSMutableAttributedString(attributedString: current)
            lifted.addAttribute(
                .foregroundColor, value: hoverColor,
                range: NSRange(location: 0, length: lifted.length))
            self.attributedTitle = lifted
            self.hoverTitleShown = lifted
        }
    }
}

/// A small physical entry point for Juke. The offset glint makes rotation
/// legible; Reduce Motion users keep the same disc without animation.
private final class SpinningDiscGlyph: NSView {
    private let spinningLayer = CALayer()
    private var renderedSize = NSSize.zero

    override init(frame frameRect: NSRect) {
        super.init(frame: frameRect)
        wantsLayer = true
        layer?.addSublayer(spinningLayer)
    }

    required init?(coder: NSCoder) { fatalError() }

    override var isOpaque: Bool { false }

    private static func renderDisc(size: NSSize) -> CGImage? {
        guard size.width > 0, size.height > 0 else { return nil }
        let image = NSImage(size: size)
        image.lockFocus()

        let bounds = NSRect(origin: .zero, size: size)
        let discRect = bounds.insetBy(dx: 1, dy: 1)
        let disc = NSBezierPath(ovalIn: discRect)
        NSGradient(colors: [
            NSColor(srgbRed: 0.55, green: 0.86, blue: 1.0, alpha: 1),
            NSColor.white,
            NSColor(srgbRed: 0.48, green: 0.60, blue: 0.92, alpha: 1),
        ])?.draw(in: disc, angle: 32)

        NSColor.white.withAlphaComponent(0.72).setStroke()
        let groove = NSBezierPath(ovalIn: discRect.insetBy(dx: 3.2, dy: 3.2))
        groove.lineWidth = 0.7
        groove.stroke()

        NSColor(srgbRed: 0.18, green: 0.38, blue: 0.75, alpha: 0.95).setFill()
        NSBezierPath(ovalIn: NSRect(x: bounds.midX + 2.8,
                                    y: bounds.midY + 3.7,
                                    width: 2.4, height: 2.4)).fill()

        NSColor(white: 0.12, alpha: 0.9).setFill()
        NSBezierPath(ovalIn: NSRect(x: bounds.midX - 2,
                                    y: bounds.midY - 2,
                                    width: 4, height: 4)).fill()
        NSColor.white.withAlphaComponent(0.85).setFill()
        NSBezierPath(ovalIn: NSRect(x: bounds.midX - 0.8,
                                    y: bounds.midY - 0.8,
                                    width: 1.6, height: 1.6)).fill()

        image.unlockFocus()
        var proposed = bounds
        return image.cgImage(forProposedRect: &proposed, context: nil, hints: nil)
    }

    override func layout() {
        super.layout()
        CATransaction.begin()
        CATransaction.setDisableActions(true)
        spinningLayer.bounds = bounds
        spinningLayer.position = NSPoint(x: bounds.midX, y: bounds.midY)
        spinningLayer.contentsGravity = .resizeAspect
        spinningLayer.contentsScale = window?.backingScaleFactor ?? 2
        if renderedSize != bounds.size {
            spinningLayer.contents = Self.renderDisc(size: bounds.size)
            renderedSize = bounds.size
        }
        CATransaction.commit()
        startSpinningIfNeeded()
    }

    private func startSpinningIfNeeded() {
        guard window != nil,
              !bounds.isEmpty,
              !NSWorkspace.shared.accessibilityDisplayShouldReduceMotion,
              spinningLayer.animation(forKey: "juke.disc.spin") == nil else { return }
        let spin = CABasicAnimation(keyPath: "transform.rotation.z")
        spin.fromValue = 0
        spin.toValue = CGFloat.pi * 2
        spin.duration = 2.8
        spin.repeatCount = .infinity
        spin.timingFunction = CAMediaTimingFunction(name: .linear)
        spinningLayer.add(spin, forKey: "juke.disc.spin")
    }
}

private final class SpinningDiscButton: HoverFeedbackButton {
    private let disc = SpinningDiscGlyph(frame: .zero)
    private var positionedForSize = NSSize.zero

    override init(frame frameRect: NSRect) {
        super.init(frame: frameRect)
        title = ""
        addSubview(disc)
    }

    required init?(coder: NSCoder) { fatalError() }

    override var intrinsicContentSize: NSSize { NSSize(width: 38, height: 26) }

    override func layout() {
        super.layout()
        let side: CGFloat = 22
        if positionedForSize != bounds.size {
            disc.frame = NSRect(x: bounds.midX - side / 2,
                                y: bounds.midY - side / 2,
                                width: side, height: side)
            positionedForSize = bounds.size
        }
    }
}

/// NSButton subclass for chip-shaped link buttons — paints a layer-backed
/// fill/border, swaps to a brighter "hover" pair when the cursor enters,
/// and switches the cursor to a pointing hand. Used by the Why-this-Keymap
/// chip and the Aesthetic.Computer / notepat.com brand badges so they all
/// behave like real links instead of mute-looking buttons.
final class HoverLinkButton: NSButton {
    var idleBackground: NSColor?
    var idleBorder: NSColor?
    var hoverBackground: NSColor?
    var hoverBorder: NSColor?
    /// Optional hover hook for buttons that can't be layer-backed (e.g. the
    /// collapsed-panel instrument readout, which keeps a non-rasterized 1px
    /// Riso shadow) and so drive their own hover feedback instead of the
    /// layer-color swap below.
    var onHoverChange: ((Bool) -> Void)?
    private var trackingArea: NSTrackingArea?

    override func resetCursorRects() {
        super.resetCursorRects()
        addCursorRect(bounds, cursor: .pointingHand)
    }

    override func updateTrackingAreas() {
        super.updateTrackingAreas()
        if let ta = trackingArea { removeTrackingArea(ta) }
        let ta = NSTrackingArea(
            rect: bounds,
            options: [.mouseEnteredAndExited, .activeAlways, .inVisibleRect],
            owner: self, userInfo: nil
        )
        addTrackingArea(ta)
        trackingArea = ta
    }

    override func mouseEntered(with event: NSEvent) {
        applyState(hovered: true)
    }

    override func mouseExited(with event: NSEvent) {
        applyState(hovered: false)
    }

    private func applyState(hovered: Bool) {
        let bg = hovered ? hoverBackground : idleBackground
        let bd = hovered ? hoverBorder : idleBorder
        layer?.backgroundColor = bg?.cgColor
        layer?.borderColor = bd?.cgColor
        onHoverChange?(hovered)
    }
}

/// NSSegmentedControl subclass that reports the currently-hovered segment
/// (or nil when the cursor leaves). Used by the input-mode picker so
/// hovering a segment can preview that mode in the menubar piano without
/// committing the click. Equal-width segments are assumed.
final class HoverSegmentedControl: NSSegmentedControl {
    var onHoverChange: ((Int?) -> Void)?
    private var trackingArea: NSTrackingArea?
    private var lastHovered: Int?

    override func updateTrackingAreas() {
        super.updateTrackingAreas()
        if let ta = trackingArea { removeTrackingArea(ta) }
        let ta = NSTrackingArea(
            rect: bounds,
            options: [.mouseEnteredAndExited, .mouseMoved,
                      .activeAlways, .inVisibleRect],
            owner: self, userInfo: nil
        )
        addTrackingArea(ta)
        trackingArea = ta
    }

    private func segment(at point: NSPoint) -> Int? {
        let count = segmentCount
        guard count > 0, bounds.contains(point) else { return nil }
        let w = bounds.width / CGFloat(count)
        let idx = Int(point.x / w)
        return max(0, min(count - 1, idx))
    }

    private func report(at point: NSPoint) {
        let seg = segment(at: point)
        if seg != lastHovered {
            lastHovered = seg
            onHoverChange?(seg)
        }
    }

    override func mouseEntered(with event: NSEvent) {
        report(at: convert(event.locationInWindow, from: nil))
    }
    override func mouseMoved(with event: NSEvent) {
        report(at: convert(event.locationInWindow, from: nil))
    }
    override func mouseExited(with event: NSEvent) {
        if lastHovered != nil {
            lastHovered = nil
            onHoverChange?(nil)
        }
    }
}

/// Settings popover for the menubar piano. Custom NSViewController with
/// native AppKit controls (NSSwitch / NSPopUpButton / NSStepper) for a
/// richer feel than a plain NSMenu.
final class MenuBandPopoverViewController: NSViewController {
    weak var menuBand: MenuBandController?
    /// Owning popover, set by AppDelegate after construction. Held weak so
    /// we don't extend its lifetime; used to animate `contentSize` when the
    /// instrument palette collapses / expands.
    var onFocusShortcutChange: ((MenuBandShortcut) -> Bool)?
    var onFocusShortcutRecordingChanged: ((Bool) -> Void)?
    var onPlayPaletteToggle: (() -> Void)?
    var onJukeToggle: (() -> Void)?
    var onPlayPaletteShortcutChange: ((MenuBandShortcut) -> Bool)?
    var onPlayPaletteShortcutRecordingChanged: ((Bool) -> Void)?
    var isPlayPaletteShown: (() -> Bool)?

    private var inputSegmented: HoverSegmentedControl!  // legacy reference; no longer added to stack
    /// Piano | Ocarina — the instrument, separate from the voice picker.
    private var instrumentSegment: NSSegmentedControl?
    private var modeButtons: [NSButton] = []           // vertical stack: Mouse Only / Notepat.com / Ableton MIDI Keys
    private var focusShortcutButton: HoverFeedbackButton!
    private var focusShortcutStatusLabel: NSTextField!
    private var focusShortcutRecorderMonitor: Any?
    private var isRecordingFocusShortcut = false
    private var playPaletteToggleButton: HoverFeedbackButton!
    private var playPaletteShortcutButton: HoverFeedbackButton!
    private var playPaletteShortcutStatusLabel: NSTextField!
    private var playPaletteShortcutRecorderMonitor: Any?
    private var isRecordingPlayPaletteShortcut = false
    private var midiSwitch: NSSwitch!
    private var midiInlineLabel: NSTextField!
    private var midiSelfTestLabel: NSTextField!  // legacy — created but never added to stack
    private var instrumentReadout: NSTextField!
    private var instrumentLabel: NSTextField!
    private var instrumentTitleRow: NSStackView!
    private var arrowsHint: ArrowKeysIndicator!
    private var qwertyMap: QwertyLayoutView!
    private var keyboardDeck: NSView!
    /// Horizontal stack of small floating boxes, one per currently-
    /// held note. Sits above the visualizer; empty (zero-height) at
    /// rest so the layout doesn't wobble when notes come and go.
    private var heldNotesStack: NSStackView!
    private var heldNotesContainer: NSView!
    /// Held so `viewDidChangeEffectiveAppearance` can repaint the
    /// layer-painted background when the user toggles light/dark
    /// mode mid-session — `NSColor.windowBackgroundColor.cgColor`
    /// is resolved once at loadView, so we have to re-resolve it on
    /// each appearance change.
    private weak var rootBackgroundView: NSView?
    /// Chord-candidate cards live in their own row directly below the
    /// visualizer bezel, mirroring the floating play palette so the
    /// popover gets the same searchable chord readout.
    private var chordCandidatesStack: NSStackView!
    private var chordCandidatesRow: NSView!
    // [v1 cutoff] tapeStaff / tapeScore / staffView / sheetView removed
    // with the staff + Verovio sheet. They return post-v1, reintegrated
    // into the single column.
    private var lastSeenHeldMidis: Set<UInt8> = []
    private var lastCompleteChordNames: Set<String> = []
    private let chordCandidatesRowHorizontalInset: CGFloat = 6
    private var instrumentSeparator: NSView!
    private var octaveStepper: NSStepper!
    private var octaveLabel: NSTextField!
    /// Master mix slider at the popover's top-left. Drives
    /// `menuBand.masterVolume` (0…1) → `synth.preLimiterMixer.outputVolume`,
    /// so dragging it scales every backend (GM / sampler / radio / sample
    /// / plugin) together. Persisted in UserDefaults under
    /// `notepat.masterVolume`.
    private var volumeSlider: NSSlider!
    private var volumeIcon: HoverFeedbackButton!
    /// Cached result of the most recent UpdateChecker fetch. Populated
    /// asynchronously after view load; surfaced inside the custom About
    /// window when the user opens it.
    private var latestRemoteVersion: UpdateChecker.VersionInfo?

    // MARK: - Score transport (Stop button + progress)
    // While a fleet/conductor score performs, the popover covers itself with a
    // big STOP button + the score title + a progress bar. STOP posts
    // `menuband.stop`, which the app cancels + relays across the fleet — so any
    // machine can cease the whole performance. Driven by a light timer while
    // the popover is on screen; the state lives on KeyboardIconRenderer.
    private var transportOverlay: NSView?
    private var transportTitle: NSTextField?
    private var transportProgress: NSProgressIndicator?
    private var transportTimer: Timer?

    /// Layered substrate for the held-notes pills + chord cards. The
    /// MTL waveform that used to live inside this bezel has been
    /// retired; the housing stays for visual continuity (rounded
    /// dark recess) but holds only the held-notes pills (top) and
    /// chord candidate cards (bottom).
    private var waveformBezel: NSView!
    /// Height of the staff bezel when shown. Animated to 0 (and the
    /// bezel hidden) when the metronome is off — the notation staff
    /// only exists while a beat grid is running, and slides into view
    /// when the metronome starts.
    private var tapeBezelHeightConstraint: NSLayoutConstraint?
    private static let tapeBezelHeight: CGFloat = 88 + 12
    // [v1 cutoff] metronome removed.

    /// Height of everything in the popover EXCEPT the instrument
    /// cluster (title row, footer, stack spacing, edge insets).
    /// Measured once in loadView while the view is unhosted and its
    /// fitting size is still trustworthy; refitAndResizePanel adds the
    /// cluster's live fitting height to it on chart expand/collapse.
    private var chromeExtraHeight: CGFloat = 0
    /// [v1] The instrument cluster (GM bee-vision grid + program readout +
    /// QWERTY map + arrow stepper + Notepat/Ableton mode picker), lifted
    /// out of the now-retired floating piano window and hosted directly in
    /// this popover so the whole instrument lives in a single column.
    private var instrumentCluster: CollapsedPianoWaveformView?
    /// Unified CDJ Radio card. Direct-download builds additionally expose the
    /// Spotify source; App Store builds use the same deck for radio stations.
    private var cdjRadioView: MenuBandCDJRadioView?
    private var abcLayerCheckbox: NSButton?
    private let underBoardRow: NSStackView = {
        let row = NSStackView()
        row.orientation = .horizontal
        row.alignment = .centerY
        row.spacing = 8
        row.translatesAutoresizingMaskIntoConstraints = false
        return row
    }()
    private var inputMonitorButton: NSButton?
    private var tapeRecButton: NSButton?
    /// Lit beside REC while a take rolls: the mic is on the tape whether or
    /// not the headset button is monitoring it.
    private var tapeMicGlyph: NSImageView?
    private var tapeChangeToken: NSObjectProtocol?
    private var interfaceResetToken: NSObjectProtocol?
    private var interfaceResetting = false
    /// Right-click menu on the headset button: audio input device /
    /// monitored input channel / output device. Rebuilt on every open so
    /// it always reflects what is actually plugged in.
    private var monitorDeviceMenu: NSMenu?
    /// Transport controls that appear next to the metronome when a
    /// Menu Band PDF score has been loaded into the staff. Play
    /// restarts from the head; Stop cancels in-flight playback.
    /// Hidden until `hasPlaybackEvents` flips true.
    private var playButton: NSButton!
    private var stopButton: NSButton!
    /// Small Metal-rendered audio bar visualizer, placed in its own
    /// dedicated strip BELOW the staff bezel. Restored after the
    /// `4f4f333a6` rc1 reshape retired the inline visualizer —
    /// keeps the staff timeline as the dominant surface but gives
    /// users an at-a-glance audio reactive readout without losing
    /// vertical popover space to a full visualizer block.
    private var miniWaveformView: WaveformView!
    private var miniWaveformBezel: HoverTrackingView!
    // Tape transport moved to the menubar status item — see
    // `KeyboardIconRenderer.drawTapeTransportStrip`. The popover no
    // longer hosts a deck panel.

    deinit {
        if let monitor = focusShortcutRecorderMonitor {
            NSEvent.removeMonitor(monitor)
        }
        if let monitor = playPaletteShortcutRecorderMonitor {
            NSEvent.removeMonitor(monitor)
        }
    }

    override func loadView() {
        // The panel chrome supplies the NSVisualEffectView material; keep
        // the content root translucent so the popover reads as glass, then
        // tint that material lightly with the active instrument family.
        let root = MenuBandPopoverRootView()
        root.wantsLayer = true
        root.layer?.backgroundColor = NSColor.clear.cgColor
        root.translatesAutoresizingMaskIntoConstraints = false
        root.onAppearanceChange = { [weak self] in
            self?.handleEffectiveAppearanceChange()
        }
        rootBackgroundView = root
        applyPopoverRootChrome()

        // Vertical stack of rows. Tight spacing + small edge insets so the
        // popover hugs the 224 px instrument grid with no slack.
        let stack = NSStackView()
        stack.orientation = .vertical
        stack.alignment = .leading
        stack.spacing = 6
        stack.edgeInsets = NSEdgeInsets(top: 8, left: 8, bottom: 8, right: 8)
        stack.translatesAutoresizingMaskIntoConstraints = false
        root.addSubview(stack)

        // [v1] No fixed stack width — the hosted instrument cluster
        // (CollapsedPianoWaveformView, added below) carries a definite
        // internal width, so the stack hugs to that width plus the 8px
        // edge insets. titleRow / quitRow derive their width from the
        // stack, so they follow the cluster automatically.

        // Top control row: octave hugs the left, MIDI hugs the right. Brand
        // title moved into the About section below — fewer wasted rows up top.
        let titleRow = NSStackView()
        titleRow.orientation = .horizontal
        titleRow.alignment = .centerY
        titleRow.distribution = .fill
        titleRow.spacing = 8

        let titleSpacer = NSView()
        titleSpacer.setContentHuggingPriority(.defaultLow, for: .horizontal)
        // Spacer is added BETWEEN the octave trio and the MIDI pair below
        // so the octave widget pins to the row's leading edge and MIDI
        // floats to the trailing edge — no longer center-clustered.

        // Compact octave: large monospaced number, then a tight pair of
        // chevron arrows to its right. NSStepper kept invisibly as the
        // value model so the rest of the controller's API doesn't change;
        // the visible buttons just nudge its `integerValue`.
        octaveLabel = NSTextField(labelWithString: "4")
        // Fully monospaced so "+", "-", and digits all carry the same
        // advance — value flips don't slide left or right between the
        // arrows. No fixed width — intrinsic content width hugs the text
        // tightly so the 4 px spacing on each side stays exactly 4 px,
        // not "4 + half-of-padding".
        octaveLabel.font = NSFont.monospacedSystemFont(ofSize: 17, weight: .semibold)
        octaveLabel.textColor = .controlAccentColor
        octaveLabel.alignment = .center

        octaveStepper = NSStepper()
        octaveStepper.minValue = -4
        octaveStepper.maxValue = 4
        octaveStepper.increment = 1
        octaveStepper.valueWraps = false
        octaveStepper.target = self
        octaveStepper.action = #selector(octaveChanged(_:))
        octaveStepper.isHidden = true   // value model only — UI is the arrows below

        // Chevrons sized to balance the 17 pt label between them.
        let chevConfig = NSImage.SymbolConfiguration(pointSize: 12, weight: .semibold)

        let leftArrow = HoverFeedbackButton()
        leftArrow.image = NSImage(systemSymbolName: "chevron.left",
                                  accessibilityDescription: L("popover.octave.down"))?
            .withSymbolConfiguration(chevConfig)
        leftArrow.isBordered = false
        leftArrow.controlSize = .small
        leftArrow.imagePosition = .imageOnly
        leftArrow.tintOnHover(idle: .secondaryLabelColor, hover: .labelColor)
        leftArrow.target = self
        leftArrow.action = #selector(octaveDown)

        let rightArrow = HoverFeedbackButton()
        rightArrow.image = NSImage(systemSymbolName: "chevron.right",
                                   accessibilityDescription: L("popover.octave.up"))?
            .withSymbolConfiguration(chevConfig)
        rightArrow.isBordered = false
        rightArrow.controlSize = .small
        rightArrow.imagePosition = .imageOnly
        rightArrow.tintOnHover(idle: .secondaryLabelColor, hover: .labelColor)
        rightArrow.target = self
        rightArrow.action = #selector(octaveUp)

        // Octave trio first — left arrow, big number, right arrow — pinned
        // to the row's leading edge with a tight 4 px gap on each side so
        // the trio reads as a single widget instead of three buttons. A tiny
        // "octave" hint label sits to the right of the rightArrow so the
        // number reads as scientific pitch notation (C4, C5, …) without
        // taking much room.
        let octaveHint = NSTextField(labelWithString: L("popover.octave"))
        octaveHint.font = NSFont.systemFont(ofSize: 9, weight: .regular)
        octaveHint.textColor = .tertiaryLabelColor

        // Visible octave readout — just the scientific octave number
        // (C4 / C5 / etc) at the leading edge of the title row, so the
        // user can tell which octave their key presses are playing
        // without doing the math from "octaveShift = -1." Stays a
        // read-only label; users change octave via , / . (notepat) or
        // z / x (ableton).
        let octaveCaption = NSTextField(labelWithString: "octave")
        octaveCaption.font = NSFont.systemFont(ofSize: 9, weight: .regular)
        octaveCaption.textColor = .tertiaryLabelColor
        octaveCaption.alignment = .right
        octaveCaption.translatesAutoresizingMaskIntoConstraints = false
        octaveLabel.font = NSFont.monospacedDigitSystemFont(ofSize: 14, weight: .bold)
        octaveLabel.toolTip = "Active octave — change with , / . (notepat) or z / x (ableton)"
        octaveLabel.translatesAutoresizingMaskIntoConstraints = false
        octaveLabel.setContentHuggingPriority(.required, for: .horizontal)
        octaveLabel.setContentCompressionResistancePriority(.required, for: .horizontal)
        // Leading-arrow chevrons retired (the keyboard handles octave
        // shifting); keep the ivars referenced so dead-code analysis
        // doesn't flag them.
        _ = leftArrow
        _ = rightArrow
        _ = octaveHint
        _ = octaveCaption
        titleRow.addArrangedSubview(octaveStepper)  // hidden, value model only

        // Spacer lives in the middle so the octave widget pins LEFT and
        // the MIDI pair pins RIGHT.
        titleRow.addArrangedSubview(titleSpacer)

        // [v1 cutoff] Metronome + score transport (play/stop) removed —
        // post-v1 they return reintegrated into the single column. The
        // title row now flows straight from the octave widget (left) to
        // the MIDI badge + octave readout (right).
        // Inline "MIDI" badge — only visible when MIDI mode is on.
        // Restores the legacy at-a-glance routing readout from the
        // popover title row that the chooser-cell-based "0 MIDI OUT"
        // was supposed to replace but felt easy to miss.
        midiInlineLabel = NSTextField(labelWithString: "MIDI")
        midiInlineLabel.font = NSFont.systemFont(ofSize: 11, weight: .heavy)
        midiInlineLabel.textColor = .controlAccentColor
        midiInlineLabel.alignment = .center
        midiInlineLabel.translatesAutoresizingMaskIntoConstraints = false
        midiInlineLabel.isHidden = !(menuBand?.midiMode ?? false)
        titleRow.addArrangedSubview(midiInlineLabel)
        titleRow.setCustomSpacing(8, after: midiInlineLabel)
        // Right-side flex spacer pushes the octave readout to the
        // very trailing edge of the popover title row so it floats
        // top-right (was nestled next to the metronome before).
        let trailingSpacer = NSView()
        trailingSpacer.setContentHuggingPriority(.defaultLow, for: .horizontal)
        titleRow.addArrangedSubview(trailingSpacer)
        // [v1 cutoff] Top-right octave readout removed — the QWERTY map's
        // octave-shifted caps + the , / . (z / x) keys already convey the
        // active octave. The `octaveLabel` ivar stays alive (it's still
        // updated by setOctave/applyOctaveLabelShadow) but is no longer
        // added to the title row, so the popover's top edge stays clean.

        // MIDI toggle is now slot 0 in the chooser ("0 MIDI OUT"). The
        // ivars below stay so existing references (status sync, the
        // legacy controller-on-change handler) keep compiling without
        // touching every callsite — they're driven invisibly.
        midiSwitch = NSSwitch()
        midiSwitch.target = self
        midiSwitch.action = #selector(midiSwitchToggled(_:))
        midiSwitch.isHidden = true
        midiInlineLabel = NSTextField(labelWithString: "")
        midiInlineLabel.isHidden = true

        stack.addArrangedSubview(titleRow)
        titleRow.widthAnchor.constraint(equalTo: stack.widthAnchor,
                                         constant: -16).isActive = true

        // (Top separator between the title row and the instrument cluster
        // removed — the dark waveform strip already reads as the boundary,
        // and the hairline divider just below the callout arrow looked
        // unfinished in the App Store popover shot.)

        // [v1] Instrument cluster — folded in from the retired floating
        // window. Self-sizing (fixed internal width + a complete vertical
        // constraint chain), so it drops straight into the column. Arrow
        // steppers drive GM program selection, matching the wiring the
        // floating panel used.
        if let mb = menuBand {
            let cluster = CollapsedPianoWaveformView(menuBand: mb, embedded: true)
            cluster.translatesAutoresizingMaskIntoConstraints = false
            cluster.onStepBackward = { [weak self] in
                self?.menuBand?.stepMelodicProgram(delta: -1)
            }
            cluster.onStepForward = { [weak self] in
                self?.menuBand?.stepMelodicProgram(delta: 1)
            }
            cluster.onStepUp = { [weak self] in
                self?.menuBand?.stepMelodicProgram(delta: -InstrumentListView.cols)
            }
            cluster.onStepDown = { [weak self] in
                self?.menuBand?.stepMelodicProgram(delta: InstrumentListView.cols)
            }
            // Instrument name pressed → chart shown/hidden; grow/shrink
            // the whole popover panel to match (top edge stays pinned
            // under the menubar).
            cluster.onChartToggled = { [weak self] in
                self?.refitAndResizePanel()
            }
            // Tap the waveform strip → the little LED scope is a door:
            // clicking it takes the same display full-screen (AppDelegate wires
            // onOpenVisualizer to visualizerOverlay.show()).
            cluster.onOpenVisualizer = { [weak self] in
                self?.onOpenVisualizer?()
            }
            instrumentCluster = cluster
            stack.addArrangedSubview(cluster)
            stack.setCustomSpacing(8, after: cluster)

            // Under the board: one row. Layers that change the sound on the
            // left (ABC, Air), listening and the signal chain on the right
            // (Juke, input monitor, tape). Filled in with those controls below.
            stack.addArrangedSubview(underBoardRow)
            stack.setCustomSpacing(8, after: underBoardRow)
            underBoardRow.widthAnchor.constraint(equalTo: stack.widthAnchor,
                                                 constant: -16).isActive = true

            let cdjRadio = MenuBandCDJRadioView(menuBand: mb)
            cdjRadio.translatesAutoresizingMaskIntoConstraints = false
            cdjRadio.isHidden = !mb.cdjRadioPresented
            cdjRadio.widthAnchor.constraint(
                equalToConstant: MenuBandCDJRadioView.preferredSize.width
            ).isActive = true
            cdjRadioView = cdjRadio
            stack.addArrangedSubview(cdjRadio)
            stack.setCustomSpacing(6, after: cdjRadio)
        }

        // Input mode picker. Three states:
        //   Pointer      — mouse only, two octaves (Notepat range)
        //   Notepat.com  — global keystroke capture, two octaves
        //   Ableton      — global keystroke capture, one octave (Live's M-mode)
        // Hovering a segment previews that mode in the menubar piano (range
        // shrinks/grows, letter labels appear) and lets you tap keys for a
        // quick demo without committing.
        // Layout block — built here, but appended to the stack
        // *below* the palettePanel so the Layout choice reads as a
        // configuration knob you reach for after picking a voice.
        let inputLabel = NSTextField(labelWithString: L("popover.layout.label"))
        inputLabel.font = NSFont.systemFont(ofSize: 11, weight: .semibold)
        inputLabel.textColor = .labelColor

        let shortcuts = NSStackView()
        shortcuts.orientation = .horizontal
        shortcuts.alignment = .centerY
        shortcuts.distribution = .fill
        shortcuts.spacing = 8
        shortcuts.translatesAutoresizingMaskIntoConstraints = false

        let focusLabel = NSTextField(labelWithString: L("popover.shortcuts.focus"))
        focusLabel.font = NSFont.systemFont(ofSize: 11)
        focusLabel.textColor = .labelColor
        shortcuts.addArrangedSubview(focusLabel)

        let focusSpacer = NSView()
        focusSpacer.setContentHuggingPriority(.defaultLow, for: .horizontal)
        shortcuts.addArrangedSubview(focusSpacer)

        focusShortcutButton = HoverFeedbackButton(
            title: MenuBandShortcutPreferences.focusShortcut.displayString,
            target: self,
            action: #selector(focusShortcutButtonClicked(_:))
        )
        focusShortcutButton.bezelStyle = .recessed
        focusShortcutButton.controlSize = .small
        focusShortcutButton.titleBrightensOnHover()
        focusShortcutButton.translatesAutoresizingMaskIntoConstraints = false
        focusShortcutButton.widthAnchor.constraint(equalToConstant: 96).isActive = true
        shortcuts.addArrangedSubview(focusShortcutButton)

        shortcuts.widthAnchor.constraint(
            equalToConstant: InstrumentListView.preferredWidth
        ).isActive = true

        focusShortcutStatusLabel = NSTextField(labelWithString: "")
        focusShortcutStatusLabel.font = NSFont.systemFont(ofSize: 10)
        focusShortcutStatusLabel.textColor = .secondaryLabelColor
        focusShortcutStatusLabel.lineBreakMode = .byTruncatingTail
        focusShortcutStatusLabel.widthAnchor.constraint(
            equalToConstant: InstrumentListView.preferredWidth
        ).isActive = true

        let playPaletteRow = NSStackView()
        playPaletteRow.orientation = .horizontal
        playPaletteRow.alignment = .centerY
        playPaletteRow.distribution = .fill
        playPaletteRow.spacing = 6
        playPaletteRow.translatesAutoresizingMaskIntoConstraints = false

        let playPaletteLabel = NSTextField(labelWithString: L("popover.shortcuts.floating"))
        playPaletteLabel.font = NSFont.systemFont(ofSize: 11)
        playPaletteLabel.textColor = .labelColor
        playPaletteLabel.lineBreakMode = .byTruncatingTail
        playPaletteLabel.setContentCompressionResistancePriority(.defaultLow, for: .horizontal)
        playPaletteRow.addArrangedSubview(playPaletteLabel)

        let playPaletteSpacer = NSView()
        playPaletteSpacer.setContentHuggingPriority(.defaultLow, for: .horizontal)
        playPaletteRow.addArrangedSubview(playPaletteSpacer)

        playPaletteToggleButton = HoverFeedbackButton(
            title: L("popover.shortcuts.show"),
            target: self,
            action: #selector(playPaletteToggleButtonClicked(_:))
        )
        playPaletteToggleButton.bezelStyle = .recessed
        playPaletteToggleButton.controlSize = .small
        playPaletteToggleButton.titleBrightensOnHover()
        playPaletteToggleButton.translatesAutoresizingMaskIntoConstraints = false
        playPaletteToggleButton.widthAnchor.constraint(equalToConstant: 48).isActive = true
        playPaletteRow.addArrangedSubview(playPaletteToggleButton)

        playPaletteShortcutButton = HoverFeedbackButton(
            title: MenuBandShortcutPreferences.playPaletteShortcut.displayString,
            target: self,
            action: #selector(playPaletteShortcutButtonClicked(_:))
        )
        playPaletteShortcutButton.bezelStyle = .recessed
        playPaletteShortcutButton.controlSize = .small
        playPaletteShortcutButton.titleBrightensOnHover()
        playPaletteShortcutButton.translatesAutoresizingMaskIntoConstraints = false
        playPaletteShortcutButton.widthAnchor.constraint(equalToConstant: 88).isActive = true
        playPaletteRow.addArrangedSubview(playPaletteShortcutButton)

        playPaletteRow.widthAnchor.constraint(
            equalToConstant: InstrumentListView.preferredWidth
        ).isActive = true

        playPaletteShortcutStatusLabel = NSTextField(labelWithString: "")
        playPaletteShortcutStatusLabel.font = NSFont.systemFont(ofSize: 10)
        playPaletteShortcutStatusLabel.textColor = .secondaryLabelColor
        playPaletteShortcutStatusLabel.lineBreakMode = .byTruncatingTail
        playPaletteShortcutStatusLabel.widthAnchor.constraint(
            equalToConstant: InstrumentListView.preferredWidth
        ).isActive = true

        // Vertical mode buttons — full labels fit without truncation, each
        // button is the full content width with an SF Symbol leading the
        // text so the mode is recognizable at a glance.
        let modeSymbolConfig = NSImage.SymbolConfiguration(pointSize: 13,
                                                           weight: .semibold)
        // "Mouse Only" was the way to disable global keyboard capture; with
        // local capture (click menubar piano → type to play, no Accessibility
        // needed) that mode is handled implicitly by simply not triggering
        // global capture. The popover now just picks the keymap layout.
        // Custom branding: Notepat.com uses the live favicon
        // (`NotepatFavicon.image`, lazily fetched + cached); Ableton
        // gets the canonical logo we render programmatically.
        let modeSpecs: [(label: String, image: NSImage?)] = [
            (L("popover.layout.notepat"),
             NotepatFavicon.image
                ?? NSImage(systemSymbolName: "keyboard",
                            accessibilityDescription: L("popover.layout.notepat"))?
                    .withSymbolConfiguration(modeSymbolConfig)),
            (L("popover.layout.ableton"),
             AbletonLogo.image(height: 11)),
        ]
        modeButtons = []
        let modeStack = NSStackView()
        modeStack.orientation = .vertical
        modeStack.alignment = .leading
        modeStack.spacing = 2
        modeStack.translatesAutoresizingMaskIntoConstraints = false
        for (idx, spec) in modeSpecs.enumerated() {
            let b = HoverFeedbackButton(title: spec.label, target: self,
                                        action: #selector(modeButtonClicked(_:)))
            b.tag = idx
            b.bezelStyle = .recessed
            b.setButtonType(.pushOnPushOff)
            b.controlSize = .regular
            b.alignment = .left
            b.imagePosition = .imageLeading
            b.imageHugsTitle = true
            b.titleBrightensOnHover()
            b.image = spec.image
            b.translatesAutoresizingMaskIntoConstraints = false
            b.widthAnchor.constraint(
                equalToConstant: InstrumentListView.preferredWidth
            ).isActive = true
            modeButtons.append(b)
            modeStack.addArrangedSubview(b)
        }
        modeStack.widthAnchor.constraint(
            equalToConstant: InstrumentListView.preferredWidth
        ).isActive = true

        let inputHint = NSTextField(labelWithString:
            L("popover.layout.hint"))
        inputHint.font = NSFont.systemFont(ofSize: 10)
        inputHint.textColor = .secondaryLabelColor

        // "Why this Keymap?" — small chip-link to the keymaps paper.
        // Sits right under the layout-mode picker so the user has a
        // one-tap path from "what is this layout" to the writeup
        // explaining the chromatic notepat keymap, the Ableton M-mode
        // overlap, and why the popover defaults to notepat.com.
        let whyKeymapAttr = NSMutableAttributedString(
            string: L("popover.layout.why"),
            attributes: [
                .font: NSFont.systemFont(ofSize: 11, weight: .semibold),
                .foregroundColor: NSColor.linkColor,
            ]
        )
        let whyKeymapButton = MenuBandPopoverViewController.makeLinkButton(
            attr: whyKeymapAttr,
            target: self,
            action: #selector(openKeymapsPaper(_:))
        )
        whyKeymapButton.toolTip = L("popover.layout.why.tooltip")

        // Layout label / mode buttons / hint are inserted into the
        // popover stack farther down — see the `palettePanel`
        // insertion point.
        let layoutBlock = (label: inputLabel, picker: modeStack,
                            hint: inputHint, link: whyKeymapButton)

        let shortcutLabel = NSTextField(labelWithString: L("popover.shortcuts.label"))
        shortcutLabel.font = NSFont.systemFont(ofSize: 11, weight: .semibold)
        shortcutLabel.textColor = .labelColor

        // Live segmented LED meter of the local synth output. Hidden in
        // MIDI mode (DAW handles audio there; our local mixer is silent
        // so the bars would just sit dark).
        //
        // Wrapped in a layer-backed bezel so the meter reads as a
        // proper VU display housing — dark recessed background, soft
        // border, uniform inner margin around the bars. Without the
        // bezel the bars sit flush against the popover walls and feel
        // unfinished.
        // [v1 cutoff] The staff bezel (waveformBezel → chordCandidates →
        // tapeStaff/StaffView) and the lazy Verovio SheetMusicView are
        // gone. The held-note/chord readout below is the only surviving
        // surface from this region; its container is built off-tree the
        // same way it was before (refreshHeldNotes populates it).
        heldNotesStack = NSStackView()
        heldNotesStack.orientation = .horizontal
        heldNotesStack.alignment = .centerY
        heldNotesStack.spacing = 4
        heldNotesStack.translatesAutoresizingMaskIntoConstraints = false
        heldNotesContainer = NSView()
        heldNotesContainer.translatesAutoresizingMaskIntoConstraints = false
        heldNotesContainer.addSubview(heldNotesStack)
        NSLayoutConstraint.activate([
            heldNotesStack.centerXAnchor.constraint(equalTo: heldNotesContainer.centerXAnchor),
            heldNotesStack.centerYAnchor.constraint(equalTo: heldNotesContainer.centerYAnchor),
        ])
        _ = heldNotesContainer

        // (MIDI switch lives in the title row above — see octave + MIDI block.)

        // MIDI self-test status — populated by the controller after each
        // toggle-on. Empty when MIDI is off.
        // Legacy textual self-test label is allocated but never added to
        // the popover stack — the test outcome is surfaced as the MIDI
        // label color in the title row instead (green = ok, red = failed).
        midiSelfTestLabel = NSTextField(labelWithString: "")

        // No divider above the Voice row — the visualizer's lit
        // bezel below is enough visual separation. Allocate the ivar
        // anyway so the dim/animation hooks below don't crash; just
        // never add it to the stack.
        instrumentSeparator = makeSeparator()
        instrumentSeparator.isHidden = true

        // Instrument named-list. All 128 GM programs in a scrollable list,
        // family-colored stripe on the left, name on the right. Hover plays
        // a preview note; click commits. Compact (~180 px window) so the
        // popover stays small even though the full list is much taller.
        // Hidden in MIDI mode — the DAW picks instruments there, so this
        // local picker would just be misleading dead UI.
        //
        // Title row: "Instrument:" left, "078  Whistle" right (greyed). The
        // readout used to live under the grid; promoting it to the title
        // row keeps the eye on a single line while browsing cells.
        // No leading "Voice:" label — the family-tinted chip itself
        // *is* the voice title now. Bigger, bolder, sits like a
        // chapter heading under the LED meter.
        instrumentLabel = NSTextField(labelWithString: "")
        instrumentLabel.isHidden = true
        instrumentReadout = NSTextField(labelWithString: "")
        // Big, bold, family-colored title with a soft drop shadow —
        // no chip backdrop. Text color carries the GM family hue
        // (set/refreshed in updateInstrumentReadout); the shadow gives
        // it presence without the rectangular bg framing it had before.
        instrumentReadout.font = NSFont.systemFont(ofSize: 18, weight: .black)
        instrumentReadout.textColor = .labelColor
        instrumentReadout.drawsBackground = false
        // No `wantsLayer = true` here — layer-backing this label adds
        // a CA rasterization step that can soften pixel-aligned glyph
        // edges and the hard 1-px shadow we set in the attributed
        // string. Plain non-layered drawing keeps the shadow crisp.
        instrumentReadout.lineBreakMode = .byTruncatingTail
        instrumentReadout.alignment = .center
        // No view-level shadow — the per-glyph shadow lives in the
        // attributed string (set in updateInstrumentReadout) so it
        // stays crisp. A view shadow on top of that double-shadows
        // the text and looks like a soft halo.
        // Center the chip in its row by flanking it with greedy
        // spacers — without these, .fill distribution lets the
        // (now-shrunken) text hug the leading edge.
        let titleLeftSpacer = NSView()
        let titleRightSpacer = NSView()
        titleLeftSpacer.setContentHuggingPriority(.defaultLow, for: .horizontal)
        titleRightSpacer.setContentHuggingPriority(.defaultLow, for: .horizontal)
        instrumentTitleRow = NSStackView(views: [titleLeftSpacer, instrumentReadout, titleRightSpacer])
        instrumentTitleRow.orientation = .horizontal
        instrumentTitleRow.alignment = .centerY
        instrumentTitleRow.distribution = .fill
        instrumentTitleRow.spacing = 0
        instrumentLabel.setContentHuggingPriority(.defaultHigh, for: .horizontal)
        instrumentReadout.setContentHuggingPriority(.defaultHigh, for: .horizontal)
        instrumentReadout.setContentCompressionResistancePriority(.required, for: .horizontal)
        titleLeftSpacer.widthAnchor.constraint(equalTo: titleRightSpacer.widthAnchor).isActive = true
        // Instrument title lives in the floating glassy panel
        // (ExpandedPianoWaveformView) — see its updateInstrumentReadout.
        // The popover stays focused on the staff + chord theory.

        // (held-notes floating-boxes container is built ABOVE the
        // visualizer — see the block before `waveformBezel`.)

        // GarageBand backend toggle was prototyped here (see
        // GarageBandLibrary + GarageBandPatchView), then deprecated
        // pending UX polish. Source files retained for future revival;
        // the popover currently exposes only the General MIDI grid.

        // Instrument chooser was lifted out — it now lives in the
        // collapsed floating panel that pairs with the popover. The
        // popover holds settings + the QWERTY chassis below.
        let palettePanel = NSView()
        palettePanel.translatesAutoresizingMaskIntoConstraints = false

        // MacBook-style keyboard chassis behind the QWERTY map +
        // arrow keys. Layer-painted rounded slab tinted to read as
        // brushed silver in light mode and space-gray in dark mode.
        // Added BEFORE the keycap views so it sits beneath them in
        // z-order — keys render on top of the chassis. Substrate
        // colors are applied per-appearance in
        // `applyAppearanceToKeyboardDeck`.
        //
        // Volume + right-side perspective: a soft drop shadow gives
        // the slab perceived thickness, and a tiny Y-axis rotation
        // (with m34 perspective) tilts the right edge slightly back,
        // so the chassis reads as a real laptop angled away from
        // the viewer. The keys are siblings of the deck (not
        // children), so they stay flat — only the substrate tilts.
        keyboardDeck = NSView()
        keyboardDeck.wantsLayer = true
        keyboardDeck.layer?.cornerRadius = 7
        keyboardDeck.layer?.borderWidth = 0.5
        keyboardDeck.layer?.shadowOpacity = 0.35
        keyboardDeck.layer?.shadowRadius = 6
        keyboardDeck.layer?.shadowOffset = CGSize(width: 0, height: -2)
        keyboardDeck.layer?.shadowColor = NSColor.black.cgColor
        var deckTransform = CATransform3DIdentity
        deckTransform.m34 = -1.0 / 900   // perspective foreshortening
        deckTransform = CATransform3DRotate(deckTransform, -.pi / 36, 0, 1, 0)
        keyboardDeck.layer?.transform = deckTransform
        keyboardDeck.translatesAutoresizingMaskIntoConstraints = false
        palettePanel.addSubview(keyboardDeck)

        arrowsHint = ArrowKeysIndicator()
        arrowsHint.toolTip = L("popover.arrows.tooltip")
        arrowsHint.translatesAutoresizingMaskIntoConstraints = false
        arrowsHint.onClick = { [weak self] dir, isDown in
            // Drive the same selection path the physical arrow keys
            // do — preview while pressed, commit on release.
            self?.simulateArrow(direction: dir, isDown: isDown)
        }
        palettePanel.addSubview(arrowsHint)
        let cornerInset: CGFloat = 4
        // Strip below the grid: keyboard chassis wraps the QWERTY
        // map on top and the arrow-keys cluster tucked into its
        // bottom-right corner. Reads like a tiny laptop keyboard
        // glued to the base of the voice grid. Tuned to hug the
        // qwerty (46h) + arrows (30h) with the qwerty/arrows gap
        // squeezed to 0 — no dead vertical band between rows.
        qwertyMap = QwertyLayoutView()
        qwertyMap.translatesAutoresizingMaskIntoConstraints = false
        // Pointer-driven play: clicks/drags on caps route through the
        // same handleLocalKey path the physical keyboard uses, so notes
        // light up, octave keys shift, and lit-state updates round-trip
        // back into the layout view automatically.
        qwertyMap.onKey = { [weak self] kc, isDown in
            _ = self?.menuBand?.handleLocalKey(
                keyCode: kc, isDown: isDown, isRepeat: false, flags: [],
                fromPointer: true
            )
        }
        palettePanel.addSubview(qwertyMap)
        NSLayoutConstraint.activate([
            // Deck wraps the keys + trackpad. Sits at the top of the
            // panel since the chooser that used to live above it is
            // now in the floating window.
            keyboardDeck.leadingAnchor.constraint(equalTo: palettePanel.leadingAnchor),
            keyboardDeck.trailingAnchor.constraint(equalTo: palettePanel.trailingAnchor),
            keyboardDeck.topAnchor.constraint(equalTo: palettePanel.topAnchor),
            keyboardDeck.bottomAnchor.constraint(equalTo: palettePanel.bottomAnchor),

            // QWERTY map sits at the top of the chassis with a
            // small inset from the deck's rounded edge.
            qwertyMap.centerXAnchor.constraint(equalTo: keyboardDeck.centerXAnchor),
            qwertyMap.topAnchor.constraint(equalTo: keyboardDeck.topAnchor, constant: 4),
            qwertyMap.widthAnchor.constraint(equalToConstant: QwertyLayoutView.intrinsicSize.width),
            qwertyMap.heightAnchor.constraint(equalToConstant: QwertyLayoutView.intrinsicSize.height),

            // Arrow cluster nestles directly below the QWERTY rows on
            // the right edge — inverted-T position, no vertical gap so
            // the cluster reads as a continuation of the qwerty deck
            // instead of a stranded floating widget.
            arrowsHint.trailingAnchor.constraint(equalTo: keyboardDeck.trailingAnchor, constant: -cornerInset),
            arrowsHint.topAnchor.constraint(equalTo: qwertyMap.bottomAnchor, constant: 0),
        ])
        // QWERTY chassis + arrow cluster moved out of the popover —
        // they live under the chooser in the floating panel now.
        // The palettePanel + its subviews are still constructed
        // above so the .onChange handlers that poke `arrowsHint`,
        // `qwertyMap`, etc. don't crash; the panel just never makes
        // it into the popover view tree.
        _ = palettePanel
        // Keymap picker, focus / play-palette shortcut rows retired
        // from the popover — the liquid floating panel hosts the
        // qwerty map + chooser as an "expanded part of the
        // instrument," and the popover stays a music-theory surface
        // (held notes + chord cards above) plus app-meta (about /
        // language / quit below). Layout block + shortcut bindings
        // are still constructed above so syncFromController + recorder
        // wiring keep compiling, just never added to the stack.
        _ = layoutBlock
        _ = shortcutLabel
        _ = shortcuts
        _ = playPaletteRow

        // Description + brand chip moved out of the popover proper —
        // they now live in the standard macOS About panel reachable via
        // the small "About" link at bottom-left. Frees the popover to
        // be operational chrome. Crash-report send button likewise
        // moved into AboutWindow (see AboutWindow.swift).

        // Language picker moved into the About window — the popover
        // stays a tight music-theory surface. The "About" link in
        // the footer row gets a flag emoji prepended so users know
        // there are options behind it (language + plugins + version).

        // Quit — outlined chip, peer to About / Keymap. Wears the AC pink
        // outline (the three footer chips each get a distinct subtle hue).
        // Bottom-right of the footer row; crash-send button (when present)
        // sits at the left of the same row.
        let quit = HoverFeedbackButton()
        quit.bezelStyle = .rounded
        quit.isBordered = true
        quit.controlSize = .small
        quit.target = self
        quit.action = #selector(quitApp)
        quit.attributedTitle = NSAttributedString(
            string: L("popover.about.quit"),
            attributes: [
                .foregroundColor: NSColor.controlTextColor,
                .font: NSFont.systemFont(ofSize: 11, weight: .semibold),
            ]
        )
        Self.outlineFooterButton(quit, color: Self.quitOutlineColor)
        // Quit holds the longest localized title ("Salir de Menu Band"), so it
        // yields/truncates FIRST when the locked-width footer is cramped —
        // keeping the shorter About + Keymap labels fully readable.
        quit.setContentCompressionResistancePriority(.defaultLow, for: .horizontal)
        // "Keymap" — plain (default-tint) button. Closes the popover and opens
        // the full-screen keymap view (large piano + QWERTY + Notepat/
        // Conventional toggle). Reuses the existing mini-visualizer-expand
        // hook. Sits in the footer so About / Keymap / Quit share one
        // bottom-aligned row (only Quit is accent-tinted).
        let keymapButton = HoverFeedbackButton()
        keymapButton.bezelStyle = .rounded
        keymapButton.isBordered = true
        keymapButton.controlSize = .small
        keymapButton.target = self
        keymapButton.action = #selector(miniVisualizerClicked(_:))
        keymapButton.attributedTitle = NSAttributedString(
            string: "Keymap",
            attributes: [
                .foregroundColor: NSColor.controlTextColor,
                .font: NSFont.systemFont(ofSize: 11, weight: .semibold),
            ])
        keymapButton.toolTip = "Open the full-screen keymap (piano + QWERTY)"
        Self.outlineFooterButton(keymapButton, color: Self.keymapOutlineColor)

#if !MAC_APP_STORE
        // Juke is the complete listening/DJ/library surface formerly shipped
        // as JukeWizard. It is a window of Menu Band, not another status item.
        let jukeButton = SpinningDiscButton(frame: .zero)
        jukeButton.bezelStyle = .inline
        jukeButton.isBordered = false
        jukeButton.controlSize = .small
        jukeButton.target = self
        jukeButton.action = #selector(openJuke(_:))
        jukeButton.toolTip = "Open Menu Band Juke"
        jukeButton.setAccessibilityLabel("Open Menu Band Juke")
        jukeButton.alphaValue = 0.88
        jukeButton.onHoverChange = { [weak jukeButton] hovered in
            jukeButton?.alphaValue = hovered ? 1 : 0.88
        }
#endif

        // ABC: a voice layer, so it reads as a toggle icon beside Air rather
        // than a settings checkbox.
        let abcCheckbox = HoverFeedbackButton()
        abcCheckbox.setButtonType(.pushOnPushOff)
        abcCheckbox.bezelStyle = .inline
        abcCheckbox.isBordered = false
        abcCheckbox.controlSize = .small
        abcCheckbox.imagePosition = .imageOnly
        abcCheckbox.image = NSImage(systemSymbolName: "textformat.abc",
                                    accessibilityDescription: "Spoken alphabet layer")
        abcCheckbox.target = self
        abcCheckbox.action = #selector(toggleABCLayer(_:))
        abcCheckbox.state = menuBand?.abcLayerEnabled == true ? .on : .off
        abcCheckbox.toolTip = "ABC — layer spoken A–Z key names over the instrument"
        abcCheckbox.setAccessibilityLabel("Spoken alphabet layer")
        abcCheckbox.setContentHuggingPriority(.required, for: .horizontal)
        abcLayerCheckbox = abcCheckbox
        refreshABCButton()

        let monitorButton = HoverFeedbackButton()
        monitorButton.bezelStyle = .inline
        monitorButton.isBordered = false
        monitorButton.controlSize = .small
        monitorButton.imagePosition = .imageOnly
        monitorButton.target = self
        monitorButton.action = #selector(toggleInputMonitoring(_:))
        monitorButton.setAccessibilityLabel("Hear mic through Menu Band")
        inputMonitorButton = monitorButton
        // Right-click: the audio-routing menu (input device / monitored
        // channel / output device). Left-click stays the monitoring toggle,
        // so the headset is both the switch and the patchbay.
        let deviceMenu = NSMenu()
        deviceMenu.delegate = self
        monitorButton.menu = deviceMenu
        monitorDeviceMenu = deviceMenu
        refreshInputMonitorButton()

        // REC sits right beside the headset: one press rolls the tape (mic
        // + tones + percussion stems), a second press stops it. The cassette
        // in the menubar / EJECT then hands the take out.
        let recButton = HoverFeedbackButton()
        recButton.bezelStyle = .inline
        recButton.isBordered = false
        recButton.controlSize = .small
        recButton.imagePosition = .imageOnly
        recButton.target = self
        recButton.action = #selector(toggleTapeRec(_:))
        recButton.setAccessibilityLabel("Record tape")
        tapeRecButton = recButton
        let micGlyph = NSImageView()
        micGlyph.image = NSImage(systemSymbolName: "mic.fill",
                                 accessibilityDescription: "Mic is being recorded")
        micGlyph.symbolConfiguration = NSImage.SymbolConfiguration(pointSize: 10, weight: .semibold)
        micGlyph.contentTintColor = .systemRed
        micGlyph.toolTip = "The mic is on this take — recording captures it even with monitoring off"
        micGlyph.isHidden = true
        micGlyph.setContentHuggingPriority(.required, for: .horizontal)
        tapeMicGlyph = micGlyph
        refreshTapeRecButton()
        if interfaceResetToken == nil {
            interfaceResetToken = NotificationCenter.default.addObserver(
                forName: .menuBandInterfaceResetting, object: nil, queue: .main
            ) { [weak self] note in
                self?.interfaceResetting = (note.object as? Bool) ?? false
                self?.refreshInputMonitorButton()
            }
        }
        if tapeChangeToken == nil {
            tapeChangeToken = NotificationCenter.default.addObserver(
                forName: .menuBandTapeChanged, object: nil, queue: .main
            ) { [weak self] _ in self?.refreshTapeRecButton() }
        }

        // The instrument gets its own row, the full width of the grid above
        // it: what you're holding, set apart from what you're listening
        // with. Piano is the default; the voice grid still picks the sound.
        let instrumentPicker = NSSegmentedControl(
            labels: MenuBandInstrument.allCases.map { $0.rawValue.capitalized },
            trackingMode: .selectOne,
            target: self,
            action: #selector(instrumentChanged(_:)))
        instrumentPicker.controlSize = .large
        instrumentPicker.segmentDistribution = .fillEqually
        instrumentPicker.font = NSFont.systemFont(ofSize: 13, weight: .medium)
        for (i, instrument) in MenuBandInstrument.allCases.enumerated() {
            instrumentPicker.setImage(InstrumentGlyphs.image(for: instrument), forSegment: i)
            instrumentPicker.setImageScaling(.scaleNone, forSegment: i)
        }
        instrumentPicker.toolTip = "Instrument — what the menu bar draws and which keys play. The voice is separate."
        instrumentPicker.translatesAutoresizingMaskIntoConstraints = false
        instrumentSegment = instrumentPicker
        if let i = stack.arrangedSubviews.firstIndex(of: underBoardRow) {
            stack.insertArrangedSubview(instrumentPicker, at: i)
            stack.setCustomSpacing(8, after: instrumentPicker)
        } else {
            stack.addArrangedSubview(instrumentPicker)
        }
        instrumentPicker.widthAnchor.constraint(equalTo: stack.widthAnchor,
                                                constant: -16).isActive = true

        // Under-board row: [Air ……]  ·  [Juke][🎧][⏺]. The ABC toggle left
        // the popover 2026-12-01; the layer itself (abcLayerEnabled) stays.
        // Air is noise on Menu Band's own engine, so the store build has it too.
        if let menuBand {
            underBoardRow.addArrangedSubview(MenuBandAirView(control: menuBand.ambientAir))
        }
        let underBoardSpacer = NSView()
        underBoardSpacer.setContentHuggingPriority(.defaultLow, for: .horizontal)
        underBoardRow.addArrangedSubview(underBoardSpacer)
#if !MAC_APP_STORE
        underBoardRow.addArrangedSubview(jukeButton)
#endif
        underBoardRow.addArrangedSubview(monitorButton)
        underBoardRow.addArrangedSubview(recButton)
        underBoardRow.addArrangedSubview(micGlyph)
        underBoardRow.setCustomSpacing(2, after: recButton)

        // (Gamepad config moved to the full-screen Keymap overlay's bottom-right
        // corner — see ExpandedPianoWaveformView.installGamepadCluster. It lives
        // next to the large QWERTY/piano where a controller player is actually
        // looking, and keeps this popover focused on the instrument.)

        // "About" — plain (default-tint) button, peer to Keymap and Quit.
        // Opens the identity/settings window (icon + flat-map language
        // picker + version + the "Looking For Players?" link).
        let aboutButton = HoverFeedbackButton()
        aboutButton.bezelStyle = .rounded
        aboutButton.isBordered = true
        aboutButton.controlSize = .small
        aboutButton.target = self
        aboutButton.action = #selector(showAboutPanel(_:))
        aboutButton.attributedTitle = NSAttributedString(
            string: L("popover.about.link"),
            attributes: [
                .foregroundColor: NSColor.controlTextColor,
                .font: NSFont.systemFont(ofSize: 11, weight: .semibold),
            ])
        aboutButton.toolTip = "About / language / version"
        Self.outlineFooterButton(aboutButton, color: Self.aboutOutlineColor)

        let quitRow = NSStackView()
        quitRow.orientation = .horizontal
        quitRow.alignment = .centerY
        quitRow.spacing = 6
        let quitSpacer = NSView()
        quitSpacer.setContentHuggingPriority(.defaultLow, for: .horizontal)
        quitRow.addArrangedSubview(aboutButton)
        quitRow.addArrangedSubview(keymapButton)
        quitRow.addArrangedSubview(quitSpacer)
        quitRow.addArrangedSubview(quit)
        stack.addArrangedSubview(quitRow)
        quitRow.widthAnchor.constraint(equalTo: stack.widthAnchor,
                                       constant: -16).isActive = true

        // Bottom pin is sub-required: while the host panel animates
        // taller/shorter than the stack's natural height (the
        // instrument-chart disclosure), a required pin would force the
        // stack to stretch — fighting the cluster's required internal
        // chain, corrupting the engine, and freezing `fittingSize` at
        // the stretched height. At 500 the stack hugs its content and
        // the window simply shows slack during the 0.2 s resize.
        let stackBottom = stack.bottomAnchor.constraint(equalTo: root.bottomAnchor)
        stackBottom.priority = NSLayoutConstraint.Priority(500)
        NSLayoutConstraint.activate([
            stack.leadingAnchor.constraint(equalTo: root.leadingAnchor),
            stack.trailingAnchor.constraint(equalTo: root.trailingAnchor),
            stack.topAnchor.constraint(equalTo: root.topAnchor),
            stackBottom,
        ])

        view = root
        // Force layout once so the autolayout fitting size accounts for
        // the flat-map (the tallest panel). The popover frame tracks
        // `preferredContentSize`, so we set it from the actual fitting
        // height rather than guessing — keeps the popover snug whether
        // the instrument map is added/removed/resized.
        let fitting = stack.fittingSize
        // Width is LOCKED to the instrument grid — a fixed pixel width that
        // never changes with language. Using `fitting.width` let a longer
        // localized footer label (e.g. "Salir de Menu Band") grow the whole
        // popover when the language switched. The grid is the intended floor
        // and is the widest required element, so its width equals the English
        // fitting width; the footer buttons truncate within it instead.
        let gridWidth = instrumentCluster?.fittingSize.width ?? fitting.width
        preferredContentSize = NSSize(width: gridWidth, height: fitting.height)
        // Baseline for the chart-disclosure resize: everything except
        // the cluster. Captured here, pre-hosting, while fittingSize
        // is uncontaminated by the panel's fixed frame.
        chromeExtraHeight = fitting.height
            - (instrumentCluster?.fittingSize.height ?? 0)
    }

    // Pause the visualizer's display link whenever the popover isn't on
    // screen. The CVDisplayLink would otherwise keep firing 60 (or 120)
    // times a second while the popover is hidden, redrawing into a layer
    // no one can see. Patch contributed by Esteban Uribe.
    override func viewWillDisappear() {
        super.viewWillDisappear()
        instrumentCluster?.setPresented(false)
        transportTimer?.invalidate()
        transportTimer = nil
    }

    /// Build the STOP overlay once, pinned to fill the popover, hidden at rest.
    private func installTransportOverlayIfNeeded() {
        guard transportOverlay == nil, isViewLoaded else { return }
        let overlay = NSView()
        overlay.wantsLayer = true
        overlay.layer?.backgroundColor = NSColor(srgbRed: 0.06, green: 0.06, blue: 0.08, alpha: 0.97).cgColor
        overlay.translatesAutoresizingMaskIntoConstraints = false
        overlay.isHidden = true
        view.addSubview(overlay)
        NSLayoutConstraint.activate([
            overlay.leadingAnchor.constraint(equalTo: view.leadingAnchor),
            overlay.trailingAnchor.constraint(equalTo: view.trailingAnchor),
            overlay.topAnchor.constraint(equalTo: view.topAnchor),
            overlay.bottomAnchor.constraint(equalTo: view.bottomAnchor),
        ])

        let nowPlaying = NSTextField(labelWithString: "NOW PLAYING")
        nowPlaying.font = .monospacedSystemFont(ofSize: 10, weight: .semibold)
        nowPlaying.textColor = NSColor(white: 1, alpha: 0.4)
        nowPlaying.alignment = .center

        let title = NSTextField(labelWithString: "")
        title.font = .systemFont(ofSize: 17, weight: .bold)
        title.textColor = .white
        title.alignment = .center
        title.lineBreakMode = .byTruncatingTail
        title.maximumNumberOfLines = 2

        let progress = NSProgressIndicator()
        progress.isIndeterminate = false
        progress.style = .bar
        progress.minValue = 0
        progress.maxValue = 1
        progress.controlSize = .small

        let stop = HoverFeedbackButton(title: "◼  STOP", target: self, action: #selector(transportStopPressed))
        stop.bezelStyle = .rounded
        stop.controlSize = .large
        stop.font = .systemFont(ofSize: 16, weight: .heavy)
        stop.tintOnHover(idle: .systemRed,
                         hover: NSColor.systemRed.blended(withFraction: 0.28, of: .white) ?? .systemRed)
        stop.keyEquivalent = "\u{1b}" // Esc also stops while the popover is open

        let stack = NSStackView(views: [nowPlaying, title, progress, stop])
        stack.orientation = .vertical
        stack.alignment = .centerX
        stack.spacing = 12
        stack.translatesAutoresizingMaskIntoConstraints = false
        overlay.addSubview(stack)
        NSLayoutConstraint.activate([
            stack.centerXAnchor.constraint(equalTo: overlay.centerXAnchor),
            stack.centerYAnchor.constraint(equalTo: overlay.centerYAnchor),
            stack.leadingAnchor.constraint(greaterThanOrEqualTo: overlay.leadingAnchor, constant: 24),
            stack.trailingAnchor.constraint(lessThanOrEqualTo: overlay.trailingAnchor, constant: -24),
            progress.widthAnchor.constraint(equalTo: stack.widthAnchor),
        ])
        transportOverlay = overlay
        transportTitle = title
        transportProgress = progress
    }

    @objc private func transportStopPressed() {
        DistributedNotificationCenter.default().postNotificationName(
            NSNotification.Name("computer.aestheticcomputer.menuband.stop"),
            object: nil, userInfo: nil, deliverImmediately: true)
        transportOverlay?.isHidden = true
    }

    /// Show/hide + update the transport based on the shared score state.
    private func updateTransport() {
        installTransportOverlayIfNeeded()
        guard let overlay = transportOverlay else { return }
        let now = Date().timeIntervalSince1970
        if let title = KeyboardIconRenderer.scoreTitle, now < KeyboardIconRenderer.scoreEnd {
            let start = KeyboardIconRenderer.scoreStart, end = KeyboardIconRenderer.scoreEnd
            transportTitle?.stringValue = title
            let span = max(0.001, end - start)
            transportProgress?.doubleValue = min(1, max(0, (now - start) / span))
            if overlay.isHidden { overlay.isHidden = false }
            overlay.layer?.zPosition = 100
            view.addSubview(overlay) // bring to front
        } else if !overlay.isHidden {
            overlay.isHidden = true
        }
    }

    override func viewDidAppear() {
        super.viewDidAppear()
        guard isViewLoaded, let menuBand = self.menuBand else { return }
        instrumentCluster?.setPresented(true)
        // Drive the STOP transport while the popover is on screen.
        updateTransport()
        transportTimer?.invalidate()
        transportTimer = Timer.scheduledTimer(withTimeInterval: 0.2, repeats: true) { [weak self] _ in
            self?.updateTransport()
        }
        syncFromController()
        applyVisualizerForMidiMode(menuBand.midiMode)
        // Voice-grid focus moved out of the popover with the chooser
        // (now in the floating panel). Nothing to make first responder
        // here.
        // Refresh the Notepat mode button if a freshly-cached
        // favicon has landed since loadView() ran. One-shot observer
        // re-installs each time the popover appears so we don't leak
        // listeners.
        NotificationCenter.default.removeObserver(self,
            name: .notepatFaviconLoaded, object: nil)
        NotificationCenter.default.addObserver(forName: .notepatFaviconLoaded,
                                                object: nil, queue: .main) { [weak self] _ in
            guard let self = self,
                  self.modeButtons.indices.contains(0),
                  let img = NotepatFavicon.image else { return }
            self.modeButtons[0].image = img
        }
    }

    override func viewDidDisappear() {
        super.viewDidDisappear()
        stopFocusShortcutRecording(status: nil)
        stopPlayPaletteShortcutRecording(status: nil)
    }

    /// Drive the program selection from the on-screen arrow keycaps.
    /// The visible chooser moved to the floating panel, so the popover
    /// now drives the program directly via the controller — preview
    /// while pressed, commit on release.
    private func simulateArrow(direction dir: Int, isDown: Bool) {
        guard let m = menuBand else { return }
        let cur = Int(m.effectiveMelodicProgram)
        var next = cur
        switch dir {
        case 0: next = cur - 1                                // ←
        case 1: next = cur + 1                                // →
        case 2: next = cur + InstrumentListView.cols          // ↓
        case 3: next = cur - InstrumentListView.cols          // ↑
        default: return
        }
        next = max(0, min(127, next))
        if isDown {
            arrowsHint.setHighlight(direction: dir, on: true)
            if next != cur {
                m.setInstrumentPreview(UInt8(next))
            }
        } else {
            arrowsHint.setHighlight(direction: dir, on: false)
            m.setInstrumentPreview(nil)
            m.setMelodicProgram(UInt8(cur))
        }
    }

    /// Refresh the active-notes LCD from the controller. Hidden when
    /// nothing is held; otherwise lit with the held note names in
    /// the GM family color of the current voice (so the LCD readout
    /// reads as part of the same instrument).
    func refreshHeldNotes() {
        guard isViewLoaded, let m = menuBand else { return }
        // Plop new note onsets onto the sheet card. Diffing held vs
        // previously-seen catches every key-down without rebuilding
        // a separate event subscription. Released notes do nothing
        // here — the sheet is append-only by design (the user said
        // "as the user plays it plops them down").
        //
        // Reverse the controller's `display = played - shift*12`
        // clamp so the staff records the *played* pitch (what the
        // synth actually sounded), not the menubar icon's clamped
        // C4–B5 display window. Without this, the dragged-out PDF
        // round-trips back to playback at the staff octave instead
        // of the original octave — sounded wrong by 12 semitones
        // every time the user had a non-zero octave shift.
        // [v1 cutoff] Per-keystroke score inscription (tapeScore) +
        // metronome gating removed with the staff. Held notes now drive
        // only the live note/chord readout below.
        qwertyMap?.litKeyCodes = m.heldKeyCodes()
        // [v1] Keep the hosted instrument cluster's grid / readout /
        // QWERTY lit-state in sync as the user plays.
        instrumentCluster?.refresh()
        for v in heldNotesStack.arrangedSubviews {
            heldNotesStack.removeArrangedSubview(v)
            v.removeFromSuperview()
        }
        let safe = max(0, min(127, Int(m.melodicProgram)))
        let famColor: NSColor
        if m.midiMode {
            famColor = NSColor.controlAccentColor
        } else if m.instrumentBackend == .kpbj {
            famColor = NSColor.systemOrange
        } else {
            famColor = InstrumentListView.colorForProgram(safe)
        }
        // When 3+ notes form a recognized triad/seventh, the controller's
        // chord-detector returns a name like "Cmaj7" — show that as a
        // single banner box on top of the meter instead of three
        // separate note labels. Falls back to per-note boxes for
        // anything that doesn't resolve to a known shape (and for
        // 1-2 note plays where there's no chord to compute).
        // Space hammer readout: a box up front with the mean strike rate
        // while the hammer runs (↑/↓ or =/- steer it, and this redraws).
        if m.isHammering {
            heldNotesStack.addArrangedSubview(makeHeldNoteBox(name: m.hammerRateLabel,
                                                               key: "⚒",
                                                               color: .systemOrange))
        }
        if let chord = m.currentChordName() {
            heldNotesStack.addArrangedSubview(makeHeldNoteBox(name: chord,
                                                               key: nil,
                                                               color: famColor))
        } else {
            // Use the keyed entries so each held note shows the
            // bare pitch class (no octave) with the keyboard key
            // that played it stacked above.
            let entries = m.heldNoteEntries()
            for entry in entries {
                heldNotesStack.addArrangedSubview(
                    makeHeldNoteBox(name: entry.pitchClass,
                                    key: entry.keyLabel,
                                    color: famColor))
            }
        }

        // [v1 cutoff] Staff note-write + circle-of-fifths ghost
        // suggestions removed with StaffView. The held-note readout
        // above is the surviving surface.
    }

    /// Per-chord-family color, for ghost notes on the staff.
    /// Major = green, minor = blue, dim = purple, dom7 = orange,
    /// maj7 = teal, sus = pink, fallback = gray.
    private func chordFamilyColor(for name: String) -> NSColor {
        let lower = name.lowercased()
        if lower.contains("maj7") {
            return NSColor(srgbRed: 0.18, green: 0.72, blue: 0.62, alpha: 1)
        }
        if lower.contains("min7") || lower.contains("m7") {
            return NSColor(srgbRed: 0.18, green: 0.40, blue: 0.85, alpha: 1)
        }
        if lower.contains("dim") {
            return NSColor(srgbRed: 0.62, green: 0.30, blue: 0.85, alpha: 1)
        }
        if lower.contains("aug") {
            return NSColor(srgbRed: 0.92, green: 0.32, blue: 0.78, alpha: 1)
        }
        if lower.contains("sus") {
            return NSColor(srgbRed: 0.95, green: 0.40, blue: 0.60, alpha: 1)
        }
        if lower.contains("7") {
            return NSColor(srgbRed: 0.96, green: 0.55, blue: 0.18, alpha: 1)
        }
        if lower.contains("min") || lower.hasSuffix("m") {
            return NSColor(srgbRed: 0.22, green: 0.52, blue: 0.95, alpha: 1)
        }
        return NSColor(srgbRed: 0.30, green: 0.78, blue: 0.36, alpha: 1)
    }

    /// Floating note badge — rounded layer-painted box with the
    /// pressed-key letter on top (smaller) and the bare pitch
    /// class on the bottom (large + heavy). `key` is optional
    /// because chord-name banners (e.g. "Cmaj7") don't have a
    /// single key letter.
    private func makeHeldNoteBox(name: String, key: String?, color: NSColor) -> NSView {
        let box = NSView()
        box.wantsLayer = true
        box.layer?.cornerRadius = 6
        box.layer?.backgroundColor = color.withAlphaComponent(0.92).cgColor
        box.layer?.borderWidth = 1
        box.layer?.borderColor = color.shadow(withLevel: 0.35)?.cgColor ?? color.cgColor
        box.translatesAutoresizingMaskIntoConstraints = false

        let stack = NSStackView()
        stack.orientation = .vertical
        stack.alignment = .centerX
        stack.spacing = 0
        stack.translatesAutoresizingMaskIntoConstraints = false

        if let key = key, !key.isEmpty {
            let keyLabel = NSTextField(labelWithString: key)
            keyLabel.font = NSFont.monospacedSystemFont(ofSize: 12, weight: .bold)
            keyLabel.textColor = NSColor.white.withAlphaComponent(0.85)
            keyLabel.drawsBackground = false
            keyLabel.alignment = .center
            stack.addArrangedSubview(keyLabel)
        }

        let noteLabel = NSTextField(labelWithString: name)
        noteLabel.font = NSFont.monospacedSystemFont(ofSize: 22, weight: .heavy)
        noteLabel.textColor = .black
        noteLabel.drawsBackground = false
        noteLabel.alignment = .center
        stack.addArrangedSubview(noteLabel)

        box.addSubview(stack)
        NSLayoutConstraint.activate([
            stack.leadingAnchor.constraint(equalTo: box.leadingAnchor, constant: 8),
            stack.trailingAnchor.constraint(equalTo: box.trailingAnchor, constant: -8),
            stack.topAnchor.constraint(equalTo: box.topAnchor, constant: 3),
            stack.bottomAnchor.constraint(equalTo: box.bottomAnchor, constant: -3),
            box.heightAnchor.constraint(equalToConstant: 52),
        ])
        return box
    }

    /// Refresh control state from the controller — call right before showing.
    func syncFromController() {
        guard isViewLoaded, let n = menuBand else { return }
        refreshABCButton()
        midiSwitch.state = n.midiMode ? .on : .off
        midiInlineLabel?.isHidden = !n.midiMode
        refreshHeldNotes()
        octaveStepper.integerValue = n.octaveShift
        updateOctaveLabel(n.octaveShift)
        instrumentSegment?.selectedSegment =
            MenuBandInstrument.allCases.firstIndex(of: n.instrument) ?? 0
        let segIdx = inputModeSegment(keymap: n.keymap)
        for (i, btn) in modeButtons.enumerated() {
            btn.state = (i == segIdx) ? .on : .off
        }
        updateFocusShortcutControls()
        updatePlayPaletteShortcutControls()
        applyPopoverRootChrome()
        applyAppearanceToVisualizer()
        updateInstrumentReadout()
        refreshCDJRadio(resize: false)
        // Keep the QWERTY layout's keymap + tint synced with the
        // controller. Voice color picks up the family hue for the
        // current voice; keymap variant follows the controller.
        let safe = max(0, min(127, Int(n.melodicProgram)))
        qwertyMap?.keymap = n.keymap
        qwertyMap?.octaveShift = n.octaveShift
        qwertyMap?.abcLayerEnabled = n.abcLayerEnabled
        if n.midiMode {
            qwertyMap?.voiceColor = .controlAccentColor
        } else if n.instrumentBackend == .kpbj {
            qwertyMap?.voiceColor = NSColor.systemOrange
        } else {
            qwertyMap?.voiceColor = InstrumentListView.colorForProgram(safe)
        }
        updateSelfTestLabel(state: n.midiMode ? n.midiSelfTest : .unknown)
        refreshUpdateInfo()
        // Instrument palette: stays in the layout but greys out when
        // MIDI mode owns the audio path. Same physical width either way.
        applyInstrumentPaletteVisibility(midiMode: n.midiMode)
        // Wire up live updates so the label reflects loopback results as
        // they land (test runs ~50ms after toggle-on; result settles a moment
        // later).
        n.onSelfTestChanged = { [weak self] in
            DispatchQueue.main.async {
                guard let self = self, let nn = self.menuBand else { return }
                self.updateSelfTestLabel(state: nn.midiMode ? nn.midiSelfTest : .unknown)
            }
        }
        // Re-fit the popover after sync. preferredContentSize was locked
        // in loadView() while the crash column was empty/hidden; a
        // multi-line crash hint can grow the layout and would otherwise
        // be clipped at the bottom of the popover.
        refitContentSize()
    }

    /// Re-measure the popover and push the new size to BOTH
    /// `preferredContentSize` (used at next open) and the live host
    /// panel via `onRequestResize` (animated grow/shrink while the
    /// popover is up). Used by the instrument-chart disclosure.
    private func refitAndResizePanel() {
        guard isViewLoaded, let cluster = instrumentCluster else { return }
        // Don't trust `view.fittingSize` here — once the root is pinned
        // inside the host panel, its fitting freezes at whatever the
        // engine solved at install time. The CLUSTER's fitting stays
        // correct (self-contained constraint chain), so the target is
        // cluster + the non-cluster chrome measured at loadView.
        var extra = chromeExtraHeight
        if cdjRadioView?.isHidden == false {
            // Baseline chrome already includes the cluster→footer spacing.
            // Revealing the card adds its height plus its own footer gap.
            extra += (cdjRadioView?.intrinsicContentSize.height ?? 0) + 6
        }
        let target = NSSize(
            width: preferredContentSize.width,
            height: extra + cluster.fittingSize.height)
        NSLog("MenuBand popover refit: cluster=%.0f extra=%.0f → %.0f×%.0f",
              cluster.fittingSize.height, chromeExtraHeight,
              target.width, target.height)
        guard target.width > 0, target.height > 0 else { return }
        preferredContentSize = target
        onRequestResize?(target)
    }

    /// Dev affordance — drives the instrument-chart disclosure the same
    /// way pressing the instrument name does. Used by the
    /// `…menuband.toggleChart` distributed notification for remote
    /// debugging/screenshots.
    func debugToggleChart() {
        instrumentCluster?.toggleChart()
    }

    /// Re-measure the stack's intrinsic fitting size and update
    /// `preferredContentSize` to match. Run after any change that can
    /// add/remove rows or change wrapping height (crash status,
    /// instrument palette toggle).
    private func refitContentSize() {
        guard isViewLoaded else { return }
        DispatchQueue.main.async { [weak self] in
            guard let self = self, self.isViewLoaded else { return }
            let fitting = self.view.fittingSize
            if fitting.height > 0 && fitting.width > 0 {
                self.preferredContentSize = NSSize(width: fitting.width,
                                                   height: fitting.height)
            }
        }
    }

    /// Format the readout in the title row as just the instrument name
    /// (no leading "078" program number — the cell's own backdrop color
    /// is the visual identifier; the number was redundant noise). A
    /// hair space on each side keeps the chip from touching its text.
    private func updateFocusShortcutControls(status: String? = nil) {
        guard focusShortcutButton != nil else { return }
        if isRecordingFocusShortcut {
            focusShortcutButton.title = L("popover.shortcuts.pressKeys")
        } else {
            focusShortcutButton.title = MenuBandShortcutPreferences.focusShortcut.displayString
        }
        focusShortcutStatusLabel.stringValue = status ?? ""
    }

    private func startFocusShortcutRecording() {
        guard focusShortcutRecorderMonitor == nil else { return }
        stopPlayPaletteShortcutRecording(status: nil)
        isRecordingFocusShortcut = true
        onFocusShortcutRecordingChanged?(true)
        updateFocusShortcutControls(status: L("popover.shortcuts.use"))
        focusShortcutRecorderMonitor = NSEvent.addLocalMonitorForEvents(
            matching: [.keyDown]
        ) { [weak self] event in
            self?.handleFocusShortcutRecording(event)
            return nil
        }
    }

    private func stopFocusShortcutRecording(status: String?) {
        guard isRecordingFocusShortcut || focusShortcutRecorderMonitor != nil else { return }
        if let monitor = focusShortcutRecorderMonitor {
            NSEvent.removeMonitor(monitor)
            focusShortcutRecorderMonitor = nil
        }
        isRecordingFocusShortcut = false
        onFocusShortcutRecordingChanged?(false)
        updateFocusShortcutControls(status: status)
    }

    private func handleFocusShortcutRecording(_ event: NSEvent) {
        if event.keyCode == UInt16(kVK_Escape) {
            stopFocusShortcutRecording(status: nil)
            return
        }
        let shortcut = MenuBandShortcut(
            keyCode: UInt32(event.keyCode),
            modifiers: MenuBandShortcut.carbonModifiers(from: event.modifierFlags)
        )
        guard shortcut.isValidForRecording else {
            updateFocusShortcutControls(status: L("popover.shortcuts.use"))
            return
        }
        guard !shortcut.isReservedForTypeMode else {
            updateFocusShortcutControls(status: L("popover.shortcuts.reserved"))
            return
        }
        let saved = onFocusShortcutChange?(shortcut) ?? false
        stopFocusShortcutRecording(
            status: saved
                ? L("popover.shortcuts.saved", shortcut.displayString)
                : L("popover.shortcuts.unavailable")
        )
    }
    private func updatePlayPaletteShortcutControls(status: String? = nil) {
        guard playPaletteShortcutButton != nil else { return }
        playPaletteToggleButton.title = (isPlayPaletteShown?() ?? false)
            ? L("popover.shortcuts.focusButton")
            : L("popover.shortcuts.show")
        if isRecordingPlayPaletteShortcut {
            playPaletteShortcutButton.title = L("popover.shortcuts.press")
        } else {
            playPaletteShortcutButton.title = MenuBandShortcutPreferences.playPaletteShortcut.displayString
        }
        playPaletteShortcutStatusLabel.stringValue = status ?? ""
    }

    private func startPlayPaletteShortcutRecording() {
        guard playPaletteShortcutRecorderMonitor == nil else { return }
        stopFocusShortcutRecording(status: nil)
        isRecordingPlayPaletteShortcut = true
        onPlayPaletteShortcutRecordingChanged?(true)
        updatePlayPaletteShortcutControls(status: "Use ⌘, ⌃, or ⌥")
        playPaletteShortcutRecorderMonitor = NSEvent.addLocalMonitorForEvents(
            matching: [.keyDown]
        ) { [weak self] event in
            self?.handlePlayPaletteShortcutRecording(event)
            return nil
        }
    }

    private func stopPlayPaletteShortcutRecording(status: String?) {
        guard isRecordingPlayPaletteShortcut || playPaletteShortcutRecorderMonitor != nil else { return }
        if let monitor = playPaletteShortcutRecorderMonitor {
            NSEvent.removeMonitor(monitor)
            playPaletteShortcutRecorderMonitor = nil
        }
        isRecordingPlayPaletteShortcut = false
        onPlayPaletteShortcutRecordingChanged?(false)
        updatePlayPaletteShortcutControls(status: status)
    }

    private func handlePlayPaletteShortcutRecording(_ event: NSEvent) {
        if event.keyCode == UInt16(kVK_Escape) {
            stopPlayPaletteShortcutRecording(status: nil)
            return
        }
        let shortcut = MenuBandShortcut(
            keyCode: UInt32(event.keyCode),
            modifiers: MenuBandShortcut.carbonModifiers(from: event.modifierFlags)
        )
        guard shortcut.isValidForRecording else {
            updatePlayPaletteShortcutControls(status: L("popover.shortcuts.use"))
            return
        }
        guard !shortcut.isReservedForTypeMode else {
            updatePlayPaletteShortcutControls(status: L("popover.shortcuts.reserved"))
            return
        }
        let saved = onPlayPaletteShortcutChange?(shortcut) ?? false
        stopPlayPaletteShortcutRecording(
            status: saved
                ? L("popover.shortcuts.saved", shortcut.displayString)
                : L("popover.shortcuts.unavailable")
        )
    }
    private func updateInstrumentReadout() {
        guard let m = menuBand else { return }
        let safe = max(0, min(127, Int(m.melodicProgram)))
        let title: String
        let famColor: NSColor
        if m.midiMode {
            // MIDI mode = "instrument 0" in the addressable system.
            // Title reads simply "MIDI" — short enough to fit and
            // makes the routing instantly legible.
            title = "MIDI"
            famColor = NSColor.controlAccentColor
        } else if m.instrumentBackend == .kpbj {
            // Voice −1: live KPBJ stream replaces the GM grid. Distinct
            // amber lets the user spot it immediately and fits the
            // KPBJ web piece's sunrise palette.
            title = "−1 KPBJ"
            famColor = NSColor.systemOrange
        } else {
            // GM voice — pair the 1-based program slot with the name
            // so the user can identify the voice by either number or
            // name at a glance. e.g. "078 Whistle".
            title = String(format: "%03d %@", safe + 1,
                           GeneralMIDI.programName(safe))
            famColor = InstrumentListView.colorForProgram(safe)
        }
        applyInstrumentReadoutStyle(title: title, famColor: famColor)
        // The visualizer is the only piece of chrome that does NOT
        // track the voice color in MIDI mode — there it reads as a
        // status badge ("MIDI" dot-matrix in system accent), so we
        // skip the retint when MIDI is on.
        if m.midiMode {
            waveformBezel?.layer?.borderColor = NSColor.controlAccentColor
                .withAlphaComponent(0.55).cgColor
        } else {
            waveformBezel?.layer?.borderColor = famColor
                .withAlphaComponent(0.55).cgColor
        }
    }

    /// Paint the title chip with YWFT Processing + Riso-misregister
    /// shadow keyed to the family color. Both the committed-update path
    /// (`updateInstrumentReadout`) and the hover-drag preview path
    /// (`instrumentList.onHover`) funnel through here so the typeface +
    /// shadow can never get wiped by a stray `.stringValue` assignment.
    private func applyInstrumentReadoutStyle(title: String, famColor: NSColor) {
        // Dark hues (Bass / Strings / Percussive) wash out against
        // the dark popover background; light hues (Piano ivory) wash
        // out in light mode. Adjust per-appearance so the title
        // always has presence.
        let isDark = view.effectiveAppearance.bestMatch(
            from: [.aqua, .darkAqua]) == .darkAqua
        // Flip the foreground/shadow relationship: max-contrast text
        // (white in dark, black in light) with the family color as a
        // hard 1-px shadow. Reads like a Risograph misregister — the
        // hue still keys the voice but the title stays legible.
        let textColor: NSColor = isDark ? .white : .black
        let shadow = NSShadow()
        // Light-tinted family color in both modes — a pastel offset
        // that reads as a Riso misregister rather than a dark drop
        // shadow weighing the title down. Light mode pushes harder
        // toward white so the offset stays clearly *lighter* than
        // the black title sitting on top.
        var shadowColor = (famColor.highlight(withLevel: isDark ? 0.3 : 0.7)
            ?? famColor)
        // Guarantee the misregister offset stays distinct from the max-contrast
        // title text. A light family hue (e.g. Piano ivory) highlights to ≈ the
        // white title in dark mode and the shadow disappears — so if the shadow
        // and text luminance collide, re-derive the shadow in the OPPOSITE
        // luminance direction from the text (the hue still keys the voice).
        let lum: (NSColor) -> CGFloat = { c in
            let s = c.usingColorSpace(.sRGB) ?? c
            return 0.299 * s.redComponent + 0.587 * s.greenComponent
                 + 0.114 * s.blueComponent
        }
        if abs(lum(shadowColor) - lum(textColor)) < 0.35 {
            shadowColor = isDark
                ? (famColor.shadow(withLevel: 0.4) ?? famColor)
                : (famColor.highlight(withLevel: 0.7) ?? famColor)
        }
        shadow.shadowColor = shadowColor
        shadow.shadowOffset = NSSize(width: 1, height: -1)
        shadow.shadowBlurRadius = 0
        // YWFT Processing — see AppDelegate.registerBundledFonts.
        // 0.7/0.8 tried to resolve the bold cut by PostScript name and
        // by family+symbolic-traits. Both paths returned a non-nil
        // wrong font (NSFont(descriptor:) silently substitutes the
        // system font on a miss instead of nil-ing), so the title
        // shipped in system black for two releases without any
        // visible signal of the failure. The reliable path is the
        // descriptor parsed directly from the .ttf URL at launch.
        // Verify familyName before accepting; log and fall back if
        // anything is off so the next regression can't hide.
        let titleFont: NSFont = {
            if let desc = AppDelegate.ywftBoldDescriptor,
               let f = NSFont(descriptor: desc, size: 18),
               f.familyName == "YWFT Processing" {
                return f
            }
            NSLog("MenuBand: YWFT bold descriptor unavailable; title falling back to system font")
            return NSFont.systemFont(ofSize: 18, weight: .black)
        }()
        instrumentReadout.attributedStringValue = NSAttributedString(
            string: title,
            attributes: [
                .font: titleFont,
                .foregroundColor: textColor,
                .shadow: shadow,
            ]
        )
    }

    // Appearance changes (light/dark toggle) repaint live: the
    // popover root + the visualizer bezel + the keyboard deck all
    // hold layer-painted CGColors that were resolved once at
    // loadView, so a system-wide light/dark flip wouldn't otherwise
    // propagate to them. `viewDidChangeEffectiveAppearance` is
    // declared on NSResponder but not on NSViewController in our
    // SDK target — the popover's custom root view (which IS an
    // NSView and does inherit the override) drives this callback
    // for us. See `MenuBandPopoverRootView` below.
    /// Public entry point so AppDelegate's system-appearance
    /// observer can trigger a full retint directly. The
    /// `viewDidChangeEffectiveAppearance` propagation through
    /// `MenuBandPopoverRootView` is best-effort and sometimes
    /// drops on a system flip while the app is in the background.
    func forceAppearanceRetint() {
        handleEffectiveAppearanceChange()
    }

    fileprivate func handleEffectiveAppearanceChange() {
        applyPopoverRootChrome()
        applyAppearanceToVisualizer()
        refreshHeldNotes()
        updateInstrumentReadout()
        applyOctaveLabelShadow()
        // Most popover children (QwertyLayoutView, InstrumentListView,
        // chord cards' draw passes) paint via `draw(_:)` using
        // dynamically-resolving NSColors like .labelColor and
        // .controlAccentColor. Those resolve against effectiveAppearance
        // *at draw time*, but AppKit doesn't auto-invalidate display
        // when appearance changes — so the views keep showing stale
        // light-mode glyphs over a dark-mode background until something
        // else nudges them. Walk the subtree once and force a redraw so
        // the whole popover lands on the new appearance in one beat.
        forceRedrawSubtree(rootBackgroundView)
    }

    /// Preview/commit changes can originate outside the popover
    /// (for example, dragging the chooser in the floating liquid
    /// panel). Keep the popover's voice-colored chrome in lockstep
    /// with the controller's effective program while that drag is
    /// still in progress, not just after mouse-up commits it.
    func refreshInstrumentVisuals() {
        guard isViewLoaded else { return }
        applyPopoverRootChrome()
        updateInstrumentReadout()
        applyAppearanceToVisualizer()
        qwertyMap?.voiceColor = currentVoiceColor()
        instrumentCluster?.refresh()
    }

    /// Update the compact now-playing card without running the popover's full
    /// state sync every second. Only a visibility edge changes panel geometry;
    /// ordinary position/title ticks repaint in place.
    func refreshCDJRadio(resize: Bool = true) {
        guard isViewLoaded, let player = cdjRadioView, let menuBand else {
            return
        }
        let shouldHide = !menuBand.cdjRadioPresented
        let visibilityChanged = player.isHidden != shouldHide
        let oldHeight = player.intrinsicContentSize.height
        player.isHidden = shouldHide
        player.refresh()
        let heightChanged = oldHeight != player.intrinsicContentSize.height
        instrumentCluster?.refresh()
        if resize && (visibilityChanged || heightChanged) { refitAndResizePanel() }
    }

    private func currentVoiceColor() -> NSColor {
        guard let m = menuBand else { return .controlAccentColor }
        if m.midiMode { return .controlAccentColor }
        if m.instrumentBackend == .kpbj { return .systemOrange }
        let safe = max(0, min(127, Int(m.effectiveMelodicProgram)))
        return InstrumentListView.colorForProgram(safe)
    }

    private func applyPopoverRootChrome() {
        guard let root = rootBackgroundView else { return }
        let appearance = root.effectiveAppearance
        let isDark = appearance.bestMatch(from: [.aqua, .darkAqua]) == .darkAqua
        let alpha: CGFloat = isDark ? 0.13 : 0.08
        root.layer?.backgroundColor = currentVoiceColor()
            .withAlphaComponent(alpha).cgColor
    }

    private func forceRedrawSubtree(_ root: NSView?) {
        guard let root = root else { return }
        root.needsDisplay = true
        for sub in root.subviews { forceRedrawSubtree(sub) }
    }

    /// Held-notes / chord bezel — bg is now transparent so the
    /// pills + chord cards float over the popover material rather
    /// than sitting on a slate slab. The border still tracks
    /// appearance via `updateInstrumentReadout` so the family
    /// color stays visible as a hairline frame.
    private func applyAppearanceToVisualizer() {
        let isDark = view.effectiveAppearance.bestMatch(
            from: [.aqua, .darkAqua]) == .darkAqua
        waveformBezel?.layer?.backgroundColor = NSColor.clear.cgColor
        applyAppearanceToKeyboardDeck(isDark: isDark)
        // Tint the mini visualizer's bars to the active instrument's
        // family color (or the system accent in MIDI mode) so the
        // strip reads as part of "this voice's chrome" rather than a
        // generic visualizer.
        if let m = menuBand, let mini = miniWaveformView {
            if m.sampleRecordingActive {
                mini.setDotMatrix(nil)
                mini.setBaseColor(.systemRed)
            } else if m.midiMode {
                mini.setDotMatrix(Self.midiDotPattern)
                mini.setBaseColor(NSColor.controlAccentColor)
            } else {
                mini.setDotMatrix(nil)
                let safe = max(0, min(127, Int(m.effectiveMelodicProgram)))
                mini.setBaseColor(InstrumentListView.colorForProgram(safe))
            }
        }
    }

    /// Repaint the keyboard chassis against the current appearance.
    /// Light mode reads as brushed silver aluminum; dark mode reads
    /// as space-gray. Shadow tints darker in light mode (more
    /// contrast against the bright substrate) and a touch lighter
    /// against the dark popover background.
    private func applyAppearanceToKeyboardDeck(isDark: Bool) {
        guard let deck = keyboardDeck?.layer else { return }
        if isDark {
            deck.backgroundColor = NSColor(white: 0.18, alpha: 1.0).cgColor
            deck.borderColor     = NSColor(white: 0.30, alpha: 1.0).cgColor
            deck.shadowOpacity   = 0.55
        } else {
            deck.backgroundColor = NSColor(white: 0.86, alpha: 1.0).cgColor
            deck.borderColor     = NSColor(white: 0.68, alpha: 1.0).cgColor
            deck.shadowOpacity   = 0.30
        }
    }

    /// Reflect the MIDI loopback self-test status as the inline "MIDI"
    /// label's color. No textual chrome — the color is the indicator.
    private func updateSelfTestLabel(state: MenuBandController.MIDISelfTest) {
        guard let label = midiInlineLabel else { return }
        switch state {
        case .ok:
            label.textColor = .systemGreen
        case .failed:
            label.textColor = .systemRed
        case .running, .unknown:
            label.textColor = .secondaryLabelColor
        }
    }

    // MARK: - Builders

    private func makeSeparator() -> NSView {
        let box = NSBox()
        box.boxType = .separator
        return box
    }

    /// Hairline outline ring on the plain footer buttons (About /
    /// Keymap) — the default rounded bezel renders nearly flat on the
    /// glass, so without it they don't read as pressable. Mid-gray
    /// works against both light and dark appearances.
    /// Footer chip outline. Each footer peer (About / Keymap / Quit)
    /// passes its own subtle brand hue so the trio reads as three
    /// distinct links rather than one repeated control. Default keeps
    /// the original neutral gray for any other caller.
    static func outlineFooterButton(_ button: NSButton,
                                    color: NSColor = NSColor(white: 0.5, alpha: 0.55)) {
        // SOLID brand-colored bezel + white title — the old outline-only style
        // was hard to read. Slightly darken the hue so white text always has
        // strong contrast against the fill.
        let solid = (color.withAlphaComponent(1.0).blended(withFraction: 0.16, of: .black)) ?? color
        button.bezelColor = solid
        button.contentTintColor = .white
        // Hover: lift the brand fill toward white. The bezel IS these buttons'
        // visual language, so brightening it reads as a real hover without
        // painting anything non-native over a system push button. Wired here
        // because all three footer chips (Quit / Keymap / About) funnel through
        // this one helper.
        if let hoverable = button as? HoverFeedbackButton {
            let lifted = solid.blended(withFraction: 0.18, of: .white) ?? solid
            hoverable.onHoverChange = { hovered in
                button.bezelColor = hovered ? lifted : solid
            }
        }
        if let attr = button.attributedTitle.mutableCopy() as? NSMutableAttributedString, attr.length > 0 {
            attr.addAttribute(.foregroundColor, value: NSColor.white,
                              range: NSRange(location: 0, length: attr.length))
            button.attributedTitle = attr
        }
        // Truncate a long localized title rather than letting the button's
        // intrinsic width grow the footer row (and with it the whole popover).
        // The popover width is locked to the instrument grid; footer labels
        // must yield to it. Which button yields first is set by per-button
        // compression resistance at the call site (Quit yields before About).
        button.cell?.lineBreakMode = .byTruncatingTail
        button.cell?.truncatesLastVisibleLine = true
    }

    /// Subtle brand hues for the three footer chips — AC violet, teal,
    /// and pink at low alpha so the outlines whisper rather than shout.
    static let aboutOutlineColor =
        NSColor(red: 167/255, green: 139/255, blue: 250/255, alpha: 0.55) // AC violet
    static let keymapOutlineColor =
        NSColor(red: 100/255, green: 210/255, blue: 220/255, alpha: 0.55) // teal
    static let quitOutlineColor =
        NSColor(red: 255/255, green: 107/255, blue: 157/255, alpha: 0.55) // AC pink

    /// Badge-style link button — flat HoverLinkButton with a layer-painted
    /// fill + optional border, so the per-link attributed title sits
    /// inside a small chip. `bezelStyle = .inline` strips the system
    /// chrome; the layer below provides the badge look. On hover the
    /// background/border brighten and the cursor flips to pointing hand.
    static func makeLinkButton(attr: NSAttributedString,
                               target: AnyObject,
                               action: Selector,
                               background: NSColor? = nil,
                               border: NSColor? = nil) -> NSButton {
        let btn = HoverLinkButton()
        btn.bezelStyle = .inline
        btn.isBordered = false
        btn.controlSize = .small
        btn.target = target
        btn.action = action
        btn.attributedTitle = attr
        btn.wantsLayer = true
        btn.layer?.cornerRadius = 5
        let idleBg = background
            ?? NSColor.controlAccentColor.withAlphaComponent(0.06)
        let idleBd = border
        let hoverBg = idleBg.withAlphaComponent(
            min(1.0, idleBg.alphaComponent + 0.18))
        let hoverBd = idleBd?.withAlphaComponent(
            min(1.0, (idleBd?.alphaComponent ?? 0.5) + 0.25))
            ?? NSColor.controlAccentColor.withAlphaComponent(0.55)
        btn.idleBackground = idleBg
        btn.idleBorder = idleBd
        btn.hoverBackground = hoverBg
        btn.hoverBorder = hoverBd
        btn.layer?.backgroundColor = idleBg.cgColor
        if let bd = idleBd {
            btn.layer?.borderColor = bd.cgColor
            btn.layer?.borderWidth = 1
        } else {
            btn.layer?.borderWidth = 0
        }
        return btn
    }

    /// "Aesthetic.Computer" — purple words flanking a pink connecting
    /// dot. Padded with hair spaces on each side so the badge has
    /// breathing room from the layer-painted border.
    static func aestheticComputerTitle() -> NSAttributedString {
        let purple = NSColor(red: 167/255, green: 139/255, blue: 250/255, alpha: 1)
        let pink   = NSColor(red: 255/255, green: 107/255, blue: 157/255, alpha: 1)
        let font = NSFont.systemFont(ofSize: 11, weight: .semibold)
        let s = NSMutableAttributedString()
        s.append(NSAttributedString(string: "Aesthetic",
            attributes: [.foregroundColor: purple, .font: font]))
        s.append(NSAttributedString(string: ".",
            attributes: [.foregroundColor: pink, .font: font]))
        s.append(NSAttributedString(string: "Computer",
            attributes: [.foregroundColor: purple, .font: font]))
        s.append(NSAttributedString(string: "  ",  // trailing badge padding
            attributes: [.font: font]))
        return s
    }

    /// "notepat.com" — all lowercase, heavy white set on the dark
    /// slab backdrop with a single down-right black drop shadow for
    /// concert-poster weight. Uniform coloring — no special dot.
    static func notepatComTitle() -> NSAttributedString {
        let font = NSFont.systemFont(ofSize: 11, weight: .heavy)
        let shadow = NSShadow()
        shadow.shadowColor = NSColor.black
        shadow.shadowOffset = NSSize(width: 1, height: -1)
        shadow.shadowBlurRadius = 0
        return NSAttributedString(string: "notepat.com",
            attributes: [
                .foregroundColor: NSColor.white,
                .font: font,
                .shadow: shadow,
            ])
    }

    private func makeSwitchRow(label: String,
                               sublabel: String,
                               switchControl: NSSwitch) -> NSView {
        let row = NSStackView()
        row.orientation = .horizontal
        row.alignment = .centerY
        row.spacing = 10
        row.distribution = .fill

        let labelStack = NSStackView()
        labelStack.orientation = .vertical
        labelStack.alignment = .leading
        labelStack.spacing = 1

        let title = NSTextField(labelWithString: label)
        title.font = NSFont.systemFont(ofSize: 12, weight: .semibold)
        title.textColor = .labelColor

        let sub = NSTextField(labelWithString: sublabel)
        sub.font = NSFont.systemFont(ofSize: 10)
        sub.textColor = .secondaryLabelColor

        labelStack.addArrangedSubview(title)
        labelStack.addArrangedSubview(sub)

        row.addArrangedSubview(labelStack)
        let spacer = NSView()
        spacer.setContentHuggingPriority(.defaultLow, for: .horizontal)
        row.addArrangedSubview(spacer)
        row.addArrangedSubview(switchControl)
        return row
    }

    // MARK: - Gamepad


    /// Hit the manifest at assets.aesthetic.computer/menuband/latest.json
    /// and stash the result for the About panel to surface. Cached for
    /// an hour inside UpdateChecker.
    private func refreshUpdateInfo() {
        UpdateChecker.fetchLatest { [weak self] info in
            self?.latestRemoteVersion = info
        }
    }

    @objc private func openMenuBandSite() {
        if let url = URL(string: "https://prompt.ac/menuband") {
            NSWorkspace.shared.open(url)
        }
    }

    /// Closure called when the user clicks the mini visualizer
    /// strip — AppDelegate hooks this to bring up the floating
    /// piano panel in expanded (Esteban's full-screen liquid)
    /// mode.
    var onMiniVisualizerExpand: (() -> Void)?

    /// Closure called when the user clicks the instrument cluster's live LED
    /// scope — AppDelegate hooks this to take that display full-screen.
    var onOpenVisualizer: (() -> Void)?

    @objc private func miniVisualizerClicked(_ sender: Any?) {
        onMiniVisualizerExpand?()
    }

    @objc private func languageChipClicked(_ sender: NSButton) {
        guard let id = sender.identifier?.rawValue else { return }
        let prefix = "menuband.lang."
        guard id.hasPrefix(prefix) else { return }
        let code = String(id.dropFirst(prefix.count))
        guard code != Localization.current else { return }
        Localization.current = code
    }

    @objc private func openKeymapsPaper(_ sender: NSButton) {
        // Prefer the copy bundled inside the app — opens in Preview offline,
        // no network round-trip — then fall back to the public hosted PDF if
        // the bundled resource somehow goes missing.
        if let url = Bundle.appResources.url(
            forResource: "keymaps-social-software-26-arxiv",
            withExtension: "pdf")
        {
            NSWorkspace.shared.open(url)
            return
        }
        if let url = URL(string:
            "https://papers.aesthetic.computer/keymaps-social-software-26-arxiv.pdf") {
            NSWorkspace.shared.open(url)
        }
    }

    private func updateOctaveLabel(_ shift: Int) {
        // Piano starts at C4 (MIDI 60), so an octave shift of 0 shows "4".
        // Show the absolute octave number — easier to read than ±N for users
        // who think in scientific pitch notation.
        let octave = 4 + shift
        octaveLabel.stringValue = "\(octave)"
        applyOctaveLabelShadow()
    }

    /// Sharp, single-pixel-offset drop shadow on the octave readout
    /// so it punches against whichever popover backdrop is active —
    /// dark shadow in light mode, light shadow in dark mode. The
    /// shadow goes through a per-glyph attributedString attribute
    /// (no NSView-level layer shadow) so it stays crisp at any DPI
    /// and doesn't bleed through transparent neighbors.
    private func applyOctaveLabelShadow() {
        guard let label = octaveLabel else { return }
        let isDark = (rootBackgroundView ?? label).effectiveAppearance
            .bestMatch(from: [.aqua, .darkAqua]) == .darkAqua
        let shadow = NSShadow()
        shadow.shadowBlurRadius = 0
        shadow.shadowOffset = NSSize(width: 1, height: -1)
        shadow.shadowColor = isDark
            ? NSColor.white.withAlphaComponent(0.55)
            : NSColor.black.withAlphaComponent(0.65)
        let attrs: [NSAttributedString.Key: Any] = [
            .font: NSFont.monospacedDigitSystemFont(ofSize: 16, weight: .heavy),
            .foregroundColor: NSColor.controlAccentColor,
            .shadow: shadow,
        ]
        label.attributedStringValue = NSAttributedString(
            string: label.stringValue, attributes: attrs)
    }

    // MARK: - Volume widget

    /// Build the compact mixer widget — speaker icon + horizontal slider —
    /// and append it to the title row at the leading edge. Mirrors the
    /// look of the chevron-bordered octave readout on the right so the
    /// top bar reads as a symmetric "input gain (left) / pitch (right)"
    /// pair.
    private func buildVolumeWidget(into row: NSStackView) {
        // Speaker icon. Doubles as a mute toggle: click to snap volume
        // to 0; click again restores the prior value (held in
        // `preMuteVolume`). Symbol auto-flips between filled wave and
        // muted slash depending on the slider value.
        volumeIcon = HoverFeedbackButton()
        volumeIcon.translatesAutoresizingMaskIntoConstraints = false
        volumeIcon.isBordered = false
        volumeIcon.controlSize = .small
        volumeIcon.imagePosition = .imageOnly
        volumeIcon.target = self
        volumeIcon.action = #selector(volumeIconClicked(_:))
        // The tint here is state-driven (refreshVolumeIcon paints it from the
        // mute level), so a captured "idle" color would go stale the moment the
        // volume changed. Brighten on enter, and on exit rebuild from the
        // source of truth rather than a remembered value.
        volumeIcon.onHoverChange = { [weak self] hovered in
            guard let self else { return }
            if hovered { self.volumeIcon.contentTintColor = .controlAccentColor }
            else { self.refreshVolumeIcon() }
        }
        volumeIcon.toolTip = "Master volume — click to mute"
        volumeIcon.widthAnchor.constraint(equalToConstant: 16).isActive = true
        volumeIcon.heightAnchor.constraint(equalToConstant: 14).isActive = true

        volumeSlider = NSSlider()
        volumeSlider.translatesAutoresizingMaskIntoConstraints = false
        volumeSlider.minValue = 0
        volumeSlider.maxValue = 1
        volumeSlider.doubleValue = Double(menuBand?.masterVolume ?? 1.0)
        volumeSlider.controlSize = .mini
        volumeSlider.isContinuous = true
        volumeSlider.target = self
        volumeSlider.action = #selector(volumeSliderChanged(_:))
        volumeSlider.toolTip = "Mix the piano — drag to set max output volume"
        // Compact — leaves room for the centered metronome + transport
        // cluster. 64 pt is wide enough for thumb-drag precision without
        // crowding the row.
        volumeSlider.widthAnchor.constraint(equalToConstant: 64).isActive = true
        // Tame the slider's intrinsic vertical height so it lines up
        // with the 14 pt octave readout on the opposite end.
        volumeSlider.heightAnchor.constraint(equalToConstant: 14).isActive = true

        row.addArrangedSubview(volumeIcon)
        row.setCustomSpacing(4, after: volumeIcon)
        row.addArrangedSubview(volumeSlider)
        row.setCustomSpacing(8, after: volumeSlider)

        refreshVolumeIcon()
    }

    /// Pick the right speaker SF Symbol for the current slider value so
    /// the icon hints at the current gain at a glance (silent / quiet /
    /// medium / loud) and flips to a slashed icon when fully muted.
    private func refreshVolumeIcon() {
        guard let icon = volumeIcon, let slider = volumeSlider else { return }
        let v = slider.doubleValue
        let name: String
        if v <= 0.001        { name = "speaker.slash.fill" }
        else if v < 0.33     { name = "speaker.wave.1.fill" }
        else if v < 0.75     { name = "speaker.wave.2.fill" }
        else                 { name = "speaker.wave.3.fill" }
        let cfg = NSImage.SymbolConfiguration(pointSize: 10, weight: .semibold)
        icon.image = NSImage(systemSymbolName: name,
                             accessibilityDescription: "Master volume")?
            .withSymbolConfiguration(cfg)
        icon.contentTintColor = v <= 0.001
            ? .secondaryLabelColor
            : .labelColor
    }

    /// Last non-zero slider value, captured at mute-time so a second
    /// click on the speaker icon restores the prior gain rather than
    /// snapping the slider all the way to full.
    private var preMuteVolume: Double = 1.0

    @objc private func volumeSliderChanged(_ sender: NSSlider) {
        let v = Float(sender.doubleValue)
        menuBand?.masterVolume = v
        if v > 0.001 { preMuteVolume = sender.doubleValue }
        refreshVolumeIcon()
    }

    @objc private func volumeIconClicked(_ sender: NSButton) {
        guard let slider = volumeSlider else { return }
        if slider.doubleValue > 0.001 {
            preMuteVolume = slider.doubleValue
            slider.doubleValue = 0
        } else {
            slider.doubleValue = preMuteVolume > 0.001 ? preMuteVolume : 1.0
        }
        menuBand?.masterVolume = Float(slider.doubleValue)
        refreshVolumeIcon()
    }

    // MARK: - Actions

    /// Wired by AppDelegate to resize the HOST PANEL when the popover's
    /// natural height changes, so the whole popover grows/shrinks rather
    /// than clipping an inner row. (Kept for the upcoming single-column
    /// resize wiring; the metronome-driven notation staff that used it
    /// was removed in the v1 cutoff.)
    var onRequestResize: ((NSSize) -> Void)?

    @objc private func midiSwitchToggled(_ sender: NSSwitch) {
        // Just toggle — don't run the heavy syncFromController. The switch
        // already shows the user's intent; the loopback test (skipped on
        // toggles after the first per session) and other panels don't need
        // to refresh.
        menuBand?.toggleMIDIMode()
        // Tactile feedback — short system tick so the flip feels mechanical
        // even though it's a software switch.
        NSSound(named: NSSound.Name("Tink"))?.play()
        // Waveform + instrument palette grey out (don't hide) when MIDI
        // mode is on — the DAW chooses the instrument and the audio path,
        // so the local controls aren't useful, but keeping them in place
        // means the popover's geometry stays stable and the user can see
        // exactly what's available without MIDI engaged.
        if let m = menuBand {
            applyVisualizerForMidiMode(m.midiMode)
            applyInstrumentPaletteVisibility(midiMode: m.midiMode)
        }
    }

    /// 16-bar × 10-segment dot-matrix pattern that spells "MIDI"
    /// across the full height of the LED bezel. Each letter is 3
    /// bars wide, with a 1-bar gap between them: 3+1+3+1+3+1+3 = 15
    /// bars, with a 1-bar right margin. Letters span every segment
    /// (bits 0–9) so the readout fills the whole display.
    static let midiDotPattern: [UInt32] = {
        var p = [UInt32](repeating: 0, count: 16)
        let FULL   : UInt32 = 0x3FF       // segs 0..9 (all rows)
        let TOP_BOT: UInt32 = 0x201       // segs 0, 9 only
        let TOP_ROW: UInt32 = 0x100       // seg 8 (M's middle peak)
        let MID_BAR: UInt32 = 0x1FE       // segs 1..8 (D's right edge)
        // M (3 cols): full left + middle peak + full right.
        p[0]  = FULL
        p[1]  = TOP_ROW
        p[2]  = FULL
        // gap p[3]
        // I (3 cols)
        p[4]  = TOP_BOT
        p[5]  = FULL
        p[6]  = TOP_BOT
        // gap p[7]
        // D (3 cols): full left, top+bottom middle, mid-only right.
        p[8]  = FULL
        p[9]  = TOP_BOT
        p[10] = MID_BAR
        // gap p[11]
        // I (3 cols)
        p[12] = TOP_BOT
        p[13] = FULL
        p[14] = TOP_BOT
        return p
    }()

    private func applyInstrumentPaletteVisibility(midiMode: Bool, animated: Bool = false) {
        // Greyed-out, not hidden: keep the rows in place so the popover
        // doesn't reflow when MIDI flips. We dim alpha rather than touching
        // `isHidden`, which would collapse the row and resize the popover.
        let dimmed: CGFloat = midiMode ? 0.35 : 1.0
        instrumentSeparator.alphaValue = dimmed
        instrumentTitleRow.alphaValue = dimmed
        // The bezel housing dims with the rest of the palette; chord
        // cards / held-notes pills inside it inherit the dim via their
        // parent. `_ = animated` keeps the parameter signature
        // compatible with existing call sites.
        waveformBezel?.alphaValue = dimmed
        _ = animated
    }

    /// 0 = Notepat, 1 = Ableton. Matches the vertical button stack in
    /// `loadView()` after the "Mouse Only" option was retired.
    private func inputModeSegment(keymap: Keymap) -> Int {
        return keymap == .ableton ? 1 : 0
    }

    @objc private func instrumentChanged(_ sender: NSSegmentedControl) {
        let all = MenuBandInstrument.allCases
        guard all.indices.contains(sender.selectedSegment) else { return }
        menuBand?.instrument = all[sender.selectedSegment]
    }

    @objc private func modeButtonClicked(_ sender: NSButton) {
        guard let m = menuBand else { return }
        // Manual radio behaviour: only the clicked button stays .on.
        for btn in modeButtons { btn.state = (btn == sender) ? .on : .off }
        switch sender.tag {
        case 0:  // Notepat.com
            m.keymap = .notepat
            #if !MAC_APP_STORE
            if !m.typeMode { m.toggleTypeMode() }
            #endif
        case 1:  // Ableton MIDI Keys
            m.keymap = .ableton
            #if !MAC_APP_STORE
            if !m.typeMode { m.toggleTypeMode() }
            #endif
        default: break
        }
    }

    @objc private func focusShortcutButtonClicked(_ sender: NSButton) {
        if isRecordingFocusShortcut {
            stopFocusShortcutRecording(status: nil)
        } else {
            startFocusShortcutRecording()
        }
    }

    @objc private func playPaletteToggleButtonClicked(_ sender: NSButton) {
        onPlayPaletteToggle?()
        updatePlayPaletteShortcutControls()
    }


    @objc private func playPaletteShortcutButtonClicked(_ sender: NSButton) {
        if isRecordingPlayPaletteShortcut {
            stopPlayPaletteShortcutRecording(status: nil)
        } else {
            startPlayPaletteShortcutRecording()
        }
    }

    private func handleInstrumentCommit(_ program: Int) {
        guard let m = menuBand else { return }
        // Don't auto-disable MIDI mode when picking a voice. A user
        // routing into Ableton expects the program change to flow
        // out the MIDI port so the DAW retargets its instrument
        // track — yanking MIDI mode off here meant their notes
        // stopped reaching Ableton until they manually re-toggled.
        // If they want a local audition, they can flip MIDI off
        // explicitly via the chooser's slot-0 cell.
        m.setMelodicProgram(UInt8(program))
        applyPopoverRootChrome()
        updateInstrumentReadout()
        debugLog("instrument commit prog=\(program) midiMode=\(m.midiMode)")
        // No post-release audition: the press-gated rollover
        // already played a preview note while the mouse was held, so
        // retriggering on release just doubles the sound. mouseUp paths
        // through onHover(nil) first which stops the preview cleanly.
    }

    /// Single source-of-truth wiring for the popover's MIDI-mode
    /// visual state. The MTL meter that this used to drive is gone;
    /// only the bezel border tint remains so MIDI mode still reads
    /// as "accent-colored" while voice mode reads as family-colored.
    func applyVisualizerForMidiMode(_ midiOn: Bool) {
        guard let m = menuBand else { return }
        applyPopoverRootChrome()
        if midiOn {
            waveformBezel?.layer?.borderColor = NSColor.controlAccentColor
                .withAlphaComponent(0.55).cgColor
        } else {
            let safe = max(0, min(127, Int(m.melodicProgram)))
            let famColor = InstrumentListView.colorForProgram(safe)
            waveformBezel?.layer?.borderColor = famColor
                .withAlphaComponent(0.55).cgColor
        }
    }

    @objc private func octaveChanged(_ sender: NSStepper) {
        menuBand?.octaveShift = sender.integerValue
        updateOctaveLabel(sender.integerValue)
    }

    @objc private func resetOctave() {
        menuBand?.octaveShift = 0
        octaveStepper.integerValue = 0
        updateOctaveLabel(0)
    }

    @objc private func octaveDown() {
        let new = max(Int(octaveStepper.minValue), octaveStepper.integerValue - 1)
        if new != octaveStepper.integerValue { menuBand?.playOctaveClick(up: false) }
        octaveStepper.integerValue = new
        menuBand?.octaveShift = new
        updateOctaveLabel(new)
    }

    @objc private func octaveUp() {
        let new = min(Int(octaveStepper.maxValue), octaveStepper.integerValue + 1)
        if new != octaveStepper.integerValue { menuBand?.playOctaveClick(up: true) }
        octaveStepper.integerValue = new
        menuBand?.octaveShift = new
        updateOctaveLabel(new)
    }

    @objc private func openAesthetic() {
        if let url = URL(string: "https://aesthetic.computer") {
            NSWorkspace.shared.open(url)
        }
    }

    /// Classic macOS About panel — bundle icon, name, version, plus a
    /// credits block carrying the "Menu Band brings the built-in macOS
    /// instruments…" line and a clickable aesthetic.computer link.
    /// Replaces the inline AC chip that used to live in the popover.
    /// Internal so AppDelegate can open it programmatically when the
    /// `computer.aestheticcomputer.menuband.showAbout` distributed
    /// notification fires.
    @objc func showAboutPanel(_ sender: Any?) {
        // Kick off a fresh update check; if it lands before the user
        // dismisses the window the next open will reflect it. The first
        // open after launch shows whatever sync-time call cached.
        refreshUpdateInfo()

        // Static factory dedupes against any window already on screen
        // — important because language switches rebuild popoverVC and
        // would otherwise drop our strong ref mid-interaction.
        let menuBand = self.menuBand
        AboutWindowController.show(
            updateInfo: latestRemoteVersion,
            onOpenPlugins: { [weak menuBand] in
                menuBand?.presentPluginPicker()
            },
            onSpeakLanguage: { [weak menuBand] name, code in
                menuBand?.speakLanguageName(name, languageCode: code)
            },
            onPlayDrum: { [weak menuBand] in
                menuBand?.playEasterEggDrum()
            },
            litNotesProvider: { [weak menuBand] in
                menuBand?.litNotes ?? []
            }
        )
    }

    @objc func showJamPanel(_ sender: Any?) {
        JamWindowController.show()
    }

    @objc private func openJuke(_ sender: Any?) {
        onJukeToggle?()
    }

    @objc private func toggleABCLayer(_ sender: NSButton) {
        menuBand?.abcLayerEnabled = sender.state == .on
        refreshABCButton()
    }

    private func refreshABCButton() {
        let on = menuBand?.abcLayerEnabled == true
        abcLayerCheckbox?.state = on ? .on : .off
        abcLayerCheckbox?.contentTintColor = on ? .systemBlue : .secondaryLabelColor
    }

    @objc private func toggleMonoOutput(_ sender: NSMenuItem) {
        menuBand?.monoOutputEnabled.toggle()
    }

    @objc private func toggleInputMonitoring(_ sender: Any?) {
        menuBand?.inputMonitoringEnabled.toggle()
        refreshInputMonitorButton()
    }

    private func refreshTapeRecButton() {
        let recording = menuBand?.tape.state == .recording
        tapeRecButton?.image = NSImage(
            systemSymbolName: recording ? "stop.circle.fill" : "record.circle",
            accessibilityDescription: recording ? "Stop recording" : "Record tape")
        tapeRecButton?.contentTintColor = recording ? .systemRed : .secondaryLabelColor
        tapeRecButton?.toolTip = recording
            ? "Recording, mic included — click to stop (then drag the cassette out or EJECT)"
            : "Record a take: mic + tones + percussion as raw stems. The mic is recorded even with monitoring off."
        tapeMicGlyph?.isHidden = !recording
    }

    @objc private func toggleTapeRec(_ sender: Any?) {
        guard let menuBand else { return }
        if menuBand.tape.state == .recording {
            menuBand.stopTape()
            // Stop = done: the take (mix + stems folder) lands on the Desktop.
            (NSApp.delegate as? AppDelegate)?.dropTapeOnDesktop()
        } else {
            menuBand.toggleTapeRecording()
        }
        refreshTapeRecButton()
    }

    private func refreshInputMonitorButton() {
        let enabled = menuBand?.inputMonitoringEnabled == true
        let symbol = enabled ? "headphones.circle.fill" : "headphones"
        inputMonitorButton?.image = NSImage(
            systemSymbolName: symbol,
            accessibilityDescription: "Hear mic through Menu Band")
        // Dimmed while the interface's streams are being rebuilt: the wait
        // is visible instead of the app looking stalled.
        inputMonitorButton?.contentTintColor = interfaceResetting
            ? .tertiaryLabelColor
            : (enabled ? .systemGreen : .secondaryLabelColor)
        inputMonitorButton?.alphaValue = interfaceResetting ? 0.45 : 1
        // The button is only about HEARING the mic. Say so, because a take
        // records the mic either way and a headset with its own sidetone
        // wants this off.
        inputMonitorButton?.toolTip = (enabled
            ? "Hearing the mic through Menu Band — click to turn off"
            : "Hear the mic through Menu Band — click to turn on")
            + " · recording captures the mic either way"
            + " · right-click to pick input / channel / output"
    }

    // MARK: - Headset right-click: audio-routing menu

    /// Disabled row that titles a section of the routing menu. macOS 14's
    /// native `sectionHeader` items aren't available at our deployment
    /// target, so this is the classic hand-rolled equivalent.
    private static func audioMenuHeader(_ title: String) -> NSMenuItem {
        let item = NSMenuItem(title: title, action: nil, keyEquivalent: "")
        item.isEnabled = false
        return item
    }

    /// A menu row holding a label + mini slider (a fader). The menu rebuilds
    /// on every open (`menuNeedsUpdate`), so the slider always shows the
    /// live value; `isContinuous` makes drags land while the menu is up.
    private static func faderMenuItem(_ label: String, value: Double, max: Double,
                                      target: AnyObject, action: Selector) -> NSMenuItem {
        let row = NSStackView()
        row.orientation = .horizontal
        row.spacing = 8
        row.edgeInsets = NSEdgeInsets(top: 2, left: 14, bottom: 2, right: 14)
        let text = NSTextField(labelWithString: label)
        text.font = NSFont.menuFont(ofSize: NSFont.systemFontSize(for: .small))
        text.widthAnchor.constraint(equalToConstant: 72).isActive = true
        let slider = NSSlider(value: value, minValue: 0, maxValue: max,
                              target: target, action: action)
        slider.controlSize = .small
        slider.isContinuous = true
        slider.widthAnchor.constraint(equalToConstant: 120).isActive = true
        slider.toolTip = max > 1 ? "\(label) — unity at the middle" : label
        row.addArrangedSubview(text)
        row.addArrangedSubview(slider)
        row.frame = NSRect(x: 0, y: 0, width: 240, height: 24)
        let item = NSMenuItem(title: label, action: nil, keyEquivalent: "")
        item.view = row
        return item
    }

    @objc private func resetMixLevels(_ sender: NSMenuItem) {
        guard let menuBand else { return }
        menuBand.tonesVolume = 1
        menuBand.percussionVolume = 0.9
        menuBand.monitorGain = 1
        menuBand.masterVolume = 1
        volumeSlider?.doubleValue = 1
        refreshVolumeIcon()
    }

    @objc private func tonesFaderChanged(_ sender: NSSlider) {
        menuBand?.tonesVolume = Float(sender.doubleValue)
    }

    @objc private func percussionFaderChanged(_ sender: NSSlider) {
        menuBand?.percussionVolume = Float(sender.doubleValue)
    }

    @objc private func micFaderChanged(_ sender: NSSlider) {
        menuBand?.monitorGain = Float(sender.doubleValue)
    }

    /// Rebuild the routing menu against live hardware. Three sections:
    ///
    ///  Input — device the mic/instrument comes from. "Automatic" is the
    ///  shipping behavior (prefer an attached Scarlett); a named pick pins
    ///  that device. The `–` (mixed) mark shows which device Automatic is
    ///  currently resolving to.
    ///
    ///  Monitor Channel — only offered when the active input has more than
    ///  one channel: mix, or one physical input alone (Scarlett Solo: 1 =
    ///  mic, 2 = instrument). Applies to the headset monitor AND the
    ///  tape's dry stem.
    ///
    ///  Output — where Menu Band plays. "System Default" follows macOS
    ///  (the shipping behavior); a named pick binds the engine directly
    ///  and leaves the system-wide setting alone.
    fileprivate func buildAudioRoutingMenu(into menu: NSMenu) {
        menu.autoenablesItems = false
        // Mic — the same switch as a left-click on the headset, spelled out,
        // with the one thing the icon cannot say under it.
        menu.addItem(Self.audioMenuHeader("Mic"))
        let hear = NSMenuItem(title: "Hear Mic Through Menu Band",
                              action: #selector(toggleInputMonitoring(_:)), keyEquivalent: "")
        hear.target = self
        hear.state = menuBand?.inputMonitoringEnabled == true ? .on : .off
        menu.addItem(hear)
        let note = NSMenuItem(title: "Recording always captures the mic", action: nil, keyEquivalent: "")
        note.isEnabled = false
        note.indentationLevel = 1
        menu.addItem(note)
        menu.addItem(.separator())
        // Mix — one fader per stem. Each slider writes straight to the
        // controller (persisted + live), and the tape logs every move.
        menu.addItem(Self.audioMenuHeader("Mix"))
        menu.addItem(Self.faderMenuItem("Tones", value: Double(menuBand?.tonesVolume ?? 1), max: 1,
                                        target: self, action: #selector(tonesFaderChanged(_:))))
        menu.addItem(Self.faderMenuItem("Percussion", value: Double(menuBand?.percussionVolume ?? 0.9), max: 1,
                                        target: self, action: #selector(percussionFaderChanged(_:))))
        let kitItem = NSMenuItem(title: "Drum Kit", action: nil, keyEquivalent: "")
        let kits = NSMenu(title: "Drum Kit")
        kits.autoenablesItems = false
        for kit in MenuBandPercussion.DrumKit.allCases {
            let item = NSMenuItem(title: kit.numberedLabel, action: #selector(pickDrumKit(_:)), keyEquivalent: "")
            item.target = self
            item.representedObject = kit.rawValue
            item.state = kit == menuBand?.drumKit ? .on : .off
            item.isEnabled = kit.isAvailable
            item.toolTip = "Keyboard and trackpad drums · Shift-Left/Right to switch kits"
            kits.addItem(item)
        }
        kits.addItem(.separator())
        kits.addItem(ccFamilyMenuItem())
        kitItem.submenu = kits
        menu.addItem(kitItem)
        menu.addItem(Self.faderMenuItem("Mic", value: Double(menuBand?.monitorGain ?? 1), max: 2,
                                        target: self, action: #selector(micFaderChanged(_:))))
        let resetMix = NSMenuItem(title: "Reset Mix (tones 100 · drums 90 · mic 100 · master 100)",
                                  action: #selector(resetMixLevels(_:)), keyEquivalent: "")
        resetMix.target = self
        menu.addItem(resetMix)
        menu.addItem(.separator())
        // Monitor latency — the IO cycle while the mic is live. Applies at
        // once, so sizes can be compared by ear without a relaunch.
        menu.addItem(Self.audioMenuHeader("Monitor Latency"))
        let currentFrames = menuBand?.monitorIOBufferFrames ?? 64
        for frames in [16, 32, 64, 128, 256] {
            let ms = Double(frames) / 48.0
            let item = NSMenuItem(
                title: String(format: "%d frames · %.1f ms per buffer", frames, ms),
                action: #selector(pickMonitorLatency(_:)), keyEquivalent: "")
            item.target = self
            item.representedObject = frames
            item.state = frames == currentFrames ? .on : .off
            menu.addItem(item)
        }
        let reset = NSMenuItem(title: "Reset Interface (rebuild USB streams)",
                               action: #selector(resetAudioInterface(_:)), keyEquivalent: "")
        reset.target = self
        reset.toolTip = "When the interface goes silent but stays listed: flip its sample rate so macOS rebuilds its streams — a replug without the plug"
        menu.addItem(reset)
        menu.addItem(.separator())
        let devices = MenuBandAudioDevices.all()
        let inputs = devices.filter { $0.inputChannels > 0 }
        let outputs = devices.filter { $0.outputChannels > 0 }
        let pinnedInputUID = MenuBandAudioDevices.pinnedInputUID
        let currentInputID = MenuBandAudioDevices.systemDefaultInputID()

        menu.addItem(Self.audioMenuHeader("Input"))
        let auto = NSMenuItem(
            title: "Automatic (mic of the output device)",
            action: #selector(pickAudioInput(_:)), keyEquivalent: "")
        auto.target = self
        auto.state = pinnedInputUID == nil ? .on : .off
        menu.addItem(auto)
        for dev in inputs {
            let item = NSMenuItem(
                title: dev.name,
                action: #selector(pickAudioInput(_:)), keyEquivalent: "")
            item.target = self
            item.representedObject = dev.uid
            item.state = pinnedInputUID == dev.uid
                ? .on
                : (pinnedInputUID == nil && dev.id == currentInputID ? .mixed : .off)
            menu.addItem(item)
        }

        // The channel list belongs to whichever device the monitor actually
        // hears right now: the pinned pick, else the system default input.
        let monitored = inputs.first {
            pinnedInputUID != nil ? $0.uid == pinnedInputUID : $0.id == currentInputID
        }
        if let monitored, monitored.inputChannels > 1 {
            menu.addItem(.separator())
            menu.addItem(Self.audioMenuHeader("Monitor Channel"))
            let picked = MenuBandAudioDevices.monitorChannel
            let mix = NSMenuItem(
                title: "Mix (all channels)",
                action: #selector(pickMonitorChannel(_:)), keyEquivalent: "")
            mix.target = self
            mix.representedObject = 0
            mix.state = picked == 0 ? .on : .off
            menu.addItem(mix)
            for ch in 1...min(monitored.inputChannels, 8) {
                let item = NSMenuItem(
                    title: "Channel \(ch)",
                    action: #selector(pickMonitorChannel(_:)), keyEquivalent: "")
                item.target = self
                item.representedObject = ch
                item.state = picked == ch ? .on : .off
                menu.addItem(item)
            }
        }

        menu.addItem(.separator())
        menu.addItem(Self.audioMenuHeader("Output"))
        let mono = NSMenuItem(title: "Mono",
                              action: #selector(toggleMonoOutput(_:)), keyEquivalent: "")
        mono.target = self
        mono.state = menuBand?.monoOutputEnabled == true ? .on : .off
        menu.addItem(mono)
        let pinnedOutputUID = MenuBandAudioDevices.pinnedOutputUID
        let currentOutputID = MenuBandAudioDevices.systemDefaultOutputID()
        let sysDefault = NSMenuItem(
            title: "System Default",
            action: #selector(pickAudioOutput(_:)), keyEquivalent: "")
        sysDefault.target = self
        sysDefault.state = pinnedOutputUID == nil ? .on : .off
        menu.addItem(sysDefault)
        for dev in outputs {
            let item = NSMenuItem(
                title: dev.name,
                action: #selector(pickAudioOutput(_:)), keyEquivalent: "")
            item.target = self
            item.representedObject = dev.uid
            item.state = pinnedOutputUID == dev.uid
                ? .on
                : (pinnedOutputUID == nil && dev.id == currentOutputID ? .mixed : .off)
            menu.addItem(item)
        }
    }

    @objc private func pickAudioInput(_ sender: NSMenuItem) {
        menuBand?.setAudioInputDevice(uid: sender.representedObject as? String)
    }

    @objc private func resetAudioInterface(_ sender: NSMenuItem) {
        menuBand?.resetAudioInterface()
    }

    /// Will's cc.oooooooooooooooo.cc library, one Strudel drum family per
    /// item. Picking one downloads its hits and switches to the cc kit.
    private func ccFamilyMenuItem() -> NSMenuItem {
        let item = NSMenuItem(title: "cc Family", action: nil, keyEquivalent: "")
        let families = NSMenu(title: "cc Family")
        families.autoenablesItems = false
        let current = MenuBandCCDrums.family
        let loading = MenuBandCCDrums.loadingFamily
        let available = MenuBandCCDrums.families
        if available.isEmpty {
            let empty = NSMenuItem(title: "Loading cc.oooooooooooooooo.cc…", action: nil, keyEquivalent: "")
            empty.isEnabled = false
            families.addItem(empty)
        }
        for family in available {
            let title = family.name == loading ? "\(family.name) — downloading…" : family.name
            let pick = NSMenuItem(title: title, action: #selector(pickCCDrumFamily(_:)), keyEquivalent: "")
            pick.target = self
            pick.representedObject = family.name
            pick.state = family.name == current ? .on : .off
            pick.toolTip = family.pads.map(\.bank).joined(separator: " · ")
            families.addItem(pick)
        }
        item.submenu = families
        return item
    }

    @objc private func pickCCDrumFamily(_ sender: NSMenuItem) {
        guard let name = sender.representedObject as? String else { return }
        menuBand?.selectCCDrumFamily(name)
    }

    @objc private func pickDrumKit(_ sender: NSMenuItem) {
        guard let value = sender.representedObject as? Int,
              let kit = MenuBandPercussion.DrumKit(rawValue: value) else { return }
        menuBand?.selectDrumKit(kit)
    }

    @objc private func pickMonitorLatency(_ sender: NSMenuItem) {
        menuBand?.setMonitorIOBufferFrames(sender.representedObject as? Int ?? 64)
    }

    @objc private func pickMonitorChannel(_ sender: NSMenuItem) {
        menuBand?.setAudioMonitorChannel(sender.representedObject as? Int ?? 0)
    }

    @objc private func pickAudioOutput(_ sender: NSMenuItem) {
        menuBand?.setAudioOutputDevice(uid: sender.representedObject as? String)
    }

    @objc private func openNotepat() {
        if let url = URL(string: "https://notepat.com") {
            NSWorkspace.shared.open(url)
        }
    }

    @objc private func quitApp() {
        // Unload our LaunchAgent first so launchd doesn't immediately
        // relaunch us, then terminate.
        let plist = "\(NSHomeDirectory())/Library/LaunchAgents/computer.aestheticcomputer.menuband.plist"
        let task = Process()
        task.launchPath = "/bin/launchctl"
        task.arguments = ["unload", plist]
        try? task.run()
        task.waitUntilExit()
        NSApp.terminate(nil)
    }
}

/// Custom NSView used as the popover root so we can repaint layer-
/// painted CGColors when the system flips light/dark mid-session.
/// NSView (via NSResponder) receives viewDidChangeEffectiveAppearance
/// callbacks; NSViewController in our SDK target does not, so the
/// root view forwards them through `onAppearanceChange` to the
/// popover view controller.
final class MenuBandPopoverRootView: NSView {
    var onAppearanceChange: (() -> Void)?
    override func viewDidChangeEffectiveAppearance() {
        super.viewDidChangeEffectiveAppearance()
        onAppearanceChange?()
    }
}

/// The headset button's right-click menu is rebuilt each time it opens, so
/// a freshly plugged interface (or one that walked away) is always
/// reflected — there is no cached device list to go stale.
extension MenuBandPopoverViewController: NSMenuDelegate {
    func menuNeedsUpdate(_ menu: NSMenu) {
        guard menu === monitorDeviceMenu else { return }
        menu.removeAllItems()
        buildAudioRoutingMenu(into: menu)
    }
}
