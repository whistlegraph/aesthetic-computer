import AppKit
import AVFoundation
import Carbon
#if !MAC_APP_STORE
import MenuBandJuke
#endif

extension Notification.Name {
    /// Posted whenever the set of currently-sounding notes changes, so the
    /// About-window icon's live key glow can refresh.
    static let menuBandLitNotesChanged = Notification.Name("menuBandLitNotesChanged")
}

final class AppDelegate: NSObject, NSApplicationDelegate {
    private var statusItem: NSStatusItem!
    /// The spinning album-art disc owned by Menu Band's CDJ Radio deck.
    private var cdjStatusItem: MenuBandCDJStatusItem?
#if !MAC_APP_STORE
    /// The Juke's now-playing disc + track text, à la the old standalone
    /// JukeWizard status item. Lives and dies with Juke playback.
    private var jukeStatusItem: MenuBandJukeStatusItem?
#endif
    private let menuBand = MenuBandController()
    /// Speech-to-singing pipeline for `.play` payloads that carry `lyrics`.
    private let singer = MenuBandSinger()
    private let singerPrepared = SingerPreparedPerformance()
#if MAC_APP_STORE
    /// Optional direct-download sensor bridge. It supplies contact frames only;
    /// this sandboxed process continues to own the instrument and its display.
    private let trackpadPlugin = MenuBandTrackpadPluginClient()
    private var trackpadPluginConnected = false
    private var trackpadPluginCaptureActive = false
    /// The selected focused input survives an idle overlay fade. Visibility is
    /// presentation only; Tab always toggles this state.
    private var focusedInputMode: FocusedInputMode = .localFX
    private var trackDrumInstallPromptActive = false
    private static let trackDrumWebURL = URL(
        string: "https://menuband.app/advanced.html#trackdrum-addon"
    )!
#endif
#if !MAC_APP_STORE
    /// The former JukeWizard, now a first-class window and service inside this
    /// process. It starts lazily when the user chooses Juke.
    private let juke = MenuBandJuke()
    /// TrackDrum is App-Store-build only, so there is no second focused input
    /// to hand the trackpad to here — focus is always local FX. The real
    /// `var` above lives in the MAC_APP_STORE block; this constant keeps the
    /// two shared read sites (`handlePitchBendCursorMove`, the transient
    /// surface gate) free of their own #if, which is how they came to be
    /// ungated and break this build in the first place.
    private let focusedInputMode: FocusedInputMode = .localFX
#endif
    /// Which trackpad page the player last tabbed into — pitch slider or
    /// TrackDrum. Both builds persist it under the same key so regaining
    /// focus reopens the surface the fingers expect, not a default.
    private static let focusedInputModeDefaultsKey = "focusedTrackpadInputMode"
    /// Live conductible drone/arp/drum loop (see MenuBandEngine + the
    /// `engine.*` distributed-notification handlers).
    private lazy var engine = MenuBandEngine(menuBand: menuBand)
    /// The popover's LED scope, taken full-screen (see VisualizerOverlay).
    private lazy var visualizerOverlay = VisualizerOverlay(menuBand: menuBand)
    /// Mic tempo follower — steers the engine's BPM to the room (engine.listen).
    private var micTempo: MenuBandMicTempo?
    /// Text-to-speech voice for the `say` hook (machines talking to each other).
    private let speechSynth = AVSpeechSynthesizer()
    /// Peer-to-peer link to other Menu Bands (Bluetooth + peer Wi-Fi, no LAN).
    private let fleet = MenuBandFleet()
    /// Wall-clock instant the current fleet/conductor performance ends. While
    /// `now < fleetDriveUntil` the chip paints its robot badge. Refreshed by
    /// every synced `play`/`say` cue; a one-shot timer clears the badge when
    /// the window elapses.
    private var fleetDriveUntil: TimeInterval = 0
    private var fleetClearTimer: Timer?
    /// Per-note timing capture for the current synced part: (intended, actual)
    /// Unix seconds for every onset. Compared across machines (join on
    /// `intended`) it proves how tightly the fleet lands together.
    private var fleetHits: [(intended: Double, actual: Double)] = []
    /// Bumped by a stop to cancel every still-pending onset: each scheduled
    /// closure captures the generation and no-ops if it no longer matches.
    private var playGeneration = 0
    /// A conducted sung sequence is running (keeps the engine warm; Escape
    /// cancels it). Set when a synced sung score starts, cleared on stop.
    private var sungSequenceActive = false

    private let hoverResponder = HoverResponder()
    /// Bridges typing in the macOS Stickies app to Menu Band note
    /// playback when the focused sticky matches the trigger color.
    /// Initialized lazily so it can capture `menuBand` after that
    /// stored property is fully set.
    private lazy var stickiesBridge = StickiesBridge(menuBand: menuBand)
    private var hoveredElement: KeyboardIconRenderer.HitResult? = nil
    /// ~10 Hz ticker that drives the REC dot's blink + elapsed timer while a
    /// tape is recording, and tears down to the idle dot when it stops.
    private var recTimer: Timer?
    /// Wall-clock moment recording actually began (0 = not yet). The REC
    /// timer counts from here rather than the tape's buffer duration, which
    /// can read stale on the UI tick.
    private var recStartTime: CFTimeInterval = 0
    private struct ExportedTape {
        let file: URL
        let stems: URL?
        let cover: NSImage?
    }
    // Main-thread state; encoding and file IO run on the serial utility queue.
    private var cachedTapeExports: [UUID: ExportedTape] = [:]
    private var pendingTapeExports: [UUID: [(ExportedTape?) -> Void]] = [:]
    /// Tracks the tape's recording state across `onChange` ticks so we can
    /// fire a single MP3 pre-warm on the recording→idle edge — covering
    /// every stop path (icon REC dot, popover transport, keyboard, 90 s
    /// auto-stop) from one place.
    private var tapeWasRecording = false
    private var trackingArea: NSTrackingArea?
    private var typeModeHotkey: GlobalHotkey?
    private var focusCaptureHotkey: GlobalHotkey?
    private var pianoWaveformHotkey: GlobalHotkey?
    private var exitFocusHotkey: GlobalHotkey?
    private var layoutToggleHotkey: GlobalHotkey?
    private var percussionToggleHotkey: GlobalHotkey?
    private var squawkHotkey: GlobalHotkey?
    private var squawkSlashHotkeys: [GlobalHotkey] = []
    /// Escape, claimed system-wide only while squawk listens.
    private var squawkEscapeHotkey: GlobalHotkey?
    /// Return, claimed while squawk listens: ends the take, types it, sends it.
    private var squawkReturnHotkey: GlobalHotkey?
    /// Set when Return ended the take, so the typed text is followed by Return.
    private var squawkSubmit = false
    /// Feeds the take into the front app as it is spoken: settled words
    /// only, appended and never taken back (see `SquawkCommitter`).
    /// `MenuBandSquawkLiveType` = 0 types once, at the end, instead.
    private var squawkCommitter = SquawkCommitter()
    private var squawkLiveType: Bool {
        UserDefaults.standard.object(forKey: "MenuBandSquawkLiveType") == nil
            || UserDefaults.standard.bool(forKey: "MenuBandSquawkLiveType")
    }
    private func squawkType(_ text: String) {
        if !text.isEmpty { MenuBandSquawk.typeIntoFocusedApp(text) }
    }
    /// Mirror of `squawk.isListening` for the key tap's thread.
    private var squawkListening = false
    /// On-device voice squawk, driven by the ⌘⌃⌥` global hotkey. Off
    /// until the About-window Advanced checkbox enables it.
    private lazy var squawk = MenuBandSquawk()
    private var popoverPanel: MenuBandPopoverPanel?
    private var popoverVC: MenuBandPopoverViewController?
    // [v1 cutoff] KidLisp TV panel + its `$` piece chooser cache + amp
    // provider state removed. The shared KidLispState + the About-opened
    // aesthetic.computer web window survive on their own.

    private var isPopoverPanelShown: Bool { popoverPanel?.isVisible == true }
    /// Pointer is on our status item (its full menu-bar-height column).
    private var mouseIsOverStatusItem: Bool {
        guard let button = statusItem?.button, let window = button.window else { return false }
        let frame = window.convertToScreen(button.frame)
        let mouse = NSEvent.mouseLocation
        return mouse.x >= frame.minX && mouse.x <= frame.maxX && mouse.y >= frame.minY - 2
    }
    private lazy var pianoWaveformWindowDelegate = PianoWaveformWindowDelegate(menuBand: menuBand)
    private lazy var reverseWaveformHUD = ReverseWaveformHUD(menuBand: menuBand)
    private lazy var soundSelectionHUD = SoundSelectionHUD()
    private var appBeforePopover: NSRunningApplication?
    private var appBeforeFocusCapture: NSRunningApplication?
    private var keyboardPerformanceFocusActive = false {
        didSet {
            guard oldValue != keyboardPerformanceFocusActive else { return }
            SessionDiagnostics.shared.record(.performanceFocus, state: keyboardPerformanceFocusActive)
            refreshEngagement(reason: keyboardPerformanceFocusActive ? "focus gained" : "focus lost")
            refreshAirFocus()
            // Leaving focus (Esc, the Command double-tap) ends a rolling take
            // and drops it on the Desktop — focus IS the recording session.
            if !keyboardPerformanceFocusActive, menuBand.tape.state == .recording {
                NSLog("MenuBand: focus ended while recording — stop + drop")
                menuBand.stopTape()
                dropTapeOnDesktop()
                updateIcon()
            }
        }
    }
    private var tapeRecordHotkey: GlobalHotkey?

    /// One path for "the player is here", whether they arrived by keyboard
    /// (performance focus) or by mouse (the app came to the front): the
    /// monitor is audible while engaged. Focus must never reset the shared
    /// USB interface or change its sample rate.
    private var engaged = false
    private func refreshEngagement(reason: String) {
        // Engage on keyboard focus OR the app coming to the front; disengage
        // only on an explicit focus loss (Esc), never on a mere app switch.
        let now = reason == "focus lost" ? false : (engaged || keyboardPerformanceFocusActive || NSApp.isActive)
        guard now != engaged else { return }
        engaged = now
        NSLog("MenuBand: engagement → \(now ? "on" : "off") (\(reason))")
        menuBand.setMonitorFocused(now)
        menuBand.logAudioBindings(context: "engagement \(now ? "on" : "off")")
    }

    /// Air plays while the player is at Menu Band — the app in front (popover
    /// open) or holding keyboard performance focus — and fades out when they
    /// leave. The slider keeps its level for their return. Separate from the
    /// mic's engagement, which an app switch must never mute.
    private func refreshAirFocus() {
        menuBand.ambientAir.setFocused(NSApp.isActive || keyboardPerformanceFocusActive)
    }

    /// Periodic check that the status item is actually visible in the
    /// menu bar. macOS silently hides items when there's no room (notch +
    /// many menubar apps). When that happens we shrink the layout —
    /// full piano → 1 octave → compact chip — until something fits.
    private var visibilityTimer: Timer?
    /// Shared menu-bar-fit negotiator. When the bar is crowded, a leader-elected
    /// broker decides which AC app yields; Menu Band's DisplayLayout ladder
    /// becomes its rungs. Supersedes the solo `adaptLayoutForAvailableSpace`
    /// (which is still used when `forceLayout` pins the icon). See MenuBarFit.
    private var fit: MenuBarFit?
    private var fitLayouts: [(layout: KeyboardIconRenderer.DisplayLayout,
                              fittedWhiteW: CGFloat?)] = []
    /// Live drag-source for the inline tape eject. NSStatusBarButton
    /// doesn't conform to NSDraggingSource so we hand a small adapter
    /// in; this ivar keeps it alive for the duration of the drag.
    private var tapeDragSource: TapeDragSource?
    /// 24fps redraw timer for the in-chip mini visualizer. Drives the
    /// per-bar sine wiggle + smooths the activity level so bars move
    /// continuously instead of snapping on note events.
    private var visualizerAnimTimer: Timer?
    /// The menubar meter is always visible, but its audio tap does not need to
    /// be. Keeping the tap pinned while Menu Band is silent prevents the synth
    /// engine from entering its idle suspend path and leaves CoreAudio doing
    /// realtime work forever. Track this consumer separately so the 24 fps UI
    /// timer can keep drawing its quiet floor without keeping audio awake.
    private var visualizerWaveformCaptureEnabled = false
    private var visualizerLastAudioActivity = CACurrentMediaTime()
    /// Last-published values for the icon's animated state. The tick
    /// only calls `updateIcon()` when these move past a small
    /// perceptual epsilon — when the synth is silent and nothing is
    /// flashing, the status item stops repainting and idle CPU
    /// drops to near zero instead of burning ~24 redraws per second.
    private var visualizerLastDrawnLevel: CGFloat = -1
    private var visualizerLastDrawnMidiFlash: CGFloat = -1
    private var visualizerLastDrawnMetroFlash: CGFloat = -1
    private var visualizerSmoothedLevel: CGFloat = 0
    /// Running adaptive peak — mirrors the main waveform's auto-gain
    /// (`smoothedPeak` in WaveformView) so the menubar bars normalize
    /// to whatever the loudest recent sample was instead of sitting
    /// flat for quiet voices. Snaps up instantly on louder peaks,
    /// decays slowly so a sustained quiet note still lights the bars.
    private var visualizerSmoothedPeak: Float = 0.05
    /// Frames remaining in the post-attack "hold" window. While > 0,
    /// the bars stay pinned to whatever level the last attack reached
    /// instead of decaying — gives a more meter-like feel where the
    /// needle hangs at peak briefly before falling back. Combined
    /// with the slow release alpha below, the bars stay readable for
    /// ~700ms after the user lifts off the keys.
    private var visualizerHoldFrames: Int = 0
    /// Reused sample buffer for the RMS meter. 256 frames at 44.1kHz
    /// ≈ 5.8ms of audio — small window keeps the menubar bars
    /// snappy on note attack rather than smearing across the prior
    /// 20+ ms.
    private var visualizerSampleBuffer = [Float](repeating: 0, count: 256)
    /// Fast-responding bass / mid / treble bar levels (0..1) for the chip's
    /// 3-bar spectrum meter, plus a shared adaptive peak for normalization
    /// and the last-drawn snapshot for the dirty check.
    private var visualizerBars: [CGFloat] = [0, 0, 0]
    /// Per-band adaptive peaks so each bar normalizes to its OWN dynamics —
    /// otherwise bass dominates the shared gain and mid/treble stay stubby,
    /// making the three bars look lopsided instead of evenly lively.
    private var visualizerBandPeaks: [Float] = [0.05, 0.05, 0.05]
    private var visualizerLastDrawnBars: [CGFloat] = [-1, -1, -1]
    private var percLatLogCounter = 0
    /// Latest mic-input RMS published by `MenuBandSampleVoice`'s tap
    /// while the user is recording (key `). Drives the menubar VU
    /// bars when the sample-voice backend is capturing audio. The
    /// visualizer animation tick reads this on every frame and
    /// substitutes it for the synth-output RMS while
    /// `menuBand.sampleRecordingActive` is true.
    private var latestMicLevel: Float = 0
    /// Consecutive checks where macOS reports the compact status item
    /// hidden. This can be transient during SystemUIServer layout, so
    /// we track it for logs/retries instead of surfacing a modal.
    private var compactHiddenCheckCount = 0

    /// Click-away monitor active while the popover is shown. Catches clicks
    /// on OTHER apps and dismisses the popover. Clicks on our status-item
    /// button stay in-app and route through `statusClicked`, which only
    /// closes the popover when the user clicks the settings chip — piano
    /// taps keep the popover open.
    private var clickAwayMonitor: Any?

    /// Global + local .flagsChanged monitors that drive the shift →
    /// uppercase-label cue. Stored so we can clean them up if needed
    /// (NSEvent monitors are otherwise leaked on app exit, which is
    /// fine here but we keep the references for symmetry).
    private var globalShiftMonitor: Any?
    private var localShiftMonitor: Any?
    /// Live chord-morph .flagsChanged monitors — while a note key is held,
    /// pressing/releasing ⌘/⌥ re-voices it (single ↔ major/minor/sus) via
    /// `menuBand.morphHeldKeys`. Rides the same global+local stream so it
    /// works in TYPE mode and quiet-focus alike.
    private var globalChordMorphMonitor: Any?
    private var localChordMorphMonitor: Any?
    /// The two bare-⌘ tap gestures. Both ride the same global/local
    /// `.flagsChanged` stream (a bare modifier isn't a valid Carbon hotkey),
    /// and neither can eat the other's taps because they key off different
    /// patterns of the SAME two ⌘ keys:
    ///
    ///   ALTERNATING ⌘ ×3 (R-L-R or L-R-L) → quiet focus (arm/disarm the
    ///                                        menubar piano for typing)
    ///   RIGHT       ⌘ ×3                   → the full-screen LED visualizer
    ///
    /// The alternating focus gesture must switch sides on each tap, so three
    /// bare RIGHT taps in a row (the visualizer) never register as focus, and
    /// vice-versa. Left ⌘ is keycode 55, right ⌘ is 54; we tell them apart via
    /// the flagsChanged event's keyCode.
    private static let leftCommandKeyCode: UInt16 = 55
    private static let rightCommandKeyCode: UInt16 = 54
    /// Device-dependent flags preserve the physical Command side. On some
    /// keyboards `CGEventSource.keyState` aliases right Command into both
    /// virtual keycodes, which made right Command alone look like the two-key
    /// recording chord and swallowed the double-tap gesture.
    private static let nxDeviceLeftCommand: UInt = 0x8
    private static let nxDeviceRightCommand: UInt = 0x10
    /// Last full physical-side state observed in `.flagsChanged`. The count-in
    /// commit reads this rather than the aliased virtual-key state.
    private var commandKeysHeld = (left: false, right: false)

    /// Alternating left/right ⌘ triple → toggle quiet focus. Tracks the side
    /// of the last bare-⌘ down edge and the run length; a repeat of the same
    /// side (or a lapsed window) restarts the run.
    private var quietFocusMonitorGlobal: Any?
    private var quietFocusMonitorLocal: Any?
    /// The direct build prefers a listen-only CGEventTap over an NSEvent
    /// global keyboard monitor, which has silently delivered zero keyDowns
    /// while flagsChanged kept flowing and let ⌘C read as a bare ⌘ tap
    /// (MenuBandLauncher's header tells the story). The Store build installs
    /// neither: a keyboard tap needs Input Monitoring, and App Review rejects
    /// a Mac App Store app that asks for it (2.4.5(v), 1.6.13 build 173).
    private var quietFocusTap: KeyEventTap?
    private var quietFocusTapHandler: ((NSEvent.EventType, UInt16, NSEvent.ModifierFlags, Double) -> Void)?
    private var quietFocusRunCount = 0
    private var lastQuietFocusTapAt: CFTimeInterval = 0
    /// Physical side of the last clean Command down edge. A qualifying pair
    /// must repeat the same side; left-right remains an ordinary two-hand move.
    private var lastQuietFocusSide: UInt16?
    /// Max gap between two same-side Command taps.
    private static let quietFocusTapWindow: CFTimeInterval = 0.50
    /// Pointer events that cancel a Command run, alongside the keyDown
    /// cancel. ⌘-click and ⌘-scroll are the two ways to use Command that
    /// leave no keystroke between the taps.
    private static let quietFocusCancellingPointerEvents:
        Set<NSEvent.EventType> = [
            .leftMouseDown, .rightMouseDown, .otherMouseDown, .scrollWheel
        ]
    /// Same set on the CGEvent side (the tap is the primary route; the
    /// NSEvent monitors are the fallback). The raw values are shared between
    /// the two enums, which is what lets the tap callback hand the handler an
    /// `NSEvent.EventType` built straight from `type.rawValue`.
    private static let quietFocusCancellingCGEvents: Set<CGEventType> = [
        .leftMouseDown, .rightMouseDown, .otherMouseDown, .scrollWheel
    ]
    /// What the fallback NSEvent monitors watch: the gesture's own events
    /// plus the pointer events that cancel a run.
    private static let quietFocusMonitorMask: NSEvent.EventTypeMask = [
        .flagsChanged, .keyDown,
        .leftMouseDown, .rightMouseDown, .otherMouseDown, .scrollWheel
    ]

    // (The visualizer's right-⌘ TRIPLE-tap gesture was removed: it had claimed
    // right-⌘ double-tap away from quiet focus, forcing focus onto an awkward
    // left/right alternating triple. The visualizer is opened by clicking the
    // scope in the popover, or the big scope in the keymap window.)
    private var popoverEscMonitor: Any?

    /// Sandbox-friendly local key capture. Armed when the user clicks the
    /// menubar piano (without opening the popover). The companion ghost
    /// timer paints letter labels on the menubar keys briefly when armed
    /// or when an actual key is pressed — visual signal that "you're
    /// capturing, type now."
    private let localCapture = LocalKeyCapture()
    // Bluetooth game controller (Xbox / DualSense / generic) → notes + all
    // controls. Lazy so `menuBand` is available to hand it. See GamepadManager.
    private lazy var gamepad = GamepadManager(controller: menuBand)
    /// Retained `ProcessInfo` activity token. Held for the app's
    /// lifetime so macOS treats Menu Band as a latency-critical
    /// instrument: no App Nap, no timer coalescing, no background
    /// throttling of the audio + gesture timers when the system is
    /// under load. Idle cost is negligible — it disables throttling,
    /// it doesn't consume CPU.
    private var playPrivilegeActivity: NSObjectProtocol?
    private var ghostUntil: CFTimeInterval = 0
    private var ghostRefreshTimer: Timer?

    /// Letter-wave state. Pivot is the most recently lit display note;
    /// `phaseStartedAt` is when the current direction began; `fadingIn`
    /// indicates direction. The renderer queries per-cell alpha derived
    /// from these — fade-in ripples outward from the pivot, fade-out
    /// retreats inward (far cells fade first, the pivot last).
    private var letterPivot: UInt8 = 60
    private var letterFadeTimer: Timer?

    // Menubar-icon "activity" animation: a brief horizontal slide of
    // the piano + a flash of the music-note glyph whenever the user
    // shifts octave or plays a note. Driven by a single 60 Hz timer
    // that runs only while either effect is in progress.
    private var lastKnownOctaveShift: Int = 0
    private var lastLitCount: Int = 0
    /// Monotonic note counter for the desktop-badge easter egg: each fresh
    /// note bumps it and writes "<seq> <noteName>" to the badge's signal file,
    /// which makes the blueberry sticker open its mouth and float a note out.
    /// No-ops on machines without the badge installed.
    private var badgeNoteSeq: Int = 0
    private var slideDirection: Int = 0
    private var slideStartedAt: CFTimeInterval = 0
    private var slideIsLimitNudge = false
    private var flashStrength: CGFloat = 0
    private var flashStartedAt: CFTimeInterval = 0
    private var iconAnimTimer: Timer?
    /// Ghost-key lean (pixels): where the menubar piano is sitting right
    /// now and where it is headed. `updateIcon` reads the target off the
    /// lit notes (`KeyboardIconRenderer.leanOffset(for:)`); `tickIconAnim`
    /// eases toward it so a reach key slides the keyboard over instead of
    /// jumping it.
    private var leanCurrent: CGFloat = 0
    private var leanTarget: CGFloat = 0
    private static let slideDuration: CFTimeInterval = 0.34
    private static let limitNudgeDistance: CGFloat = 16
    private static let flashDuration: CFTimeInterval = 0.18
    /// Per-MIDI displayed alpha. Each tick we smooth this value
    /// toward the cell's target — so transitions are organic
    /// regardless of when keys are pressed (no snap when the user
    /// plays a fresh key while letters are still fading out).
    private var letterAlphas: [UInt8: CGFloat] = [:]
    /// MIDI notes whose attack wave has already touched them. Once a
    /// cell is reached it stays reached for the duration of the
    /// session — pivot changes mid-wave don't dim already-bright
    /// cells back to 0.
    private var letterReached: Set<UInt8> = []
    /// Wallclock time the current attack wave started — i.e. the
    /// first key press of this session. Reset after the wave fully
    /// retreats to 0.
    private var letterAttackStartedAt: CFTimeInterval = 0
    // Slower wave so neighboring cells trickle into view as the user
    // plays — the ghost letters build up across the whole board over a
    // second-ish of activity instead of all snapping in at once. Fade-
    // out is also softer so when playing stops, the letters settle out
    // gracefully rather than blinking off.
    private static let letterWaveStep: CFTimeInterval = 0.06    // 60 ms per cell of distance
    private static let letterFadeInDur: CFTimeInterval = 0.18
    private static let letterFadeOutDur: CFTimeInterval = 0.32

    /// Held so the KVO observation on NSApp.effectiveAppearance
    /// stays alive for the lifetime of the app delegate. Fires
    /// `systemAppearanceChanged()` whenever the system flips
    /// dark↔light.
    private var appearanceObservation: NSKeyValueObservation?
    /// Polling fallback for theme changes — KVO and the system
    /// distributed notification can occasionally drop the event
    /// for LSUIElement apps without a visible window.
    private var appearancePollTimer: Timer?
    private var lastObservedDarkMode: Bool = false
    private var lastLoggedButtonAppearance = ""

    // MARK: - Pitch-bend (trackpad gesture while playing)
    /// Current bend amount in [-1, 1] (mapped to ±2 semitones via
    /// the GM default bend range). 0 = no bend.
    private var bendAmount: Float = 0
    private let singerPerformance = SingerPerformancePlayer()
    /// Current "space" amount in [0, 1], the reverb half of the
    /// bipolar X axis (negative side). 0 = dry/up-front, 1 = big
    /// room. Eases back to 0 alongside the bend spring on release.
    private var spaceAmount: Float = 0
    /// Current echo amount in [0, 1], the delay half of the bipolar
    /// X axis (positive side). Held with the other fx after release
    /// (see `startFxRelease`).
    private var echoAmount: Float = 0
    /// Bipolar X-axis driver in [-1, +1] for the chart's puck. Right
    /// (positive) feeds `echoAmount`, left (negative) feeds
    /// `spaceAmount`; center is 0 = no fx. Lets a single horizontal
    /// swipe pick either effect — the puck visibly slides past
    /// center to the side the user dragged.
    private var fxX: Float = 0
    /// Tiny post-release catch before returning to neutral. Long holds made
    /// the puck appear stuck and disconnected the return from the gesture.
    private var fxHoldTimer: Timer?
    /// Smooth return timer for bend/space/echo once the catch expires.
    private var fxRampTimer: Timer?
    /// Fx values snapshotted at the instant the return begins.
    private var fxRampFromBend: Float = 0
    private var fxRampFromSpace: Float = 0
    private var fxRampFromEcho: Float = 0
    private var fxRampFromX: Float = 0
    private var fxRampStart: Date?
    // MARK: Source-side bend smoothing
    /// The trackpad gesture writes its latest accumulated pitch-bend TARGET
    /// here; `bendEaseTimer` then slews `bendAmount` (the value actually sent
    /// to the synths) toward it at a bounded rate. Without this, one trackpad
    /// `.mouseMoved` event jumps `bendAmount` in a single step and EVERY
    /// backend re-pitches at the next render quantum — the DLS MIDISynth, the
    /// varispeed sample/radio voices, and even the GM synth (whose own ~4 ms
    /// internal glide is too fast to bridge the ~10 ms between frames). That
    /// per-frame discontinuity is the "pop" heard while sliding fast. Easing
    /// at the source keeps each step well under a quarter-tone so nothing
    /// clicks.
    private var bendGestureTarget: Float = 0
    /// X travels through the same filter as pitch. Previously X jumped to
    /// every raw contact while Y eased, which made diagonal motion kink and
    /// lag on only one axis.
    private var fxXGestureTarget: Float = 0
    private var bendEaseTimer: Timer?
    private var bendEaseLastTick: CFTimeInterval?
    /// Whether the in-flight ease should broadcast to all channels (Shift).
    private var bendEaseAllChannels: Bool = false
    /// True while one or more fingers rest on the trackpad (fed by
    /// LocalKeyCapture's touch sensor). The bend holds — and survives
    /// note changes / legato — for as long as this is true; it only
    /// springs back once the last finger lifts.
    private var trackpadTouchActive = false
    /// The physical drum skin is the default trackpad instrument. Tab toggles
    /// between that skin and pitch-bend FX; Shift momentarily exposes sliding
    /// FX from a continuous surface.
    enum TrackpadPadMode { case fx, kit, skin, synth, split, mouse }   // mouse = trackpad handed back to the pointer
    enum FocusedInputMode: String { case localFX, trackDrum }
    private var trackpadPadMode: TrackpadPadMode = .skin
    private var trackpadPercussionState = TrackpadPercussionPad.State()
    private var trackpadPercussionGroups: [TrackpadPercussionPad.Voice: UInt64] = [:]
    private var trackpadSkinTouches: [CGPoint] = []
    private var trackpadContactsByID: [Int32: CGPoint] = [:]
    private var trackpadFXPrimaryContact = TrackpadPrimaryContact()
    /// Previous frame's primary-finger position on the FX page. nil between
    /// grabs — the slide is relative, so each fresh grab re-anchors here
    /// instead of jumping the held values to the new touch point.
    private var trackpadFXLastPrimaryPoint: CGPoint?
    /// Which half of the ⇧Tab-bisected pad each finger belongs to.
    private var trackpadSplitOwnership = TrackpadSplitSurface.Ownership()
    private var trackpadSkinFrameTimestamp: Double = 0
    /// Stabilized lengths-per-second for membrane friction. Raw per-frame
    /// distances inherit trackpad quantization and callback jitter, which made
    /// a steady drag sound as though it were repeatedly accelerating.
    private var trackpadScratchSpeed: Double?
    /// Scratch must be an uninterrupted drag, never a by-product of fingers
    /// alternately tapping the membrane. Begins/lifts reset this candidate;
    /// only sustained travel across several hardware frames arms friction.
    private var trackpadScratchCandidateTravel: CGFloat = 0
    private var trackpadScratchCandidateFrames = 0
    private var trackpadScratchArmed = false
    /// Ordinary registered button state, separate from touch contacts so a
    /// light tap never enters the physically-clicked expression layer.
    private var trackpadPhysicalClickHeld = false
    private var trackpadAudioRunsOffMain: Bool {
        #if !MAC_APP_STORE
        return true
        #else
        return false
        #endif
    }
    static func shouldArmTrackpadScratch(frames: Int, travel: CGFloat) -> Bool {
        frames >= 2 && travel >= 0.012
    }
    static func physicalClickScratchMultiplier(clicked: Bool) -> Double {
        // A physical click should reveal more skin detail, not pitch the
        // friction into a cartoon/vinyl chirp. Keep the boost modest because
        // gesture speed also drives the scratch's octave lift.
        clicked ? 1.55 : 1.0
    }
    private var trackpadSurfaceEnergy = TrackpadSurfaceEnergy()
    private var trackpadMembrane = TrackpadMembraneSimulation()
    private var polyrhythmTrainer = PolyrhythmTrainerClock()
    /// The circles at wall size: one lane per rhythm across the whole
    /// display, bursting where a finger lands. Lives and dies with the trainer.
    /// Typed division entry — the digits/`/` string being composed while the
    /// circles are out ("7/4", "2/3/4"). Applied live on every keystroke;
    /// goes stale after `polyrhythmEntryTimeout` so `/` returns to walking
    /// the preset/off loop once the player stops typing.
    private var polyrhythmEntryBuffer = ""
    private var polyrhythmEntryLastKeyAt: CFTimeInterval = -.infinity
    private static let polyrhythmEntryTimeout: CFTimeInterval = 2.0
    /// `/` off the TrackDrum surface: ToneTrials, the scale combo-trials
    /// director, with desktop lanes anchored beneath the menu-bar keys.
    private let toneTrials = ToneTrials()
    private let toneTracks = ToneTrialsTracks()
    /// Animates the desktop lanes only during practice.
    private var toneTrialsRepaintTimer: Timer?
    /// Previous lit-note set, so the trials are fed exactly the notes that
    /// just began (`onLitChanged` itself only reports that the set changed).
    private var toneTrialsLitNotes: Set<UInt8> = []
    private var trackpadEnergyTimer: Timer?
    private var trackpadOverlayLastDraw: Double = 0
    /// Keep the last percussion surface readable after the final lift, like
    /// the menubar key-label ghost, before easing the chart away.
    private static let trackpadOverlayIdleHold: TimeInterval = 1.6
    private static let trackpadOverlayFadeDuration: TimeInterval = 0.38
    private var trackpadLatencyLogCounter = 0
    private var trackpadLatencySamples: [Double] = []
    private var trackpadDetectedBegins = 0
    private var trackpadTriggeredArticulations = 0
    private var trackpadRecoveredReplacements = 0
    private var trackpadUntriggeredBeginFrames = 0
    /// Latest set of fingers on the trackpad (normalized 0…1, origin
    /// bottom-left) from the direct-build MultitouchSupport tap or the focused
    /// App Store NSTouch path. Drives the multitouch performance surfaces.
    private var mtTouches: [CGPoint] = []
    /// True only where the private MultitouchSupport tap is compiled in.
    #if !MAC_APP_STORE
    private let trackpadFxAvailable = true
    /// Double-tap left ⌘ → fullscreen trackpad-as-screen shape wall. Shares the
    /// MultitouchSupport frames; while its wall is up, `handleTrackpadFrame`
    /// routes fingers here instead of into the pitch-bend fx pad.
    private let shapedown = Shapedown()
    /// While the percussion pad owns the trackpad, keep physical clicks and
    /// scroll gestures from leaking into the app beneath the frozen cursor.
    /// Keyboard events pass through, including Tab and Escape.
    private let trackpadPercussionGestureTap = ShapedownGestureTap()
    /// Clear full-screen click target used only when Accessibility denies the
    /// global event tap. It keeps wallpaper clicks away from Show Desktop.
    private let trackpadPercussionClickShield = TrackpadClickShield()
    /// Contact-to-drum triggering runs independently of AppKit presentation.
    /// The main-thread handler below still owns every visual and cursor state.
    private lazy var trackpadAudioLane = TrackpadAudioLane(output: menuBand, queue: menuBand.performance.queue)
    /// Record gesture (folded into the quiet-focus ⌘ monitor): hold both the
    /// left and right Command keys through the full count-in.
    /// Scheduled count-in beats + the final record-start, so releasing a ⌘
    /// mid-hold can cancel them.
    private var countInWork: [DispatchWorkItem] = []
    /// Count-in animation clock. The existing transient icon timer reads these
    /// at 60 Hz to shake/redline the piano and advance its progress bar.
    private var countInStartedAt: CFTimeInterval = 0
    private var countInDuration: CFTimeInterval = 0
    /// True from the moment recording starts until it's dumped — drives the red
    /// keys.
    private var recordModeActive = false
    /// Session CGEventTap that swallows Tab WHILE a trackpad pad is live, so the macOS
    /// ⌘-Tab app switcher (owned by the Dock, above any normal key handler) and
    /// plain focus traversal can't steal the gesture — Tab toggles percussion
    /// and pitch bend instead. Needs Accessibility (same as TYPE mode);
    /// when it can't install, the local-monitor plain-Tab path still toggles
    /// ⌥ is a chord hand in Menu Band, and macOS opens System Settings for
    /// ⌥ + any media-row key system-wide (Sound for volume/mute, Displays for
    /// brightness, Keyboard for the key light). Mid-performance that launch
    /// activates System Settings and the capture panel resigns: the 11:50
    /// defocus on 2026-10-22 was exactly this, with the Sound pane up. While
    /// performance focus is armed, ⌥-media chords are sunk before the system
    /// sees them. Plain media keys still pass, and every one is logged.
    private func installMediaKeyGuard() {
        guard bendTabTap.onSystemDefined == nil else { return }
        bendTabTap.onSystemDefined = { [weak self] keyType, isDown, flags in
            guard let self,
                  self.keyboardPerformanceFocusActive || self.pitchBendCursorPushed
            else { return false }
            let option = flags.contains(.maskAlternate)
            if isDown {
                debugLog("media key type=\(keyType) during focus option=\(option)\(option ? " — sunk (opens System Settings)" : "")")
            }
            return option
        }
    }

    /// (it just can't suppress ⌘-Tab). `pitchBendCursorPushed` is read from the
    /// tap thread — a Bool set on main; a one-frame stale read is harmless.
    private lazy var bendTabTap: KeyEventTap = KeyEventTap(source: .bendTab) {
        [weak self] keyCode, isDown, isRepeat, flags in
        guard let self else { return false }

        // Exact ⌘Tab is Menu Band's global ABC toggle. Claim both edges before
        // the performance-focus gate so the chord never opens macOS's app
        // switcher. Plain Tab retains its TrackDrum/FX surface switch below.
        let commandTab = Self.isABCToggleShortcut(
            keyCode: keyCode,
            flags: NSEvent.ModifierFlags(rawValue: UInt(flags.rawValue))
        )
        if commandTab {
            if isDown && !isRepeat {
                DispatchQueue.main.async {
                    // Inside performance focus the ⌘ hand is on chords, so a
                    // Tab under it means the same as a bare Tab: step the pad
                    // page (skin → mouse → fx). The ABC layer keeps ⌘Tab
                    // outside focus.
                    if self.trackpadFxAvailable,
                       self.pitchBendCursorPushed || self.keyboardPerformanceFocusActive {
                        self.toggleTrackpadPadMode(split: false)
                    } else {
                        self.menuBand.abcLayerEnabled.toggle()
                    }
                }
            }
            return true
        }

        // Escape must remain available even when the percussion click wall or
        // KeyMap owns AppKit focus. The session tap runs ahead of either local
        // monitor, so this is the reliable way out of a latched trackpad mode.
        // The key tap sees Escape before the squawk hotkey can: end the take
        // here so Escape does not also fall through to the focus handling.
        if keyCode == 53 /* kVK_Escape */, self.squawkListening {
            if isDown && !isRepeat { DispatchQueue.main.async { self.squawk.stop() } }
            return true
        }
        if keyCode == 36 /* kVK_Return */, self.squawkListening {
            if isDown && !isRepeat {
                DispatchQueue.main.async { self.squawkSubmit = true; self.squawk.stop() }
            }
            return true
        }
        if keyCode == 53 /* kVK_Escape */, isDown {
            // Escape ALWAYS cancels a running conducted sequence, from any app.
            if self.sungSequenceActive || KeyboardIconRenderer.scoreTitle != nil {
                DispatchQueue.main.async {
                    NSLog("⏹ SEQUENCE cancelled by Escape")
                    self.stopScore(broadcast: true)
                }
                return true
            }
            if self.pitchBendCursorPushed {
                DispatchQueue.main.async { debugLog("focus exit via global Escape monitor"); self.exitPerformanceFocusFromEscape() }
                return true
            }
        }

        guard self.pitchBendCursorPushed || self.keyboardPerformanceFocusActive
            || (keyCode == 48 && self.pianoWaveformWindowDelegate.isKeyboardFocused)
        else { return false }

        let slashAction = Self.trackDrumSlashAction(
            keyCode: keyCode,
            flags: NSEvent.ModifierFlags(rawValue: UInt(flags.rawValue))
        )
        if let slashAction, isDown,
           self.trackpadPadMode == .skin || self.trackpadPadMode == .fx {
            if !isRepeat {
                DispatchQueue.main.async {
                    switch slashAction {
                    // Routed by what's on screen: circles when the
                    // TrackDrum surface is up, ToneTrials otherwise.
                    case .trainer: self.handleTrainerSlash()
                    case .scales: self.startScaleTracks()
                    }
                }
            }
            return true
        }
        let rateDelta = Self.trackDrumRateDelta(
            keyCode: keyCode,
            flags: NSEvent.ModifierFlags(rawValue: UInt(flags.rawValue))
        )
        if let rateDelta, self.trackpadPadMode == .skin,
           self.polyrhythmTrainer.isActive {
            if isDown && !isRepeat {
                DispatchQueue.main.async { self.changePolyrhythmRate(by: rateDelta) }
            }
            return true
        }
        if let rateDelta, self.trackpadPadMode == .fx,
           self.toneTrials.isActive {
            if isDown && !isRepeat {
                DispatchQueue.main.async {
                    self.stepToneTrial(by: rateDelta > 0 ? 1 : -1)
                }
            }
            return true
        }
        let entryDigit = Self.trackDrumEntryDigit(
            keyCode: keyCode,
            flags: NSEvent.ModifierFlags(rawValue: UInt(flags.rawValue))
        )
        if let entryDigit, self.trackpadPadMode == .skin,
           self.polyrhythmTrainer.isActive {
            if isDown && !isRepeat {
                DispatchQueue.main.async { self.handlePolyrhythmDigit(entryDigit) }
            }
            return true
        }

        // These two ⌥⌘ chords are claimed globally outside Menu Band:
        // D toggles the Dock and X enters Slab's prox-keyboard focus. While
        // Menu Band owns performance focus they are musical sus chords. Sink
        // the system action and route the complete down/up pair into the same
        // local note engine as the focused capture panel.
        let commandOption = flags.contains(.maskCommand)
            && flags.contains(.maskAlternate)
        let protectedChord = commandOption
            && (keyCode == UInt16(kVK_ANSI_D) || keyCode == UInt16(kVK_ANSI_X))
        if protectedChord {
            let localFlags = NSEvent.ModifierFlags(rawValue: UInt(flags.rawValue))
            let consumed = self.menuBand.handleLocalKey(
                keyCode: keyCode, isDown: isDown,
                isRepeat: isRepeat, flags: localFlags
            )
            if consumed && isDown {
                DispatchQueue.main.async {
                    let pivot = self.menuBand.litNotes.max() ?? 60
                    self.extendGhost(0.4, pivot: pivot)
                }
            }
            return true
        }

        guard keyCode == 48 /* Tab */, isDown else { return false }
        let splitTab = flags.contains(.maskShift)
        if !isRepeat {
            DispatchQueue.main.async { self.toggleTrackpadPadMode(split: splitTab) }
        }
        return true  // consume — don't let ⌘-Tab / focus traversal fire
    }
    #else
    // Public NSTouch frames make the focused percussion surface available in
    // the sandbox. It remains deliberately focus-local; no global HID tap.
    private let trackpadFxAvailable = true
    #endif
    /// Permission-free final boundary for clicks whose hidden pointer lands on
    /// Menu Band itself. This is required in the Store build too: the helper
    /// blocks globally when permitted, while AppKit can always protect its own
    /// piano keys before their actions fire.
    private var trackpadPercussionLocalClickShield: Any?
    /// Tracks the last lit-note count we observed in `onLitChanged`
    /// so we can detect the all-notes-released edge and trigger
    /// both the bend rubber-band and the cursor pop.
    private var pitchBendCursorPushed = false
    /// Whether the chart cursor is actually on AppKit's NSCursor stack.
    /// Separate from `pitchBendCursorPushed`, which KeyMap sets without
    /// pushing anything: every push must be popped exactly once, or the
    /// chart stays stuck as the real pointer (drawn in whatever theme was
    /// live when it was pushed) beside the overlay's own chart.
    private var pitchBendChartCursorStacked = false
    /// Mirrors `CGAssociateMouseAndMouseCursorPosition(0)` state.
    /// Avoids spurious calls on every onLitChanged tick — only
    /// flips on the keyboard-held edges.
    private var pitchBendCursorLocked = false
    /// Whether Menu Band currently owns the pointer/trackpad performance
    /// surface. Explicit quiet focus keeps it latched until Escape/focus loss;
    /// an implicit keyboard-note session releases it after the last note.
    private var pitchBendModeLatched = false
    /// True when quiet focus (or the App Store popover) explicitly owns the
    /// trackpad as an instrument. Tab may cycle this session through FX, but
    /// only Escape/focus loss should tear it down. Ordinary hold-a-note pitch
    /// bending remains transient and may still auto-end after release.
    private var trackpadPerformanceSessionActive = false
    /// Floating window that draws the bend wheel above every app.
    /// Used in lockstep with `CGDisplayHideCursor` so the real
    /// system cursor is invisible during pitch bend — that's what
    /// stops the cross-app flicker (other apps' cursorUpdate
    /// handlers can't fight a cursor that isn't being drawn).
    private var pitchBendOverlay: PitchBendCursorOverlayWindow?
    /// True while the system cursor is hidden via CGDisplayHideCursor.
    /// CGDisplayHide/Show calls are reference-counted — unbalanced
    /// hides leak across app sessions, so this guards a 1-to-1
    /// pairing.
    private var pitchBendSystemCursorHidden = false
    /// Polls the cursor while focus is armed — see `startFocusCursorWatchdog`.
    private var focusCursorWatchdog: Timer?
    private var focusCursorGraceUntil: CFTimeInterval = 0
    /// Screen position the cursor occupied when the bend lock engaged. The
    /// display normally anchors beneath Menu Band; this remains its fallback
    /// if the status item's window is temporarily unavailable.
    private var pitchBendLockScreenPoint: NSPoint = .zero
    /// Short grace timer that ends the pitch-bend graphic after the last
    /// keyboard note lifts. A small delay so a fast legato note change
    /// (release one key, press the next) doesn't flicker the overlay.
    private var pitchBendEndTimer: Timer?
    /// While the pitch graph is open, releasing the last note doesn't kill
    /// the bend immediately — for `pitchBendReleaseGrace` seconds, trackpad
    /// movement re-engages the slide with no key held. Each move pushes this
    /// deadline forward; when movement stops past it, the session ends.
    private var pitchBendReleaseGraceUntil: Date?
    /// Local + global NSEvent monitors for trackpad scroll events.
    /// Held so we can teardown if needed (we don't, but per-instance
    /// retention is cleaner than globals).
    private var bendScrollLocal: Any?
    private var bendScrollGlobal: Any?
    private var octaveScrollLocal: Any?
    /// Running accumulator for the in-flight two-finger swipe.
    /// Reset on `.began` so consecutive gestures don't pile up,
    /// but the remainder within one gesture is preserved so a
    /// fast flick can shift multiple octaves.
    private var octaveScrollAccum: CGFloat = 0
    /// Pixels of accumulated swipe travel per octave step. Tuned
    /// low so a short flick on the menubar icon shows immediate
    /// movement — the first ~9 pixels of any swipe already step
    /// once. Combined with momentum-decay filtering, that gives a
    /// responsive "incremental" feel without overshooting.
    private static let octaveScrollPxPerStep: CGFloat = 9
    /// Brief catch after the last note/finger releases. Replaying inside it
    /// cancels the return without making the surface appear stuck.
    private static let fxHoldDuration: TimeInterval = 0.08
    /// Post-release "catch" window for the pitch graph: after the last
    /// keyboard note lifts, trackpad movement keeps bending for this long
    /// (re-armed on each move) so a fast release-then-swipe still grabs the
    /// graph instead of dropping the gesture. 250–500ms reads as deliberate
    /// without lingering.
    private static let pitchBendReleaseGrace: TimeInterval = 0.4
    /// Once the catch expires, bend/space/echo ease to 0 over this long.
    private static let fxRampDuration: TimeInterval = 0.48
    /// Trackpad-points-per-unit-bend. 80pt of vertical drag pulls
    /// to a full ±1 (= ±2 semitones at default GM range), so a
    /// modest two-finger flick reads as a noticeable bend.
    private static let bendSensitivityPerPoint: Float = 1.0 / 80.0
    /// Max bend magnitude in `bendAmount` units (1 unit = one octave via
    /// `bendSemitonesPerUnit`). The accumulator clamps here so there's no
    /// wind-up past the edge, and the overlay puck normalizes against it so
    /// the grid edge IS the cap. ±2 = two octaves down / up — which is also
    /// AVAudioUnitTimePitch's hard limit (±2400 cents) for the radio voice,
    /// so the radio reaches its true floor/ceiling at the grid edges.
    private static let bendRange = MenuBandController.bendRangeOctaves
    /// Time constant for both axes of the FX surface. A single exponential
    /// response keeps diagonals round and attached to the finger without
    /// overshoot or frame-rate-dependent elasticity.
    private static let fxGestureResponse: TimeInterval = 0.025
    /// Ease tick rate (Hz). Fine-grained relative to a CoreAudio render
    /// quantum so the synths see a continuous slide, not a staircase.
    private static let bendEaseHz: Double = 120.0
    /// Trackpad-points-per-unit-space (X-axis). Deliberately less
    /// touchy than pitch: ~200pt of horizontal travel sweeps fully
    /// dry → full room, so it's a controllable ambience wash rather
    /// than a hair-trigger.
    private static let spaceSensitivityPerPoint: Float = 1.0 / 200.0
    /// Trackpad-points-per-unit-echo (⌥Option + X-axis). Matched to
    /// the space sensitivity so the two horizontal modes feel the
    /// same under the finger — only the modifier changes the target.
    private static let echoSensitivityPerPoint: Float = 1.0 / 200.0
    /// Echo half of the horizontal fx axis (swipe RIGHT). When false the
    /// X axis is clamped to its left/space (reverb) half only; flip to
    /// `false` again to temporarily disable echo.
    private static let fxEchoEnabled = true
    /// Idle-page rub sensitivity for the trackpad path, whose per-frame
    /// travel arrives normalized (a brisk scrub moves ~0.02/frame). Scaled
    /// so casual rubbing sits low and only a fast scratch approaches the
    /// cue's ceiling.
    private static let fxRubTrackpadGain: Float = 14
    /// Same feel for the focused-pointer path, whose deltas arrive in
    /// points (~2–15/event).
    private static let fxRubPointerGain: Float = 1.0 / 30.0

    func applicationDidFinishLaunching(_ notification: Notification) {
        debugLog("applicationDidFinishLaunching pid=\(ProcessInfo.processInfo.processIdentifier)")
        #if MAC_APP_STORE
        installStoreMenus()
        #endif
        // Claim latency-critical scheduling for the whole session so a
        // busy system (a release compile, ffmpeg, etc.) can't starve
        // the audio render + bend/decay timers mid-play. Pairs with
        // ProcessType=Interactive in the launchd plist.
        playPrivilegeActivity = ProcessInfo.processInfo.beginActivity(
            options: [.userInitiated, .latencyCritical],
            reason: "Menu Band live instrument audio"
        )
        Self.registerBundledFonts()
        LaunchPing.send()
        // Behind-main tooltip (fleet builds only; see RevisionChecker).
        RevisionChecker.onChange = { [weak self] in self?.updateIcon() }
        RevisionChecker.start()
        // No launch-time update prompt: new builds arrive whole from the suite lock
        // (slab/bin/slab-suite.mjs), never compiled here behind a dialog.
        MenuBandUpdater.onChange = { [weak self] in self?.updateIcon() }
        MenuBandUpdater.onWillPresent = { [weak self] in
            self?.prepareForModalAlert()
        }
        localCapture.onWillArm = { [weak self] in
            MenuBandUpdater.dismissNotice()
            self?.refreshPerformanceInputRouting()
            self?.menuBand.setKeyboardPerformanceActive(true)
        }
        #if MAC_APP_STORE
        // Launch-at-login (App Store build only — the DMG build uses a
        // LaunchAgent). Reconcile the OS registration with the user's stored
        // preference. Fresh App Store installs remain opt-in.
        MenuBandLoginItem.apply()
        trackpadPlugin.onConnectionChanged = { [weak self] connected in
            guard let self else { return }
            self.trackpadPluginConnected = connected
            debugLog("TrackDrum helper \(connected ? "connected" : "disconnected")")
            // A newly available helper becomes the default until the player
            // explicitly chooses a mode with Tab. Once they do, that choice
            // survives future launches.
            if connected,
               UserDefaults.standard.string(
                forKey: Self.focusedInputModeDefaultsKey
               ) == nil {
                self.focusedInputMode = .trackDrum
            }
            if connected, self.focusedInputMode == .trackDrum,
               self.localCapture.isArmed {
                self.trackDrumInstallPromptActive = false
                self.activateDefaultTrackpadDrum()
                self.showPitchBendOverlay()
                self.pitchBendOverlay?.fadeOut(
                    after: Self.trackpadOverlayIdleHold,
                    duration: Self.trackpadOverlayFadeDuration
                )
            }
            if !connected, self.trackpadPluginCaptureActive {
                // CGDisplayHideCursor's global hide count can survive a
                // helper SIGKILL. Balance it from Menu Band before teardown
                // so a crashed TrackDrum can never strand an invisible cursor.
                CGDisplayShowCursor(CGMainDisplayID())
                self.handleTrackpadFrame(
                    [], timestamp: CACurrentMediaTime(),
                    callbackTime: CACurrentMediaTime()
                )
                self.endPitchBendSession()
                if self.localCapture.isArmed {
                    self.showTrackDrumInstallPrompt()
                }
            }
        }
        trackpadPlugin.onExitRequested = { [weak self] in
            debugLog("focus exit via trackpad plugin exit request")
            self?.exitPerformanceFocusFromEscape(reason: .trackDrumAction)
        }
        trackpadPlugin.onSummonRequested = { [weak self] in
            guard let self else { return }
            // TrackDrum owns the global gesture, including while this app was
            // not running. Land it where the in-process ⌘⌘ lands: focus armed,
            // popover untouched. Opening the panel here made the same gesture
            // mean two different things depending on whether Menu Band
            // happened to be running — the glow and the rising bell are the
            // cue that it landed, not a panel in the way of the instrument.
            DispatchQueue.main.async { [weak self] in
                self?.beginFocusCaptureFromShortcut(keepPopoverOpen: true, reason: .trackDrumAction)
            }
        }
        trackpadPlugin.onFrame = { [weak self] contacts, timestamp, callbackTime in
            guard let self, self.trackpadPluginCaptureActive else { return }
            self.handleTrackpadFrame(
                contacts, timestamp: timestamp, callbackTime: callbackTime
            )
        }
        trackpadPlugin.start()
        #endif
        #if !MAC_APP_STORE
        trackpadPercussionGestureTap.onPhysicalClickChanged = {
            [weak self] clicked in
            self?.handleTrackpadPhysicalClick(clicked)
        }
        // Global trackpad tap via private MultitouchSupport — the
        // focus-independent input source for the trackpad pad (NSTouch never
        // reaches this non-activating menubar panel). Frames arrive on the main
        // thread; route them through the bend/fx + overlay handler.
        MultitouchTrackpad.shared.onFrame = {
            [weak self] contacts, timestamp, callbackTime in
            self?.handleTrackpadFrame(contacts, timestamp: timestamp,
                                      callbackTime: callbackTime)
        }
        MultitouchTrackpad.shared.onRealtimeFrame = {
            [weak self] contacts, timestamp, callbackTime, shiftDown in
            guard let self else { return }
            self.trackpadAudioLane.process(
                contacts: contacts,
                timestamp: timestamp,
                callbackTime: callbackTime,
                shiftDown: shiftDown,
                suppressed: self.shapedown.isActive
            )
        }
        MultitouchTrackpad.shared.start()
        // Arm the global double-tap-⌘ listener for the Shapedown wall.
        shapedown.start()
        // `--mbscore <path>` → auto-perform a take (record-pipeline test).
        runMBScoreIfRequested()
        // Try to install the Tab-suppression tap up front (retried per-bend in
        // case Accessibility is granted after launch).
        installMediaKeyGuard()
        _ = bendTabTap.start()
        #endif
        // Apply forceLayout *before* statusItem creation so the initial
        // status-item length matches the pinned layout's imageSize.
        // Otherwise the icon flashes the default `.full` width until
        // the next updateIcon() catches up.
        applyForcedLayoutIfAny()
        // Mirror the tape-deck feature flag from UserDefaults into the
        // renderer BEFORE the status item is sized — otherwise the bar
        // would briefly reserve room for the deck and then snap back.
        KeyboardIconRenderer.tapeFeatureEnabled = UserDefaults.standard
            .bool(forKey: KeyboardIconRenderer.tapeFeatureDefaultsKey)
#if !MAC_APP_STORE
        // Back takes up to the signed-in AC handle; drains anything a
        // previous run left queued.
        MenuBandCloud.shared.start()
#endif
        NotificationCenter.default.addObserver(
            self,
            selector: #selector(handleTapeFeatureToggled(_:)),
            name: .menuBandTapeFeatureChanged,
            object: nil
        )
        NotificationCenter.default.addObserver(
            self,
            selector: #selector(handlePercussionSplitToggled(_:)),
            name: .menuBandPercussionSplitChanged,
            object: nil
        )
        NotificationCenter.default.addObserver(
            self,
            selector: #selector(handleUseACMIDIToggled(_:)),
            name: .menuBandUseACMIDIChanged,
            object: nil
        )
        NotificationCenter.default.addObserver(
            self,
            selector: #selector(handleSquawkEnabledToggled(_:)),
            name: .menuBandSquawkEnabledChanged,
            object: nil
        )
        NotificationCenter.default.addObserver(
            self,
            selector: #selector(handleSquawkToggleRequested(_:)),
            name: .menuBandSquawkToggleRequested,
            object: nil
        )
        // Broadcast listening state so the popover MIC cell can fill/empty.
        squawk.onStateChange = { [weak self] listening in
            NotificationCenter.default.post(
                name: .menuBandSquawkStateChanged, object: listening)
            guard let self else { return }
            self.squawkListening = listening
            // The cue lands when the mic is really open, so it means "speak":
            // blue and a rising chirp. The end says which way it went: green
            // and a "yes" when Return sends the take, orange and a burp when
            // Escape leaves it in the prompt.
            if listening {
                FocusCueBeep.shared.play(rising: true)
                FocusFlashOverlay.shared.flash(rising: true)
            } else if self.squawkSubmit {
                FocusCueBeep.shared.squawkSent()
                FocusFlashOverlay.shared.flashSent()
            } else {
                FocusCueBeep.shared.squawkLeft()
                FocusFlashOverlay.shared.flashLeft()
            }
            if listening {
                self.squawkSubmit = false
                self.squawkCommitter = SquawkCommitter()
                SquawkOSD.shared.begin()
                self.registerSquawkEscapeHotkey()
            } else {
                self.squawkEscapeHotkey?.unregister()
                self.squawkEscapeHotkey = nil
                self.squawkReturnHotkey?.unregister()
                self.squawkReturnHotkey = nil
            }
        }
        squawk.onPartialText = { [weak self] text in
            SquawkOSD.shared.update(text: text)
            if let self, self.squawkLiveType { self.squawkType(self.squawkCommitter.partial(text)) }
        }
        squawk.onLevel = { SquawkOSD.shared.push(level: CGFloat($0)) }
        squawk.onEmpty = { [weak self] in
            self?.squawkSubmit = false
            SquawkOSD.shared.hide()
        }
        squawk.onFinalText = { [weak self] text in
            // Return ended the take: type it, then send it. The Return is
            // held back a beat so the app in front has taken the text first.
            let submit = self?.squawkSubmit ?? false
            self?.squawkSubmit = false
            let send = {
                if submit {
                    DispatchQueue.main.asyncAfter(deadline: .now() + 0.12) { MenuBandSquawk.pressKey(36 /* kVK_Return */) }
                }
            }
            if let self, self.squawkLiveType {
                // The settled words are already in the prompt: add the rest.
                self.squawkType(self.squawkCommitter.finish(text))
                SquawkOSD.shared.hide()
                send()
            } else {
                SquawkOSD.shared.fire(text: text) {
                    MenuBandSquawk.typeIntoFocusedApp(text)
                    send()
                }
            }
        }
        Timer.scheduledTimer(withTimeInterval: 5.0, repeats: true) { _ in
            debugLog("heartbeat")
        }
        menuBand.onChange = { [weak self] in
            DispatchQueue.main.async {
                guard let self = self else { return }
                if self.menuBand.typeMode { MenuBandUpdater.dismissNotice() }
                // Pre-warm the MP3 export on the recording→idle edge so the
                // first drag-out / EJECT after a take feels instant. One
                // hook covers all stop paths; callers share the same pending
                // export, including an explicit stop-and-drop.
                let recordingNow = self.menuBand.tape.state == .recording
                // The tape stopping on its own (90 s cap) must land on the
                // Desktop like every other stop; the explicit stops already
                // dropped, so only drop when nothing else did for this take.
                if self.tapeWasRecording && !recordingNow && !self.tapeDroppedThisTake {
                    NSLog("MenuBand: tape stopped by itself — dropping on Desktop")
                    self.dropTapeOnDesktop()
                }
                if recordingNow { self.tapeDroppedThisTake = false }
#if !MAC_APP_STORE
                // Record mode ends with the take, however the tape stopped
                // (90 s cap, ⌘⌃⌥R, the popover). Only Escape cleared it
                // before, so any other stop left the keys red and ⌘⌘ dead.
                if self.tapeWasRecording && !recordingNow && self.recordModeActive {
                    NSLog("MenuBand: tape stopped outside Escape — leaving record mode")
                    self.recordModeActive = false
                    self.updateIcon()
                }
#endif
                if self.tapeWasRecording && !recordingNow
                    && self.menuBand.tape.hasRecording {
                    self.prewarmTapeMP3()
                }
                self.tapeWasRecording = recordingNow
                // Trigger the slide + flash whenever the octave shift
                // changes — acts as the visual feedback for the
                // ,/. keys (or popover stepper). Direction matches
                // the change so up=right, down=left.
                let cur = self.menuBand.octaveShift
                if cur != self.lastKnownOctaveShift {
                    // Octave UP → piano slides LEFT (the camera is
                    // panning right toward higher notes). Octave DOWN
                    // → piano slides RIGHT (camera pans left). Reads
                    // like the player physically dragged the
                    // keyboard sideways under their hand.
                    let dir = (cur > self.lastKnownOctaveShift) ? -1 : 1
                    self.lastKnownOctaveShift = cur
                    self.kickIconAnim(slide: dir, flash: 1.0)
                }
                self.pushStaffPitchShift()
                self.updateIcon()
                self.updatePianoWaveformWindow()
                // Refresh the popover too so live state changes
                // (octave shift via , / . , MIDI mode flip, etc.)
                // reflect immediately while the popover is open.
                if self.isPopoverPanelShown {
                    self.popoverVC?.syncFromController()
                }
            }
        }
        menuBand.onOctaveLimitNudge = { [weak self] delta in
            DispatchQueue.main.async {
                guard let self = self else { return }
                let dir = delta > 0 ? -1 : 1
                self.kickIconAnim(slide: dir, flash: 0.55, limitNudge: true)
            }
        }
        menuBand.onLitChanged = { [weak self] in
            guard let self = self else { return }
            // Feed ToneTrials exactly the notes that just began — the diff
            // against the previous lit set — so the trials judge strikes,
            // not releases.
            if self.toneTrials.isActive {
                let lit = Set(self.menuBand.litNotes)
                let now = CACurrentMediaTime()
                for note in lit.subtracting(self.toneTrialsLitNotes) {
                    self.toneTrials.registerNote(Int(note), at: now)
                }
                self.toneTrialsLitNotes = lit
                self.updateScaleTracks()
            }
            // Subtle flash on every fresh note hit so the icon
            // pulses with playing activity. Only on count
            // increment — releases don't re-fire the flash.
            let prev = self.lastLitCount
            let cur = self.menuBand.litNotes.count
            if cur > prev {
                self.kickIconAnim(slide: 0, flash: 0.7)
                // Replaying within the post-release window: freeze the
                // fx exactly where they are (mid-hold or mid-ramp) so
                // the sound continues seamlessly and never resets.
                self.cancelFxRelease()
                // Ping the desktop badge so the blueberry sings (no-op if absent).
                let topName = self.menuBand.litNotes.max().map(MenuBandController.noteName) ?? ""
                self.emitBadgeNote(topName)
            }
            // Pitch-bend cursor lifecycle — only engages when
            // the user is playing via the KEYBOARD (not mouse
            // taps). Locking the cursor on a mouse-tapped note
            // would freeze drag mid-stroke on the menubar
            // piano, so we gate on `keyboardNotesHeld`. Trackpad
            // pitch-bend is a keyboard-mode feature: hold a
            // letter → cursor locks → swipe to bend → release
            // letter → cursor unlocks + spring rubber-band.
            let kbHeld = self.menuBand.keyboardNotesHeld
            if kbHeld && self.trackpadPadMode != .mouse {
                // A menubar-key click arms local keyboard capture after the
                // mouse-up, but it does not come through the explicit quiet-
                // focus shortcut. Open a transient drum surface on the first
                // hardware note too. Previously the code below disassociated
                // the cursor without pushing/arming the surface, so subsequent
                // trackpad frames were discarded and the pointer stayed frozen.
                if Self.shouldOpenTransientTrackpadSurface(
                    keyboardNotesHeld: kbHeld,
                    modeLatched: self.pitchBendModeLatched
                ) {
                    if self.localCapture.isArmed {
                        // Keep the Tab-selected mode. A note can arm the
                        // already-selected slide, but it must never take the
                        // trackpad away from TrackDrum.
                        if self.focusedInputMode == .localFX {
                            self.activateFocusedLocalFX()
                        }
                    } else {
                        // Global TYPE-mode notes have no local focus owner and
                        // retain the transient direct-build drum behavior.
                        self.activateDefaultTrackpadDrum(persistent: false)
                    }
                }
                // A keyboard note is held — keep (or arm) the pitch-bend
                // graphic and cancel any pending teardown left over from a
                // momentary gap (fast legato note changes).
                self.pitchBendEndTimer?.invalidate()
                self.pitchBendEndTimer = nil
                self.pitchBendReleaseGraceUntil = nil
            } else if Self.shouldEndTrackpadSessionAfterNoteChange(
                isLatched: self.pitchBendModeLatched,
                performanceSessionActive: self.trackpadPerformanceSessionActive,
                keyboardNotesHeld: false
            ) {
                // No keyboard note held anymore. The pitch-shift graphic is
                // a hold-to-bend visual, so tear it down once the last key
                // lifts — after a short grace so a quick legato hand-off
                // doesn't flicker it. (Shift stays the deliberate exception:
                // it keeps bending still-ringing notes with no key down.)
                self.scheduleGraphicEndIfNoKeyHeld()
            }
            self.lastLitCount = cur
            self.updateIcon()
            self.popoverVC?.refreshHeldNotes()
            // Drive the About-window icon's live key glow (if open).
            NotificationCenter.default.post(name: .menuBandLitNotesChanged,
                                            object: nil)
            self.updatePianoWaveformWindow()
            // Refresh the pitch-bend pad so the puck's key-held highlight
            // tracks note presses even without trackpad motion (no-op when
            // the overlay isn't visible).
            self.updatePitchBendOverlayImage()
        }
        menuBand.onInstrumentVisualChange = { [weak self] in
            DispatchQueue.main.async {
                guard let self = self else { return }
                self.updateIcon()
                self.popoverVC?.refreshInstrumentVisuals()
                self.updatePianoWaveformWindow()
            }
        }
        menuBand.onCDJRadioChange = { [weak self] in
            DispatchQueue.main.async {
                guard let self else { return }
                self.popoverVC?.refreshCDJRadio()
                self.updateCDJStatusItem()
                self.updatePianoWaveformWindow()
            }
        }
        menuBand.onMIDIEvent = {
            // Spike the square indicator to full on every
            // outbound noteOn; the visualizer animation tick
            // decays it back toward zero.
            KeyboardIconRenderer.midiActivityFlash = 1
            // [v1 cutoff] KidLisp TV amp-envelope stamp removed with the TV.
        }
        menuBand.bootstrap()
        debugLog("didFinishLaunching: post-bootstrap")
        let cdjStatusItem = MenuBandCDJStatusItem()
        cdjStatusItem.onClick = { [weak self] in self?.showPopover() }
        cdjStatusItem.onScratchBegin = { [weak self] in
            self?.menuBand.beginCDJScratch() ?? false
        }
        cdjStatusItem.onScratch = { [weak self] delta, velocity in
            self?.menuBand.scratchCDJ(deltaPoints: delta, velocity: velocity)
        }
        cdjStatusItem.onScratchEnd = { [weak self] in
            self?.menuBand.endCDJScratch()
        }
        self.cdjStatusItem = cdjStatusItem
        updateCDJStatusItem()
#if !MAC_APP_STORE
        // The Juke's menu-bar disc: cover art spinning beside "artist — title"
        // whenever the Juke is playing, exactly like the old standalone
        // JukeWizard. Hidden whenever the Juke has nothing loaded.
        let jukeStatusItem = MenuBandJukeStatusItem()
        jukeStatusItem.onClick = { [weak self] in self?.juke.open() }
        jukeStatusItem.menuProvider = { [weak self] in self?.makeJukeMenu() ?? NSMenu() }
        self.jukeStatusItem = jukeStatusItem
        juke.onNowPlayingChange = { [weak self] nowPlaying in
            guard let item = self?.jukeStatusItem else { return }
            if let nowPlaying {
                item.update(
                    title: nowPlaying.title,
                    artist: nowPlaying.artist,
                    disc: nowPlaying.disc,
                    playing: nowPlaying.playing)
            } else {
                item.hide()
            }
        }
#endif
        // Subscribe to mic RMS during sample-voice recording. The
        // sample voice's input tap fires this on the main queue with
        // each block's RMS [0, 1]. We just stash it; the visualizer
        // animation tick (`startVisualizerAnimation`) picks it up the
        // next frame and substitutes it for the synth-output RMS
        // while recording is active.
        menuBand.setSampleLevelHandler { [weak self] lvl in
            self?.latestMicLevel = lvl
        }
        lastKnownOctaveShift = menuBand.octaveShift
        pianoWaveformWindowDelegate.onDismiss = { [weak self] in
            guard let self else { return }
            // Expanded KeyMap temporarily owns the trackpad routing. Closing
            // it must never leave either its pitch surface or TrackDrum
            // suppression behind.
            if self.pitchBendModeLatched || self.pitchBendCursorPushed {
                self.endPitchBendSession()
            } else {
                #if !MAC_APP_STORE
                self.setTrackpadFighterSuppressed(false)
                #endif
            }
            self.updateIcon()
            self.popoverVC?.syncFromController()
            self.updatePianoWaveformWindowSuppression()
        }
        // While the popover is on screen, the floating panel's
        // collapsed frame snaps right-aligned to the popover's
        // left edge. The closure returns nil when the popover
        // isn't visible, falling the panel back to the menubar
        // status-item anchor.
        // The corner ghost hangs under the menu-bar keyboard: tell the face where it is.
        SingerFace.SimSlot.keyboardFrame = { [weak self] in
            guard let self, let button = self.statusItem?.button, let w = button.window else { return nil }
            return w.convertToScreen(button.frame)
        }
        pianoWaveformWindowDelegate.popoverFrameProvider = { [weak self] in
            guard let self = self, self.isPopoverPanelShown else { return nil }
            return self.popoverPanel?.frame
        }
        pianoWaveformWindowDelegate.isPianoFocusActive = { [weak self] in
            guard let self = self else { return false }
            return self.localCapture.isArmed || self.pianoWaveformWindowDelegate.isKeyboardFocused
        }
        pianoWaveformWindowDelegate.onFocusRelease = { [weak self] in
            debugLog("focus exit via piano window release")
            self?.exitPerformanceFocusFromEscape(reason: .pianoWindowRelease)
        }
        pianoWaveformWindowDelegate.onTrackpadModeToggle = { [weak self] split in
            self?.toggleTrackpadPadMode(split: split)
        }
        pianoWaveformWindowDelegate.onToggleKeymap = { [weak self] in
            self?.toggleKeyboardLayoutShortcut()
        }
        // Click the keymap window's big LED scope → the whole screen becomes
        // that scope, same as clicking the little scope in the popover. The
        // keymap window steps aside: the visualizer is meant to be the only
        // thing on screen. This and the popover scope are now the ONLY ways in —
        // the right-⌘ triple-tap gesture was retired.
        pianoWaveformWindowDelegate.onOpenVisualizer = { [weak self] in
            guard let self = self else { return }
            self.pianoWaveformWindowDelegate.dismiss(reason: .closeButton)
            self.visualizerOverlay.show()
        }
        // ^ (Shift+6) while playing: the jam wall, up or down, hands on
        // keys. The popover steps aside; the wall is meant to be the only
        // thing on screen besides the piano up top.
        menuBand.onToggleVisualizer = { [weak self] in
            guard let self = self else { return }
            if self.isPopoverPanelShown { self.closePopover() }
            self.visualizerOverlay.toggle(fromKeyboard: true)
        }
        // The wall covers the menu bar and paints the piano back on top:
        // hand it the status item's live image and screen frame.
        visualizerOverlay.menuBarItem = { [weak self] in
            (self?.statusItem?.button?.image, self?.statusItem?.button?.window?.frame)
        }
        // Every note and drum feeds the wall (while it's up) and the desktop
        // beat bus (always), so the Pals wallpaper moves with the music even
        // with nothing else on screen. GM drums on channel 9 (.mbscore and
        // MIDI-file playback) land on the kit's pads by their GM number.
        menuBand.onVisualNote = { [weak self] note, vel, on, ch in
            if ch == 9 {
                guard on, vel > 0 else { return }
                let pad = Self.padForGMDrum(note)
                MenuBandBeatBus.shared.drum(pad, velocity: vel)
                DispatchQueue.main.async { self?.visualizerOverlay.drumHit(pad, velocity: vel) }
                return
            }
            if on { MenuBandBeatBus.shared.note(note, velocity: vel) }
            DispatchQueue.main.async {
                if on {
                    // Slab's compositor zoom can outlive its initiating input.
                    // A musical onset is an explicit return to the normal
                    // desktop, without sharing the note or velocity.
                    DistributedNotificationCenter.default().postNotificationName(
                        NSNotification.Name("computer.aestheticcomputer.menuband.note-started"),
                        object: nil,
                        userInfo: nil,
                        deliverImmediately: true
                    )
                }
                self?.visualizerOverlay.noteEvent(midi: note, velocity: vel, on: on)
            }
        }
        menuBand.onVisualDrum = { [weak self] drum, vel, _ in
            MenuBandBeatBus.shared.drum(drum, velocity: vel)
            DispatchQueue.main.async { self?.visualizerOverlay.drumHit(drum, velocity: vel) }
        }

        // Magnify the icon to fill the bar's usable height. The status
        // button centers (doesn't downscale) its image, so we scale up only
        // as far as the thickness allows — bigger on roomy/notched bars,
        // 1× on a tight bar. Hit-testing compensates via the same factor.
        let barThickness = NSStatusBar.system.thickness
        let baseIconH = KeyboardIconRenderer.baseImageSize.height
        if baseIconH > 0 {
            KeyboardIconRenderer.iconScale =
                max(1.0, min(1.6, (barThickness - 0.5) / baseIconH))
        }
        // Keep Menu Band to the RIGHT of the wand: lower preferred position than
        // datewizard's (higher = further left). Seed once; a ⌘-drag persists over it.
        let mbPosKey = "NSStatusItem Preferred Position menuband"
        if UserDefaults.standard.object(forKey: mbPosKey) == nil {
            UserDefaults.standard.set(8, forKey: mbPosKey)
        }
        statusItem = NSStatusBar.system.statusItem(withLength: KeyboardIconRenderer.imageSize.width)
        statusItem.autosaveName = "menuband"
        debugLog("statusItem created, button=\(statusItem.button != nil) length=\(statusItem.length)")
        if let button = statusItem.button {
            let cell = NoHighlightStatusBarCell()
            cell.imagePosition = .imageOnly
            cell.isBordered = false
            cell.highlightsBy = []
            button.cell = cell
            button.imagePosition = .imageOnly
            button.target = self
            button.action = #selector(statusClicked(_:))
            button.sendAction(on: [.leftMouseDown, .rightMouseDown])
            button.isBordered = false

            hoverResponder.onMove = { [weak self] ev in self?.handleHover(event: ev) }
            hoverResponder.onExit = { [weak self] in self?.handleHoverExit() }
            let area = NSTrackingArea(
                rect: button.bounds,
                options: [.mouseMoved, .mouseEnteredAndExited,
                          .activeAlways, .inVisibleRect],
                owner: hoverResponder, userInfo: nil
            )
            button.addTrackingArea(area)
            trackingArea = area
            // Drag-drop a .mid / .midi file onto the menubar icon
            // to play it back through the synth as if a player
            // piano was striking the keys. A Menu Band-authored
            // .pdf works the same way — its embedded MusicXML is
            // round-tripped through Verovio to produce playable
            // MIDI, the popover opens to show the staff, and the
            // synth plays the score back. Drop target is a
            // transparent subview that fills the button so the
            // button still receives clicks normally.
            let dropTarget = MidiDropTargetView(frame: button.bounds)
            dropTarget.autoresizingMask = [.width, .height]
            dropTarget.onDrop = { [weak self] url in
                let ext = url.pathExtension.lowercased()
                if ext == "pdf" {
                    self?.handlePDFFileDrop(url: url)
                } else {
                    self?.handleMidiFileDrop(url: url)
                }
            }
            button.addSubview(dropTarget)
        }
        menuBand.onRewindChanged = { [weak self] reversing, levels in
            guard let self else { return }
            if reversing {
                let screen = self.pitchBendOverlay?.screen
                    ?? self.statusItem?.button?.window?.screen
                    ?? NSScreen.main
                self.reverseWaveformHUD.show(
                    levels: levels,
                    above: self.pitchBendOverlay?.frame,
                    on: screen
                )
            } else {
                self.reverseWaveformHUD.hide()
            }
        }
        NotificationCenter.default.addObserver(
            forName: MenuBandPercussion.DrumKit.didChange, object: nil, queue: .main
        ) { [weak self] note in
            guard let self, let kit = note.object as? MenuBandPercussion.DrumKit else { return }
            self.soundSelectionHUD.show("Drums \(kit.numberedLabel)",
                                        on: self.statusItem?.button?.window?.screen)
        }
        NotificationCenter.default.addObserver(
            forName: PianoSource.didChange, object: nil, queue: .main
        ) { [weak self] note in
            guard let self, let source = note.object as? PianoSource else { return }
            self.soundSelectionHUD.show("Piano \(source.numberedLabel)",
                                        on: self.statusItem?.button?.window?.screen)
        }
        updateIcon()

        // Pre-build the waveform strip panel so the first note press
        // doesn't stall on panel + Metal pipeline construction.
        pianoWaveformWindowDelegate.reposition(statusItemButton: statusItem.button)
        pianoWaveformWindowDelegate.onStepBackward = { [weak self] in
            self?.menuBand.stepMelodicProgram(delta: -1)
        }
        pianoWaveformWindowDelegate.onStepForward = { [weak self] in
            self?.menuBand.stepMelodicProgram(delta: +1)
        }
        pianoWaveformWindowDelegate.onStepUp = { [weak self] in
            self?.menuBand.stepMelodicProgram(delta: -InstrumentListView.cols)
        }
        pianoWaveformWindowDelegate.onStepDown = { [weak self] in
            self?.menuBand.stepMelodicProgram(delta: +InstrumentListView.cols)
        }
        // The collapsed picker's "Keymap" button opens the full-screen
        // keymap view (large piano + QWERTY + mode toggle).
        pianoWaveformWindowDelegate.onOpenKeymap = { [weak self] in
            self?.showExpandedKeymap()
        }
        pianoWaveformWindowDelegate.warmUp()

        // Four independent global controls: show the floating piano,
        // focus its keys, exit that focus, and switch the keyboard layout.
        // [v1] The alternating-⌘ triple (startQuietFocusTapMonitor) is the
        // ONLY system-wide focus key. It already arms AND disarms focus capture,
        // so the focus/exit global hotkeys are redundant; the piano-waveform
        // hotkey is dead (that overlay is retired); and layout + percussion
        // toggles still fire from the LOCAL `localCapture.onKey` handler —
        // `[`/`]` latch the percussion halves in-band. All other global
        // RegisterEventHotKey bindings stay unregistered:
        // _ = registerFocusCaptureHotkey(MenuBandShortcutPreferences.focusShortcut)
        // _ = registerPianoWaveformHotkey(MenuBandShortcutPreferences.playPaletteShortcut)
        // _ = registerExitFocusHotkey(MenuBandShortcutPreferences.exitFocusShortcut)
        // registerLayoutToggleHotkey()
        // registerPercussionToggleHotkey()

        // Voice squawk (⌘⌃⌥`) — self-gates on the Advanced flag, so this
        // is a no-op unless the user has switched it on in the About window.
        registerSquawkHotkey()
        // ⌘⌃⌥R — tape record / stop-and-drop (always on; it's the studio's REC).
        registerTapeRecordHotkey()
        registerInterfaceResetHotkey()
        NotificationCenter.default.addObserver(
            forName: NSApplication.didBecomeActiveNotification, object: nil, queue: .main
        ) { [weak self] _ in
            self?.refreshEngagement(reason: "app active")
            self?.refreshAirFocus()
        }
        // (No resign observer for the monitor on purpose: clicking into
        // Terminal or a DAW must not mute the mic — only Esc / losing
        // performance focus does.) Air is the exception: it is a sound for
        // the player at Menu Band, so leaving the app fades it out.
        NotificationCenter.default.addObserver(
            forName: NSApplication.didResignActiveNotification, object: nil, queue: .main
        ) { [weak self] _ in
            self?.refreshAirFocus()
            self?.hidePopoverForOwnNotePress()
        }
        refreshAirFocus()

        // Start the Stickies bridge — watches the focused sticky's text
        // and plays a note for each character typed after an `mbN` token,
        // through the same keymap the physical keyboard uses. Requires
        // Accessibility permission; startup checks silently for an existing grant.
        #if !MAC_APP_STORE
        // The bridge reads another app's text through Accessibility. The
        // sandbox permits AX with the user's consent, so this is no longer
        // categorically impossible on the Mac App Store — but reading a
        // second app's document contents is an unproven ask with App
        // Review, so the MAS build ships without it until that's settled.
        // (Gating here also means the lazy `stickiesBridge` is never
        // constructed in that build.)
        if stickiesBridge.isEnabled {
            stickiesBridge.start()
        }
        #endif

        // Dev affordance: post the
        // `computer.aestheticcomputer.menuband.showPopover`
        // distributed notification to toggle the popover from the
        // shell. Used during iteration to flash the popover open
        // after rebuild without hunting for the menubar item.
        DistributedNotificationCenter.default().addObserver(
            self,
            selector: #selector(handleShowPopoverNotification(_:)),
            name: NSNotification.Name("computer.aestheticcomputer.menuband.showPopover"),
            object: nil
        )

#if !MAC_APP_STORE
        DistributedNotificationCenter.default().addObserver(
            self,
            selector: #selector(handleShowJukeNotification(_:)),
            name: NSNotification.Name("computer.aestheticcomputer.menuband.showJuke"),
            object: nil
        )
#endif

        // Sibling remote: toggle the popover's instrument-chart
        // disclosure (same path as pressing the instrument name).
        // Lets the shell exercise the expand/collapse resize without
        // clicking.
        DistributedNotificationCenter.default().addObserver(
            self,
            selector: #selector(handleToggleChartNotification(_:)),
            name: NSNotification.Name("computer.aestheticcomputer.menuband.toggleChart"),
            object: nil
        )

        // Sibling remote: open the About window directly. Lets the
        // shell verify (or screenshot) that the About panel renders
        // correctly without first walking through the popover.
        DistributedNotificationCenter.default().addObserver(
            self,
            selector: #selector(handleShowAboutNotification(_:)),
            name: NSNotification.Name("computer.aestheticcomputer.menuband.showAbout"),
            object: nil
        )

        // Sibling remote: open the full-screen keymap view directly (same
        // path the popover's "Keymap" footer button drives). Lets the shell
        // verify / screenshot the expanded keymap screen without clicking.
        DistributedNotificationCenter.default().addObserver(
            self,
            selector: #selector(handleShowKeymapNotification(_:)),
            name: NSNotification.Name("computer.aestheticcomputer.menuband.showKeymap"),
            object: nil
        )

        // Sibling remote: raise the full-screen LED visualizer (same path the
        // popover's LED scope drives). Toggles, so a second post takes it down
        // without needing to reach for the mouse or Escape.
        DistributedNotificationCenter.default().addObserver(
            self,
            selector: #selector(handleShowVisualizerNotification(_:)),
            name: NSNotification.Name("computer.aestheticcomputer.menuband.showVisualizer"),
            object: nil
        )

        // Sibling remote: open the Apple Help book (same path as the About
        // window's "Manual" link). Also the reliable way to exercise Help
        // Viewer registration from the shell.
        DistributedNotificationCenter.default().addObserver(
            self,
            selector: #selector(handleShowManualNotification(_:)),
            name: NSNotification.Name("computer.aestheticcomputer.menuband.showManual"),
            object: nil
        )

        // Sibling remote: autoplay a melody. Switches to the GM program
        // named in userInfo["program"] (default Whistle, 78) and plays the
        // note sequence in userInfo["notes"] through the real tap path, so
        // the audio, the lit menubar keys, and the popover waveform all
        // animate exactly as if a human were playing. Lets the fleet drive
        // a machine to literally perform a refrain over ssh — no keyboard,
        // no AX, just one posted notification. See `handlePlayNotification`.
        DistributedNotificationCenter.default().addObserver(
            self,
            selector: #selector(handlePlayNotification(_:)),
            name: NSNotification.Name("computer.aestheticcomputer.menuband.play"),
            object: nil
        )
        DistributedNotificationCenter.default().addObserver(self,
            selector: #selector(handleSlideNotification(_:)),
            name: NSNotification.Name("computer.aestheticcomputer.menuband.slide"), object: nil)

        for action in ["fleetPrepare", "fleetReady"] {
            DistributedNotificationCenter.default().addObserver(self,
                selector: #selector(handleSingerPrepareNotification(_:)),
                name: NSNotification.Name("computer.aestheticcomputer.menuband." + action), object:nil)
        }

        // Stop: cease the current score everywhere. Posting this (Stop button,
        // hotkey, or `conduct.mjs stop`) cancels pending onsets + silences, and
        // relays over the fleet so any machine can halt the whole performance.
        DistributedNotificationCenter.default().addObserver(
            self,
            selector: #selector(handleStopNotification(_:)),
            name: NSNotification.Name("computer.aestheticcomputer.menuband.stop"),
            object: nil
        )

        // Gaze: turn the lid camera on or off outside a score (userInfo
        // "on" = 1/0), so the camera permission prompt can be raised before a
        // performance instead of during its first sung line.
        DistributedNotificationCenter.default().addObserver(
            self,
            selector: #selector(handleGazeNotification(_:)),
            name: NSNotification.Name("computer.aestheticcomputer.menuband.gaze"),
            object: nil
        )

        // Fluoddity ecosystem voice (experimental melodic backend): userInfo
        // "enabled" (1/0) flips the routing, "seed" (uint) picks a genome,
        // "mutate" (float) evolves the current one. CLI-drivable while the
        // voice has no picker cell yet — same JXA posting pattern as `.play`.
        DistributedNotificationCenter.default().addObserver(
            self,
            selector: #selector(handleFluoddityNotification(_:)),
            name: NSNotification.Name("computer.aestheticcomputer.menuband.fluoddity"),
            object: nil
        )

#if !MAC_APP_STORE
        // A room-audio receiver on THIS Mac (the ac-audio-room CLI, usually
        // ssh-spawned by another Mac's Juke) heartbeats a beacon file —
        // distnoted doesn't reliably cross from a login session into the
        // Aqua session, so liveness is the file's freshness. While fresh,
        // the Juke disc spins as the "part of the performance" light.
        Timer.scheduledTimer(withTimeInterval: 2.0, repeats: true) {
            [weak self] _ in self?.pollRoomGuestBeacon()
        }
#endif

        // Live engine: a conductible drone/arp/drum loop that runs
        // indefinitely and morphs on command (see MenuBandEngine). Four
        // verbs — start / chord / pattern / stop — let the fleet evolve a
        // piece of music over ssh without ever stopping the sound.
        for verb in ["start", "chord", "pattern", "stop", "listen"] {
            DistributedNotificationCenter.default().addObserver(
                self,
                selector: #selector(handleEngineNotification(_:)),
                name: NSNotification.Name("computer.aestheticcomputer.menuband.engine.\(verb)"),
                object: nil
            )
        }

        // Text-to-speech: let one machine speak (machines chatting before a
        // duet, count-ins, narration). Synced via startEpoch like everything
        // else. See handleSayNotification.
        DistributedNotificationCenter.default().addObserver(
            self,
            selector: #selector(handleSayNotification(_:)),
            name: NSNotification.Name("computer.aestheticcomputer.menuband.say"),
            object: nil
        )

        // Multipeer fleet: play a received part, and expose two local triggers
        // — `fleet.play` (conduct self + relay the peer's part over MC) and
        // `fleet.status` (speak the connection state, for testing).
        //
        // GATED OUT of the Mac App Store build for v1: MultipeerConnectivity
        // advertising would trigger a Local Network permission prompt and add
        // peer-to-peer review surface, and the sandboxed behavior isn't verified
        // on a signed build yet. Never starting it leaves the MCSession/advertiser
        // constructed but inert (no advertise, no prompt). Ship the fleet as a
        // fast-follow once the signed-build Multipeer path + lazy prompt-on-use
        // start are verified. (The direct-download build keeps the fleet live.)
        #if !MAC_APP_STORE
        fleet.onMessage = { [weak self] msg in
            switch msg["t"] as? String {
            case "play":
                var info: [String: String] = [:]
                for (k, v) in msg { if let s = v as? String { info[k] = s } }
                self?.playFromInfo(info)
            case "stop":
                self?.stopScore(broadcast: false)   // don't echo — avoid a relay loop
            default:
                break
            }
        }
        fleet.start()
        DistributedNotificationCenter.default().addObserver(
            self,
            selector: #selector(handleFleetPlayNotification(_:)),
            name: NSNotification.Name("computer.aestheticcomputer.menuband.fleet.play"),
            object: nil
        )
        DistributedNotificationCenter.default().addObserver(
            self,
            selector: #selector(handleFleetStatusNotification(_:)),
            name: NSNotification.Name("computer.aestheticcomputer.menuband.fleet.status"),
            object: nil
        )
        #endif

        // Pointer slide: once keyboard-performance focus is active, every
        // ordinary mouse movement owns pitch/space/echo. Local + global
        // monitors preserve the older held-note and TYPE-mode paths too.
        // Only listen for cursor moves WITHOUT a held mouse
        // button — a click-and-drag (e.g. drag across menubar
        // piano keys) would otherwise be interpreted as a bend
        // gesture. Trackpad pitch-bend is a single-finger
        // hover/swipe motion and exclusively generates
        // `.mouseMoved` events.
        bendScrollLocal = NSEvent.addLocalMonitorForEvents(
            matching: [.mouseMoved]
        ) { [weak self] event in
            self?.handlePitchBendCursorMove(event: event)
            return event
        }
        bendScrollGlobal = NSEvent.addGlobalMonitorForEvents(
            matching: [.mouseMoved]
        ) { [weak self] event in
            self?.handlePitchBendCursorMove(event: event)
        }

        // Two-finger trackpad swipe → octave step. Captures the
        // event app-wide so a swipe over the menubar icon, the
        // popover, or the floating piano panel all step octaves
        // regardless of which subview happens to be under the
        // cursor. Filtering by `eventWindowIsOurs` keeps the
        // monitor from intercepting scrolls in unrelated AppKit
        // windows (the About panel, the Aesthetic web window, etc).
        octaveScrollLocal = NSEvent.addLocalMonitorForEvents(
            matching: [.scrollWheel]
        ) { [weak self] event in
            return self?.handleOctaveScroll(event: event) ?? event
        }

        // System dark/light flips after sleep used to leave Menu Band
        // half-redrawn — the menubar icon redrawn fresh, but the
        // popover + floating panel kept stale colors. Two-pronged
        // listener: KVO on NSApp.effectiveAppearance covers the
        // canonical AppKit hand-off, and the lower-level
        // distributed notification (`AppleInterfaceThemeChanged`)
        // catches the case where the system flip happens while the
        // app is suspended (KVO can fire before our views are
        // back). Both funnel through `systemAppearanceChanged()`
        // which forces a top-to-bottom retint.
        // Belt-and-suspenders: poll the system appearance every
        // 0.6s and force a retint when it changes. KVO and the
        // distributed notification both occasionally miss flips
        // for LSUIElement (menubar) apps that don't have a
        // visible window — this guarantees the icon + popover +
        // panel catch up even if those paths drop the event.
        lastObservedDarkMode = NSApp.effectiveAppearance.bestMatch(
            from: [.aqua, .darkAqua]) == .darkAqua
        appearancePollTimer = Timer.scheduledTimer(withTimeInterval: 0.6,
                                                     repeats: true) { [weak self] _ in
            guard let self = self else { return }
            let nowDark = NSApp.effectiveAppearance.bestMatch(
                from: [.aqua, .darkAqua]) == .darkAqua
            if nowDark != self.lastObservedDarkMode {
                self.lastObservedDarkMode = nowDark
                self.systemAppearanceChanged()
            }
        }
        appearanceObservation = NSApp.observe(\.effectiveAppearance,
                                              options: [.old, .new]) { [weak self] _, _ in
            DispatchQueue.main.async { self?.systemAppearanceChanged() }
        }
        DistributedNotificationCenter.default().addObserver(
            self,
            selector: #selector(systemAppearanceChangedNotification(_:)),
            name: NSNotification.Name("AppleInterfaceThemeChangedNotification"),
            object: nil
        )
        // Sleep/wake recovery: when the system suspends, KVO +
        // distributed-notification + the polling timer can all
        // miss the theme flip that happened during sleep. Reset
        // our cached state on wake and force a retint so the
        // popover comes back in sync with the system theme.
        NSWorkspace.shared.notificationCenter.addObserver(
            self,
            selector: #selector(systemDidWake(_:)),
            name: NSWorkspace.didWakeNotification,
            object: nil
        )

        // Local key capture wiring. Routes keys to the same note logic the
        // global tap uses, with the ghost-label flash on every press so the
        // user sees the layout dynamically appear while typing.
        localCapture.onPerformanceKey = { [weak self] key, down, repeated, flags in
            guard let self else { return }
            self.menuBand.performance.enqueueInput { [weak self] in
                guard let self else { return }
                let consumed = self.menuBand.handleLocalKey(
                    keyCode: key, isDown: down, isRepeat: repeated, flags: flags)
                if consumed && down {
                    DispatchQueue.main.async { [weak self] in
                        guard let self, self.localCapture.isArmed else { return }
                        self.didPlayKeyboardInput()
                    }
                }
            }
        }
        localCapture.onPerformanceFlags = { [weak self] flags in
            self?.menuBand.morphHeldKeys(rawFlags: flags)
        }
        localCapture.onPerformanceRelease = { [weak self] in
            self?.menuBand.releaseAllHeldNotes()
        }
        localCapture.onKey = { [weak self] keyCode, isDown, isRepeat, flags in
            guard let self = self else { return false }
            // Local fallback for an exact ⌘Tab when the global Accessibility
            // tap is unavailable. On the direct build the global tap above is
            // what reliably beats the Dock's app switcher.
            if Self.isABCToggleShortcut(keyCode: keyCode, flags: flags) {
                if isDown && !isRepeat {
                    if self.trackpadFxAvailable,
                       self.pitchBendCursorPushed || self.keyboardPerformanceFocusActive {
                        self.toggleTrackpadPadMode(split: false)
                    } else {
                        self.menuBand.abcLayerEnabled.toggle()
                    }
                }
                return true
            }
            // PLAIN Tab toggles percussion and pitch bend — but only
            // mid-bend (the overlay is up) and only where the MultitouchSupport
            // tap exists. ⇧Tab bisects the pad (pitch left, drum right).
            // Other modified Tabs (⌘-Tab app switcher, ⌃-Tab, …) must pass
            // straight through, so require no command/option/control here.
            if keyCode == 48 /* kVK_Tab */, self.trackpadFxAvailable,
               (self.pitchBendCursorPushed || self.keyboardPerformanceFocusActive),
               !flags.contains(.command), !flags.contains(.option),
               !flags.contains(.control) {
                if isDown && !isRepeat {
                    self.toggleTrackpadPadMode(split: flags.contains(.shift))
                }
                return true
            }
            // Escape disarms capture explicitly. Useful when the user
            // wants to release focus without clicking another app. Also
            // the explicit exit for latched pitch-bend mode.
            if isDown && keyCode == 53 /* kVK_Escape */ {
#if !MAC_APP_STORE
                // In record mode, Escape DUMPS the take to the Desktop and
                // leaves capture armed — so the keyboard keeps playing after.
                // Only unfocus when NOT in record mode.
                if self.recordModeActive {
                    self.stopRecordingAndSave()
                    self.localCapture.arm() // Escape closed the fast input gate; recording keeps focus.
                    return true
                }
#endif
                debugLog("focus exit via Escape action in capture")
                self.exitPerformanceFocusFromEscape()
                return true
            }
            let slashAction = Self.trackDrumSlashAction(
                keyCode: keyCode, flags: flags
            )
            if let slashAction,
               self.trackpadPadMode == .skin || self.trackpadPadMode == .fx,
               (self.pitchBendCursorPushed || self.keyboardPerformanceFocusActive) {
                if isDown && !isRepeat {
                    switch slashAction {
                    // Routed by what's on screen: circles when the
                    // TrackDrum surface is up, ToneTrials otherwise.
                    case .trainer: self.handleTrainerSlash()
                    case .scales: self.startScaleTracks()
                    }
                }
                return true
            }
            if let rateDelta = Self.trackDrumRateDelta(keyCode: keyCode, flags: flags),
               self.trackpadPadMode == .skin, self.polyrhythmTrainer.isActive {
                if isDown && !isRepeat { self.changePolyrhythmRate(by: rateDelta) }
                return true
            }
            if let rateDelta = Self.trackDrumRateDelta(keyCode: keyCode, flags: flags),
               self.trackpadPadMode == .fx, self.toneTrials.isActive {
                if isDown && !isRepeat {
                    self.stepToneTrial(by: rateDelta > 0 ? 1 : -1)
                }
                return true
            }
            if let entryDigit = Self.trackDrumEntryDigit(keyCode: keyCode, flags: flags),
               self.trackpadPadMode == .skin, self.polyrhythmTrainer.isActive {
                if isDown && !isRepeat { self.handlePolyrhythmDigit(entryDigit) }
                return true
            }
            if isDown && MenuBandShortcutPreferences.layoutShortcut.matches(
                keyCode: UInt32(keyCode),
                modifiers: MenuBandShortcut.carbonModifiers(from: flags)
            ) {
                self.toggleKeyboardLayoutShortcut()
                return true
            }
            if isDown && MenuBandShortcut.defaultPercussionToggle.matches(
                keyCode: UInt32(keyCode),
                modifiers: MenuBandShortcut.carbonModifiers(from: flags)
            ) {
                self.togglePercussionSplitFromShortcut()
                return true
            }
            // [v1 cutoff] Spacebar no longer toggles a metronome (removed);
            // it falls through to the normal note/key path.
            // Arrow keys always step the GM program — the chooser
            // grid lives in the floating panel that pairs with the
            // popover, so when either is open the user expects ←/→/
            // ↑/↓ to drive the bee-vision center. Each press both
            // commits the new program AND auditions a preview note
            // so the user hears the new voice without manually
            // pressing a piano key.
            // Arrow keys are unmapped — they pass through to the
            // focused app like any other navigation key. The
            // keyboard easter egg for stepping instruments has
            // been retired (use the on-screen ArrowKeysIndicator
            // chevrons in the floating panel for mouse-driven
            // stepping).
            let consumed = self.menuBand.handleLocalKey(
                keyCode: keyCode, isDown: isDown, isRepeat: isRepeat, flags: flags
            )
            if consumed && isDown { self.didPlayKeyboardInput() }
            return consumed
        }
        localCapture.isOwnStatusItemPress = { [weak self] in
            guard let self, let window = self.statusItem.button?.window else { return false }
            return NSEvent.pressedMouseButtons & 1 != 0
                && window.frame.contains(NSEvent.mouseLocation)
        }
        localCapture.isPointerLockedForPerformance = { [weak self] in
            guard let self else { return false }
            return self.keyboardPerformanceFocusActive
                && self.pitchBendCursorLocked && self.pitchBendSystemCursorHidden
        }
        localCapture.captureContext = { [weak self] in
            self.map { "padMode=\($0.trackpadPadMode)" } ?? ""
        }
        localCapture.onCaptureEnd = { [weak self] reason in
            self?.menuBand.setKeyboardPerformanceActive(false)
            // Focus lost (user clicked another app). Drop the ghost and
            // any held notes so we don't leave anything hanging. Only the
            // explicit keyboard-performance focus owns the stop cue; a
            // mouse-opened popover must dismiss without a red flash.
            if reason == .resignedKey,
               self?.keyboardPerformanceFocusActive == true {
                self?.playPerformanceFocusExitFeedback()
            }
            self?.finishLocalCapture(reason: reason)
        }
        localCapture.onTrackpadTouchActiveChanged = { [weak self] active in
            self?.setTrackpadTouchActive(active)
        }
        localCapture.onTrackpadPhysicalClick = { [weak self] clicked in
            self?.handleTrackpadPhysicalClick(clicked)
        }
        #if MAC_APP_STORE
        localCapture.onTrackpadFrame = { [weak self] contacts, timestamp, callbackTime in
            guard self?.trackpadPluginConnected != true else { return }
            self?.handleTrackpadFrame(contacts, timestamp: timestamp,
                                      callbackTime: callbackTime)
        }
        #endif

        // Bluetooth game controller. The Menu button toggles the popover
        // (showPopover already closes it when shown). The gamepad config UI
        // now lives in the full-screen Keymap overlay and self-refreshes off
        // the GameController connect/disconnect notifications, so no popover
        // callback is needed here.
        gamepad.onTogglePopover = { [weak self] in self?.showPopover() }
        gamepad.start()

        // Pre-instance the popover VC + force its view to load now so the
        // first click pops it instantly. The actual NSPanel host is
        // built lazily in `showPopover()` (panel position depends on
        // the floating piano panel's frame, which only exists once the
        // status item is on screen).
        installPopoverVC()

        // Language change → rebuild the popover with the new translations.
        // Cheaper than walking every label with a setter, and means future
        // strings just have to live in `Localization.tables` to participate.
        NotificationCenter.default.addObserver(
            forName: Localization.didChange,
            object: nil, queue: .main
        ) { [weak self] _ in
            self?.rebuildPopoverForLanguageChange()
        }
        // `queue: nil` on purpose — the teardown must finish BEFORE the
        // notice window exists. Hopping through the main OperationQueue
        // would let the panel appear while quiet focus still owns the
        // keyboard, and its local key monitor would swallow the Escape
        // and Return meant for the notice. Posters are all on main.
        NotificationCenter.default.addObserver(
            forName: .menuBandMicPermissionAlertWillShow,
            object: nil, queue: nil
        ) { [weak self] _ in
            self?.prepareForModalAlert()
        }

        startFitNegotiation()
        startShiftStateMonitors()
        startChordMorphMonitors()
        startQuietFocusTapMonitor()
        startVisualizerAnimation()

        // Retint the running app's icon (About panel + Dock) to the
        // user's accent color. Sets NSApp.applicationIconImage rather
        // than mutating the bundle on disk — writing FinderInfo xattrs
        // to the bundle invalidated the signature and SIGKILLed the
        // process on lazy code-page loads (notably during PDF drag).
        // Refreshed whenever the accent changes.
        IconTinter.applyTintedIcon()
        NotificationCenter.default.addObserver(
            forName: NSColor.systemColorsDidChangeNotification,
            object: nil, queue: .main
        ) { _ in
            IconTinter.applyTintedIcon()
        }

        // `--focus-on-launch` is set by MenuBandLauncher when it
        // wakes MenuBand from a double-tap ⌘⌘. The shortcut should
        // not just launch the app — it should land in the same
        // popover-open + focus-armed state the in-process double-tap
        // handler produces. Fire that handler once the run loop has
        // settled (the status item button isn't positioned yet inside
        // applicationDidFinishLaunching, so showPopover bails without
        // the deferred dispatch).
        if CommandLine.arguments.contains("--focus-on-launch") {
            debugLog("--focus-on-launch flag detected; arming focus after run-loop settles")
            DispatchQueue.main.asyncAfter(deadline: .now() + 0.4) { [weak self] in
                self?.toggleQuietFocusFromCommandTap()
            }
        }
        #if MAC_APP_STORE
        // Wait for the status item to acquire its screen position before the
        // first presentation. Reopening later uses the same idempotent action.
        DispatchQueue.main.asyncAfter(deadline: .now() + 0.4) { [weak self] in
            self?.openMainWindow(nil)
        }
        // Release-QA hook for the separately distributed input bridge. It
        // exercises the real in-app Tracktramp renderer without adding a
        // standalone TrackDrum surface.
        if CommandLine.arguments.contains("--trackpad-plugin-preview") {
            DispatchQueue.main.asyncAfter(deadline: .now() + 0.6) { [weak self] in
                guard let self else { return }
                self.activateDefaultTrackpadDrum()
                let now = CACurrentMediaTime()
                self.handleTrackpadFrame([
                    TrackpadContact(
                        identifier: 1,
                        point: CGPoint(x: 0.28, y: 0.32),
                        state: 3
                    ),
                    TrackpadContact(
                        identifier: 2,
                        point: CGPoint(x: 0.68, y: 0.66),
                        state: 3
                    ),
                ], timestamp: now, callbackTime: now)
                DispatchQueue.main.asyncAfter(deadline: .now() + 0.22) { [weak self] in
                    let endedAt = CACurrentMediaTime()
                    self?.handleTrackpadFrame(
                        [], timestamp: endedAt, callbackTime: endedAt
                    )
                }
            }
        }
        #endif
    }

    // MARK: - Popover lifecycle

    @objc private func openMainWindow(_ sender: Any?) {
        NSApp.activate(ignoringOtherApps: true)
        if isPopoverPanelShown {
            popoverPanel?.makeKeyAndOrderFront(nil)
        } else {
            showPopover()
        }
    }

    /// A Finder double-click or `open -a "Menu Band"` while we're already up
    /// arrives as a reopen, in every build — the direct-download app is an
    /// accessory with no Dock tile, so without this the click did nothing
    /// visible and looked like the app had failed to launch.
    func applicationShouldHandleReopen(_ sender: NSApplication, hasVisibleWindows flag: Bool) -> Bool {
        DispatchQueue.main.async { [weak self] in self?.openMainWindow(nil) }
        return false
    }

    #if MAC_APP_STORE
    private func installStoreMenus() {
        let menu = NSMenu()
        let appItem = NSMenuItem()
        let appMenu = NSMenu(title: "Menu Band")
        appMenu.addItem(withTitle: "Quit Menu Band", action: #selector(NSApplication.terminate(_:)), keyEquivalent: "q")
        appItem.submenu = appMenu
        menu.addItem(appItem)

        let windowItem = NSMenuItem()
        let windowMenu = NSMenu(title: "Window")
        windowMenu.autoenablesItems = false
        let open = NSMenuItem(title: "Open Menu Band", action: #selector(openMainWindow(_:)), keyEquivalent: "")
        open.target = self
        windowMenu.addItem(open)
        let close = NSMenuItem(title: "Close Menu Band", action: #selector(closeMainWindow(_:)), keyEquivalent: "w")
        close.target = self
        windowMenu.addItem(close)
        windowItem.submenu = windowMenu
        menu.addItem(windowItem)
        NSApp.mainMenu = menu
        NSApp.windowsMenu = windowMenu
    }

    @objc private func closeMainWindow(_ sender: Any?) {
        closePopover()
    }

    func applicationShouldTerminateAfterLastWindowClosed(_ sender: NSApplication) -> Bool { false }

    func applicationDockMenu(_ sender: NSApplication) -> NSMenu? {
        let menu = NSMenu()
        let open = NSMenuItem(title: "Open Menu Band", action: #selector(openMainWindow(_:)), keyEquivalent: "")
        open.target = self
        menu.addItem(open)
        return menu
    }
    #endif

    /// Build a fresh `MenuBandPopoverViewController`, hand it our callbacks,
    /// and install it as the popover's content. Called once at launch and
    /// again whenever the language flips so every label rebuilds against
    /// the new translation table without us having to track each one.
    private func installPopoverVC() {
        let vc = MenuBandPopoverViewController()
        vc.menuBand = menuBand
        vc.onFocusShortcutChange = { [weak self] shortcut in
            self?.applyFocusShortcut(shortcut) ?? false
        }
        vc.onFocusShortcutRecordingChanged = { [weak self] isRecording in
            self?.setShortcutRecording(isRecording)
        }
        vc.onPlayPaletteToggle = { [weak self] in
            self?.togglePianoWaveformFromCommand()
        }
        vc.onPlayPaletteShortcutChange = { [weak self] shortcut in
            self?.applyPlayPaletteShortcut(shortcut) ?? false
        }
        vc.onPlayPaletteShortcutRecordingChanged = { [weak self] isRecording in
            self?.setShortcutRecording(isRecording)
        }
        vc.isPlayPaletteShown = { [weak self] in
            self?.pianoWaveformWindowDelegate.isShown ?? false
        }
#if !MAC_APP_STORE
        vc.onJukeToggle = { [weak self] in
            guard let self else { return }
            if self.isPopoverPanelShown { self.closePopover() }
            self.juke.toggle()
        }
#endif
        // Click on the mini visualizer strip → hide the popover
        // (without dismissing the floating panel — `closePopover`'s
        // default tears down both) and transition the floating
        // panel into Esteban's full-screen liquid expanded view.
        vc.onMiniVisualizerExpand = { [weak self] in
            guard let self = self else { return }
            if self.isPopoverPanelShown {
                self.closePopover(dismissFloatingPanel: false)
            }
            self.showExpandedKeymap()
        }
        // Click the cluster's LED scope → the whole screen becomes that scope.
        // The popover goes with it: the visualizer is meant to be the only
        // thing on screen, and it plays from the keyboard once it's up.
        vc.onOpenVisualizer = { [weak self] in
            guard let self = self else { return }
            if self.isPopoverPanelShown {
                self.closePopover()
            }
            self.visualizerOverlay.show()
        }
        popoverVC = vc
        _ = vc.view
    }

    /// Swap the popover's content for a freshly-built VC so every string
    /// re-reads from the current locale. Preserves whether the popover was
    /// open — re-shows it relative to the status item if so.
    private func rebuildPopoverForLanguageChange() {
        let wasShown = isPopoverPanelShown
        if wasShown { closePopover() }
        installPopoverVC()
        popoverVC?.syncFromController()
        if wasShown { showPopover() }
    }

    /// Release every surface that could trap the user behind a notice.
    ///
    /// A permission failure is raised from the middle of play, which is
    /// exactly when Menu Band owns the most of the machine: quiet focus
    /// has the keyboard through the invisible capture panel, the click
    /// shield is swallowing physical clicks, the pointer is hidden and
    /// disassociated, and the visualizer may be covering the screen at
    /// `.screenSaver`. Leave any of that standing and the notice becomes
    /// unreachable — the app reads as crashed and permanently focused.
    /// So hand the machine back FIRST, then let the notice appear.
    private func prepareForModalAlert() {
        // Clear this BEFORE ending the bend: active percussion focus retains
        // the click shields and cursor lock between notes.
        keyboardPerformanceFocusActive = false
        localCapture.keepsCaptureArmedOnResign = false
        localCapture.disarm(reason: .resignedKey)
        endPitchBendSession()
        if visualizerOverlay.isShown {
            visualizerOverlay.dismiss()
        }
        if isPopoverPanelShown {
            closePopover()
        }
        pianoWaveformWindowDelegate.dismiss(reason: .programmatic)
        #if !MAC_APP_STORE
        stopTrackpadPercussionSystemClickShield()
        stopTrackpadPercussionLocalClickShield()
        #endif
        stopFocusCursorWatchdog()
        unlockSystemCursorIfNeeded()
        showSystemCursorIfNeeded()
        CGAssociateMouseAndMouseCursorPosition(1)
        finishPianoWaveformKeyboardFocus()
        appBeforeFocusCapture = nil
        if menuBand.typeMode {
            menuBand.disableTypeModeForFocusCapture()
        }
    }

    // MARK: - Global shortcuts

    private func registerTypeModeHotkey() {
        let hotkey = GlobalHotkey(
            signature: OSType(0x4E544B59),  // 'NTKY'
            id: 1
        ) { [weak self] in
            self?.menuBand.toggleTypeMode()
        }
        let shortcut = MenuBandShortcut.typeMode
        if hotkey.register(keyCode: shortcut.keyCode, modifiers: shortcut.modifiers) {
            typeModeHotkey = hotkey
        }
    }

    private func registerLayoutToggleHotkey() {
        let hotkey = GlobalHotkey(
            signature: OSType(0x4D424C54),  // 'MBLT'
            id: 1
        ) { [weak self] in
            self?.toggleKeyboardLayoutShortcut()
        }
        let shortcut = MenuBandShortcutPreferences.layoutShortcut
        if hotkey.register(
            keyCode: shortcut.keyCode,
            modifiers: shortcut.modifiers
        ) {
            layoutToggleHotkey = hotkey
        }
    }

    /// ⌘⌃⌥R: start a take; press again to stop and drop it on the Desktop.
    private func registerTapeRecordHotkey() {
        let hotkey = GlobalHotkey(
            signature: OSType(0x4D425243),  // 'MBRC'
            id: 1
        ) { [weak self] in
            guard let self else { return }
            if self.menuBand.tape.state == .recording {
                NSLog("MenuBand: ⌘⌥R — stop + drop")
                self.menuBand.stopTape()
                self.dropTapeOnDesktop()
            } else {
                // Focused recording mode: take performance focus first (which
                // also unmutes the monitor), then roll.
                NSLog("MenuBand: ⌘⌥R — focus + record")
                if !self.keyboardPerformanceFocusActive {
                    self.beginFocusCaptureFromShortcut(keepPopoverOpen: true, reason: .recordingAction)
                }
                self.menuBand.toggleTapeRecording()
            }
            self.updateIcon()
        }
        let shortcut = MenuBandShortcut.defaultTapeRecord
        // Inside focus the capture panel owns the keys: route the same
        // shortcut through it so a second ⌘⌥R stops the take instead of
        // tripping the focus gesture.
        localCapture.recordShortcut = shortcut
        localCapture.onRecordShortcut = { [weak self] in
            guard let self else { return }
            if self.menuBand.tape.state == .recording {
                NSLog("MenuBand: ⌘⌥R (in focus) — stop + drop")
                self.menuBand.stopTape()
                self.dropTapeOnDesktop()
            } else {
                NSLog("MenuBand: ⌘⌥R (in focus) — record")
                self.menuBand.toggleTapeRecording()
            }
            self.updateIcon()
        }
        if hotkey.register(keyCode: shortcut.keyCode, modifiers: shortcut.modifiers) {
            tapeRecordHotkey = hotkey
            NSLog("MenuBand: ⌘⌥R bound to focus + record")
        } else {
            NSLog("MenuBand: could not bind ⌘⌥R")
        }
    }

    private var interfaceResetHotkey: GlobalHotkey?
    /// ⌘⌥⇧R: Reset Interface, same as the headset menu item.
    private func registerInterfaceResetHotkey() {
        let hotkey = GlobalHotkey(
            signature: OSType(0x4D425249),  // 'MBRI'
            id: 1
        ) { [weak self] in
            NSLog("MenuBand: ⌘⌥⇧R — interface reset")
            self?.menuBand.resetAudioInterface()
        }
        let shortcut = MenuBandShortcut.defaultInterfaceReset
        if hotkey.register(keyCode: shortcut.keyCode, modifiers: shortcut.modifiers) {
            interfaceResetHotkey = hotkey
            NSLog("MenuBand: ⌘⌥⇧R bound to interface reset")
        }
    }

    private func registerPercussionToggleHotkey() {
        let hotkey = GlobalHotkey(
            signature: OSType(0x4D425052),  // 'MBPR'
            id: 1
        ) { [weak self] in
            self?.togglePercussionSplitFromShortcut()
        }
        let shortcut = MenuBandShortcut.defaultPercussionToggle
        if hotkey.register(keyCode: shortcut.keyCode, modifiers: shortcut.modifiers) {
            percussionToggleHotkey = hotkey
        }
    }

    /// Bind ⌘⌃⌥` to voice squawk as push-to-talk — hold to listen, release
    /// to finalize + inject — but only while the Advanced flag is on.
    /// Idempotent; safe to call after the checkbox flips.
    func registerSquawkHotkey() {
        guard MenuBandSquawk.isEnabled else { return }
        guard squawkHotkey == nil else { return }
        let hotkey = GlobalHotkey(
            signature: OSType(0x4D444354),  // 'MDCT'
            id: 1,
            onTrigger: { [weak self] in self?.squawk.start() },
            onRelease: { [weak self] in self?.squawk.stop() }
        )
        let shortcut = MenuBandShortcut.squawk
        if hotkey.register(keyCode: shortcut.keyCode, modifiers: shortcut.modifiers) {
            squawkHotkey = hotkey
        }
        registerSquawkSlashHotkeys()
    }

    /// ⌥⌘/ (and ⌥⌘?, the same key with ⇧) starts listening; Escape (or the
    /// same key again) ends the take and inserts it. Never hold-to-talk: both
    /// hands stay free to play while speaking.
    private func registerSquawkSlashHotkeys() {
        guard squawkSlashHotkeys.isEmpty else { return }
        let slash = MenuBandShortcut.squawkSlash
        for (id, extra) in [(UInt32(2), UInt32(0)), (UInt32(3), UInt32(shiftKey))] {
            let hotkey = GlobalHotkey(
                signature: OSType(0x4D444354),  // 'MDCT'
                id: id,
                onTrigger: { [weak self] in self?.squawk.toggle() }
            )
            if hotkey.register(keyCode: slash.keyCode, modifiers: slash.modifiers | extra) {
                squawkSlashHotkeys.append(hotkey)
            } else {
                NSLog("MenuBand: could not bind ⌥⌘/ (id \(id))")
            }
        }
    }

    /// Claim Escape and Return while listening, so neither reaches the app
    /// in front (in a terminal harness Escape would interrupt the agent).
    /// Escape (or ⌥⌘/ again) ends the take and leaves the text in the
    /// prompt; Return ends it and sends it.
    private func registerSquawkEscapeHotkey() {
        if squawkEscapeHotkey == nil {
            let hotkey = GlobalHotkey(
                signature: OSType(0x4D444354),  // 'MDCT'
                id: 4,
                onTrigger: { [weak self] in self?.squawk.stop() }
            )
            if hotkey.register(keyCode: UInt32(kVK_Escape), modifiers: 0) {
                squawkEscapeHotkey = hotkey
            } else {
                NSLog("MenuBand: could not claim Escape for squawk")
            }
        }
        if squawkReturnHotkey == nil {
            let hotkey = GlobalHotkey(
                signature: OSType(0x4D444354),  // 'MDCT'
                id: 5,
                onTrigger: { [weak self] in
                    self?.squawkSubmit = true
                    self?.squawk.stop()
                }
            )
            if hotkey.register(keyCode: UInt32(kVK_Return), modifiers: 0) {
                squawkReturnHotkey = hotkey
            } else {
                NSLog("MenuBand: could not claim Return for squawk")
            }
        }
    }

    /// Tear the squawk hotkey down (stops any in-flight listening) when
    /// the Advanced flag is switched off.
    func unregisterSquawkHotkey() {
        squawk.stop()
        squawkHotkey?.unregister()
        squawkHotkey = nil
        squawkSlashHotkeys.forEach { $0.unregister() }
        squawkSlashHotkeys = []
        squawkEscapeHotkey?.unregister()
        squawkEscapeHotkey = nil
        squawkReturnHotkey?.unregister()
        squawkReturnHotkey = nil
    }

    /// React to the About-window checkbox: arm or disarm the ⌘⌃⌥` hotkey to
    /// match the freshly-written flag.
    @objc private func handleSquawkEnabledToggled(_ note: Notification) {
        if MenuBandSquawk.isEnabled {
            registerSquawkHotkey()
        } else {
            unregisterSquawkHotkey()
        }
    }

    /// A UI affordance (popover MIC cell) asked to start/stop squawk.
    @objc private func handleSquawkToggleRequested(_ note: Notification) {
        guard MenuBandSquawk.isEnabled else { return }
        squawk.toggle()
    }

    private func togglePercussionSplitFromShortcut() {
        menuBand.togglePercussionSplit()
        // Audible cue so the toggle lands without looking at the menubar.
        menuBand.playPercussionToggleCue(on: menuBand.percussionSplit)
    }

    @discardableResult
    private func registerPianoWaveformHotkey(_ shortcut: MenuBandShortcut) -> Bool {
        let hotkey = GlobalHotkey(
            signature: OSType(0x4D425050),  // 'MBPP'
            id: 1
        ) { [weak self] in
            self?.togglePianoWaveformFromShortcut()
        }
        guard hotkey.register(keyCode: shortcut.keyCode, modifiers: shortcut.modifiers) else {
            return false
        }
        pianoWaveformHotkey = hotkey
        return true
    }

    @discardableResult
    private func registerFocusCaptureHotkey(_ shortcut: MenuBandShortcut) -> Bool {
        let hotkey = GlobalHotkey(
            signature: OSType(0x4D42464B),  // 'MBFK'
            id: 1
        ) { [weak self] in
            self?.toggleFocusCaptureFromShortcut()
        }
        guard hotkey.register(keyCode: shortcut.keyCode, modifiers: shortcut.modifiers) else {
            return false
        }
        focusCaptureHotkey = hotkey
        return true
    }

    @discardableResult
    private func registerExitFocusHotkey(_ shortcut: MenuBandShortcut) -> Bool {
        let hotkey = GlobalHotkey(
            signature: OSType(0x4D425846),  // 'MBXF'
            id: 1
        ) { [weak self] in
            self?.exitPianoFocusFromShortcut()
        }
        guard hotkey.register(keyCode: shortcut.keyCode, modifiers: shortcut.modifiers) else {
            return false
        }
        exitFocusHotkey = hotkey
        localCapture.cancelShortcut = shortcut
        return true
    }

    private func shortcutConflictsWithAssignedRole(
        _ shortcut: MenuBandShortcut,
        excluding current: MenuBandShortcut
    ) -> Bool {
        [
            MenuBandShortcutPreferences.focusShortcut,
            MenuBandShortcutPreferences.playPaletteShortcut,
            MenuBandShortcutPreferences.exitFocusShortcut,
            MenuBandShortcutPreferences.layoutShortcut
        ].contains { $0 != current && $0 == shortcut }
    }

    private func applyFocusShortcut(_ shortcut: MenuBandShortcut) -> Bool {
        guard shortcut.isValidForRecording,
              !shortcut.isReservedForTypeMode,
              !shortcutConflictsWithAssignedRole(shortcut, excluding: MenuBandShortcutPreferences.focusShortcut) else {
            return false
        }
        let previous = MenuBandShortcutPreferences.focusShortcut
        focusCaptureHotkey?.unregister()
        focusCaptureHotkey = nil
        guard registerFocusCaptureHotkey(shortcut) else {
            _ = registerFocusCaptureHotkey(previous)
            return false
        }
        MenuBandShortcutPreferences.focusShortcut = shortcut
        return true
    }

    private func applyPlayPaletteShortcut(_ shortcut: MenuBandShortcut) -> Bool {
        guard shortcut.isValidForRecording,
              !shortcut.isReservedForTypeMode,
              !shortcutConflictsWithAssignedRole(shortcut, excluding: MenuBandShortcutPreferences.playPaletteShortcut) else {
            return false
        }
        let previous = MenuBandShortcutPreferences.playPaletteShortcut
        pianoWaveformHotkey?.unregister()
        pianoWaveformHotkey = nil
        guard registerPianoWaveformHotkey(shortcut) else {
            _ = registerPianoWaveformHotkey(previous)
            return false
        }
        MenuBandShortcutPreferences.playPaletteShortcut = shortcut
        return true
    }

    private func setShortcutRecording(_ isRecording: Bool) {
        if isRecording {
            typeModeHotkey?.unregister()
            typeModeHotkey = nil
            focusCaptureHotkey?.unregister()
            focusCaptureHotkey = nil
            pianoWaveformHotkey?.unregister()
            pianoWaveformHotkey = nil
            exitFocusHotkey?.unregister()
            exitFocusHotkey = nil
            layoutToggleHotkey?.unregister()
            layoutToggleHotkey = nil
        } else {
            if typeModeHotkey == nil { registerTypeModeHotkey() }
            if focusCaptureHotkey == nil {
                _ = registerFocusCaptureHotkey(MenuBandShortcutPreferences.focusShortcut)
            }
            if pianoWaveformHotkey == nil {
                _ = registerPianoWaveformHotkey(MenuBandShortcutPreferences.playPaletteShortcut)
            }
            if exitFocusHotkey == nil {
                _ = registerExitFocusHotkey(MenuBandShortcutPreferences.exitFocusShortcut)
            }
            if layoutToggleHotkey == nil { registerLayoutToggleHotkey() }
        }
    }

    private func togglePianoWaveformFromShortcut() {
        if pianoWaveformWindowDelegate.isShown {
            pianoWaveformWindowDelegate.toggleFromShortcut()
            updatePianoWaveformWindowSuppression()
            return
        }
        beginPianoWaveformPresentation()
        pianoWaveformWindowDelegate.toggleFromShortcut()
        updatePianoWaveformWindowSuppression()
    }

    private func togglePianoWaveformFromCommand() {
        let appToRestore = appBeforePopover
        beginPianoWaveformPresentation()
        appBeforePopover = nil
        pianoWaveformWindowDelegate.showFromCommand(restoringTo: appToRestore)
        updatePianoWaveformWindowSuppression()
    }

    private func beginPianoWaveformPresentation() {
        closePopover()
        if localCapture.isArmed {
            localCapture.disarm(reason: .resignedKey)
        }
        if menuBand.typeMode {
            menuBand.disableTypeModeForFocusCapture()
        }
        updatePianoWaveformWindowSuppression()
    }

    /// KeyMap is an ordinary mouse-driven screen. Entering it releases the
    /// focused drum wall and cursor lock, while reserving TrackDrum's global
    /// four-corner gesture until KeyMap closes. Held notes may still opt into
    /// the original continuous pitch/space/echo surface below.
    private func showExpandedKeymap(
        restoringTo previousApp: NSRunningApplication? = nil
    ) {
        MenuBandUpdater.dismissNotice()
        if pitchBendModeLatched || pitchBendCursorLocked
            || pitchBendCursorPushed {
            endPitchBendSession()
        }
        #if !MAC_APP_STORE
        stopTrackpadPercussionSystemClickShield()
        stopTrackpadPercussionLocalClickShield()
        showSystemCursorIfNeeded()
        CGAssociateMouseAndMouseCursorPosition(1)
        setTrackpadFighterSuppressed(true)
        #endif
        pianoWaveformWindowDelegate.showExpandedForPopover(
            restoringTo: previousApp
        )
        // KeyMap starts with ordinary pointing and melodic FX. Its first Tab
        // hands that surface to TrackDrum, even before a note opens the slider.
        trackpadPadMode = .fx
    }

    private func toggleFocusCaptureFromShortcut() {
        SessionDiagnostics.shared.record(.focusRequested, reason: .shortcut)
        // Focus is separate from show/hide: K brings the expanded piano
        // forward and leaves it ready for keyboard play. E exits focus.
        let popoverWasOpen = isPopoverPanelShown
        closePopover()
        if menuBand.typeMode {
            menuBand.disableTypeModeForFocusCapture()
        }
        if popoverWasOpen {
            DispatchQueue.main.async { [weak self] in
                self?.showExpandedKeymap()
            }
        } else {
            showExpandedKeymap()
        }
    }

    /// Alternating-⌘ tap toggle: arm/disarm keyboard play WITHOUT bringing
    /// up the expanded piano overlay (that's what ⌃⌥⌘K does). Just
    /// readies the menubar instrument for typing, with a little chime
    /// so the silent focus change is felt.
    private func toggleQuietFocusFromCommandTap() {
        SessionDiagnostics.shared.record(.focusRequested, reason: .commandGesture)
        // The alternating ⌘ triple is FOCUS-ONLY now: it arms (or re-arms) quiet
        // focus and is inert once already focused — unfocusing is Esc's job
        // (see the localCapture Esc handler). Keeps the gesture a pure
        // "bring me into play" action that can't accidentally drop focus.
        guard !localCapture.isArmed else { return }
        // Arm focus capture WITHOUT touching the popover — the red glow +
        // rising bell are the "it landed" cue. keepPopoverOpen:true leaves an
        // already-open popover as-is rather than closing it.
        beginFocusCaptureFromShortcut(keepPopoverOpen: true, reason: .commandGesture)
        FocusFlashOverlay.shared.flash(rising: false)
        menuBand.playFocusCue(rising: true)
    }

    private func exitPianoFocusFromShortcut() {
        SessionDiagnostics.shared.record(.focusExitRequested, reason: .shortcut)
        if localCapture.isArmed {
            localCapture.disarm(reason: .cancelled)
            return
        }
        finishPianoWaveformKeyboardFocus()
    }

    /// Legacy focus-capture path — preserved as a stub so the
    /// existing keyboard-performance focus callers keep
    /// compiling. The shortcut itself was repurposed above.
    private func _unusedLegacyFocusCapture() {
        if pianoWaveformWindowDelegate.isKeyboardFocused {
            finishPianoWaveformKeyboardFocus()
            return
        }
        if localCapture.isArmed, keyboardPerformanceFocusActive {
            localCapture.disarm(reason: .cancelled)
            return
        }
        beginFocusCaptureFromShortcut()
    }

    private func beginFocusCaptureFromShortcut(keepPopoverOpen: Bool = false,
                                               reason: SessionDiagnostics.Reason = .shortcut) {
        SessionDiagnostics.shared.record(.focusRequested, reason: reason)
        let frontmost = NSWorkspace.shared.frontmostApplication
        if frontmost?.bundleIdentifier == Bundle.main.bundleIdentifier {
            appBeforeFocusCapture = nil
        } else {
            appBeforeFocusCapture = frontmost
        }
        if !keepPopoverOpen {
            closePopover()
        }
        if menuBand.typeMode {
            menuBand.disableTypeModeForFocusCapture()
        }
        keyboardPerformanceFocusActive = true
        #if !MAC_APP_STORE
        // Install the global click shield before activating our key-capture
        // panel. Its synchronous readiness handshake prevents the first
        // physical trackpad click from leaking through to Show Desktop.
        if trackpadFxAvailable {
            _ = startTrackpadPercussionSystemClickShield()
        }
        #endif
        localCapture.arm()
        enterFullPerformanceFocus()
    }

    /// The pointer-owning half of focus: the TrackDrum (or local slide) skin,
    /// plus the hidden, pinned cursor that says Menu Band has the surface.
    /// Split out because focus has two doors — the ⌘⌘ gesture above, and the
    /// first mapped physical key promoting a mouse audition (see the
    /// `localCapture.onKey` handler). Both need the whole thing; the key path
    /// used to flip `keyboardPerformanceFocusActive` alone and leave the
    /// trackpad dead.
    ///
    /// Assumes `localCapture` is already armed — the shortcut path installs
    /// its click shield before arming for the readiness handshake, and every
    /// other shield here is idempotent.
    private func enterFullPerformanceFocus() {
        if trackpadPadMode == .mouse {
            endPitchBendSession()
            unlockSystemCursorIfNeeded()
            showSystemCursorIfNeeded()
            startFocusCursorWatchdog()
            updateIcon()
            return
        }
        #if MAC_APP_STORE
        // Command-Command is the explicit trackpad-performance gesture. If
        // TrackDrum is available, always arm it here even when a previous Tab
        // choice persisted local slide. Pointer movement can still hand this
        // same focused session straight back to local slide.
        focusedInputMode = Self.commandFocusInputMode(
            trackDrumConnected: trackpadPluginConnected
        )
        if focusedInputMode == .trackDrum {
            if trackpadPluginConnected {
                // Once installed, TrackDrum owns the focused trackpad by
                // default. Its surface remains hidden until the first touch.
                activateDefaultTrackpadDrum()
            } else {
                showTrackDrumInstallPrompt()
            }
        } else {
            prepareFocusedLocalFXIdle()
        }
        #else
        // Direct builds have the in-process MultitouchSupport TrackDrum, so
        // Command focus should enter its skin immediately. Starting in the
        // mouse-FX idle state left the realtime audio lane off and let the FX
        // release timer restore the cursor, which made the focus watchdog
        // cancel the session before the first strike.
        activateDefaultTrackpadDrum()
        // …then, if the player had tabbed into the pitch slider last time,
        // hand the armed session straight over to it — the same flip Tab
        // performs, minus the chime. Entering through the drum first keeps
        // the realtime lane / session arming on the one proven path.
        if UserDefaults.standard.string(forKey: Self.focusedInputModeDefaultsKey)
            == FocusedInputMode.localFX.rawValue {
            restoreFocusedPitchSlider()
        }
        #endif
        // KeyMap's FX page keeps the pointer usable while notes are held.
        // Explicit percussion focus owns it until Tab or Escape releases it.
        if Self.shouldKeepKeymapPointerLive(keymapShown: pianoWaveformWindowDelegate.isShown,
                                          mode: trackpadPadMode) {
            unlockSystemCursorIfNeeded()
            showSystemCursorIfNeeded()
        } else {
            hideSystemCursorIfNeeded()
            lockSystemCursorIfNeeded()
        }
        startFocusCursorWatchdog()
        updateIcon()
        updatePianoWaveformWindow()
    }

    private func finishLocalCapture(reason: LocalKeyCapture.EndReason) {
        stopFocusCursorWatchdog()
        unlockSystemCursorIfNeeded()
        showSystemCursorIfNeeded()
        debugLog("local capture ended: \(reason)")
        let shouldRestoreFocus = keyboardPerformanceFocusActive && reason == .cancelled
        keyboardPerformanceFocusActive = false
        localCapture.keepsCaptureArmedOnResign = false
        #if MAC_APP_STORE
        trackDrumInstallPromptActive = false
        #endif
        pitchBendOverlay?.dismiss()
        // Menu Band lost key focus → exit latched pitch mode too.
        if pitchBendModeLatched { endPitchBendSession() }
        menuBand.releaseAllHeldNotes()
        ghostUntil = 0
        ghostRefreshTimer?.invalidate()
        ghostRefreshTimer = nil
        updateIcon()
        updatePianoWaveformWindow()
        if shouldRestoreFocus {
            restorePreviousAppFocus()
        }
        appBeforeFocusCapture = nil
    }

    private func restorePreviousAppFocus() {
        SessionDiagnostics.shared.record(.focusRestoreRequested, reason: .observed)
        guard let app = appBeforeFocusCapture,
              !app.isTerminated,
              app.bundleIdentifier != Bundle.main.bundleIdentifier else { return }
        app.activate(options: [.activateIgnoringOtherApps])
    }

    private func finishPianoWaveformKeyboardFocus() {
        menuBand.releaseAllHeldNotes()
        pianoWaveformWindowDelegate.clearInteraction()
        pianoWaveformWindowDelegate.releaseKeyboardFocus()
        updateIcon()
        updatePianoWaveformWindow()
    }

    /// One escape boundary for the local capture panel, expanded KeyMap, and
    /// the session event tap. Keeping teardown here prevents a key-window
    /// change from stranding a hidden/disassociated pointer.
    private func exitPerformanceFocusFromEscape(reason: SessionDiagnostics.Reason = .escapeAction) {
        SessionDiagnostics.shared.record(.focusExitRequested, reason: reason)
        #if !MAC_APP_STORE
        if recordModeActive {
            stopRecordingAndSave()
            return
        }
        #endif

        if pitchBendModeLatched || pitchBendCursorLocked
            || pitchBendCursorPushed {
            endPitchBendSession()
        }
        let captureWasArmed = localCapture.isArmed
        if pianoWaveformWindowDelegate.isShown {
            pianoWaveformWindowDelegate.dismiss(
                reason: captureWasArmed ? .programmatic : .closeButton
            )
        }
        playPerformanceFocusExitFeedback()
        if captureWasArmed {
            localCapture.disarm(reason: .cancelled)
        } else {
            menuBand.releaseAllHeldNotes()
        }
    }

    private func playPerformanceFocusExitFeedback() {
        FocusFlashOverlay.shared.flash(rising: false)
        menuBand.playFocusCue(rising: false)
    }

    private func toggleKeyboardLayoutShortcut() {
        switch menuBand.keymap {
        case .notepat: menuBand.keymap = .ableton
        case .ableton: menuBand.keymap = .milkyTracker
        case .milkyTracker: menuBand.keymap = .notepat
        }
    }

    /// Drag-and-drop entry point — replays the file's notes
    /// through `startTapNote` / `stopTapNote` so the popover
    /// staff + the menubar icon light up alongside the audio,
    /// like a player piano performing the file.
    private func handleMidiFileDrop(url: URL) {
        // Cancel any previous playback and silence held notes
        // before kicking off the new file — superseding playback
        // shouldn't leave stuck notes from the old one.
        MidiFilePlayer.stop()
        menuBand.releaseAllHeldNotes()
        let started = MidiFilePlayer.play(
            url: url,
            onNoteOn: { [weak self] midi, velocity in
                self?.menuBand.startTapNote(midi, velocity: velocity,
                                            pan: 0, displayNote: midi)
            },
            onNoteOff: { [weak self] midi in
                self?.menuBand.stopTapNote(midi)
            },
            onFinish: { [weak self] in
                self?.menuBand.releaseAllHeldNotes()
            }
        )
        if !started {
            NSLog("MenuBand: MIDI drop \(url.lastPathComponent) had no playable events")
        }
    }

    /// [v1 cutoff] Menu Band PDF-score import rode on the Verovio
    /// SheetMusicView, which was removed for v1. Dropping a `.pdf`
    /// now just logs and is ignored; MIDI-file drops still play.
    /// Score import returns post-v1 with the reintegrated staff.
    private func handlePDFFileDrop(url: URL) {
        NSLog("MenuBand: PDF drop \(url.lastPathComponent) ignored — score import is not in v1")
    }

    // MARK: - Adaptive menubar layout

    /// `true` when the status item button is laid out on a real screen.
    /// macOS leaves the button's window assigned but with `screen == nil`
    /// when there's no room for it in the menu bar.
    private let statusVisibilityProbe = MenuBarVisibilityProbe()
    private func checkStatusItemVisibility(_ completion: @escaping (Bool) -> Void) {
        guard let window = statusItem.button?.window, window.screen != nil,
              NSScreen.screens.contains(where: { $0.frame.intersects(window.frame) }) else {
            completion(false)
            return
        }
        let width = window.frame.width
        statusVisibilityProbe.sample(width: width, preferredName: "menuband") { [weak self] visible in
            guard self?.statusItem.button?.window?.frame.width == width else { return }
            completion(visible)
        }
    }

    /// `forceLayout` UserDefaults key: lets the user pin the layout to
    /// `full` / `fullSlim` / `oneOctave` / `compact` regardless of how
    /// much menubar room exists. Intended both as a dev/QA aid and as
    /// a preference for users who like a specific footprint.
    ///
    ///   defaults write computer.aestheticcomputer.menuband forceLayout fullSlim
    ///   launchctl kickstart -k gui/$(id -u)/computer.aestheticcomputer.menuband
    ///
    /// Clear with `defaults delete ... forceLayout`.
    /// 24fps redraw loop driving the mini visualizer's continuous
    /// motion. Level is exponentially smoothed toward the live note
    /// count so attacks ramp up over a couple frames and releases
    /// glide back to idle. Phase is just CACurrentMediaTime — the
    /// renderer uses it to spread bar wiggles by a per-bar offset.
    /// Suppressed when the popover or palette is open (no point
    /// burning frames on a hidden meter).
    private func startVisualizerAnimation() {
        visualizerAnimTimer?.invalidate()
        setVisualizerWaveformCaptureEnabled(false)
        // 24fps is enough for the tiny menubar VU meter and avoids
        // spending a full CPU core on synchronous status-item redraws.
        // Bars are ALWAYS animating (popover or palette open or not);
        // when silent they fall to a flat/short floor instead of
        // vanishing, so the menubar still looks "alive."
        let frameRate: CGFloat = 24
        let timer = Timer(timeInterval: TimeInterval(1.0 / frameRate), repeats: true) { [weak self] timer in
            guard let self = self else { return }
            let now = CACurrentMediaTime()
            let tapeActive = self.menuBand.tape.state == .recording
                || self.menuBand.tape.state == .playing
            let audioActive = self.menuBand.sampleRecordingActive
                || !self.menuBand.litNotes.isEmpty
                || tapeActive
            if audioActive {
                self.visualizerLastAudioActivity = now
                self.setVisualizerWaveformCaptureEnabled(true)
            } else if now - self.visualizerLastAudioActivity > 1.0 {
                // One second preserves the meter's release tail, then lets the
                // synth remove its tap and suspend the otherwise-idle engine.
                self.setVisualizerWaveformCaptureEnabled(false)
            }
            // Once all release tails are invisible, skip the RMS/filter work
            // and back off this visual-only clock. Note handling never waits
            // on it; updateIcon wakes it on the next input/state change.
            let meterAtRest = !audioActive && !self.visualizerWaveformCaptureEnabled
                && self.visualizerSmoothedLevel < 0.001
                && self.visualizerBars.allSatisfy { $0 < 0.001 }
                && KeyboardIconRenderer.midiActivityFlash == 0
                && KeyboardIconRenderer.metronomeFlash == 0
                && !self.menuBand.percussionSplit
            if meterAtRest {
                timer.fireDate = Date(timeIntervalSinceNow: 0.25)
                return
            }
            // Two RMS sources, one consumer:
            //   • While the user is recording (holding `), the bars
            //     pulse with mic-input level — published by
            //     `MenuBandSampleVoice`'s input tap into
            //     `latestMicLevel`.
            //   • Otherwise (the normal case), the bars pulse with
            //     the synth's own pre-limiter mixer output, computed
            //     from the 256-sample waveform tap below.
            let rms: Float
            if self.menuBand.sampleRecordingActive {
                rms = self.latestMicLevel
            } else if self.visualizerWaveformCaptureEnabled {
                self.menuBand.synthSnapshotWaveform(into: &self.visualizerSampleBuffer)
                var sumSq: Float = 0
                for s in self.visualizerSampleBuffer { sumSq += s * s }
                rms = sqrt(sumSq / Float(self.visualizerSampleBuffer.count))
            } else {
                // Do not keep recycling the last captured ring after the tap
                // goes away; decay the visualizer cleanly to its idle floor.
                self.visualizerSampleBuffer.withUnsafeMutableBufferPointer {
                    $0.initialize(repeating: 0)
                }
                rms = 0
            }

            // Adaptive auto-gain — same envelope as WaveformView's
            // `smoothedPeak`. Snap up the moment we see a louder
            // sample so transients are captured at full scale; bleed
            // down slowly so a sustained quiet sound still pushes the
            // bars near the top once the peak settles.
            if rms > self.visualizerSmoothedPeak {
                self.visualizerSmoothedPeak = rms
            } else {
                self.visualizerSmoothedPeak =
                    max(0.05, self.visualizerSmoothedPeak * 0.92 + rms * 0.08)
            }
            let gain = 0.95 / self.visualizerSmoothedPeak
            let target = CGFloat(min(1.0, rms * gain))

            // Hold-then-decay envelope: snap-up on attack, hang at
            // peak for ~250ms, then bleed down slowly (~480ms half-
            // life). Total tail ≈ 700ms before bars settle to the
            // silent floor — gives the meter a satisfying "needle
            // hangs" feel instead of cutting back to flat the
            // instant a key releases.
            let holdFramesAtPeak = Int(round(frameRate * 0.25))
            let releaseAlpha: CGFloat = 0.056 // ~480ms half-life at 24fps
            if target >= self.visualizerSmoothedLevel {
                self.visualizerSmoothedLevel = target
                self.visualizerHoldFrames = holdFramesAtPeak
            } else if self.visualizerHoldFrames > 0 {
                self.visualizerHoldFrames -= 1
            } else {
                self.visualizerSmoothedLevel +=
                    (target - self.visualizerSmoothedLevel) * releaseAlpha
            }
            KeyboardIconRenderer.miniVisualizerLevel = self.visualizerSmoothedLevel
            KeyboardIconRenderer.miniVisualizerPhase = CACurrentMediaTime()
            // MIDI activity square decays toward 0 each tick. Got
            // a fresh hit? `onMIDIEvent` already spiked it to 1.
            KeyboardIconRenderer.midiActivityFlash *= 0.86
            if KeyboardIconRenderer.midiActivityFlash < 0.01 {
                KeyboardIconRenderer.midiActivityFlash = 0
            }
            // Metronome blink — popover's metronome spikes this to
            // 1 on each beat; decay slow enough that the yellow
            // tint reads as a clear pulse, not a flicker.
            KeyboardIconRenderer.metronomeFlash *= 0.88
            if KeyboardIconRenderer.metronomeFlash < 0.01 {
                KeyboardIconRenderer.metronomeFlash = 0
            }
            // Three real bars — split the live waveform into bass / mid /
            // treble via one-pole filters, RMS each, normalize to a shared
            // adaptive peak, and smooth with INSTANT attack + fast release
            // so the meter is honest and time-accurate (no decorative
            // wiggle). While recording, the mic level fans across the bars.
            var bass: Float = 0, mid: Float = 0, treble: Float = 0
            if self.menuBand.sampleRecordingActive {
                bass = self.latestMicLevel
                mid = self.latestMicLevel * 0.8
                treble = self.latestMicLevel * 0.6
            } else {
                var lpLow: Float = 0, lpMid: Float = 0
                let aLow: Float = 0.035, aMid: Float = 0.22
                var bSq: Float = 0, mSq: Float = 0, tSq: Float = 0
                for s in self.visualizerSampleBuffer {
                    lpLow += aLow * (s - lpLow)
                    lpMid += aMid * (s - lpMid)
                    let b = lpLow
                    let m = lpMid - lpLow
                    let t = s - lpMid
                    bSq += b * b; mSq += m * m; tSq += t * t
                }
                let n = Float(self.visualizerSampleBuffer.count)
                bass = (bSq / n).squareRoot()
                mid = (mSq / n).squareRoot()
                treble = (tSq / n).squareRoot()
            }
            // Per-band adaptive gain: normalize each band to ITS OWN recent
            // peak so bass (lower absolute energy) still swings full-height
            // instead of staying a stub — all three bars read evenly.
            let bandVals: [Float] = [bass, mid, treble]
            var bandTargets: [CGFloat] = [0, 0, 0]
            // Noise gate: below this the signal is effectively silence, so
            // skip the per-band gain (which would otherwise amplify the
            // noise floor into twitching bars) and let them fall to the
            // flat baseline.
            let gateOpen = max(bass, max(mid, treble)) > 0.004
            for i in 0..<3 where gateOpen {
                if bandVals[i] > self.visualizerBandPeaks[i] {
                    self.visualizerBandPeaks[i] = bandVals[i]
                } else {
                    self.visualizerBandPeaks[i] =
                        max(0.015, self.visualizerBandPeaks[i] * 0.95 + bandVals[i] * 0.05)
                }
                let gain = 0.95 / self.visualizerBandPeaks[i]
                bandTargets[i] = CGFloat(min(1, bandVals[i] * gain))
            }
            for i in 0..<3 {
                if bandTargets[i] >= self.visualizerBars[i] {
                    self.visualizerBars[i] = bandTargets[i]      // instant attack
                } else {
                    self.visualizerBars[i] += (bandTargets[i] - self.visualizerBars[i]) * 0.4
                }
            }
            KeyboardIconRenderer.miniVisualizerBars = self.visualizerBars
            var barsDirty = false
            for i in 0..<3 where abs(self.visualizerBars[i] - self.visualizerLastDrawnBars[i]) > 0.02 {
                barsDirty = true
            }

            // Percussion vibe: push the live per-drum hit pulses so the
            // right-hand keys shake/blink with each hit. Keep repainting
            // while any pulse is still fresh.
            var percActive = false
            if self.menuBand.percussionSplit {
                let now = CACurrentMediaTime()
                let pulses = self.menuBand.percussionPulses()
                KeyboardIconRenderer.drumPulses = pulses
                KeyboardIconRenderer.drumPulseNow = now
                for p in pulses where p.at > 0 && (now - p.at) < 0.45 && p.level > 0.01 {
                    percActive = true
                    break
                }
                // Surface the drum trigger→render latency ~1×/sec while
                // playing so we can verify it stays at/below one buffer.
                if percActive {
                    self.percLatLogCounter += 1
                    if self.percLatLogCounter % 24 == 0 {
                        NSLog(String(format: "MenuBand perc latency: trigger→render %.2f ms",
                                     self.menuBand.percussionTriggerHandoffMs()))
                    }
                }
            } else if !KeyboardIconRenderer.drumPulses.isEmpty {
                KeyboardIconRenderer.drumPulses = []
            }

            // Only repaint the status item when one of the animated
            // signals has actually moved a visible amount. The phase
            // value updates every tick but the per-bar wiggle is too
            // subtle to see when the levels are flat (silent floor),
            // so the eye won't notice the skipped frame — but
            // skipping is the difference between idle CPU at ~0%
            // versus a steady drain from constant menubar repaints.
            let level = self.visualizerSmoothedLevel
            let midi = CGFloat(KeyboardIconRenderer.midiActivityFlash)
            let metro = CGFloat(KeyboardIconRenderer.metronomeFlash)
            let levelStep: CGFloat = 0.01
            let flashStep: CGFloat = 0.02
            let abcHeld = self.menuBand.abcLayerEnabled
                && !self.menuBand.litNotes.isEmpty
            let dirty = percActive || abcHeld || barsDirty
                || abs(level - self.visualizerLastDrawnLevel) > levelStep
                || abs(midi - self.visualizerLastDrawnMidiFlash) > flashStep
                || abs(metro - self.visualizerLastDrawnMetroFlash) > flashStep
            if dirty {
                self.visualizerLastDrawnLevel = level
                self.visualizerLastDrawnMidiFlash = midi
                self.visualizerLastDrawnMetroFlash = metro
                self.visualizerLastDrawnBars = self.visualizerBars
                self.updateIcon()
            }
        }
        RunLoop.main.add(timer, forMode: .common)
        visualizerAnimTimer = timer
    }

    private func setVisualizerWaveformCaptureEnabled(_ enabled: Bool) {
        guard enabled != visualizerWaveformCaptureEnabled else { return }
        visualizerWaveformCaptureEnabled = enabled
        menuBand.setWaveformCaptureEnabled(enabled)
    }

    /// Watch shift state globally + locally so the menubar piano can
    /// uppercase its letter labels while the user holds shift. The
    /// uppercase letters are the visual cue that linger / bell-ring
    /// mode is armed; lowercase = normal.
    /// Map the current modifier mask to which keyboard half should render
    /// uppercase. Mirrors `MenuBandController.lingerSide`: the left/right
    /// shift are told apart by the device-dependent bits (0x2 / 0x4) the
    /// plain `.shift` mask collapses. A single shift sides; caps lock or
    /// both shifts arm the whole board.
    private static func uppercaseSide(for flags: NSEvent.ModifierFlags)
        -> KeyboardIconRenderer.UppercaseSide {
        let raw = UInt64(flags.rawValue)
        let left = (raw & 0x0000_0002) != 0
        let right = (raw & 0x0000_0004) != 0
        if left && !right { return .left }
        if right && !left { return .right }
        if flags.contains(.shift) || flags.contains(.capsLock) { return .all }
        return .none
    }

    private func startShiftStateMonitors() {
        let handler: (NSEvent) -> Void = { [weak self] event in
            guard let self = self else { return }
            // Caps lock latches the mode; shift is the momentary. The
            // shift *side* picks which half uppercases (mirrors the sided
            // linger); caps / both shifts uppercase the whole board.
            let caps = event.modifierFlags.contains(.capsLock)
            let side = Self.uppercaseSide(for: event.modifierFlags)
            var dirty = false
            if KeyboardIconRenderer.labelsUppercaseSide != side {
                KeyboardIconRenderer.labelsUppercaseSide = side
                dirty = true
            }
            if KeyboardIconRenderer.lingerCapsLatched != caps {
                KeyboardIconRenderer.lingerCapsLatched = caps
                dirty = true
            }
            if dirty {
                self.updateIcon()
                // Staff view's note letters honor labelsUppercase too;
                // repaint held notes so capitalization flips along
                // with the menubar piano + qwerty map.
                self.popoverVC?.refreshHeldNotes()
            }
        }
        globalShiftMonitor = NSEvent.addGlobalMonitorForEvents(
            matching: .flagsChanged
        ) { event in handler(event) }
        localShiftMonitor = NSEvent.addLocalMonitorForEvents(
            matching: .flagsChanged
        ) { event in handler(event); return event }
        // Initial-state sync: .flagsChanged only fires on changes, so
        // a caps-lock already on at launch wouldn't paint uppercase
        // until something toggles. Read the current modifier mask once
        // at startup to seed the renderer correctly.
        let initial = NSEvent.modifierFlags
        let initialCaps = initial.contains(.capsLock)
        let initialSide = Self.uppercaseSide(for: initial)
        var initialDirty = false
        if KeyboardIconRenderer.labelsUppercaseSide != initialSide {
            KeyboardIconRenderer.labelsUppercaseSide = initialSide
            initialDirty = true
        }
        if KeyboardIconRenderer.lingerCapsLatched != initialCaps {
            KeyboardIconRenderer.lingerCapsLatched = initialCaps
            initialDirty = true
        }
        if initialDirty { updateIcon() }
    }

    /// Live chord morph: while a note key is physically held, watch ⌘/⌥/⌃
    /// and re-voice the held key between a single note and a triad. The chord
    /// scheme matches the keyDown path — ⌘ = major, ⌥ = minor, ⌘+⌥ = sus,
    /// ⌃ = augmented (the raised-fifth opposite of minor) — so a note that
    /// started plain and one that started chorded morph the same way. The
    /// raw flags go through whole because ⌘ and ⌥ are handed: the left
    /// ones morph only left-half keys, the right ones only right-half keys.
    /// Both a global monitor (TYPE mode / background apps) and a local one
    /// (quiet-focus, Menu Band frontmost) feed the same handler; the
    /// controller no-ops when nothing is held, so wiring both is harmless.
    private func startChordMorphMonitors() {
        let handler: (NSEvent) -> Void = { [weak self] event in
            guard let self = self else { return }
            if !self.localCapture.capturedModifierEvent(at: event.timestamp)
                && !self.menuBand.capturedModifierEvent(at: event.timestamp) {
                self.menuBand.morphHeldKeys(rawFlags: UInt64(event.modifierFlags.rawValue))
            }
        }
        globalChordMorphMonitor = NSEvent.addGlobalMonitorForEvents(
            matching: .flagsChanged
        ) { event in handler(event) }
        localChordMorphMonitor = NSEvent.addLocalMonitorForEvents(
            matching: .flagsChanged
        ) { event in handler(event); return event }
    }

    /// Double-tap either physical ⌘ → toggle focus capture. Two bare same-side ⌘ down
    /// edges inside `quietFocusTapWindow` arm / disarm the menubar piano for
    /// typing. A single bare ⌘ does nothing, so ⌘ stays free as a normal
    /// modifier for the rest of the system. The toggle fires a dry click on the
    /// qualifying second press so the user feels the gesture land.
    ///
    /// Left-left and right-right are equivalent. Switching sides restarts the
    /// run so ordinary two-handed Command use cannot trip the gesture.
    ///
    /// (History worth keeping: this WAS a right-⌘ double-tap, then a right-⌘
    /// TRIPLE-tap visualizer gesture took the key, so focus was moved onto an
    /// awkward left/right ALTERNATING triple to stay disjoint. That alternating
    /// gesture is gone: the visualizer no longer has a ⌘ gesture at all — it's
    /// opened by clicking the scope in the popover or the big scope in the
    /// keymap window — which frees right-⌘ double-tap to be what it always
    /// should have been.)
    ///
    /// A bare modifier isn't a valid Carbon hotkey, so we watch the raw
    /// flagsChanged/keyDown stream — through a listen-only CGEventTap, with
    /// NSEvent monitors only as a fallback (see `installQuietFocusTap`).
    private func startQuietFocusTapMonitor() {
        let handler: (NSEvent.EventType, UInt16, NSEvent.ModifierFlags, Double) -> Void = {
            [weak self] eventType, keyCode, modifierFlags, eventTime in
            guard let self = self else { return }
            // The two taps must be DIRECTLY consecutive — any real key between
            // them breaks the run, unconditionally. `.flagsChanged` fires the
            // instant ⌘ goes down, BEFORE the letter lands, so rattling off
            // ⌘C ⌘V looks exactly like two bare ⌘ taps unless we notice the
            // keys in between. An earlier version only cancelled while ⌘ was
            // still held, but a keystroke can land either side of the ⌘
            // release, so ⌘C ⌘ (and even ⌘ c ⌘) still paired up. Only the
            // Command keycodes themselves are exempt: synthesized input
            // (System Events' `key code 54`) delivers a modifier's own keycode
            // as a keyDown, and treating that as a chord would cancel the very
            // run it's trying to make.
            //
            // A click or a scroll between the taps breaks the run for exactly
            // the reason a keystroke does: it is real work in another app.
            // ⌘-click (open a link in a new tab) and ⌘-scroll (zoom) are the
            // ways to use Command that put no keyDown between the two edges,
            // so the keyDown cancel below never sees them — two ordinary
            // ⌘-clicks in a browser read as a ⌘⌘ double-tap and armed the
            // keyboard mid-typing. Reported by @alexf, 2026-08-18.
            if Self.quietFocusCancellingPointerEvents.contains(eventType) {
                // A scroll only breaks the run while ⌘ is actually in it —
                // that's the zoom gesture. Plain scrolling keeps emitting
                // momentum events for about a second after the fingers lift,
                // and those must not eat a ⌘⌘ made right afterwards. A click
                // has no momentum tail, so it cancels unconditionally.
                if eventType != .scrollWheel
                    || modifierFlags.contains(.command) {
                    self.quietFocusRunCount = 0
                }
                return
            }
            if eventType == .keyDown {
                let isCommandKey = keyCode == Self.leftCommandKeyCode
                    || keyCode == Self.rightCommandKeyCode
                if !isCommandKey {
                    self.quietFocusRunCount = 0
                }
#if !MAC_APP_STORE
                if keyCode == 53 /* Escape */ {
                    // Escape cancels a count-in, or dumps a rolling take.
                    if !self.countInWork.isEmpty { self.cancelCountIn(); return }
                    if self.menuBand.isTapeRecording || self.recordModeActive {
                        self.stopRecordingAndSave()
                        return
                    }
                }
#endif
                return
            }
            guard eventType == .flagsChanged else { return }
            let side = keyCode
            guard side == Self.leftCommandKeyCode || side == Self.rightCommandKeyCode
            else {
                // A different modifier moved between the taps — a chord in
                // progress, not a double-tap. (⇧/⌥/⌃ edges never reach the
                // keyDown cancel above, so break the run here.)
                self.quietFocusRunCount = 0
                return
            }

            // Prefer the event's physical-side flags. `keyState` aliases the
            // two Command keycodes on some hardware, so right Command alone can
            // otherwise appear to mean "both held". Fall back only for devices
            // that omit side flags entirely.
            let commandState = self.commandKeyState(modifierFlags: modifierFlags)
            self.commandKeysHeld = commandState
            let sideIsHeld = side == Self.leftCommandKeyCode
                ? commandState.left : commandState.right
            self.menuBand.setVisualControlKey(side, isDown: sideIsHeld)
#if !MAC_APP_STORE
            let bothHeld = commandState.left && commandState.right
            // Releasing either ⌘ cancels a count-in in progress.
            if !bothHeld { self.cancelCountIn() }
#endif
            guard sideIsHeld else { return }   // up edge — done

#if !MAC_APP_STORE
            // Both ⌘ held together (bare) → start the 3s record count-in.
            let mask = modifierFlags.intersection([.shift, .control, .option, .command])
            if bothHeld, mask == .command {
                self.beginCountIn()
                return
            }
#else
            let mask = modifierFlags.intersection([.shift, .control, .option, .command])
#endif
            // Otherwise: bare-⌘ double-tap tracking for PLAY.
            guard mask == .command else { self.quietFocusRunCount = 0; return }
            let now = eventTime
            let sameSide = self.lastQuietFocusSide == side
            let inWindow = sameSide && now - self.lastQuietFocusTapAt <= Self.quietFocusTapWindow
            self.quietFocusRunCount = (inWindow && self.quietFocusRunCount > 0)
                ? self.quietFocusRunCount + 1
                : 1
            self.lastQuietFocusTapAt = now
            self.lastQuietFocusSide = side
            guard self.quietFocusRunCount >= 2 else { return }
            // Same-side ⌘ DOUBLE = PLAY (arm the keyboard).
            self.quietFocusRunCount = 0
            self.lastQuietFocusTapAt = 0
            self.lastQuietFocusSide = nil
            debugLog("quiet focus gesture qualified side=\(side)")
            FocusCueBeep.shared.click()
            self.toggleQuietFocusFromCommandTap()
        }
        quietFocusTapHandler = handler
#if MAC_APP_STORE
        // Store build: never ask for Input Monitoring. App Review rejected
        // 1.6.13 (build 173) under 2.4.5(v) for the prompt that
        // `CGRequestListenEventAccess` raises at launch, and a keyboard
        // CGEventTap raises the same prompt on its own. The gesture is
        // local-only here: it works while Menu Band is the focused app,
        // which is where quiet focus is armed from anyway.
        quietFocusMonitorLocal = NSEvent.addLocalMonitorForEvents(
            matching: Self.quietFocusMonitorMask
        ) { handler($0.type, $0.keyCode, $0.modifierFlags, $0.timestamp); return $0 }
#else
        // Direct build: the tap is the primary route here too. The NSEvent
        // global monitor has silently stopped delivering keyDowns while
        // flagsChanged kept flowing — which starves the cancel above and
        // lets ⌘C ⌘ arm focus. Fall back to the monitors only when the tap
        // can't be created (Accessibility trust missing or stale).
        // The tap is created on Accessibility trust alone, but macOS only
        // feeds it keyboard edges under Input Monitoring — without that the
        // tap sits there silent and ⌘⌘ never fires. The 1.6.13 store fix
        // dropped this request from both builds; the direct build needs it
        // back (the store build gets its global ⌘⌘ from TrackDrum instead).
        let listenGranted = CGPreflightListenEventAccess() || CGRequestListenEventAccess()
        let tapInstalled = installQuietFocusTap()
        debugLog("⌘⌘ tap installed=\(tapInstalled) axTrusted=\(AXIsProcessTrusted()) listen=\(listenGranted)")
        if !tapInstalled {
            NSLog("MenuBand: ⌘⌘ tap creation failed — falling back to NSEvent monitors")
            quietFocusMonitorGlobal = NSEvent.addGlobalMonitorForEvents(
                matching: Self.quietFocusMonitorMask
            ) { handler($0.type, $0.keyCode, $0.modifierFlags, $0.timestamp) }
            quietFocusMonitorLocal = NSEvent.addLocalMonitorForEvents(
                matching: Self.quietFocusMonitorMask
            ) { handler($0.type, $0.keyCode, $0.modifierFlags, $0.timestamp); return $0 }
        }
#endif
    }

    /// Listen-only session tap feeding `quietFocusTapHandler`. Re-enables
    /// itself when macOS disables it (timeout / user input), the failure
    /// that otherwise kills a tap permanently and silently.
    private func installQuietFocusTap() -> Bool {
        // flagsChanged + keyDown drive the gesture; the pointer types are
        // there only to CANCEL a run (see the handler's pointer guard).
        var mask: CGEventMask =
            (1 << CGEventType.flagsChanged.rawValue) |
            (1 << CGEventType.keyDown.rawValue)
        for type in Self.quietFocusCancellingCGEvents {
            mask |= (1 << type.rawValue)
        }
        let tap = KeyEventTap(source: .quietFocus, observing: mask) { [weak self] type, event in
            guard let eventType = NSEvent.EventType(rawValue: UInt(type.rawValue)) else { return }
            let keyCode = UInt16(event.getIntegerValueField(.keyboardEventKeycode))
            let flags = NSEvent.ModifierFlags(rawValue: UInt(event.flags.rawValue))
            let eventTime = Double(event.timestamp) / 1_000_000_000
            DispatchQueue.main.async { [weak self] in
                self?.quietFocusTapHandler?(eventType, keyCode, flags, eventTime)
            }
        }
        tap.onDiscontinuity = { [weak self] in
            DispatchQueue.main.async { [weak self] in
                self?.quietFocusRunCount = 0
                self?.lastQuietFocusTapAt = 0
                self?.lastQuietFocusSide = nil
            }
        }
        guard tap.start() else { return false }
        quietFocusTap = tap
        return true
    }

    /// Recording's physical-key gate. Both Command keys must remain down for
    /// the entire count-in; a single Command key can only use its tap gesture.
    private func commandKeyState(
        modifierFlags: NSEvent.ModifierFlags
    ) -> (left: Bool, right: Bool) {
        let raw = modifierFlags.rawValue
        let left = (raw & Self.nxDeviceLeftCommand) != 0
        let right = (raw & Self.nxDeviceRightCommand) != 0
        if left || right { return (left, right) }

        return (
            CGEventSource.keyState(
                .combinedSessionState, key: CGKeyCode(Self.leftCommandKeyCode)
            ),
            CGEventSource.keyState(
                .combinedSessionState, key: CGKeyCode(Self.rightCommandKeyCode)
            )
        )
    }

    private var bothCommandKeysAreDown: Bool {
        commandKeysHeld.left && commandKeysHeld.right
    }

    /// Recording's two-Command gesture is a background summon, not an action
    /// available while Menu Band already owns keyboard/app focus.
    private var menuBandIsFocused: Bool {
        if localCapture.isArmed || pianoWaveformWindowDelegate.isKeyboardFocused {
            return true
        }
        return NSWorkspace.shared.frontmostApplication?.bundleIdentifier
            == Bundle.main.bundleIdentifier
    }

    private func applyForcedLayoutIfAny() {
        let raw = UserDefaults.standard.string(forKey: "forceLayout") ?? ""
        guard !raw.isEmpty,
              let layout = KeyboardIconRenderer.DisplayLayout(rawValue: raw) else {
            KeyboardIconRenderer.forceLayout = nil
            return
        }
        KeyboardIconRenderer.forceLayout = layout
        KeyboardIconRenderer.displayLayout = layout
        debugLog("forceLayout pinned to \(raw)")
    }

    /// Join the shared menu-bar-fit bus. Menu Band's DisplayLayout adaptive
    /// order (compact→full) becomes its rungs, each measured for width. The
    /// broker moves us up/down the ladder to fit alongside the other AC apps;
    /// our priority (40) is above DateWizard's badge (20), so its countdown
    /// sheds before we start dropping piano keys.
    ///
    /// `forceLayout` (dev/QA pin) bypasses negotiation and keeps the solo
    /// adapter, which honors the pin as a ceiling.
    private func startFitNegotiation() {
        if KeyboardIconRenderer.forceLayout != nil {
            startAdaptiveLayoutChecks()
            return
        }
        guard let statusItem, fit == nil else { return }

        // Build compact→full by walking `.larger` (the order array is private).
        // Partial keyboards use the 17pt keys; once all 14 are present, offer
        // 18…22pt steps before the ideal 23pt width. That fills the former
        // 84pt fullSlim→full dead zone instead of leaving usable bar space idle.
        var layouts: [(layout: KeyboardIconRenderer.DisplayLayout,
                       fittedWhiteW: CGFloat?)] = []
        var step: KeyboardIconRenderer.DisplayLayout? = .compact
        while let cur = step {
            if cur == .full {
                for width in stride(from: KeyboardIconRenderer.slimWhiteW,
                                    to: KeyboardIconRenderer.regularWhiteW,
                                    by: 1) {
                    layouts.append((cur, width))
                }
                layouts.append((cur, nil))
            } else {
                layouts.append((cur, cur == .compact
                    ? nil
                    : KeyboardIconRenderer.slimWhiteW))
            }
            step = cur.larger
        }

        // Measure each rung's icon width (temporarily swap the globals, restore).
        let savedLayout = KeyboardIconRenderer.displayLayout
        let savedSlim = KeyboardIconRenderer.slimKeys
        let savedFittedWhiteW = KeyboardIconRenderer.fittedWhiteW
        let rungs: [MenuBarFit.Rung] = layouts.map { rung in
            KeyboardIconRenderer.displayLayout = rung.layout
            KeyboardIconRenderer.fittedWhiteW = rung.fittedWhiteW
            KeyboardIconRenderer.slimKeys = (rung.fittedWhiteW ?? KeyboardIconRenderer.regularWhiteW)
                < KeyboardIconRenderer.regularWhiteW
            let name: String
            if rung.fittedWhiteW == KeyboardIconRenderer.slimWhiteW {
                name = rung.layout.rawValue + "Slim"
            } else if let width = rung.fittedWhiteW {
                name = rung.layout.rawValue + "W\(Int(width))"
            } else {
                name = rung.layout.rawValue
            }
            return .init(name: name, width: KeyboardIconRenderer.imageSize.width)
        }
        KeyboardIconRenderer.displayLayout = savedLayout
        KeyboardIconRenderer.slimKeys = savedSlim
        KeyboardIconRenderer.fittedWhiteW = savedFittedWhiteW
        fitLayouts = layouts

        let startIdx = layouts.lastIndex {
            $0.layout == savedLayout && $0.fittedWhiteW == savedFittedWhiteW
        }
            ?? layouts.count - 1
        // priority 20 (below datewizard's 40): Menu Band yields piano keys before
        // the wand sheds its countdown badge.
        fit = MenuBarFit(slug: "menuband", priority: 20, rungs: rungs,
                         statusItem: statusItem, startAt: startIdx) { [weak self] _, idx in
            guard let self, idx >= 0, idx < self.fitLayouts.count else { return }
            KeyboardIconRenderer.displayLayout = self.fitLayouts[idx].layout
            KeyboardIconRenderer.fittedWhiteW = self.fitLayouts[idx].fittedWhiteW
            KeyboardIconRenderer.slimKeys =
                (self.fitLayouts[idx].fittedWhiteW ?? KeyboardIconRenderer.regularWhiteW)
                    < KeyboardIconRenderer.regularWhiteW
            self.updateIcon()
        }
        fit?.start()
    }

    private func startAdaptiveLayoutChecks() {
        // Initial fit pass — give the system a beat to lay out before
        // probing visibility.
        DispatchQueue.main.asyncAfter(deadline: .now() + 0.4) { [weak self] in
            self?.adaptLayoutForAvailableSpace()
        }
        // Periodic re-check. Was 6s — bumped to 2s so when an app
        // quits and frees menubar room, we re-expand within a
        // couple seconds instead of feeling stuck in thin-keys
        // mode for half a minute.
        visibilityTimer?.invalidate()
        visibilityTimer = Timer.scheduledTimer(withTimeInterval: 2.0, repeats: true) { [weak self] _ in
            self?.adaptLayoutForAvailableSpace()
        }
    }

    private func adaptLayoutForAvailableSpace() {
        // `forceLayout` used to hard-pin and disable adapt entirely
        // — that left the icon stuck in whatever layout was chosen
        // even after the user freed up menubar space. Treat it as
        // a CEILING instead: the adapter can shrink below it under
        // pressure but never expands past it.
        let ceiling: KeyboardIconRenderer.DisplayLayout? =
            KeyboardIconRenderer.forceLayout
        let current = KeyboardIconRenderer.displayLayout
        checkStatusItemVisibility { [weak self] visible in
            guard let self, KeyboardIconRenderer.displayLayout == current else { return }
            self.applyAdaptiveVisibility(visible, current: current, ceiling: ceiling)
        }
    }

    private func applyAdaptiveVisibility(_ visible: Bool,
                                         current: KeyboardIconRenderer.DisplayLayout,
                                         ceiling: KeyboardIconRenderer.DisplayLayout?) {
        if !visible {
            // Shrink to the next-smaller layout. If we're already at
            // .compact and STILL not visible, keep retrying quietly.
            // SystemUIServer can report a compact status item as
            // hidden during transient relayout even when the menu bar
            // has room; a modal here reads as accusatory and is often
            // simply wrong.
            if let smaller = current.smaller {
                compactHiddenCheckCount = 0
                debugLog("statusItem hidden — shrinking \(current) → \(smaller)")
                KeyboardIconRenderer.displayLayout = smaller
                updateIcon()
                DispatchQueue.main.asyncAfter(deadline: .now() + 0.35) { [weak self] in
                    self?.adaptLayoutForAvailableSpace()
                }
            } else {
                compactHiddenCheckCount += 1
                if compactHiddenCheckCount == 1 || compactHiddenCheckCount % 10 == 0 {
                    debugLog("statusItem hidden at compact; retrying quietly check=\(compactHiddenCheckCount)")
                }
                updateIcon()
            }
            return
        }

        compactHiddenCheckCount = 0

        // Visible. If we previously shrunk, try to expand back. Set the
        // larger layout, force a layout, then re-check; revert if we
        // lost the slot.
        guard let bigger = current.larger else { return }
        // Respect the ceiling — never expand past forceLayout.
        if let ceiling = ceiling, bigger.adaptiveRank > ceiling.adaptiveRank {
            return
        }
        KeyboardIconRenderer.displayLayout = bigger
        updateIcon()
        // Verify after 0.6s — was 0.25s, but the menubar's slot
        // recompute is async and 0.25s sometimes caught a transient
        // "no screen" state that wasn't real, causing us to revert
        // and feel stuck in the smaller layout. 0.6s gives the OS
        // a beat to settle without making the user wait.
        DispatchQueue.main.asyncAfter(deadline: .now() + 0.6) { [weak self] in
            guard let self = self else { return }
            self.checkStatusItemVisibility { [weak self] visible in
                guard let self, KeyboardIconRenderer.displayLayout == bigger else { return }
                if !visible {
                    debugLog("expand \(current) → \(bigger) didn't fit; reverting")
                    KeyboardIconRenderer.displayLayout = current
                    self.updateIcon()
                } else {
                    debugLog("statusItem expanded \(current) → \(bigger)")
                    self.adaptLayoutForAvailableSpace()
                }
            }
        }
    }

    private func alertNoMenuBarSpace() {
        let alert = NSAlert()
        alert.messageText = L("alert.noMenuBarSpace.title")
        alert.informativeText = L("alert.noMenuBarSpace.body")
        alert.alertStyle = .informational
        alert.addButton(withTitle: L("alert.ok"))
        NSApp.activate(ignoringOtherApps: true)
        alert.runModal()
    }

    func applicationWillTerminate(_ notification: Notification) {
        quietFocusTap?.stop()
        SessionDiagnostics.shared.record(.terminationBegan, reason: .appTermination)
        #if MAC_APP_STORE
        trackpadPlugin.setCaptureEnabled(false)
        trackpadPlugin.stop()
        #endif
        #if !MAC_APP_STORE
        trackpadAudioLane.stop()
        setTrackpadFighterSuppressed(false)
        #endif
        pianoWaveformWindowDelegate.dismiss(reason: .programmatic)
        menuBand.shutdown()
        // If we crashed (or were killed) mid-pitch-bend, the system
        // cursor stays hidden across sessions because CGDisplayHide/Show
        // are reference-counted globally. Restore here so the user never
        // ends up with an invisible cursor on next launch. The pointer
        // association matters more on the way out than the drawing does:
        // a pointer left disassociated is a mouse that does not move.
        unlockSystemCursorIfNeeded()
        showSystemCursorIfNeeded()
        pitchBendOverlay?.dismiss()
        SessionDiagnostics.shared.end()
    }

    /// YWFT Processing descriptors built straight from the .ttf URLs.
    /// Both bundled cuts share the PostScript name "YWFT-Processing",
    /// so any name-based lookup (`NSFont(name:)` or
    /// `NSFontDescriptor(fontAttributes: [.family: ...])` + symbolic
    /// traits) silently returns the wrong cut or falls through to the
    /// system font without nil-ing. Loading the descriptor directly
    /// from the file URL is the only way to be sure a given draw call
    /// gets that exact .ttf.
    static var ywftBoldDescriptor: NSFontDescriptor?
    static var ywftRegularDescriptor: NSFontDescriptor?

    /// Register the YWFT Processing font files we ship in the SPM
    /// bundle so AppKit can find them by PostScript name, AND cache
    /// per-cut descriptors built directly from the .ttf URLs.
    /// Registration alone is unreliable for these specific files
    /// because both cuts share a PostScript name (the original 0.7/0.8
    /// title-rendering bug), so callers should prefer the cached
    /// descriptors. Called once at launch.
    /// Internal (not private) so the headless capture entry points
    /// (PopoverCLI/AboutCLI/JamCLI) can register the bundled YWFT Processing
    /// font too — they build the view tree without going through
    /// applicationDidFinishLaunching, so without this call the instrument
    /// title falls back to system font in App Store screenshots.
    static func registerBundledFonts() {
        let bundle = Bundle.appResources
        for name in ["ywft-processing-regular", "ywft-processing-bold"] {
            guard let url = bundle.url(forResource: name, withExtension: "ttf") else {
                NSLog("MenuBand: bundled font missing — \(name).ttf")
                continue
            }
            var error: Unmanaged<CFError>?
            if !CTFontManagerRegisterFontsForURL(url as CFURL, .process, &error) {
                NSLog("MenuBand: font register failed for \(name): \(error?.takeRetainedValue().localizedDescription ?? "?")")
            }
            guard let descs = CTFontManagerCreateFontDescriptorsFromURL(url as CFURL) as? [NSFontDescriptor],
                  let desc = descs.first else {
                NSLog("MenuBand: no descriptor parsed for \(name).ttf")
                continue
            }
            if name.hasSuffix("bold") {
                ywftBoldDescriptor = desc
            } else {
                ywftRegularDescriptor = desc
            }
        }
        if ywftBoldDescriptor == nil {
            NSLog("MenuBand: ywft-processing-bold descriptor unavailable — title will fall back to system font")
        }
    }

    // MARK: - Icon animation (slide + flash)

    /// Kick off the icon's transient animation. `slide` ∈ {-1, 0, +1}:
    /// −1 scrolls the piano left, +1 right, 0 leaves it alone. `flash`
    /// is the peak brightness boost on the music-note glyph (0…1).
    /// Either parameter can re-trigger an already-running animation
    /// — most recent value wins.
    private func kickIconAnim(slide: Int, flash: CGFloat, limitNudge: Bool = false) {
        let now = CACurrentMediaTime()
        if slide != 0 {
            slideDirection = slide
            slideStartedAt = now
            slideIsLimitNudge = limitNudge
        }
        if flash > 0.001 {
            flashStrength = max(flashStrength, flash)
            flashStartedAt = now
        }
        startIconAnimTimerIfNeeded()
        updateIcon()
    }

    private func startIconAnimTimerIfNeeded() {
        guard iconAnimTimer == nil else { return }
        iconAnimTimer = Timer.scheduledTimer(
            withTimeInterval: 1.0/60.0, repeats: true
        ) { [weak self] _ in
            self?.tickIconAnim()
        }
    }

    private func tickIconAnim() {
        let now = CACurrentMediaTime()
        var slideActive = false
        var flashActive = false
        var countInActive = false
        if slideDirection != 0 {
            if (now - slideStartedAt) >= Self.slideDuration {
                slideDirection = 0
                slideIsLimitNudge = false
            } else {
                slideActive = true
            }
        }
        if flashStrength > 0.01 {
            if (now - flashStartedAt) >= Self.flashDuration {
                flashStrength = 0
            } else {
                flashActive = true
            }
        }
#if !MAC_APP_STORE
        if KeyboardIconRenderer.countInProgress != nil, countInDuration > 0 {
            countInActive = true
            let elapsed = max(0, now - countInStartedAt)
            KeyboardIconRenderer.countInProgress = CGFloat(
                min(1, elapsed / countInDuration)
            )
        }
#endif
        var leanActive = false
        if abs(leanTarget - leanCurrent) > 0.2 {
            // ~95% of the way in ten frames: quick enough to keep up with
            // a Z-X run, slow enough to read as the keyboard leaning.
            leanCurrent += (leanTarget - leanCurrent) * 0.3
            leanActive = true
        } else if leanCurrent != leanTarget {
            leanCurrent = leanTarget
        }
        if !slideActive && !flashActive && !countInActive && !leanActive {
            iconAnimTimer?.invalidate()
            iconAnimTimer = nil
        }
        updateIcon()
    }

    /// Computed slide offset for the current frame. The status item acts as
    /// a fixed viewport over a longer piano strip; changing octaves scrolls
    /// the keys by exactly one octave underneath that mask.
    private func currentSlideOffset() -> CGFloat {
        guard slideDirection != 0 else { return 0 }
        let elapsed = CACurrentMediaTime() - slideStartedAt
        if elapsed >= Self.slideDuration { return 0 }
        let t = elapsed / Self.slideDuration  // 0…1
        let dir = CGFloat(slideDirection)
        if slideIsLimitNudge {
            let phase = CGFloat(t)
            return sin(.pi * phase) * Self.limitNudgeDistance * dir
        }
        let w = KeyboardIconRenderer.octaveSlideDistance
        let phase = CGFloat(t)
        let eased = 1 - pow(1 - phase, 3)
        return (eased - 1) * w * dir
    }

    /// Computed flash strength for the current frame. Linear decay
    /// from the peak value down to 0 over `flashDuration`.
    private func currentFlashStrength() -> CGFloat {
        guard flashStrength > 0.01 else { return 0 }
        let elapsed = CACurrentMediaTime() - flashStartedAt
        if elapsed >= Self.flashDuration { return 0 }
        let t = CGFloat(elapsed / Self.flashDuration)
        return flashStrength * (1 - t)
    }

    private func updateCDJStatusItem() {
        guard let cdjStatusItem else { return }
        cdjStatusItem.setVisible(menuBand.cdjRadioPresented)
        cdjStatusItem.update(
            title: menuBand.cdjRadioTitle,
            artworkURL: menuBand.cdjRadioArtworkURL,
            playing: menuBand.cdjRadioPlaying)
    }

    private func didPlayKeyboardInput() {
        // A mouse click may provisionally arm the local key panel, but
        // the first mapped PHYSICAL key is what promotes that state to
        // keyboard-performance focus. Mouse-only auditions therefore
        // never acquire slide ownership or the red defocus cue.
        // Typing after a click is keyboard focus only. It must NOT take the
        // pointer: promoting it into the full ⌘⌘ surface hid and pinned the
        // cursor and installed the global click shield, so a player who
        // clicked a key and typed could no longer click anything else until
        // they knew to press Escape. The trackpad drum stays behind the
        // explicit ⌘⌘ gesture; a click in another app resigns the capture
        // panel and ends this focus the ordinary way.
        self.keyboardPerformanceFocusActive = true
        // Note plays only — the floating panel is reserved
        // for explicit triggers (LED chip / gear popover).
        // Earlier this called `showIfNeeded()` so a typed
        // letter would auto-open the panel; the surprise
        // pop-up was not what the user wanted while playing.
        // Use the most-recent lit display note as the wave pivot
        // so the ripple emanates from whichever key the user just
        // played. This is a UI readout; it never gates the note.
        let pivot = self.menuBand.litNotes.max() ?? 60
        DispatchQueue.main.async { self.extendGhost(0.4, pivot: pivot) }
    }

    private func refreshPerformanceInputRouting() {
        var reserved: Set<UInt16> = [48, 53, 44]
        if trackpadPadMode == .skin && polyrhythmTrainer.isActive {
            reserved.formUnion([18, 19, 20, 21, 23, 22, 26, 28, 25, 29, 27, 24])
        }
        if trackpadPadMode == .fx && toneTrials.isActive {
            reserved.formUnion([27, 24])
        }
        var shortcuts = [MenuBandShortcutPreferences.layoutShortcut,
                         MenuBandShortcut.defaultPercussionToggle]
        if let shortcut = localCapture.recordShortcut { shortcuts.append(shortcut) }
        if let shortcut = localCapture.cancelShortcut { shortcuts.append(shortcut) }
        localCapture.configurePerformanceRouting(keymap: menuBand.keymap,
                                                  reservedKeys: reserved,
                                                  shortcuts: shortcuts)
    }

    private let iconRefresh = CoalescedUIRefresh()
    func updateIcon() {
        if !Thread.isMainThread {
            DispatchQueue.main.async { [weak self] in self?.updateIcon() }
            return
        }
        refreshPerformanceInputRouting()
        iconRefresh.request { [weak self] in self?.renderIcon() }
    }

    private func renderIcon() {

        if let timer = visualizerAnimTimer,
           timer.fireDate.timeIntervalSinceNow > 1.0 / 24.0 {
            timer.fireDate = Date()
        }
        guard let button = statusItem.button else { return }
        // Keep the renderer's drum-zone coloring in sync with the live split.
        KeyboardIconRenderer.percussionLeftActive = menuBand.percussionLeft
        KeyboardIconRenderer.percussionRightActive = menuBand.percussionRight
        // Use *effective* keymap/typeMode so popover hover-preview can
        // override the live state without writing to UserDefaults. The
        // renderer keeps `imageSize` constant across keymaps (always the
        // 2-octave Notepat layout area) — Ableton is drawn with negative
        // space on the right — so the status item slot never resizes and
        // the popover anchor stays put.
        //
        // Ghost-label flash: when the user clicks the menubar piano (or
        // types while armed), letters render on the keys for ~0.5–0.7 s.
        // It's a temporal "you're capturing right now" hint, not a
        // permanent overlay.
        KeyboardIconRenderer.activeKeymap = menuBand.keymap
        // Sync the playing flag so the chip's linger fermata can hide
        // when the user is just resting on shift between phrases.
        KeyboardIconRenderer.playingActive = !menuBand.litNotes.isEmpty
        // Sample-voice recording state — the renderer reads this to
        // tint the chip + VU bars red while the user is holding the
        // record key.
        // Red keys for sample-voice recording, a rolling tape take, OR an armed
        // record mode waiting on the first keypress.
#if MAC_APP_STORE
        KeyboardIconRenderer.recordingActive =
            menuBand.sampleRecordingActive || menuBand.isTapeRecording
#else
        KeyboardIconRenderer.recordingActive =
            menuBand.sampleRecordingActive || menuBand.isTapeRecording || recordModeActive
#endif
        // Tape state — refreshed every paint so the cassette REC dot,
        // mic LED, fill bar and playhead track the controller in real
        // time. Position fractions are computed off the tape's own
        // duration accessors; phase is wall-clock so the reels keep
        // turning smoothly between paint ticks.
        let tape = menuBand.tape
        let fillFrac = CGFloat(tape.durationSeconds / MenuBandTape.maxDurationSeconds)
        let playFrac = CGFloat(tape.positionSeconds / max(0.001, tape.durationSeconds))
        KeyboardIconRenderer.tapeRecording = (tape.state == .recording)
        KeyboardIconRenderer.tapePlaying = (tape.state == .playing)
        KeyboardIconRenderer.tapeFillFraction = min(1, max(0, fillFrac))
        KeyboardIconRenderer.tapePlayheadFraction = min(1, max(0, playFrac))
        KeyboardIconRenderer.tapeMicHot =
            (tape.state == .recording) &&
            (MenuBandSampleVoice.micAuthorizationStatus() == .authorized)
        KeyboardIconRenderer.tapePhase = CACurrentMediaTime()
        // Note: miniVisualizerLevel + miniVisualizerPhase are driven by
        // the visualizerAnimTimer (24fps smoothed VU motion), not from
        // here — overriding them on every note-event redraw would
        // erase the smoothing.
        // Voice-subscript override: backends that don't map to a GM
        // program get a glyph instead of a digit. Sample voice → "`"
        // (the record key); KPBJ radio → its CALLSIGN ("kpbj") so the
        // station keeps its identity in the menubar instead of an opaque
        // "−1" slot number. The badge auto-widens to fit (voiceBadgeDigits
        // below), same as 3-digit GM numbers. Everything else falls
        // through to the 1-based GM program number.
        let voiceLabel: String?
        switch menuBand.instrumentBackend {
        case .sample:    voiceLabel = "`"
        case .kpbj:      voiceLabel = menuBand.radioStation.label
        case .fluoddity: voiceLabel = "~1"
        case .acPiano:   voiceLabel = "`1"
        case .whistle:   voiceLabel = "`79"
        case .composite: voiceLabel = "~2"
        default:         voiceLabel = nil
        }
        // Reserve badge width for the actual subscript so 3-digit GM
        // numbers (100–128) don't crop. Must be set BEFORE sizing the slot.
        let badgeText = menuBand.midiMode
            ? "M"
            : (voiceLabel ?? String(Int(menuBand.effectiveMelodicProgram) + 1))
        KeyboardIconRenderer.voiceBadgeDigits = badgeText.count
        // The full-screen singer covers the keyboard. Its synchronous
        // CoreGraphics icon redraw otherwise steals the face's frame budget.
        // The ordinary visualizer tick refreshes it when the face closes.
        if SingerFace.fullscreenVisible {
            // Drop the retained vector display list too: on newer AppKit it
            // can otherwise be rasterized again during unrelated CA flushes.
            if button.image != nil { button.image = nil }
            return
        }
        let iconWidth = KeyboardIconRenderer.imageSize.width
        if statusItem.length != iconWidth { statusItem.length = iconWidth }
        // Reach keys (Z X ; ') lean the piano to reveal their ghost slot.
        let lean = KeyboardIconRenderer.leanOffset(for: menuBand.litNotes)
        if lean != leanTarget {
            leanTarget = lean
            startIconAnimTimerIfNeeded()
        }
        let artwork = KeyboardIconRenderer.image(
            litNotes: menuBand.litNotes,
            playbackLitNotes: menuBand.playbackLitNotes,
            enabled: menuBand.midiMode,
            typeMode: menuBand.typeMode,
            abcMode: menuBand.abcLayerEnabled,
            melodicProgram: menuBand.effectiveMelodicProgram,
            voiceLabel: voiceLabel,
            hovered: hoveredElement,
            letterAlpha: { [weak self] midi in
                self?.letterAlpha(for: midi) ?? 0
            },
            slideOffsetX: currentSlideOffset(),
            leanOffsetX: leanCurrent,
            settingsFlash: currentFlashStrength()
        )
        // Flatten once per requested frame. AppKit can composite a status
        // item repeatedly; those passes must not replay the drawing closure.
        // Resolve colors against the app's light/dark mode, like the rest of
        // the renderer: a flattened bitmap loses the button's live vibrancy,
        // so its vibrant appearance can resolve labelColor to black.
        let buttonAppearance = button.effectiveAppearance.name.rawValue
        if buttonAppearance != lastLoggedButtonAppearance {
            lastLoggedButtonAppearance = buttonAppearance
            debugLog("status button appearance \(buttonAppearance), app \(NSApp.effectiveAppearance.name.rawValue)")
        }
        button.image = rasterizedArtwork(artwork, scale: button.window?.backingScaleFactor ?? 2,
                                         appearance: NSApp.effectiveAppearance)
        let layoutName: String
        switch menuBand.keymap {
        case .notepat: layoutName = "Notepat"
        case .ableton: layoutName = "AWSED"
        case .milkyTracker: layoutName = "MilkyTracker"
        }
        let routing = menuBand.audioRoutingContextLabel.map { " - \($0)" } ?? ""
        let revision = (MenuBandUpdater.statusLine ?? RevisionChecker.statusLine).map { " · \($0)" } ?? ""
        // Read aloud, never hovered: a toolTip on a menu bar item gets stranded as a floater.
        let context = "\(menuBand.voiceContextLabel) - \(menuBand.octaveContextLabel) - \(layoutName) layout\(routing)\(revision)"
        if button.accessibilityLabel() != context { button.setAccessibilityLabel(context) }
        // Let AppKit batch presentation after the coalesced image update.
        button.needsDisplay = true
    }

    /// Extend the letter ghost duration and pivot the wave at the given
    /// display note. Each keypress restarts (or extends) the fade-in
    /// from that pivot; when the ghost expires the wave reverses outward
    /// (far cells fade out first). The animation tick drives 60 Hz
    /// redraws while the fade is in progress, then auto-stops.
    /// Schedule / extend the letter ghost. Each press advances the
    /// attack wave (cells become "reached" as the wave passes them)
    /// and resets the release deadline. No timed curves — per-cell
    /// alpha is smoothed toward its target on every tick, so any
    /// pivot change or fresh press while letters are decaying just
    /// nudges the targets and the physics handles the rest. No snaps.
    private func extendGhost(_ duration: CFTimeInterval, pivot: UInt8? = nil) {
        let now = CACurrentMediaTime()
        // Fresh attack: when the previous wave fully decayed back to
        // 0, restart the wave clock so cell-distance delays are
        // measured from the new press.
        let stable = letterAlphas.allSatisfy { $0.value < 0.01 }
        if stable {
            letterAttackStartedAt = now
            letterReached.removeAll()
        }
        if let pivot = pivot { letterPivot = pivot }
        // Hold the ghost open long enough for the wave to fully fill,
        // so distant cells get to 1.0 before any release wave kicks
        // in.
        let maxDist: CFTimeInterval = 24
        let fillDur = maxDist * Self.letterWaveStep + 0.10
        let phaseElapsed = now - letterAttackStartedAt
        let untilFull = max(0, fillDur - phaseElapsed)
        let effective = max(duration, untilFull + 0.05)
        ghostUntil = max(ghostUntil, now + effective)
        startLetterFadeTickIfNeeded()
        updateIcon()
    }

    /// Legacy API — left as a no-op since the physics-based model
    /// has no explicit fade-out phase. The release behavior happens
    /// automatically when `now > ghostUntil` and the per-cell tick
    /// flips targets to 0 with the reverse-distance delay.
    private func startLetterFadeOut() {}

    private func startLetterFadeTickIfNeeded() {
        guard letterFadeTimer == nil else { return }
        letterFadeTimer = Timer.scheduledTimer(withTimeInterval: 1.0/60.0, repeats: true) { [weak self] _ in
            self?.tickLetterFade()
        }
    }

    private func tickLetterFade() {
        let now = CACurrentMediaTime()
        let attackPhase = now - letterAttackStartedAt
        let maxDist: CFTimeInterval = 24
        // Pivot's release start time. Beyond this wallclock, the
        // release wave begins; far cells flip to target=0 first.
        let releaseAnchor = max(ghostUntil,
                                letterAttackStartedAt + maxDist * Self.letterWaveStep)

        // 1. Walk the attack wave forward — any cell whose distance
        //    is now within the wave's reach joins `letterReached`.
        for midi in 0...127 where !letterReached.contains(UInt8(midi)) {
            let dist = CFTimeInterval(abs(Int(midi) - Int(letterPivot)))
            if attackPhase >= dist * Self.letterWaveStep {
                letterReached.insert(UInt8(midi))
            }
        }

        // 2. Compute target alpha per cell, then smooth toward it.
        //    Asymmetric rates: faster attack so playing reads as
        //    immediate, slower release so decay feels like it has
        //    weight. Rates are per-frame (60 Hz tick).
        let attackRate: CGFloat = 0.30
        let decayRate:  CGFloat = 0.045
        let isReleasing = now > ghostUntil
        // Track whether any cell actually moved this tick. `updateIcon` is an
        // expensive CoreGraphics redraw of the whole keyboard glyph; the per-
        // cell arithmetic below is cheap. While the letters are HELD lit
        // (all reached, ghost not yet expired) every cell sits pinned at its
        // target and nothing moves — but the timer must keep ticking to catch
        // the release transition (`now > ghostUntil`). So we keep ticking but
        // only redraw when there's motion. This is what kept the menubar icon
        // pinned at ~50% CPU: 60 Hz identical redraws during a static hold.
        var moved = false
        for midi in 0...127 {
            let key = UInt8(midi)
            let cur = letterAlphas[key] ?? 0
            let target: CGFloat
            if !letterReached.contains(key) {
                target = 0
            } else if !isReleasing {
                target = 1
            } else {
                // Release wave: far cells (from pivot) drop first.
                let dist = CFTimeInterval(abs(Int(midi) - Int(letterPivot)))
                let releaseDelay = (maxDist - dist) * Self.letterWaveStep
                let cellReleaseAt = releaseAnchor + releaseDelay
                target = (now < cellReleaseAt) ? 1 : 0
            }
            let rate: CGFloat = (target > cur) ? attackRate : decayRate
            let next = cur + (target - cur) * rate
            // Skip near-zero noise so we can detect the all-stable
            // state and stop the tick.
            let clamped: CGFloat = abs(next) < 0.001 ? 0 : next
            if abs(clamped - cur) > 0.0005 { moved = true }
            letterAlphas[key] = clamped
        }

        // 3. Park the timer when everything has fully decayed and the
        //    ghost is past — saves CPU while idle.
        let fullyDecayed = letterAlphas.values.allSatisfy { $0 < 0.01 }
        if isReleasing && fullyDecayed {
            letterAlphas.removeAll()
            letterReached.removeAll()
            letterFadeTimer?.invalidate()
            letterFadeTimer = nil
            updateIcon()   // draw the final cleared frame once
            return
        }
        // Only repaint when a cell actually moved — a held, fully-lit ghost
        // costs zero redraws until the release wave starts.
        if moved { updateIcon() }
    }

    /// Per-cell alpha based on radial distance from the pivot. Fade-in
    /// starts at the pivot and ripples outward; fade-out starts at the
    /// outermost cell and retreats toward the pivot.
    private func letterAlpha(for midi: UInt8) -> CGFloat {
        if menuBand.abcLayerEnabled { return 1.0 }
        if keyboardPerformanceFocusActive { return 1.0 }
        return letterAlphas[midi] ?? 0
    }

    // MARK: - Hover

    private var lastHoverLogTime: TimeInterval = 0
    private func handleHover(event: NSEvent) {
        let now = CACurrentMediaTime()
        if now - lastHoverLogTime > 1.0 {
            lastHoverLogTime = now
            debugLog("handleHover (1Hz throttle)")
        }
        // Pointer motion is visual only. Device probes and engine locking
        // belong to the independent diagnostics timer, not hover handling.
        handleHoverInner(event: event)
    }

    private func handleHoverInner(event: NSEvent) {
        guard let button = statusItem.button else { return }
        let imgSize = KeyboardIconRenderer.imageSize
        let bb = button.bounds
        let xOff = (bb.width - imgSize.width) / 2.0
        let yOff = (bb.height - imgSize.height) / 2.0
        let local = button.convert(event.locationInWindow, from: nil)
        let yLocal = button.isFlipped ? (bb.height - local.y) : local.y
        let pt = NSPoint(x: local.x - xOff, y: yLocal - yOff)
        let result = KeyboardIconRenderer.hit(at: pt)
        if hoveredElement != result {
            hoveredElement = result
            updateIcon()
        }
        // Hover intentionally does NOT reveal the pitch strip - the
        // cursor merely passing over the menubar item should never pop
        // a GUI. The floating piano/waveform panel appears only via an
        // explicit press or the settings popover.
    }

    private func handleHoverExit() {
        clearMenuBarPointerFocus()
    }

    private func clearMenuBarPointerFocus() {
        if hoveredElement != nil {
            hoveredElement = nil
            updateIcon()
        }
        // Pointer left—or was deliberately hidden—so the menubar key no
        // longer owns pointer focus. Keyboard-held notes remain untouched.
        pianoWaveformWindowDelegate.scheduleHideFromHover()
    }

    // MARK: - Click + drag

    @objc private func statusClicked(_ sender: Any?) {
        guard let button = statusItem.button else { return }
        let event = NSApp.currentEvent
        let isRight = event?.type == .rightMouseDown
        let isCtrl = event?.modifierFlags.contains(.control) ?? false
        debugLog("statusClicked type=\(event?.type.rawValue.description ?? "nil") isRight=\(isRight) isCtrl=\(isCtrl) midiMode=\(menuBand.midiMode)")

        if hoveredElement != nil {
            hoveredElement = nil
            updateIcon()
        }

        if isRight || isCtrl {
            showPopover()
            return
        }
        guard let downEvent = event, downEvent.type == .leftMouseDown else { return }

        let imgSize = KeyboardIconRenderer.imageSize
        let bb = button.bounds
        let xOff = (bb.width - imgSize.width) / 2.0
        let yOff = (bb.height - imgSize.height) / 2.0
        func imagePoint(from windowPoint: NSPoint) -> NSPoint {
            let local = button.convert(windowPoint, from: nil)
            let yLocal = button.isFlipped ? (bb.height - local.y) : local.y
            return NSPoint(x: local.x - xOff, y: yLocal - yOff)
        }

        // macOS 27 hands the status-item action an event whose
        // locationInWindow is the button's centre, not the pointer — every
        // click read as the middle key and the chips were unreachable. The
        // pointer itself is still truthful, so hit-test from the screen
        // location and only fall back to the event.
        func liveWindowPoint(fallback: NSPoint) -> NSPoint {
            guard let window = button.window else { return fallback }
            return window.convertPoint(fromScreen: NSEvent.mouseLocation)
        }

        let initialHitPt = imagePoint(from: liveWindowPoint(fallback: downEvent.locationInWindow))
        let initial = KeyboardIconRenderer.hit(at: initialHitPt)
        debugLog("hit pt=(\(initialHitPt.x),\(initialHitPt.y)) -> \(String(describing: initial))")
        let startDisplayNote: UInt8
        switch initial {
        case .openSettings:
            showPopover()
            return
        case .openVisualizer:
            // The mini-visualizer is a child of the music-note chip,
            // not a separate trigger. Clicking it routes to the same
            // popover-open path so the panels only ever open from a
            // single deliberate action — the music-note icon — and
            // never from a stray tap on the LED bars.
            showPopover()
            return
        case .tape:
            handleTapeMouseDown(button: button,
                                downEvent: downEvent,
                                imagePoint: { imagePoint(from: liveWindowPoint(fallback: $0)) })
            return
        case .tapeRew:
            menuBand.rewindTape()
            updateIcon()
            return
        case .tapeStop:
            menuBand.stopTape()  // recording→idle edge pre-warms the MP3 cache
            updateIcon()
            return
        case .tapePlay:
            menuBand.playTape()
            updateIcon()
            return
        case .tapeFfwd:
            menuBand.tapeSeekToEnd()
            updateIcon()
            return
        case .recDot:
            // Far-left red dot: press to start recording a tape (dot becomes
            // a live timer); press again to stop and drop the take onto the
            // Desktop with its tape-art icon.
            if menuBand.tape.state == .recording {
                menuBand.stopTape()
                stopRecTicker()
                dropTapeOnDesktop()
            } else {
                menuBand.toggleTapeRecording()  // handles mic-auth + start
                startRecTicker()
            }
            updateIcon()
            return
        case .tapeRec:
            menuBand.toggleTapeRecording()
            updateIcon()
            return
        case .tapeEject:
            // Drop the finished take onto the Desktop as a shareable MP3
            // (cover art embedded) — the same artifact the cassette
            // drag-out and the REC-dot stop produce. The cassette body
            // still owns the live drag-to-anywhere gesture; this button is
            // the "didn't think to drag it" fallback. Stop any in-flight
            // recording first so the export sees a finalized buffer.
            let stateBefore = menuBand.tape.state
            let hasRec = menuBand.tape.hasRecording
            let dur = menuBand.tape.durationSeconds
            NSLog("MenuBand: eject button pressed — state=\(stateBefore) hasRecording=\(hasRec) duration=\(dur)s")
            if stateBefore == .recording {
                menuBand.stopTape()
                stopRecTicker()
            }
            dropTapeOnDesktop()  // export MP3 + reveal (or beep if empty)
            updateIcon()
            return
        case .note(let n):
            startDisplayNote = n
        case .none:
            return
        }

        let initialPt = initialHitPt
        let initialShift = downEvent.modifierFlags.contains(.shift)
            || downEvent.modifierFlags.contains(.capsLock)

        // Percussion split: a click on a right-hand key plays the drum kit
        // instead of a melodic note — same split the keyboard uses. Track
        // whichever voice is live (melodic note vs. drum group) so a drag
        // across keys and the mouse-up release the correct one.
        var currentDisplay: UInt8?
        var currentPlayed: UInt8?
        var currentDrumGroup: UInt64?
        var currentDrumDisplay: UInt8?

        func stopCurrentVoice() {
            if let c = currentPlayed { menuBand.stopTapNote(c); currentPlayed = nil }
            if let g = currentDrumGroup { menuBand.percussionNoteOff(g); currentDrumGroup = nil }
            if let d = currentDrumDisplay { menuBand.drumLitOff(d); currentDrumDisplay = nil }
        }
        func startVoice(_ display: UInt8, at pt: NSPoint, shift: Bool) {
            let (v, p) = NoteExpression.values(for: display, at: pt)
            if menuBand.isPercussionDisplayNote(display) {
                // Shift-click accents the drum (a harder hit).
                menuBand.playABCLayer(forDisplayNote: display)
                currentDrumGroup = menuBand.percussionKeyHit(
                    displayNote: display, velocity: v, pan: p, accent: shift)
                menuBand.drumLitOn(display)
                currentDrumDisplay = display
            } else if let played = playedNote(for: display) {
                menuBand.startTapNote(played, velocity: v, pan: p,
                                      displayNote: display, linger: shift)
                currentPlayed = played
            }
            currentDisplay = display
        }

        startVoice(startDisplayNote, at: initialPt, shift: initialShift)
        // Menubar piano taps play the note ONLY — no floating
        // panel pop-up. Reserve the panel for the popover-paired
        // flow and the explicit LED-chip / shortcut entry points.
        //
        // Track the REAL button, not our event stream. macOS 27 deactivates
        // the app on the menu-bar press and ends its mouse tracking with it:
        // `NSApp.nextEvent` handed back a mouse-up ~150 ms in while the
        // finger was still down, so every held key released early. The HID
        // button state and the pointer are still truthful, so poll those,
        // pumping the tracking run loop so icon repaints keep landing.
        var lastPt = initialPt
        while NSEvent.pressedMouseButtons & 1 != 0 {
            RunLoop.current.run(mode: .eventTracking,
                                before: Date(timeIntervalSinceNow: 1.0 / 120.0))
            usleep(4_000)
            let pt = imagePoint(from: liveWindowPoint(fallback: lastPt))
            if pt == lastPt { continue }
            lastPt = pt
            let hoveredDisplay = KeyboardIconRenderer.noteAt(pt)
            if hoveredDisplay != currentDisplay {
                stopCurrentVoice()
                if let nxtDisplay = hoveredDisplay {
                    // Sample shift+capslock state per-note during the drag
                    // so the user can shift-press, release shift mid-drag,
                    // and still get linger from a latched caps lock.
                    let flags = NSEvent.modifierFlags
                    let shiftNow = flags.contains(.shift) || flags.contains(.capsLock)
                    startVoice(nxtDisplay, at: pt, shift: shiftNow)
                } else {
                    currentDisplay = nil
                }
            } else if let c = currentPlayed, let display = currentDisplay {
                let (_, p) = NoteExpression.values(for: display, at: pt)
                menuBand.updateTapPan(c, pan: p)
            }
        }
        stopCurrentVoice()
        debugLog("statusClicked: button released after \(String(format: "%.0f", (Date().timeIntervalSince(downEvent.timestamp > 0 ? Date(timeIntervalSinceNow: -(ProcessInfo.processInfo.systemUptime - downEvent.timestamp)) : Date())) * 1000)) ms")

        // A mouse audition provisionally arms local key delivery, but it is
        // not keyboard-performance focus. The first mapped physical key
        // promotes it; clicking away before then stays silent.
        if !menuBand.typeMode {
            DispatchQueue.main.async { [weak self] in
                guard let self, !self.menuBand.typeMode else { return }
                self.localCapture.arm()
                self.pianoWaveformWindowDelegate.refresh()
            }
        }
    }

    private func playedNote(for displayNote: UInt8) -> UInt8? {
        let value = Int(displayNote) + menuBand.octaveShift * 12
        guard value >= 0, value <= 127 else { return nil }
        return UInt8(value)
    }

    // MARK: - Tape mouse routing
    //
    // Mouse-down on the inline cassette enters a small dispatcher that
    // distinguishes between a click (toggle REC) and a drag (eject the
    // current recording onto the desktop). Same mouse-tracking trick as
    // SheetMusicView's PDF pull-out — we run our own modal-ish event
    // loop until either `mouseUp` (click) or a meaningful drag delta
    // arrives (eject).

    /// Start the REC dot's live timer: each tick mirrors the tape's record
    /// state + elapsed time into the renderer and repaints the icon. Stops
    /// itself if the tape leaves the recording state for any reason.
    private func startRecTicker() {
        recTimer?.invalidate()
        recStartTime = 0
        // 20 Hz so the bubble morph + blink read smoothly.
        let t = Timer(timeInterval: 0.05, repeats: true) { [weak self] _ in
            guard let self = self else { return }
            let recording = self.menuBand.tape.state == .recording
            KeyboardIconRenderer.recActive = recording
            if recording {
                if self.recStartTime == 0 { self.recStartTime = CACurrentMediaTime() }
                KeyboardIconRenderer.recElapsed = CACurrentMediaTime() - self.recStartTime
            } else if self.recStartTime != 0 {
                // Recording ended on its own (hit the 90 s ceiling) — tear
                // the ticker down. The recording→idle edge (handled in
                // onChange) warms the MP3 cache for a snappy drag-out.
                self.stopRecTicker()
                return
            }
            self.updateIcon()
        }
        RunLoop.main.add(t, forMode: .common)
        recTimer = t
    }

    private func stopRecTicker() {
        recTimer?.invalidate()
        recTimer = nil
        recStartTime = 0
        KeyboardIconRenderer.recActive = false
        KeyboardIconRenderer.recElapsed = 0
        updateIcon()
    }

    /// Stop-and-drop: the direct build writes a shareable MP3 to the Desktop;
    /// the sandboxed Store build asks the user where to save its WAV.
    private var tapeDroppedThisTake = false
    func dropTapeOnDesktop() {
        menuBand.stopTape()
        guard let snapshot = menuBand.tape.snapshotForExport() else {
            NSSound.beep()
            return
        }
        tapeDroppedThisTake = true
        exportTapeMP3(snapshot: snapshot) { [weak self] result in
            guard let self else { return }
            guard let result else {
                if self.menuBand.tape.takeID == snapshot.takeID { self.tapeDroppedThisTake = false }
                NSLog("MenuBand: tape export failed")
                NSSound.beep()
                return
            }
#if MAC_APP_STORE
            self.presentTapeSavePanel(source: result.file)
#else
            guard let desktop = FileManager.default.urls(for: .desktopDirectory, in: .userDomainMask).first else {
                NSWorkspace.shared.activateFileViewerSelecting([result.file])
                return
            }
            MenuBandTape.exportQueue.async {
                // Keep the cached artifacts intact for a later drag/eject.
                // Both files belong to the captured take, even if REC has
                // already started again by the time the encoder finishes.
                let dest = self.uniqueDestinationOnDesktop(in: desktop,
                    preferredName: result.file.lastPathComponent)
                var reveal = result.file
                do {
                    try FileManager.default.copyItem(at: result.file, to: dest)
                    reveal = dest
                    if let stems = result.stems {
                        let target = self.uniqueDestinationOnDesktop(in: desktop,
                            preferredName: stems.lastPathComponent)
                        try FileManager.default.copyItem(at: stems, to: target)
                    }
                } catch { NSLog("MenuBand: tape copy failed: \(error)") }
                let revealedFile = reveal
                DispatchQueue.main.async {
                    ReadyChime.shared.play()   // done baking
                    NSWorkspace.shared.activateFileViewerSelecting([revealedFile])
                }
            }
#endif
        }
    }

#if MAC_APP_STORE
    /// Save through an explicit user-selected destination. `NSSavePanel` grants
    /// the sandbox access only to the URL the user chose.
    private func presentTapeSavePanel(source: URL) {
        let panel = NSSavePanel()
        panel.title = "Save Menu Band Recording"
        panel.prompt = "Save"
        panel.nameFieldStringValue = source.lastPathComponent
        panel.canCreateDirectories = true
        panel.isExtensionHidden = false
        panel.begin { response in
            guard response == .OK, let destination = panel.url else { return }
            do {
                if FileManager.default.fileExists(atPath: destination.path) {
                    try FileManager.default.removeItem(at: destination)
                }
                try FileManager.default.copyItem(at: source, to: destination)
                NSWorkspace.shared.activateFileViewerSelecting([destination])
            } catch {
                let alert = NSAlert()
                alert.alertStyle = .warning
                alert.messageText = "Couldn’t Save Recording"
                alert.informativeText = error.localizedDescription
                alert.runModal()
            }
        }
    }
#endif

    /// Every consumer joins one asynchronous export of a frozen take. No
    /// WAV conversion, artwork rendering, ffmpeg wait, or export lock on main.
    private func exportTapeMP3(snapshot supplied: MenuBandTape? = nil,
                               completion: @escaping (ExportedTape?) -> Void) {
        dispatchPrecondition(condition: .onQueue(.main))
        guard let snapshot = supplied ?? menuBand.tape.snapshotForExport() else { completion(nil); return }
        let id = snapshot.takeID
        if let cached = cachedTapeExports[id], FileManager.default.fileExists(atPath: cached.file.path) {
            completion(cached)
            return
        }
        if pendingTapeExports[id] != nil {
            pendingTapeExports[id]?.append(completion)
            return
        }
        pendingTapeExports[id] = [completion]
        let program = Int(menuBand.melodicProgram)
        // A take only has a real tempo when something was keeping time: the
        // polyrhythm trainer or the conductor engine. Free play sends none
        // (notes.mid is stamped 120 regardless).
        let bpm: Double? = polyrhythmTrainer.isActive ? Double(polyrhythmTrainer.bpm)
            : engine.running ? engine.bpm : nil
        MenuBandTape.exportQueue.async { [self] in
            let started = ProcessInfo.processInfo.systemUptime
            var result: ExportedTape?
            if let take = snapshot.eject() {
                var file = take.file
#if !MAC_APP_STORE
                if let cover = take.cover,
                   let mp3 = transcodeToMP3(wav: take.file, cover: cover, micWasInMix: snapshot.micWasInMix) {
                    file = mp3
                    NSWorkspace.shared.setIcon(cover, forFile: file.path, options: [])
                }
#endif
                result = ExportedTape(file: file, stems: take.stems, cover: take.cover)
#if !MAC_APP_STORE
                // Every take is exported once (the recording→idle pre-warm),
                // so this is the one place a take enters the cloud queue.
                MenuBandCloud.shared.enqueue(takeID: id, recordedAt: take.date,
                    duration: take.duration, program: program, bpm: bpm,
                    mix: file, stems: take.stems, cover: take.cover)
#endif
            }
            NSLog("MenuBand: tape export finished in \(ProcessInfo.processInfo.systemUptime - started)s off main")
            let exported = result
            DispatchQueue.main.async { [self] in
                if let exported {
                    if cachedTapeExports.count >= 4 { cachedTapeExports.removeAll() }
                    cachedTapeExports[id] = exported
                }
                let callbacks = pendingTapeExports.removeValue(forKey: id) ?? []
                callbacks.forEach { $0(exported) }
            }
        }
    }

    private func prewarmTapeMP3() {
        guard menuBand.tape.hasRecording else { return }
        exportTapeMP3 { _ in }
    }

#if !MAC_APP_STORE
    /// Transcode the 4-channel tape WAV to a stereo MP3, embedding `cover`
    /// (the cassette art) as the ID3 attached picture. Pure CPU/IO — no
    /// NSWorkspace, no main-thread hops. The caller stamps the file icon. Returns
    /// nil if no ffmpeg is found or the encode fails.
    private func transcodeToMP3(wav: URL, cover: NSImage, micWasInMix: Bool) -> URL? {
        guard let ffmpeg = Self.ffmpegPath() else { return nil }
        // Write the cover to a temp PNG for ffmpeg to embed.
        let tmp = FileManager.default.temporaryDirectory
        let coverURL = tmp.appendingPathComponent("ac-tape-cover-\(UUID().uuidString).png")
        let haveCover = writePNG(cover, to: coverURL)
        defer { try? FileManager.default.removeItem(at: coverURL) }
        let mp3 = tmp.appendingPathComponent(
            wav.deletingPathExtension().lastPathComponent + ".mp3")
        try? FileManager.default.removeItem(at: mp3)

        // Voice not monitored (built-in mic + speakers, or monitoring off):
        // the mic stem carries the instruments bleeding from the speakers.
        // Menu Band knows exactly what it played, so cancel it: an adaptive
        // filter (NLMS, 2048 taps) learns the speaker→mic path from the
        // rendered mix and subtracts it. The cleaned stem is saved next to
        // the raw one (voice-clean.wav) and is what the mp3 carries.
        // Only when the instruments can actually reach the mic: through the
        // Mac's own speakers. On a headset or any other output there is no
        // bleed to learn, and the filter then converges on the voice itself
        // and removes it (a BlackShark take lost 33 dB of voice, 2026-11-28).
        var cleanVoice: URL?
        let speakersBleed = MenuBandAudioDevices.preferredOutputID()
            .flatMap { MenuBandAudioDevices.uid(for: $0) } == "BuiltInSpeakerDevice"
        if !micWasInMix && !speakersBleed {
            NSLog("MenuBand: output is not the built-in speakers — voice stem used as recorded, no echo cancel")
        }
        if !micWasInMix && speakersBleed {
            let stemsDir = wav.deletingLastPathComponent()
                .appendingPathComponent(wav.deletingPathExtension().lastPathComponent + "-stems", isDirectory: true)
            let out = (FileManager.default.fileExists(atPath: stemsDir.path) ? stemsDir : tmp)
                .appendingPathComponent("voice-clean.wav")
            try? FileManager.default.removeItem(at: out)
            let aec = Process()
            aec.qualityOfService = .utility
            aec.executableURL = URL(fileURLWithPath: ffmpeg)
            aec.arguments = ["-y", "-threads", "1", "-i", wav.path, "-filter_threads", "1", "-filter_complex",
                             "[0:a]pan=mono|c0=0.5*c0+0.5*c1[ref];[0:a]pan=mono|c0=c2[mic];[mic][ref]anlms=order=2048:mu=0.0015:out_mode=e[v]",
                             "-map", "[v]", "-c:a", "pcm_s16le", out.path]
            aec.standardOutput = nil; aec.standardError = nil
            if (try? aec.run()) != nil {
                aec.waitUntilExit()
                if aec.terminationStatus == 0, FileManager.default.fileExists(atPath: out.path) {
                    cleanVoice = out
                    NSLog("MenuBand: voice stem echo-cancelled against the mix → \(out.lastPathComponent)")
                } else {
                    NSLog("MenuBand: echo cancel failed (status \(aec.terminationStatus)) — using the raw mic stem")
                }
            }
        }

        var args = ["-y", "-threads", "1", "-i", wav.path]
        if let cleanVoice { args += ["-i", cleanVoice.path] }
        let coverIndex = cleanVoice == nil ? 1 : 2
        // The room goes on the record at full level; the Mic fader only sets
        // how loud the monitor is, so turning it down against feedback never
        // thins the take.
        let voiceGain: Float = 1.0
        // Channels 1–2 are the instruments only (the monitor never reaches
        // the tape's mix bus); add the (cancelled) mic stem on top.
        let graph: String
        if micWasInMix {
            graph = "[0:a]pan=stereo|c0=c0|c1=c1[out]"
        } else if cleanVoice != nil {
            graph = "[0:a]pan=stereo|c0=c0|c1=c1[inst];[1:a]volume=\(voiceGain)[v];[inst][v]amix=inputs=2:normalize=0[out]"
        } else {
            graph = "[0:a]pan=stereo|c0=c0+\(voiceGain)*c2|c1=c1+\(voiceGain)*c3[out]"
        }
        if haveCover {
            args += ["-i", coverURL.path, "-filter_threads", "1", "-filter_complex", graph,
                     "-map", "[out]", "-map", "\(coverIndex):v:0",
                     "-c:v", "copy", "-disposition:v:0", "attached_pic",
                     "-metadata:s:v", "title=Album cover",
                     "-metadata:s:v", "comment=Cover (front)"]
        } else {
            args += ["-filter_threads", "1", "-filter_complex", graph, "-map", "[out]"]
        }
        args += ["-threads", "1", "-c:a", "libmp3lame", "-b:a", "192k", "-ac", "2",
                 "-id3v2_version", "3", mp3.path]

        let proc = Process()
        proc.qualityOfService = .utility
        proc.executableURL = URL(fileURLWithPath: ffmpeg)
        proc.arguments = args
        proc.standardOutput = nil
        proc.standardError = nil
        do { try proc.run(); proc.waitUntilExit() }
        catch {
            NSLog("MenuBand: ffmpeg launch failed: \(error)")
            return nil
        }
        guard proc.terminationStatus == 0,
              FileManager.default.fileExists(atPath: mp3.path) else {
            NSLog("MenuBand: mp3 encode failed (status \(proc.terminationStatus))")
            return nil
        }
        return mp3
    }
#endif


#if !MAC_APP_STORE
    /// Locate a usable ffmpeg (Homebrew arm64 / Intel). The launch-agent's
    /// PATH may not include Homebrew, so probe absolute paths.
    private static func ffmpegPath() -> String? {
        for p in [FileManager.default.homeDirectoryForCurrentUser.appendingPathComponent(".local/bin/ffmpeg").path,
                  "/opt/homebrew/bin/ffmpeg", "/usr/local/bin/ffmpeg"] {
            if FileManager.default.isExecutableFile(atPath: p) { return p }
        }
        return nil
    }

    /// Write an NSImage to a PNG file (best available representation).
    private func writePNG(_ image: NSImage, to url: URL) -> Bool {
        guard let tiff = image.tiffRepresentation,
              let rep = NSBitmapImageRep(data: tiff),
              let png = rep.representation(using: .png, properties: [:]) else { return false }
        do { try png.write(to: url); return true }
        catch { NSLog("MenuBand: cover PNG write failed: \(error)"); return false }
    }

    /// Pick a non-colliding filename inside `dir` for the freshly
    /// ejected WAV. macOS' move would fail (or silently overwrite) if
    /// a tape with the same name is already on the Desktop.
    private func uniqueDestinationOnDesktop(in dir: URL,
                                            preferredName: String) -> URL {
        var candidate = dir.appendingPathComponent(preferredName)
        if !FileManager.default.fileExists(atPath: candidate.path) {
            return candidate
        }
        let base = (preferredName as NSString).deletingPathExtension
        let ext  = (preferredName as NSString).pathExtension
        var n = 2
        while true {
            let name = ext.isEmpty
                ? "\(base) \(n)"
                : "\(base) \(n).\(ext)"
            candidate = dir.appendingPathComponent(name)
            if !FileManager.default.fileExists(atPath: candidate.path) {
                return candidate
            }
            n += 1
        }
    }
#endif

    private func handleTapeMouseDown(button: NSStatusBarButton,
                                     downEvent: NSEvent,
                                     imagePoint: (NSPoint) -> NSPoint) {
        let startPt = imagePoint(downEvent.locationInWindow)
        while let next = NSApp.nextEvent(
            matching: [.leftMouseDragged, .leftMouseUp],
            until: .distantFuture,
            inMode: .eventTracking,
            dequeue: true
        ) {
            if next.type == .leftMouseUp {
                // Click without drag → no-op. REC moved out to the
                // dedicated red transport button; the cassette body is
                // now a pure drag-source.
                return
            }
            // .leftMouseDragged
            let p = imagePoint(next.locationInWindow)
            if abs(p.x - startPt.x) > 5 || abs(p.y - startPt.y) > 5 {
                if startTapeEjectDrag(button: button, event: next) {
                    return
                }
                // Drag-out failed (no recording, write error). Wait
                // for mouseUp so we don't leave a stuck drag state.
            }
        }
    }

    /// File promises let the cassette follow the pointer immediately while
    /// its export finishes. The drop retains this exact take and its stems.
    @discardableResult
    private func startTapeEjectDrag(button: NSStatusBarButton,
                                    event: NSEvent) -> Bool {
        menuBand.stopTape()
        guard let snapshot = menuBand.tape.snapshotForExport() else { return false }
        exportTapeMP3(snapshot: snapshot) { _ in }
#if MAC_APP_STORE
        let ext = "wav", type = "com.microsoft.waveform-audio"
#else
        let ext = Self.ffmpegPath() == nil ? "wav" : "mp3"
        let type = ext == "mp3" ? "public.mp3" : "com.microsoft.waveform-audio"
#endif
        let source = TapeDragSource()
        let audio = TapeFilePromise(name: snapshot.exportName + "." + ext) { [self] done in
            exportTapeMP3(snapshot: snapshot) { result in
                // An encoder failure still saves a WAV through stop-and-drop;
                // never deliver WAV bytes under an MP3 file promise.
                done(result?.file.pathExtension == ext ? result?.file : nil)
            }
        }
        let stems = TapeFilePromise(name: snapshot.exportName + "-stems") { [self] done in
            exportTapeMP3(snapshot: snapshot) { done($0?.stems) }
        }
        let local = button.convert(event.locationInWindow, from: nil)
        let frame = NSRect(x: local.x - 48, y: local.y - 48, width: 96, height: 96)
        let preview = cachedTapeExports[snapshot.takeID]?.cover
            ?? NSImage(named: NSImage.multipleDocumentsName)
        let audioItem = NSDraggingItem(pasteboardWriter: audio.provider(fileType: type))
        audioItem.setDraggingFrame(frame, contents: preview)
        let stemsItem = NSDraggingItem(pasteboardWriter: stems.provider(fileType: "public.folder"))
        stemsItem.setDraggingFrame(frame.offsetBy(dx: 18, dy: -18), contents: NSImage(named: NSImage.folderName))
        tapeDragSource = source
        button.beginDraggingSession(with: [audioItem, stemsItem], event: event, source: source)
        return true
    }

    // MARK: - Popover

    /// Close the popover and tear down the click-away monitor. Called from
    /// `statusClicked` (settings-chip toggle) and from the click-away
    /// monitor itself when the user clicks anywhere outside our app.
    /// Closes with a short fade-out (~140 ms) so the popover dissolves
    /// the way standard macOS menu pop-ups do, instead of cutting away.
    /// macOS 27 hosts status items out of process, so a press on our own
    /// music note deactivates Menu Band a few frames before `statusClicked`
    /// arrives to close the popover. Left alone, the popover redraws in
    /// its inactive greys and then fades — a visible flash on every close.
    /// Blank it the moment we resign; `statusClicked` finishes the close.
    private func hidePopoverForOwnNotePress() {
        guard let panel = popoverPanel, panel.isVisible,
              NSEvent.pressedMouseButtons & 1 != 0,
              mouseIsOverStatusItem,
              let button = statusItem?.button, let window = button.window
        else { return }
        let imgSize = KeyboardIconRenderer.imageSize
        let bb = button.bounds
        let local = button.convert(
            window.convertPoint(fromScreen: NSEvent.mouseLocation), from: nil)
        let yLocal = button.isFlipped ? (bb.height - local.y) : local.y
        let point = NSPoint(x: local.x - (bb.width - imgSize.width) / 2.0,
                            y: yLocal - (bb.height - imgSize.height) / 2.0)
        switch KeyboardIconRenderer.hit(at: point) {
        case .openSettings, .openVisualizer: break
        default: return
        }
        debugLog("popover blanked for own note press")
        panel.alphaValue = 0
        // The click that should follow never came: close anyway rather
        // than leave an invisible popover holding focus.
        DispatchQueue.main.asyncAfter(deadline: .now() + 0.4) { [weak self, weak panel] in
            guard let self, let panel, self.popoverPanel === panel else { return }
            self.closePopover(restoreFocus: true)
        }
    }

    private func closePopover(dismissFloatingPanel: Bool = true,
                              restoreFocus: Bool = false,
                              caller: String = #function, line: Int = #line) {
        debugLog("closePopover from \(caller):\(line); shown=\(isPopoverPanelShown)")
        menuBand.closeInputInterface()
        // Tear down monitors immediately so a stray click during the
        // fade can't re-trigger close.
        if let m = clickAwayMonitor { NSEvent.removeMonitor(m); clickAwayMonitor = nil }
        if let m = popoverEscMonitor { NSEvent.removeMonitor(m); popoverEscMonitor = nil }
        // A plain dismissal (the note again, Escape) hands focus back to the
        // app that was in front, unless the user already moved on. Closes
        // that lead into another Menu Band window leave focus to it.
        if restoreFocus, let previous = appBeforePopover, !previous.isTerminated,
           NSWorkspace.shared.frontmostApplication?.processIdentifier
               == ProcessInfo.processInfo.processIdentifier {
            previous.activate()
        }
        appBeforePopover = nil
        let panelToFade = popoverPanel
        // Capture the CURRENT content view now. The fade's completion
        // runs ~0.14s later, by which point a language-change rebuild
        // may have already swapped `popoverVC` to a freshly-shown VC —
        // dereferencing `popoverVC` in the completion would then yank
        // the NEW popover's view out of its panel and blank it. Pin the
        // old view here so we only detach what we're actually fading.
        let fadingContentView = popoverVC?.view
        // Drop the reference now so isPopoverPanelShown becomes
        // false synchronously — prevents toggle paths from racing
        // with the in-flight fade.
        popoverPanel = nil
        // Fluoddity keeps a face while you play: once the popover goes
        // away with the ecosystem backend still active, the little TV
        // takes over (skipped for the language-rebuild close/reopen
        // cycle, which passes dismissFloatingPanel: false).
        if dismissFloatingPanel, menuBand.instrumentBackend == .fluoddity {
            FluoddityTV.shared.show(menuBand: menuBand)
        }
        // The popover's touch sensor goes away with it. Clear the
        // resting-finger flag so a held bend doesn't strand once the
        // sensor that was reporting it is gone (the capture-panel sensor
        // takes over again if the user keeps playing with notes held).
        if !menuBand.keyboardNotesHeld { setTrackpadTouchActive(false) }
        #if MAC_APP_STORE
        // The sandboxed percussion surface is explicitly scoped to the open
        // popover. Do not leave its warm audio/session state behind after the
        // only public NSTouch responder goes away.
        if pitchBendModeLatched { endPitchBendSession() }
        #endif
        // [v1 cutoff] KidLisp TV panel removed — no child panel to tear down.
        if let panel = panelToFade {
            NSAnimationContext.runAnimationGroup({ ctx in
                ctx.duration = 0.14
                ctx.timingFunction = CAMediaTimingFunction(name: .easeOut)
                panel.animator().alphaValue = 0
            }, completionHandler: {
                fadingContentView?.removeFromSuperview()
                panel.orderOut(nil)
                // Reset alpha so the next show isn't invisible.
                panel.alphaValue = 1
            })
        }
        // Floating window normally pairs with the popover — fade
        // alongside. Skip when caller is about to switch the panel
        // into expanded mode (mini-visualizer click), where we want
        // the panel to STAY UP and just transition presentation.
        if dismissFloatingPanel {
            pianoWaveformWindowDelegate.dismiss(reason: .programmatic)
        }
        updatePianoWaveformWindowSuppression()
    }

    /// Distributed-notification entry point for the dev affordance
    /// registered in `applicationDidFinishLaunching`. Always *opens*
    /// the popover (never closes) — repeated triggers from a shell
    /// rebuild loop should leave it visible, not flicker shut.
    @objc private func handleShowPopoverNotification(_ note: Notification) {
        DispatchQueue.main.async { [weak self] in
            guard let self = self else { return }
            if !self.isPopoverPanelShown {
                self.showPopover()
            }
        }
    }

#if !MAC_APP_STORE
    /// Right-clicking the Juke's disc. Its reason to exist is the last item:
    /// floating records outlive their mixer window, and quitting Menu Band
    /// used to be the only way to be rid of them.
    private func makeJukeMenu() -> NSMenu {
        let menu = NSMenu(title: "Juke")
        let open = NSMenuItem(title: "Open Juke", action: #selector(jukeMenuOpen),
                              keyEquivalent: "")
        open.target = self
        menu.addItem(open)
        let records = juke.openRecordCount
        guard records > 0 else { return menu }
        menu.addItem(.separator())
        let close = NSMenuItem(
            title: records == 1 ? "Close Floating Record"
                                : "Close \(records) Floating Records",
            action: #selector(jukeMenuCloseRecords), keyEquivalent: "")
        close.target = self
        menu.addItem(close)
        return menu
    }

    @objc private func jukeMenuOpen() { juke.open() }
    @objc private func jukeMenuCloseRecords() { juke.closeAllRecords() }

    @objc private func handleShowJukeNotification(_ note: Notification) {
        DispatchQueue.main.async { [weak self] in
            guard let self else { return }
            if self.isPopoverPanelShown { self.closePopover() }
            self.juke.open()
        }
    }
#endif

    @objc private func handleToggleChartNotification(_ note: Notification) {
        DispatchQueue.main.async { [weak self] in
            self?.popoverVC?.debugToggleChart()
        }
    }

    /// Remote entry point for opening the About window. Mirrors the
    /// showPopover dev affordance — used by tooling/screenshots to
    /// verify chrome that lives only in the About panel (the
    /// crash-report send button, the language picker, the plugins
    /// chip) without driving the menubar.
    @objc private func handleTapeFeatureToggled(_ note: Notification) {
        let enabled = UserDefaults.standard
            .bool(forKey: KeyboardIconRenderer.tapeFeatureDefaultsKey)
        KeyboardIconRenderer.tapeFeatureEnabled = enabled
        // Status item width changes with the flag — resize the slot
        // before redrawing so the icon doesn't get cropped/scaled.
        let iconWidth = KeyboardIconRenderer.imageSize.width
        if statusItem.length != iconWidth { statusItem.length = iconWidth }
        updateIcon()
    }

    @objc private func handlePercussionSplitToggled(_ note: Notification) {
        menuBand.reloadPercussionSplit()
    }

    @objc private func handleUseACMIDIToggled(_ note: Notification) {
        menuBand.reloadUseACMIDI()
    }

    @objc private func handleShowKeymapNotification(_ note: Notification) {
        DispatchQueue.main.async { [weak self] in
            self?.showExpandedKeymap()
        }
    }

    /// General MIDI percussion number → the kit's nearest pad.
    private static func padForGMDrum(_ n: UInt8) -> MenuBandPercussion.Drum {
        switch n {
        case 35, 36: return .kick
        case 38, 40, 37: return .snare
        case 39: return .clap
        case 42, 44: return .hatClosed
        case 46: return .hatOpen
        case 49, 57, 52: return .crash
        case 51, 53, 59: return .ride
        case 55: return .splash
        case 56: return .cowbell
        case 54, 69, 70: return .tambo
        case 76, 77, 75: return .block
        default: return .snap
        }
    }

    @objc private func handleShowVisualizerNotification(_ note: Notification) {
        DispatchQueue.main.async { [weak self] in
            guard let self = self else { return }
            if self.isPopoverPanelShown { self.closePopover() }
            self.visualizerOverlay.toggle()
        }
    }

    /// Remote autoplay. `userInfo` (all string-valued, since it crosses a
    /// process boundary via DistributedNotificationCenter):
    ///   - `program`: GM melodic program 0–127 (default 78 = Whistle).
    ///   - `bpm`:     tempo in beats/min (default 132).
    ///   - `velocity`: 1–127 (default 100).
    ///   - `notes`:   comma-separated `sym:beats` tokens. `sym` is a MIDI
    ///                note ("67"), a drum letter (k/s/h/ho/c/rd/cr — kick,
    ///                snare, closed/open hat, clap, ride, crash), or `r` for a
    ///                rest. e.g. "67:1,72:1,r:1" or "k:1,h:0.5,s:1,h:0.5".
    ///                Beats are fractional-friendly ("60:0.5").
    ///   - `notes2`/`notes3`/`notes4`: optional extra voices played in
    ///                parallel from the same start — one per drum so a kit can
    ///                groove under a melody. Each honors `velocity2`/`3`/`4`.
    ///   - `startEpoch`: optional Unix time (seconds, fractional ok) to begin
    ///                playback at. Lets two NTP-synced machines start on the
    ///                exact same beat for call-and-response across the fleet —
    ///                the sequence waits until that wall-clock instant
    ///                regardless of when the notification arrived. If absent
    ///                or already past, playback starts right away.
    /// Each note rides `startTapNote`/`stopTapNote` so it lights the keys
    /// and feeds the waveform — the machine performs, it doesn't just emit
    /// audio. A bare post (no userInfo) plays the default whistle refrain.
    @objc private func handlePlayNotification(_ note: Notification) {
        playFromInfo(note.userInfo as? [String: String] ?? [:])
    }

    private func applyCodeSlide(x: Float, y: Float) {
        guard x.isFinite, y.isFinite else { return }
        cancelFxRelease()
        fxXGestureTarget = max(-1, min(Self.fxEchoEnabled ? 1 : 0, x))
        bendGestureTarget = max(-Self.bendRange, min(Self.bendRange, y))
        bendEaseAllChannels = true
        startBendEase()
    }

    @objc private func handleSlideNotification(_ note: Notification) {
        let info = note.userInfo as? [String: String] ?? [:]
        DispatchQueue.main.async { [weak self] in
            guard let self else { return }
            if let expression = Double(info["expression"] ?? ""), expression.isFinite {
                SingerFace.shared.setExpression(expression)
            }
            guard ["x","y","space","pitch"].contains(where: { info[$0] != nil }) else { return }
            let x = Float(info["x"] ?? "") ?? info["space"].flatMap(Float.init).map { -$0 } ?? self.fxX
            let y = Float(info["y"] ?? "") ?? info["pitch"].flatMap(Float.init).map { $0/12 } ?? self.bendAmount
            guard x.isFinite, y.isFinite else { return }
            self.singerPerformance.stop()
            self.applyCodeSlide(x: x, y: y)
            NSLog("🎚 slide: space %.3f, pitch %+.2f semitones", max(0,-x), y*12)
        }
    }

    @objc private func handleSingerPrepareNotification(_ note: Notification) {
        let info = note.userInfo as? [String:String] ?? [:]
        guard let id = info["prepareId"] else { return }
        DispatchQueue.main.async { [weak self] in
            guard let self else { return }
            if note.name.rawValue.hasSuffix("fleetReady") { self.singerPrepared.ready(id); return }
            guard !self.sungSequenceActive else { return }
            self.singerPrepared.prepare(id,info:info,singer:self.singer,format:self.menuBand.singerVoice.format)
        }
    }

    @objc private func handleGazeNotification(_ note: Notification) {
        let on = (note.userInfo?["on"] as? String ?? "1") != "0"
        DispatchQueue.main.async { on ? SingerGaze.shared.start() : SingerGaze.shared.stop() }
    }

    @objc private func handleStopNotification(_ note: Notification) {
        stopScore(broadcast: true)
    }

#if !MAC_APP_STORE
    /// True while the Juke disc is showing a room-guest state (this Mac
    /// rendering a channel of another Mac's room) rather than a real local
    /// Juke session — so we only ever hide what we ourselves showed.
    private var roomGuestShowing = false

    /// The ac-audio-room receiver touches /tmp/ac-room-guest.json every 5 s
    /// while it renders; fresh file = this Mac is someone's channel. Stale
    /// or missing (SIGKILL, network gone, room closed) and the badge
    /// retires itself within a poll or two.
    private func pollRoomGuestBeacon() {
        let path = "/tmp/ac-room-guest.json"
        let fm = FileManager.default
        guard let attrs = try? fm.attributesOfItem(atPath: path),
              let modified = attrs[.modificationDate] as? Date,
              Date().timeIntervalSince(modified) < 12,
              let data = fm.contents(atPath: path),
              let obj = try? JSONSerialization.jsonObject(with: data) as? [String: Any] else {
            if roomGuestShowing {
                roomGuestShowing = false
                jukeStatusItem?.hide()
            }
            return
        }
        guard let item = jukeStatusItem else { return }
        // Never cover a real Juke display with the guest badge.
        guard roomGuestShowing || !item.isShowing else { return }
        let channel = (obj["channel"] as? String ?? "guest").uppercased()
        let host = obj["host"] as? String ?? "room"
        if !roomGuestShowing {
            roomGuestShowing = true
            // One banner per engagement: which channel this Mac just became.
            let banner = NSUserNotification()
            banner.title = "Room audio engaged"
            banner.informativeText = "This Mac is the \(channel) channel of \(host)'s room."
            NSUserNotificationCenter.default.deliver(banner)
        }
        item.update(title: "room \(channel) ← \(host)", artist: "",
                    disc: nil, playing: true)
    }
#endif

    /// See the `.fluoddity` observer registration for the userInfo contract.
    /// Order matters: seed/mutate first, then the enable flip, so one posting
    /// can pick a genome and switch on in the same breath.
    @objc private func handleFluoddityNotification(_ note: Notification) {
        let info = note.userInfo as? [String: String] ?? [:]
        DispatchQueue.main.async { [weak self] in
            guard let self = self else { return }
            if let s = info["seed"], let seed = UInt32(s) {
                self.menuBand.setFluodditySeed(seed)
            }
            if let m = info["mutate"], let amount = Float(m) {
                self.menuBand.mutateFluoddity(amount: amount)
            }
            if let e = info["enabled"] {
                self.menuBand.setFluoddityBackend(e == "1" || e.lowercased() == "true")
            }
        }
    }

    /// Cease the current score: cancel every pending onset, silence all voices,
    /// and clear the transport + robot badge. `broadcast` relays the stop over
    /// the fleet so a Stop on ANY machine halts the whole performance.
    func stopScore(broadcast: Bool) {
        DispatchQueue.main.async { [weak self] in
            guard let self = self else { return }
            self.singerPrepared.cancelAll()
            self.playGeneration += 1            // pending onsets become no-ops
            self.singerPerformance.stop()
            self.applyCodeSlide(x: 0, y: 0)
            if self.sungSequenceActive {
                NSLog("⏹ SEQUENCE END")
                self.sungSequenceActive = false
                self.menuBand.keepEngineWarm = false
            }
            self.menuBand.stopAllSingers()      // drop any queued sung line (sim slots too)
            self.menuBand.panic()               // silence anything ringing
            if self.menuBand.percussionSplit { self.menuBand.percussionSplit = false }
            self.menuBand.octaveShift = 0
            KeyboardIconRenderer.scoreTitle = nil
            KeyboardIconRenderer.scoreStart = 0
            KeyboardIconRenderer.scoreEnd = 0
            LyricCaption.hideAll()
            SingerFace.hideAll()
            self.fleetDriveUntil = 0
            self.fleetClearTimer?.invalidate()
            KeyboardIconRenderer.fleetDriving = false
            self.updateIcon()
            if broadcast { self.fleet.send(["t": "stop"]) }
        }
    }

    /// Finder double-click / `open` of a `.mbscore` document lands here.
    func application(_ application: NSApplication, open urls: [URL]) {
        for url in urls where url.pathExtension.lowercased() == "mbscore" {
            playScoreFile(url)
        }
    }

    /// Play a `.mbscore` composition on THIS Menu Band — the machine you
    /// double-clicked on becomes the host. Reads the JSON and fires every voice
    /// at one shared start instant so the whole arrangement renders locally
    /// (in sync, robot badge lit). No conductor, no ssh — just open the file.
    /// A collection (`tracks` naming sibling scores, no `voices`) opens to its
    /// track list instead; picking a track comes back through here.
    func playScoreFile(_ url: URL) {
        guard let data = try? Data(contentsOf: url),
              let obj = try? JSONSerialization.jsonObject(with: data) as? [String: Any] else {
            NSLog("🎼 mbscore: could not read \(url.lastPathComponent)")
            return
        }
        if obj["voices"] == nil, let tracks = obj["tracks"] as? [[String: Any]] {
            NSLog("🎼 mbscore collection: \(obj["title"] as? String ?? url.lastPathComponent) — \(tracks.count) track(s)")
            ScoreTrackListController.present(collection: url, obj: obj,
                play: { [weak self] track in self?.playScoreFile(track) },
                stop: { [weak self] in self?.stopScore(broadcast: false) })
            return
        }
        guard let voices = obj["voices"] as? [[String: Any]] else {
            NSLog("🎼 mbscore: \(url.lastPathComponent) carries neither voices nor tracks")
            return
        }
        let bpm = obj["bpm"].map { "\($0)" } ?? "120"
        let lead = (obj["lead"] as? Double) ?? 3.0
        let epoch = String(format: "%.3f", Date().timeIntervalSince1970 + max(0.3, lead))
        NSLog("🎼 mbscore host play: \(obj["title"] as? String ?? url.lastPathComponent) — \(voices.count) voice(s)")
        // Lab scores can request a local synth-only take. Recording begins
        // before the shared downbeat and stops after the longest declared
        // track, producing a concrete WAV/DMG for level and sidechain QA.
        #if !MAC_APP_STORE
        if obj["record"] as? Bool == true {
            let beat = 60.0 / max(1, Double(bpm) ?? 120)
            let longestBeats = voices.flatMap { voice in
                ["notes", "notes2", "notes3", "notes4"].compactMap {
                    voice[$0] as? String
                }
            }.map { spec in
                spec.split(separator: ",").reduce(0.0) { total, token in
                    let parts = token.split(separator: ":")
                    return total + (parts.count == 2 ? (Double(parts[1]) ?? 0) : 0)
                }
            }.max() ?? 0
            menuBand.startSynthOnlyRecording()
            let stopAfter = max(0.3, lead) + longestBeats * beat + 0.8
            DispatchQueue.main.asyncAfter(deadline: .now() + stopAfter) { [weak self] in
                guard let self else { return }
                self.menuBand.stopTapeNow()
                DispatchQueue.global(qos: .userInitiated).async {
                    let saved = self.menuBand.saveStoppedTakeToDesktop()
                    NSLog("MenuBand mix-test take saved → \(saved?.path ?? "none")")
                }
            }
        }
        #endif
        let title = obj["title"] as? String
        for voice in voices {
            var info: [String: String] = ["bpm": bpm, "startEpoch": epoch]
            if let title { info["title"] = title }
            for (k, v) in voice where k != "name" { info[k] = "\(v)" }
            playFromInfo(info)
        }
    }

    /// Light the chip's robot badge through `end` (Unix seconds). Called by
    /// synced `play`/`say` cues so the menubar shows "a machine is driving me"
    /// for the length of a fleet performance. Extends the window if a later
    /// cue reaches further; a one-shot timer drops the badge when it lapses.
    private func markFleetActive(until end: TimeInterval) {
        DispatchQueue.main.async { [weak self] in
            guard let self = self else { return }
            self.fleetDriveUntil = max(self.fleetDriveUntil, end)
            KeyboardIconRenderer.fleetDriving = true
            self.updateIcon()
            self.fleetClearTimer?.invalidate()
            let delay = max(0.2, self.fleetDriveUntil - Date().timeIntervalSince1970)
            self.fleetClearTimer = Timer.scheduledTimer(withTimeInterval: delay,
                                                        repeats: false) { [weak self] _ in
                guard let self = self else { return }
                KeyboardIconRenderer.fleetDriving = false
                self.updateIcon()
            }
        }
    }

    /// Parse a play spec (from a distributed notification or a fleet message)
    /// and schedule it. Keys are documented on handlePlayNotification.
    func playFromInfo(_ info: [String: String]) {
        var info = info
        // A closed lid at cue time: this member sings "open me" to the
        // score's notes instead of its words (LidState.swift).
        if let lyrics = info["lyrics"], !lyrics.isEmpty, Self.lidIsClosed() {
            info["lyrics"] = Self.openMeLyrics(for: lyrics)
            NSLog("▶ lid closed — singing \"open me\" to the score")
        }
        let prepared = info["preparedId"].flatMap { singerPrepared.take($0,info:info) }
        if info["preparedId"] != nil && prepared == nil {
            NSLog("Trio prepared play rejected: missing/stale/mismatched preparation")
            return
        }
        if prepared != nil {
            guard let epoch = Double(info["startEpoch"] ?? ""), epoch.isFinite,
                  epoch-Date().timeIntervalSince1970 >= 2 else {
                NSLog("Trio prepared play rejected: insufficient scheduling lead"); return
            }
        }
        let program = UInt8(info["program"] ?? "") ?? 78
        let bpm = Double(info["bpm"] ?? "") ?? 132
        let velocity = UInt8(info["velocity"] ?? "") ?? 100
        // Shared start instant (see `startEpoch` above). 0.2s minimum so a
        // local post still gets a beat for the program change to settle.
        var leadIn = 0.2
        if let epoch = Double(info["startEpoch"] ?? "") {
            leadIn = max(0.2, epoch - Date().timeIntervalSince1970)
        }
        let beat = 60.0 / max(1, bpm)
        // Up to four parallel voices share the same start instant: `notes`
        // plus `notes2`/`notes3`/`notes4`. Each can carry its own
        // `velocity`/`velocity2`/… (falling back to the shared velocity).
        // That lets ONE post lay a drum kit — kick, snare, hat on separate
        // tracks — optionally under a melody. A bare post (no `notes`) plays
        // the default whistle refrain.
        var tracks: [(spec: String, vel: UInt8)] = []
        for suffix in ["", "2", "3", "4"] {
            guard let s = info["notes" + suffix] else { continue }
            let v = UInt8(info["velocity" + suffix] ?? "") ?? velocity
            tracks.append((s, v))
        }
        if tracks.isEmpty {
            tracks.append(("67:1,72:1,76:1,79:1,81:2,79:1,76:1,74:1,76:1,79:1,76:1,72:3,r:1",
                           velocity))
        }
        // `lyrics` makes the first track a SUNG voice: its notes light the
        // keys but the instrument stays silent — the singer sounds them.
        let sung = SungLine(info: info, bpm: bpm)
        NSLog("▶ play keys: %@ · lyrics=%@", info.keys.sorted().joined(separator: ","), info["lyrics"].map { "\($0.count) chars" } ?? "nil")

        // Log and bracket each sequence. A synced cue carrying lyrics is a
        // conducted sung sequence: keep the engine warm for its whole length
        // so the singer never hits the idle-pause clock hole, and let Escape
        // cancel it.
        let isSungSequence = info["lyrics"] != nil && info["startEpoch"] != nil
        if isSungSequence {
            NSLog("▶ SEQUENCE START: %@ · bpm=%@ · voice=%@",
                  info["title"] ?? "(untitled)", info["bpm"] ?? "?", info["singVoice"] ?? "?")
            self.sungSequenceActive = true
            self.menuBand.keepEngineWarm = true
        }

        // Fleet tell: a synced cue (carries startEpoch) means a conductor is
        // driving us — light the robot badge through the end of the longest
        // track so it stays lit for the whole part, then auto-clears.
        let syncEpoch = Double(info["startEpoch"] ?? "")
        if let epoch = syncEpoch {
            let maxBeats = tracks.map { track in
                track.spec.split(separator: ",").reduce(0.0) { acc, tok in
                    let p = tok.split(separator: ":")
                    return acc + (p.count == 2 ? (Double(p[1]) ?? 0) : 0)
                }
            }.max() ?? 0
            markFleetActive(until: epoch + maxBeats * beat + 0.5)
            let recv = Date().timeIntervalSince1970
            NSLog("⏱️ cue target=%.3f recv=%.3f lead=%.0fms bpm=%.0f tracks=%d",
                  epoch, recv, (epoch - recv) * 1000, bpm, tracks.count)
        }

        // `sim=i/n`: the simulator — this payload is member i of n, all on
        // this one machine: its own singer node (panned), a tile-sized face
        // and caption instead of the whole display.
        let simSlot = SingerFace.SimSlot(info["sim"])
        // `corner=1|<pt>`: the preview — a small ghost tile under the menu-bar
        // keys on this body, resting between its lines; the voice stays the
        // shared singer.
        let cornerSlot = SingerFace.SimSlot.corner(info["corner"])
        let tileSlot = simSlot ?? cornerSlot
        DispatchQueue.main.async { [weak self] in
            guard let self = self else { return }
            // Stop may have invalidated the prepared cache between receipt
            // and this main-queue turn. Never revive that cancelled take.
            if let id = info["preparedId"], self.singerPrepared.take(id,info:info) == nil { return }
            let gen = self.playGeneration   // stop bumps this to cancel onsets
            // A conducted melody should play THROUGH an active Fluoddity
            // ecosystem, not silently yank it back to GM — only switch
            // programs when the post names one explicitly (or nothing
            // special is active).
            if info["program"] != nil
                || self.menuBand.instrumentBackend != .fluoddity {
                self.menuBand.setMelodicProgram(program)
            }
            // Surface the instrument change on the menubar chip immediately —
            // a conducted part switching patch should read like a user picking
            // an instrument, not change silently under the hood.
            self.updateIcon()

            // Wall-clock anchor: schedule every onset to an ABSOLUTE instant
            // (a shared epoch), not a relative offset from now — no per-note
            // drift, and both machines lock to the exact same targets. Convert
            // each target epoch to a mach-time deadline (low leeway, high
            // precision) via a single (wall, uptime) anchor captured now.
            let downbeatEpoch = syncEpoch ?? (Date().timeIntervalSince1970 + leadIn)
            if syncEpoch != nil { self.fleetHits.removeAll(keepingCapacity: true) }
            let anchorWall = Date().timeIntervalSince1970
            let anchorUp = DispatchTime.now()
            func at(_ epoch: Double) -> DispatchTime {
                let ns = (epoch - anchorWall) * 1_000_000_000
                return DispatchTime(uptimeNanoseconds: anchorUp.uptimeNanoseconds &+ UInt64(max(0, ns)))
            }

            // Drive this part like a person would, so the whole UI reacts.
            // Scan the tracks first: are there drums? what melodic register?
            var melodicNotes: [Int] = []
            var hasDrums = false
            for track in tracks {
                for token in track.spec.split(separator: ",") {
                    let p = token.split(separator: ":")
                    guard p.count == 2, p[0] != "r" else { continue }
                    if AppDelegate.drum(for: p[0]) != nil { hasDrums = true }
                    else if let m = Int(p[0]) { melodicNotes.append(m) }
                }
            }
            // Longest track = when the part ends (used to restore UI state).
            let partBeats = tracks.map { tr in
                tr.spec.split(separator: ",").reduce(0.0) { a, tok in
                    let q = tok.split(separator: ":")
                    return a + (q.count == 2 ? (Double(q[1]) ?? 0) : 0)
                }
            }.max() ?? 0
            let partEnd = leadIn + partBeats * beat + 0.3
            // Remember the score for the popover transport (title + window).
            if syncEpoch != nil {
                if let t = info["title"] { KeyboardIconRenderer.scoreTitle = t }
                KeyboardIconRenderer.scoreStart = downbeatEpoch
                KeyboardIconRenderer.scoreEnd = max(KeyboardIconRenderer.scoreEnd, downbeatEpoch + partBeats * beat + 0.4)
            }

            // (1) Drum mode: ANY part with drums enters percussion mode through
            //     the REAL toggle so the keyboard visibly arms the kit — exactly
            //     like pressing [ / ]. A drums-ONLY part arms the whole board; a
            //     part with melody too arms just the RIGHT octave (upper half =
            //     drums, lower half stays melodic) — the "drum overlay on one
            //     octave" a player would set up. Restored when the part ends.
            let hasMelody = !melodicNotes.isEmpty
            let priorLeft = self.menuBand.percussionLeft
            let priorRight = self.menuBand.percussionRight
            if hasDrums {
                DispatchQueue.main.asyncAfter(deadline: .now() + max(0, leadIn - 0.2)) { [weak self] in
                    guard let self = self else { return }
                    if hasMelody { self.menuBand.percussionRight = true }   // upper octave = drums
                    else { self.menuBand.percussionSplit = true }           // whole board = drums
                    self.menuBand.playPercussionToggleCue(on: true, pan: hasMelody ? 96 : 64)
                }
                DispatchQueue.main.asyncAfter(deadline: .now() + partEnd) { [weak self] in
                    guard let self = self else { return }
                    self.menuBand.percussionLeft = priorLeft
                    self.menuBand.percussionRight = priorRight
                }
            }

            // (2) Octave: shift the board so this part's register is in view and
            //     the UI octave indicator MOVES, like a user tapping octave up/
            //     down. When drums own the upper octave, center the melody on the
            //     LOWER octave so the two halves don't collide.
            let priorOctave = self.menuBand.octaveShift
            let melCenter = hasDrums ? 65 : 71
            var octShift = 0
            if hasMelody {
                let sorted = melodicNotes.sorted()
                let median = sorted[sorted.count / 2]
                octShift = max(-4, min(4, Int((Double(median - melCenter) / 12.0).rounded())))
                if octShift != priorOctave {
                    let s = octShift
                    DispatchQueue.main.asyncAfter(deadline: .now() + max(0, leadIn - 0.2)) { [weak self] in
                        self?.menuBand.octaveShift = s
                    }
                    DispatchQueue.main.asyncAfter(deadline: .now() + partEnd) { [weak self] in
                        self?.menuBand.octaveShift = priorOctave
                    }
                }
            }

            if let line = sung {
                // Heavy (speech + WORLD + render) off main; back here only to
                // check the generation and drop the buffer on the downbeat.
                // Line by line, in order: each line is scheduled the moment
                // it is ready, so line 1 sounds on the downbeat while the rest
                // of a long lyric is still rendering behind it.
                let voice = simSlot.map { self.menuBand.simSingerVoice($0) } ?? self.menuBand.singerVoice
                let lines = line.splitLines()
                func renderLine(_ i: Int) {
                    guard i < lines.count, self.playGeneration == gen else { return }
                    let accept: (SungRender?) -> Void = { [weak self] r in
                        guard let self = self, self.playGeneration == gen else { return }
                        if let r = r {
                            if prepared == nil { SingerPreparedPerformance.applyDynamics(r,line:lines[i],index:i,info:info) }
                            let lead = voice.schedule(r, atEpoch: downbeatEpoch + r.spanOffset)
                            NSLog("🎤 sing: line %d/%d scheduled %.2f s at downbeat %.3f + %.2f s (lead %+.0f ms, %d/%d notes, peak %.3f)",
                                  i + 1, lines.count, r.duration, downbeatEpoch, r.spanOffset, lead * 1000,
                                  r.notesUsed, r.noteCount, r.peak)
                        } else {
                            NSLog("🎤 sing: line %d/%d — nothing to sing", i + 1, lines.count)
                        }
                        renderLine(i + 1)
                    }
                    if let prepared { accept(i < prepared.count ? prepared[i] : nil) }
                    else { self.singer.render(lines[i], into:voice.format, completion:accept) }
                }
                renderLine(0)
            }

            // Captions: the sung line on screen, the syllable being sung lit.
            // Follows track 0's onsets — the same clock that lights the keys —
            // so the words keep time even when the singer runs late.
            var captionLines: [[String]] = []
            var lineOfSyllable: [Int] = []
            var syllableText: [String] = []
            var lineStart: [Int] = []
            // `captionMode=word`: only the word being sung is up, syllable by
            // syllable, nothing before or after it (jeffrey, TIAT, Oct 22).
            let captionWord = info["captionMode"] == "word"
            var wordOfSyllable: [Int] = []     // global word index per syllable
            var sylInWord: [Int] = []
            var wordText: [String] = []
            if let line = sung, info["caption"] != "0" {
                for lt in line.lineTokens {
                    let li = captionLines.count
                    captionLines.append(lt)
                    lineStart.append(lineOfSyllable.count)
                    for t in lt {
                        let wi = wordText.count
                        wordText.append(t)
                        for (j, syl) in t.split(separator: "-").enumerated() {
                            lineOfSyllable.append(li); syllableText.append(String(syl))
                            wordOfSyllable.append(wi); sylInWord.append(j)
                        }
                    }
                }
            }
            let captionAccent = LyricCaption.color(hex: info["captionColor"])
            let captionSize = CGFloat(Double(info["captionSize"] ?? "") ?? 0)
            let caption = LyricCaption.at(tileSlot)
            let face = SingerFace.at(tileSlot)
            if simSlot == nil { self.menuBand.singerVoice.face = face }   // the jaw meter reaches the tile
            if let performance = SingerPerformance.decode(info["performance"]) {
                face.configure(epoch: downbeatEpoch, bpm: bpm, expression: performance.expression)
                self.singerPerformance.play(performance, epoch: downbeatEpoch, bpm: bpm) { [weak self] x,y in
                    self?.applyCodeSlide(x: x, y: y)
                }
                NSLog("🎭 performance: %d slide keys; expression %.2f", performance.keys.count, performance.expression)
            }
            // `face=neo|blueberry|blush` puts the member's cartoon face up for
            // the sung part; its mouth follows the same onsets.
            let faceMember = (info["face"] ?? "0") == "0" ? nil : info["face"]
            // `faceAlpha=0.7` — the skin becomes a translucent wash (default flat).
            // `gaze=0` — leave the lid camera off (default: eyes follow the room).
            let faceAlpha = CGFloat(Double(info["faceAlpha"] ?? "") ?? (cornerSlot != nil ? 0.72 : 1))
            let faceGaze = (info["gaze"] ?? "1") != "0"
            if cornerSlot != nil, let fm = faceMember {
                // the ghost is up from the downbeat, resting until its first line
                DispatchQueue.main.asyncAfter(deadline: at(downbeatEpoch - 0.6)) { [weak self] in
                    guard let self = self, self.playGeneration == gen else { return }
                    face.show(member: fm, accent: captionAccent, skin: faceAlpha, gaze: faceGaze)
                    face.rest(true)
                }
            }
            var sylIndex = 0

            for (ti, track) in tracks.enumerated() {
                var t = leadIn  // wait for the shared start instant (or 0.2s)
                let vel = track.vel
                let lightOnly = sung != nil && ti == 0
                for token in track.spec.split(separator: ",") {
                    let parts = token.split(separator: ":")
                    guard parts.count == 2, let beats = Double(parts[1]) else { continue }
                    let dur = beats * beat
                    let sym = parts[0]
                    if sym == "r" { t += dur; continue }   // rest
                    let onAt = t
                    if let drum = AppDelegate.drum(for: sym) {
                        // Percussion one-shot — route through the SAME visible
                        // path a drum keypress uses: hit the kit AND light the
                        // corresponding pad, so the keyboard animates like a
                        // person is drumming (not a silent engine hit).
                        let litNote = AppDelegate.drumLightNote(for: sym)
                        let onEpoch = downbeatEpoch + (onAt - leadIn)
                        let offEpoch = onEpoch + max(0.025, dur * 0.9)
                        DispatchQueue.main.asyncAfter(deadline: at(onEpoch)) { [weak self] in
                            guard let self = self, self.playGeneration == gen else { return }
                            // The face jumps on every kick; velocity 0 is a silent kick
                            // (another member sounds it) so all faces land together.
                            if drum == .kick, faceMember != nil { face.kick() }
                            guard vel > 0 else { return }
                            let group = self.menuBand.percussionNoteOn(
                                drum, velocity: vel, pan: 64, accent: false
                            )
                            self.menuBand.drumLitOn(litNote)
                            if syncEpoch != nil { self.fleetHits.append((onEpoch, Date().timeIntervalSince1970)) }
                            DispatchQueue.main.asyncAfter(deadline: at(offEpoch)) { [weak self] in
                                self?.menuBand.percussionNoteOff(group)
                                self?.menuBand.drumLitOff(litNote)
                            }
                        }
                    } else if let midi = UInt8(sym) {
                        // Melodic note via the real tap path (lights keys + waveform).
                        // Hold for most of the slot; a small gap keeps repeated
                        // notes articulated instead of slurring into one.
                        let offAt = t + dur * 0.9
                        // Lit cell = the note as seen under the part's octave
                        // shift, folded into the visible board (C4–B5). With the
                        // octave indicator moved to match, the RIGHT key lights
                        // in the RIGHT register — like a user who octave-shifted
                        // then pressed the key. Audio still sounds the true pitch.
                        // When drums own the upper octave, keep melody in the
                        // lower half (60–71); otherwise the full board (60–83).
                        let melHi = hasDrums ? 71 : 83
                        var disp = Int(midi) - octShift * 12
                        while disp < 60 { disp += 12 }
                        while disp > melHi { disp -= 12 }
                        let display = UInt8(disp)
                        let onEpoch = downbeatEpoch + (onAt - leadIn)
                        let offEpoch = downbeatEpoch + (offAt - leadIn)
                        if lightOnly {
                            let si = sylIndex
                            sylIndex += 1
                            if si < lineOfSyllable.count {
                                let li = lineOfSyllable[si], k = si - lineStart[li]
                                let words = captionLines[li]
                                let syl = syllableText[si]
                                if k == 0 {
                                    DispatchQueue.main.asyncAfter(deadline: at(onEpoch - 0.4)) { [weak self] in
                                        guard let self = self, self.playGeneration == gen else { return }
                                        if !captionWord { caption.show(line: li, tokens: words, accent: captionAccent, size: captionSize) }
                                        if si == 0, let fm = faceMember { face.show(member: fm, accent: captionAccent, skin: faceAlpha, gaze: faceGaze) }
                                        if faceMember != nil { face.rest(false) }
                                    }
                                }
                                if captionWord {
                                    // The word lands a frame ahead of its first syllable and
                                    // is replaced by the next word; each syllable pops in turn.
                                    let wi = wordOfSyllable[si], j = sylInWord[si], wordLine = 100_000 + wi
                                    DispatchQueue.main.asyncAfter(deadline: at(onEpoch - 0.03)) { [weak self] in
                                        guard let self = self, self.playGeneration == gen else { return }
                                        if j == 0 { caption.show(line: wordLine, tokens: [wordText[wi]], accent: captionAccent, size: captionSize, single: true) }
                                        caption.highlight(line: wordLine, syllable: j)
                                    }
                                    let lastOfWord = si + 1 == wordOfSyllable.count || wordOfSyllable[si + 1] != wi
                                    if lastOfWord {
                                        DispatchQueue.main.asyncAfter(deadline: at(offEpoch + 0.45)) { [weak self] in
                                            guard let self = self, self.playGeneration == gen else { return }
                                            caption.hide(line: wordLine)
                                        }
                                    }
                                } else {
                                    DispatchQueue.main.asyncAfter(deadline: at(onEpoch)) { [weak self] in
                                        guard let self = self, self.playGeneration == gen else { return }
                                        caption.highlight(line: li, syllable: k)
                                    }
                                }
                                // lips lead the sound by a frame or two, never behind
                                if faceMember != nil {
                                    DispatchQueue.main.asyncAfter(deadline: at(onEpoch - 0.05)) { [weak self] in
                                        guard let self = self, self.playGeneration == gen else { return }
                                        face.onset(syl, hold: dur)
                                    }
                                }
                                if si + 1 == lineOfSyllable.count || lineOfSyllable[si + 1] != li {
                                    DispatchQueue.main.asyncAfter(deadline: at(offEpoch + 1.2)) { [weak self] in
                                        guard let self = self, self.playGeneration == gen else { return }
                                        if !captionWord { caption.hide(line: li) }
                                        if faceMember != nil { face.rest(true) }
                                    }
                                }
                                if si + 1 == lineOfSyllable.count, faceMember != nil {
                                    DispatchQueue.main.asyncAfter(deadline: at(offEpoch + 1.8)) { [weak self] in
                                        guard let self = self, self.playGeneration == gen else { return }
                                        face.hide()
                                    }
                                }
                            }
                            // Sung note: the refcounted visual-only lit path
                            // (drumLitOn is just "hold this cell lit").
                            DispatchQueue.main.asyncAfter(deadline: at(onEpoch)) { [weak self] in
                                guard let self = self, self.playGeneration == gen else { return }
                                self.menuBand.drumLitOn(display)
                            }
                            DispatchQueue.main.asyncAfter(deadline: at(offEpoch)) { [weak self] in
                                self?.menuBand.drumLitOff(display)
                            }
                            t += dur
                            continue
                        }
                        DispatchQueue.main.asyncAfter(deadline: at(onEpoch)) { [weak self] in
                            guard let self = self, self.playGeneration == gen else { return }
                            self.menuBand.startTapNote(midi, velocity: vel, displayNote: display)
                            if syncEpoch != nil { self.fleetHits.append((onEpoch, Date().timeIntervalSince1970)) }
                        }
                        DispatchQueue.main.asyncAfter(deadline: at(offEpoch)) { [weak self] in
                            self?.menuBand.stopTapNote(midi)
                        }
                    }
                    t += dur
                }
            }

            // Timing proof: after the part, log per-onset jitter (actual −
            // intended, ms) and a summary. Both machines target identical
            // `intended` epochs, so aligning their logs on `int=` shows the true
            // cross-machine skew. Logged after playback so it never perturbs it.
            if syncEpoch != nil {
                DispatchQueue.main.asyncAfter(deadline: at(downbeatEpoch + partBeats * beat + 0.4)) { [weak self] in
                    guard let self = self, !self.fleetHits.isEmpty else { return }
                    let hits = self.fleetHits.sorted { $0.intended < $1.intended }
                    let jit = hits.map { ($0.actual - $0.intended) * 1000 }
                    let n = Double(jit.count)
                    let mean = jit.reduce(0, +) / n
                    let sd = (jit.map { ($0 - mean) * ($0 - mean) }.reduce(0, +) / n).squareRoot()
                    let third = max(1, jit.count / 3)
                    let head = jit.prefix(third).reduce(0, +) / Double(third)
                    let tail = jit.suffix(third).reduce(0, +) / Double(third)
                    NSLog("⏱️ part done: n=%d mean=%.1f sd=%.1f min=%.1f max=%.1f drift(head→tail)=%.1f→%.1fms",
                          jit.count, mean, sd, jit.min() ?? 0, jit.max() ?? 0, head, tail)
                    for h in hits {
                        NSLog("⏱️ hit int=%.3f act=%.3f jit=%+.1fms", h.intended, h.actual, (h.actual - h.intended) * 1000)
                    }
                }
            }
        }
    }

    /// Map a `play` drum token to a kit voice. `k` kick · `s` snare ·
    /// `h` closed hat · `ho` open hat · `c` clap · `rd` ride · `cr` crash.
    private static func drum(for sym: Substring) -> MenuBandPercussion.Drum? {
        switch sym {
        case "k":  return .kick
        case "s":  return .snare
        case "h":  return .hatClosed
        case "ho": return .hatOpen
        case "c":  return .clap
        case "rd": return .ride
        case "cr": return .crash
        default:   return nil
        }
    }

    /// Which display-note (piano cell) each `play` drum lights while it fires,
    /// so a conducted beat animates the keyboard like a real drum keypress.
    /// Spread low→high across the visible board so a kit reads as motion:
    /// kick/snare/clap sit low, hats and cymbals up top.
    /// Drums light the UPPER octave (≥ lingerSplitMidi = 72) — the half armed
    /// for percussion — so a conducted beat animates the drum pads exactly where
    /// a player's armed keys would be, leaving the lower octave for melody.
    private static func drumLightNote(for sym: Substring) -> UInt8 {
        switch sym {
        case "k":  return 72   // kick  — low of the drum octave
        case "s":  return 74   // snare
        case "c":  return 73   // clap
        case "h":  return 78   // closed hat
        case "ho": return 80   // open hat
        case "rd": return 82   // ride
        case "cr": return 83   // crash
        default:   return 76
        }
    }

    /// Single entry point for all `engine.*` verbs. `userInfo` (string-valued):
    ///   start   — `bpm`, `chord` ("60,64,67"), `program`, `arp` ("0,1,2,1"
    ///             chord-tone indices, -1 = rest), `step` (beats/step),
    ///             `drums` ("k,h,s,h,…", empty = rest). Begins the loop and
    ///             holds the chord as a pad.
    ///   chord   — `chord` + `glide` (s): crossfade-morph the held chord; the
    ///             arpeggio follows the new tones automatically.
    ///   pattern — any of `arp`/`drums`/`bpm`/`step`: reshape the loop live
    ///             without stopping the sound.
    ///   stop    — `fade` (s): fade the pad out and halt the loop.
    @objc private func handleEngineNotification(_ note: Notification) {
        let info = note.userInfo as? [String: String] ?? [:]
        let verb = note.name.rawValue.components(separatedBy: ".").last ?? ""
        DispatchQueue.main.async { [weak self] in
            guard let self = self else { return }
            switch verb {
            case "start":
                self.engine.start(
                    bpm: Double(info["bpm"] ?? "") ?? 110,
                    chord: AppDelegate.parseBytes(info["chord"]),
                    program: UInt8(info["program"] ?? "") ?? 89,
                    arp: AppDelegate.parseInts(info["arp"]),
                    stepBeats: Double(info["step"] ?? "") ?? 0.5,
                    drums: AppDelegate.parseSteps(info["drums"]))
            case "chord":
                self.engine.morph(toChord: AppDelegate.parseBytes(info["chord"]),
                                  glide: Double(info["glide"] ?? "") ?? 1.5)
            case "pattern":
                if let a = info["arp"]   { self.engine.setArp(AppDelegate.parseInts(a)) }
                if let d = info["drums"] { self.engine.setDrums(AppDelegate.parseSteps(d)) }
                if let b = Double(info["bpm"] ?? "")  { self.engine.setBPM(b) }
                if let s = Double(info["step"] ?? "") { self.engine.setStepBeats(s) }
            case "stop":
                self.engine.stop(fade: Double(info["fade"] ?? "") ?? 0.6)
            case "listen":
                // Mic-driven tempo follow: detect the room's BPM and steer the
                // engine's loop to it. `on=0/false/off` stops listening.
                let off = ["0", "false", "off"].contains((info["on"] ?? "1").lowercased())
                if off {
                    self.micTempo?.stop()
                } else {
                    if self.micTempo == nil {
                        let mt = MenuBandMicTempo()
                        mt.onTempo = { [weak self] bpm in self?.engine.setBPM(bpm) }
                        self.micTempo = mt
                    }
                    // `kick=1`: hit a kick on every detected onset (beat follow),
                    // so the machine locks to the *phase* of the room's beat,
                    // not just its tempo.
                    if ["1", "true"].contains((info["kick"] ?? "").lowercased()) {
                        let v = UInt8(info["kickvel"] ?? "") ?? 122
                        // Kick fires from the phase-locked beat clock (steady +
                        // aligned), not raw onsets (jittery).
                        self.micTempo?.onBeat = { [weak self] in
                            self?.menuBand.engineDrum(.kick, velocity: v)
                        }
                    } else {
                        self.micTempo?.onBeat = nil
                    }
                    self.micTempo?.start()
                }
            default:
                break
            }
        }
    }

    /// Speak text via AVSpeechSynthesizer. userInfo: `text` (required),
    /// `voice` (a voice name like "Daniel"/"Samantha", an AVSpeech identifier,
    /// or a BCP-47 language), `rate` (0–1, default ~0.5), `pitch` (0.5–2),
    /// `volume` (0–1), `startEpoch` (UTC instant to speak at, for synced
    /// cross-machine dialogue/count-ins).
    @objc private func handleSayNotification(_ note: Notification) {
        let info = note.userInfo as? [String: String] ?? [:]
        guard let text = info["text"], !text.isEmpty else { return }
        let rate = Float(info["rate"] ?? "") ?? AVSpeechUtteranceDefaultSpeechRate
        let pitch = Float(info["pitch"] ?? "") ?? 1.0
        let volume = Float(info["volume"] ?? "") ?? 1.0
        let voiceName = info["voice"]
        var leadIn = 0.0
        if let epoch = Double(info["startEpoch"] ?? "") {
            leadIn = max(0, epoch - Date().timeIntervalSince1970)
            // Synced speech = a fleet performance (greeting / sign-off).
            // Keep the robot badge lit through the utterance (~13 chars/sec).
            markFleetActive(until: epoch + Double(text.count) / 13.0 + 0.7)
        }
        DispatchQueue.main.asyncAfter(deadline: .now() + leadIn) { [weak self] in
            let u = AVSpeechUtterance(string: text)
            u.rate = rate
            u.pitchMultiplier = max(0.5, min(2.0, pitch))
            u.volume = max(0, min(1, volume))
            if let name = voiceName, let v = AppDelegate.speechVoice(named: name) {
                u.voice = v
            }
            self?.speechSynth.speak(u)
        }
    }

    /// Conductor trigger (local): play `notesSelf` here and relay `notesPeer`
    /// to the connected Multipeer peer, both at one shared instant (peer's
    /// clock = mine + the measured offset). userInfo: program/bpm/velocity/lead
    /// + notesSelf + notesPeer. No ssh, no LAN — the relay rides Bluetooth/AWDL.
    @objc private func handleFleetPlayNotification(_ note: Notification) {
        let info = note.userInfo as? [String: String] ?? [:]
        let lead = Double(info["lead"] ?? "") ?? 1.2
        let startLocal = Date().timeIntervalSince1970 + lead
        var mine = info
        mine["notes"] = info["notesSelf"] ?? ""
        mine["startEpoch"] = String(format: "%.3f", startLocal)
        mine.removeValue(forKey: "notesSelf")
        mine.removeValue(forKey: "notesPeer")
        playFromInfo(mine)
        if let off = fleet.firstPeerOffset {
            fleet.send([
                "t": "play",
                "program": info["program"] ?? "78",
                "bpm": info["bpm"] ?? "132",
                "velocity": info["velocity"] ?? "100",
                "notes": info["notesPeer"] ?? "",
                "startEpoch": String(format: "%.3f", startLocal + off),
            ])
        }
    }

    /// Speak the fleet connection state — audible test feedback over ssh.
    @objc private func handleFleetStatusNotification(_ note: Notification) {
        DispatchQueue.main.async { [weak self] in
            guard let self = self else { return }
            let peers = self.fleet.connectedPeers.map { $0.displayName }
            let txt: String
            if peers.isEmpty {
                txt = "No peers connected yet."
            } else {
                let off = Int((self.fleet.firstPeerOffset ?? 0) * 1000)
                txt = "Connected to \(peers.joined(separator: ", ")). Offset \(off) milliseconds."
            }
            self.speechSynth.speak(AVSpeechUtterance(string: txt))
        }
    }

    /// Resolve a `say` voice: exact AVSpeech identifier, then voice name
    /// (case-insensitive, exact then contains), then a BCP-47 language.
    private static func speechVoice(named s: String) -> AVSpeechSynthesisVoice? {
        let all = AVSpeechSynthesisVoice.speechVoices()
        if let v = all.first(where: { $0.identifier == s }) { return v }
        let lower = s.lowercased()
        if let v = all.first(where: { $0.name.lowercased() == lower }) { return v }
        if let v = all.first(where: { $0.name.lowercased().contains(lower) }) { return v }
        return AVSpeechSynthesisVoice(language: s)
    }

    private static func parseBytes(_ s: String?) -> [UInt8] {
        (s ?? "").split(separator: ",").compactMap {
            UInt8($0.trimmingCharacters(in: .whitespaces))
        }
    }
    private static func parseInts(_ s: String?) -> [Int] {
        (s ?? "").split(separator: ",").compactMap {
            Int($0.trimmingCharacters(in: .whitespaces))
        }
    }
    /// Comma-split keeping empties so a `drums` pattern preserves its rests.
    private static func parseSteps(_ s: String?) -> [String] {
        guard let s = s, !s.isEmpty else { return [] }
        return s.split(separator: ",", omittingEmptySubsequences: false)
            .map { $0.trimmingCharacters(in: .whitespaces) }
    }

    @objc private func handleShowManualNotification(_ note: Notification) {
        debugLog("handleShowManualNotification received")
        DispatchQueue.main.async { AppDelegate.openTips() }
    }

    /// Open the Menu Band manual ("Tips").
    ///
    /// Prefer the real macOS Help Viewer — classic, searchable, indexed. The
    /// `.help` book is bundled in Resources/ and registered via the
    /// CFBundleHelpBook* keys, so `showHelp(nil)` opens it. But Help Viewer can
    /// silently no-op for a menu-bar (LSUIElement) app, and `showHelp` reports
    /// nothing back — so we check whether Help Viewer actually came up and, if
    /// not, fall back to our own `WKWebView` window (which loads the SAME
    /// bundled book, never the website). Either way the `.help` bundle stays
    /// the single content source.
    /// Open Settings. Centralized here for the same reason as `openTips` — the
    /// About window has no `MenuBandController` reference, and the controller
    /// is what the Haptics toggle writes through.
    static func openSettings() {
        NSApplication.shared.activate(ignoringOtherApps: true)
        let controller = (NSApp.delegate as? AppDelegate)?.menuBand
        SettingsWindowController.showOrFocus(menuBand: controller)
    }

    static func openTips() {
        NSApplication.shared.activate(ignoringOtherApps: true)

        guard helpBookIsBundled() else {
            TipsWindowController.show()
            return
        }

        NSApplication.shared.showHelp(nil)
        // Give helpd a beat to launch Help Viewer; if it didn't, show our own.
        DispatchQueue.main.asyncAfter(deadline: .now() + 0.7) {
            if !helpViewerIsRunning() {
                TipsWindowController.show()
            }
        }
    }

    /// The Apple Help book is present in the app bundle (Resources/). When it
    /// isn't — e.g. an unusual build layout — skip Help Viewer entirely.
    private static func helpBookIsBundled() -> Bool {
        Bundle.main.url(forResource: "MenuBand", withExtension: "help") != nil
    }

    /// Whether macOS Help Viewer is running, used to tell if `showHelp` took.
    private static func helpViewerIsRunning() -> Bool {
        NSWorkspace.shared.runningApplications.contains {
            $0.bundleIdentifier == "com.apple.helpviewer"
        }
    }

    @objc private func handleShowAboutNotification(_ note: Notification) {
        debugLog("handleShowAboutNotification received")
        DispatchQueue.main.async { [weak self] in
            guard let self = self else {
                debugLog("handleShowAboutNotification: self gone")
                return
            }
            guard let vc = self.popoverVC else {
                debugLog("handleShowAboutNotification: popoverVC nil")
                return
            }
            // showAboutPanel rebuilds the AboutWindowController each
            // call, so repeated triggers are safe — they swap a fresh
            // window in and toss the previous one.
            debugLog("handleShowAboutNotification: presenting About")
            vc.showAboutPanel(nil)
        }
    }

    private func showPopover() {
        debugLog("showPopover entry; isPopoverPanelShown=\(isPopoverPanelShown)")
        // Safety: clear any stranded pitch-bend cursor-hide. CGDisplayHide/
        // Show are reference-counted and an interrupted bend (focus lost
        // mid-gesture) can leak a hide that leaves the cursor invisible —
        // restore it whenever the popover opens so the pointer is always
        // present over the popover.
        showSystemCursorIfNeeded()
        guard let button = statusItem.button,
              let buttonWindow = button.window else {
            debugLog("showPopover: no button/window — bail")
            return
        }
        // If we slept since the last open, the cached theme may be
        // stale — re-evaluate against the live system appearance
        // and trigger a retint pass before the popover is shown so
        // the colors are fresh on this open.
        let nowDark = NSApp.effectiveAppearance.bestMatch(
            from: [.aqua, .darkAqua]) == .darkAqua
        if nowDark != lastObservedDarkMode {
            lastObservedDarkMode = nowDark
            systemAppearanceChanged()
        }
        popoverVC?.syncFromController()
        if isPopoverPanelShown {
            closePopover(restoreFocus: true)   // the note clicked again
        } else {
            guard let vc = popoverVC else { return }
            // The popover's own FLUODDITY strip covers the TV's job while
            // it's open.
            FluoddityTV.shared.hide()
            // Force the VC's view to lay out so we have its real
            // preferredContentSize before stuffing it into the panel.
            _ = vc.view
            vc.view.layoutSubtreeIfNeeded()
            let contentSize = vc.preferredContentSize.width > 0
                ? vc.preferredContentSize
                : vc.view.fittingSize
            // Hand the floating-panel delegate the popover's width
            // so its predicted (pre-show) anchor lines up with the
            // live frame — keeps the panel from hopping the first
            // time the popover opens.
            pianoWaveformWindowDelegate.popoverPreferredWidth = contentSize.width

            let panel = MenuBandPopoverPanel(
                content: vc.view,
                contentSize: contentSize)

            // When the popover is key (quiet-focus + popover open), it — not
            // the invisible capture panel — sees key-equivalents. Route ⌘/⌥+
            // letter chords through the same local note path so they chord
            // consistently and shadow Cut/Copy/etc. for mapped note keys
            // (⌘ = major, ⌥ = minor, ⌘+⌥ = sus).
            panel.keyEquivalentHandler = { [weak self] event in
                guard let self = self else { return false }
                let flags = event.modifierFlags
                guard flags.contains(.command) || flags.contains(.control)
                    || flags.contains(.option) else { return false }
                return self.menuBand.handleLocalKey(
                    keyCode: event.keyCode, isDown: true,
                    isRepeat: event.isARepeat, flags: flags)
            }

            // Grow / shrink the whole popover when the notation staff
            // slides in or out (metronome on/off), keeping the top edge
            // pinned under the menubar.
            vc.onRequestResize = { [weak panel] size in
                // Snap (not animate) the panel to its new height: the top
                // edge stays pinned under the menubar and the BOTTOM drops
                // to reserve the picker's space instantly, so the content
                // above never reflow-bounces while a frame animation catches
                // up. The picker fills the new bottom space in place.
                panel?.resizeContent(to: size, animated: false)
            }

            // Show the floating piano FIRST so its frame is known and
            // we can flush the popover's left edge against the
            // floating panel's right edge.
            pianoWaveformWindowDelegate.showCollapsedForPopover()
            updatePianoWaveformWindowSuppression()

            // Compute screen positions:
            //  • leftScreenX  = right edge of the floating piano panel
            //                  (so the popover sits flush against it)
            //  • topScreenY   = bottom of the menubar
            //  • arrowScreenX = horizontal center of the gear/note icon
            let imgSize = KeyboardIconRenderer.imageSize
            let bb = button.bounds
            let xOff = (bb.width - imgSize.width) / 2.0
            let latch = KeyboardIconRenderer.settingsRectPublic
            // latch is in base coords; the displayed icon is magnified, so
            // scale the gear center to land the popover arrow correctly.
            let gearLocal = NSPoint(x: xOff + latch.midX * KeyboardIconRenderer.iconScale, y: 0)
            let gearWindow = button.convert(gearLocal, to: nil)
            let gearScreen = buttonWindow.convertPoint(toScreen: gearWindow)
            let buttonScreenFrame = buttonWindow.convertToScreen(button.frame)
            let topScreenY = buttonScreenFrame.minY

            // Center the popover under the gear icon — the arrow tip
            // lands at the popover's horizontal midpoint and the
            // popover extends evenly to either side. Pairs with
            // the floating panel's snug-left placement so the icon
            // sits right at the seam between panel and popover.
            let leftScreenX: CGFloat = gearScreen.x - contentSize.width / 2

            panel.position(
                leftScreenX: leftScreenX,
                topScreenY: topScreenY,
                arrowScreenX: gearScreen.x)

            // Pair-and-show: panel goes up first, then we record the
            // ownership reference + arm focus/click-away monitors.
            let frontmost = NSWorkspace.shared.frontmostApplication
            appBeforePopover = frontmost?.bundleIdentifier == Bundle.main.bundleIdentifier
                ? nil
                : frontmost
            #if MAC_APP_STORE
            // Public NSTouch delivery needs a truly active app (see
            // MenuBandPopoverPanel.windowStyle); focus goes back on close.
            NSApp.activate(ignoringOtherApps: true)
            #endif
            // Direct build: the panel is nonactivating, so it takes key for
            // arrows and space without pulling the front app's focus away.
            panel.makeKeyAndOrderFront(nil)
            popoverPanel = panel
            debugLog("popover panel ordered front; visible=\(panel.isVisible) frame=\(panel.frame)")

            // Now that the popover's live frame is available
            // (popoverFrameProvider can read popoverPanel.frame),
            // re-anchor the floating piano panel so it lands at
            // the right spot on first show. Without this nudge the
            // panel uses the *predicted* popover frame — which is
            // close but not exact — and only snaps to the live
            // position on the first refresh trigger (e.g. a
            // keypress). User noticed: "when I press a keyboard
            // key the liquid popover is in the right place" —
            // fixing the cause here.
            pianoWaveformWindowDelegate.refresh()

            // [v1 cutoff] KidLisp TV panel removed — the popover no longer
            // spawns a child LCD screen / `$` piece chooser. The shared
            // KidLispState + floating aesthetic.computer web window (opened
            // from About) survive independently.

            // Arm local key capture so arrow keys + spacebar reach
            // our handler while the popover is up. The InstrumentList
            // used to be in the popover and grabbed keys via its
            // first-responder; once it moved to the floating panel
            // nothing was capturing arrows for the controller.
            if !localCapture.isArmed { localCapture.arm() }
            #if MAC_APP_STORE
            // The sandbox has no global focus gesture. Opening the focused
            // popover is the explicit user action that arms its public
            // NSTouch percussion surface; closing/unfocusing tears it down.
            prepareFocusedLocalFXIdle()
            #endif
            DispatchQueue.main.async { [weak panel] in
                panel?.makeKey()
            }

            // Public NSTouch delivery follows the hit-tested view's ancestry,
            // so capture on the popover chrome rather than an invisible sibling.
            panel.chrome.onTrackpadActiveChanged = { [weak self] active in
                self?.setTrackpadTouchActive(active)
            }
            #if MAC_APP_STORE
            panel.chrome.onTrackpadFrame = { [weak self] contacts, timestamp, callbackTime in
                guard self?.trackpadPluginConnected != true else { return }
                self?.handleTrackpadFrame(contacts, timestamp: timestamp,
                                          callbackTime: callbackTime)
            }
            #endif
            // Click-away monitor: clicks on OTHER apps close the popover.
            // In-app clicks (status item button, the popover itself) don't
            // fire global monitors and therefore don't dismiss — that's how
            // we keep the popover open while the user taps menubar piano
            // keys.
            if clickAwayMonitor == nil {
                clickAwayMonitor = NSEvent.addGlobalMonitorForEvents(
                    matching: [.leftMouseDown, .rightMouseDown]
                ) { [weak self] _ in
                    // macOS 27 hosts status items out of process, so a click
                    // on our own item also arrives here, ahead of
                    // `statusClicked`. Closing now would make that click
                    // reopen the popover instead of toggling it shut.
                    guard let self, !self.mouseIsOverStatusItem else { return }
                    // Out-of-process hosting can also report a press on the
                    // popover itself as global; that is not a click away.
                    if let frame = self.popoverPanel?.frame,
                       frame.contains(NSEvent.mouseLocation) { return }
                    self.closePopover()
                }
            }
            // Esc closes the popover when it has key focus.
            if popoverEscMonitor == nil {
                popoverEscMonitor = NSEvent.addLocalMonitorForEvents(
                    matching: [.keyDown]
                ) { [weak self] event in
                    if event.keyCode == 53 /* kVK_Escape */ {
                        self?.closePopover(restoreFocus: true)
                        return nil
                    }
                    return event
                }
            }
        }
    }

    // MARK: - Menubar waveform strip

    // MARK: - Octave swipe

    /// Two-finger trackpad scroll → octave step, dispatched
    /// app-wide via local NSEvent monitor. Filters to scroll
    /// events whose window is one of ours (menubar status item,
    /// popover panel, floating piano panel). Returns nil to
    /// consume the event when it's been claimed for octave
    /// stepping; returns the event unchanged otherwise so
    /// scrollable views (instrument list, etc) still get their
    /// natural scroll.
    private func handleOctaveScroll(event: NSEvent) -> NSEvent? {
        guard eventIsOverOurChrome(event) else { return event }
        // Ignore the post-fling momentum decay so a single flick
        // doesn't keep stepping past the user's intended landing
        // octave.
        if event.momentumPhase != [] { return event }
        if event.phase == .began { octaveScrollAccum = 0 }
        let dx = event.scrollingDeltaX
        let dy = event.scrollingDeltaY
        let delta = abs(dy) >= abs(dx) ? dy : dx
        if delta == 0 { return event }
        octaveScrollAccum += delta
        var stepped = false
        // Direction is FLIPPED from the raw scroll delta: a natural-scroll
        // swipe UP should raise the octave, but scrollingDeltaY is positive
        // when content moves up. Each real step (octave actually changed —
        // not clamped at ±4) fires a wood-block tick so the swipe has detents.
        while octaveScrollAccum >= Self.octaveScrollPxPerStep {
            let before = menuBand.octaveShift
            menuBand.stepOctave(delta: -1)
            if menuBand.octaveShift != before { menuBand.playOctaveTick(up: false) }
            octaveScrollAccum -= Self.octaveScrollPxPerStep
            stepped = true
        }
        while octaveScrollAccum <= -Self.octaveScrollPxPerStep {
            let before = menuBand.octaveShift
            menuBand.stepOctave(delta: 1)
            if menuBand.octaveShift != before { menuBand.playOctaveTick(up: true) }
            octaveScrollAccum += Self.octaveScrollPxPerStep
            stepped = true
        }
        // Consume the event so AppKit doesn't double-handle it
        // (e.g. the instrument list trying to scroll inside the
        // popover during a swipe meant for octave shifting).
        _ = stepped
        return nil
    }

    /// True when the scroll event originated over the menubar
    /// status item only. Popover + floating piano panel are
    /// explicitly EXCLUDED so their internal scroll regions
    /// (instrument list, sheet music PDF, etc) keep their own
    /// scroll behavior — octave swipe is reserved for the
    /// menubar piano icon itself.
    private func eventIsOverOurChrome(_ event: NSEvent) -> Bool {
        guard let window = event.window else { return false }
        return window === statusItem.button?.window
    }

    // MARK: - Pitch-bend gesture

    /// Central sink for "is a finger resting on the trackpad right now."
    /// Fed by BOTH the off-screen key-capture sensor panel (active when
    /// no other window is key — e.g. playing with the popover closed)
    /// AND the in-popover sensor (active while the popover is the key
    /// window). Either source flipping the flag lets the trackpad
    /// pitch-bend gesture engage; whichever currently owns the key
    /// window's responder chain is the one delivering indirect touches.
    /// Main-thread sink for every MultitouchSupport frame (direct-download
    /// build only). Maintains the live touch set, drives the reliable
    /// finger-down/up gate the dead NSTouch sensor never could, feeds the
    /// performance-surface transitions when a mode owns it, and keeps the
    /// overlay's touch dots fresh.
    private func handleTrackpadFrame(_ contacts: [TrackpadContact], timestamp: Double,
                                     callbackTime: Double) {
        let previousContacts = trackpadContactsByID
        let changes = TrackpadContactChanges.resolve(
            previous: previousContacts, contacts: contacts
        )
        trackpadContactsByID = changes.activeByID
        if trackpadPadMode == .mouse { return }   // pointer owns the trackpad
        #if MAC_APP_STORE
        // Renewed from any live contact, which is too loose: a resting finger
        // streams frames forever, so the guard never lapses and an app switch
        // re-arms instead of exiting — TrackDrum stealing focus back is that
        // bug. Narrowing this to `began` broke play instead, because the
        // resign worth protecting does not land inside one contact's onset.
        // The signal actually wanted is the click the helper's shield ate,
        // which only the helper can see; until it reports one over the bridge
        // this stays loose on purpose.
        if trackpadPluginCaptureActive, !contacts.isEmpty {
            localCapture.protectNextResignForTrackDrumInput()
        }
#else
        if keyboardPerformanceFocusActive,
           trackpadPadMode == .skin || trackpadPadMode == .split,
           !contacts.isEmpty {
            localCapture.protectNextResignForTrackDrumInput()
        }
#endif
        if !changes.began.isEmpty || !changes.lifted.isEmpty {
            debugLog(
                "TrackDrum contacts: began=\(changes.began.count) "
                + "lifted=\(changes.lifted.count) active=\(changes.active.count)"
            )
        }
        if polyrhythmTrainer.isActive {
            for point in changes.began {
                // Score from the hardware callback clock, not from whenever
                // the main thread gets around to drawing the result. The
                // contact's normalized x picks the circle: equal vertical
                // bands left to right, so each finger individuates a rhythm.
                polyrhythmTrainer.registerTap(
                    at: callbackTime, normalizedX: Double(point.x)
                )
            }
        }
        let touches = changes.active.map(\.point)
        let priorTouchCount = mtTouches.count
        mtTouches = touches
        trackpadDetectedBegins += changes.began.count
        if changes.sameCountReplacement { trackpadRecoveredReplacements += 1 }
#if !MAC_APP_STORE
        // Shapedown wall takes over the trackpad while it's up — the fingers
        // draw shapes, they don't bend pitch.
        if shapedown.isActive {
            shapedown.ingest(touches)
            return
        }
#endif
        let active = !touches.isEmpty
        if active != trackpadTouchActive { setTrackpadTouchActive(active) }
        // The default skin owns unmodified touches. Shift borrows the same
        // surface for the original sliding FX and mirrors the current touch
        // set into the skin memory so releasing Shift cannot create a false
        // "new finger" strike.
        let continuousSurface = trackpadPadMode == .skin || trackpadPadMode == .synth
        let shiftSlides = continuousSurface
            && NSEvent.modifierFlags.contains(.shift)
        let articulationCountBefore = trackpadTriggeredArticulations
        let performAudioOnMain = !trackpadAudioRunsOffMain
        if trackpadPadMode == .kit, pitchBendCursorPushed {
            updateTrackpadPercussion(touches, began: changes.began,
                                     callbackTime: callbackTime,
                                     performAudio: performAudioOnMain)
        } else if trackpadPadMode == .fx, pitchBendCursorPushed {
            if let primaryTouch = trackpadFXPrimaryContact.update(changes.active) {
                applyTrackpadFXSlide(to: primaryTouch)
            } else {
                // Primary lifted (or ceded). The slider HOLDS its values —
                // clearing the anchor is what makes the next grab continue
                // from them instead of jumping to the new finger's spot.
                trackpadFXLastPrimaryPoint = nil
            }
        } else if trackpadPadMode == .split, pitchBendCursorPushed {
            // A finger that lands left of center rides the slider exactly
            // as the fx page does; one that lands right of it strikes the
            // drum. Each keeps that job until it lifts, wherever it drifts.
            let frame = trackpadSplitOwnership.resolve(
                previous: previousContacts, active: changes.active
            )
            if let primaryTouch = trackpadFXPrimaryContact.update(frame.pitch) {
                applyTrackpadFXSlide(to: primaryTouch)
            } else {
                trackpadFXLastPrimaryPoint = nil
            }
            updateTrackpadSurface(
                frame.drumTouches,
                timestamp: timestamp, callbackTime: callbackTime,
                began: frame.drumBegan, lifted: frame.drumLifted,
                synthetic: false, performAudio: performAudioOnMain
            )
        } else if shiftSlides {
            trackpadSkinTouches = touches
            trackpadSkinFrameTimestamp = timestamp
            trackpadScratchSpeed = nil
            trackpadScratchCandidateTravel = 0
            trackpadScratchCandidateFrames = 0
            trackpadScratchArmed = false
            menuBand.stopTrackpadDrumSkinScratch()
        } else if continuousSurface, pitchBendCursorPushed {
            updateTrackpadSurface(touches, timestamp: timestamp,
                                  callbackTime: callbackTime,
                                  began: changes.began,
                                  lifted: changes.lifted,
                                  synthetic: trackpadPadMode == .synth,
                                  performAudio: performAudioOnMain)
        }
        if pitchBendCursorPushed, !changes.began.isEmpty,
           trackpadTriggeredArticulations == articulationCountBefore,
           !shiftSlides, trackpadPadMode != .fx {
            trackpadUntriggeredBeginFrames += 1
        }
        if pitchBendCursorPushed {
            if !touches.isEmpty {
                if !changes.began.isEmpty {
                    pitchBendOverlay?.resumeFromFade()
                }
                // Focus arms the instrument but does not advertise it. The
                // first real hardware contact reveals the surface instantly;
                // subsequent frames stay coalesced to display cadence.
                if pitchBendOverlay?.isVisible != true {
                    showPitchBendOverlay()
                }
                // Audio already staged off-main. Let the display clock pick up
                // contact changes instead of forcing a WindowServer commit for
                // every rapid down/up edge.
                updateTrackpadOverlayIfDue()
            } else if priorTouchCount > 0,
                      Self.shouldFadeTrackpadOverlayAfterLift(
                        performanceSessionActive: trackpadPerformanceSessionActive
                      ) {
                // Preserve the final contact/energy state long enough to read,
                // then ease it away on the same rhythm as the key-label ghost.
                if !polyrhythmTrainer.isActive {
                    pitchBendOverlay?.fadeOut(
                        after: Self.trackpadOverlayIdleHold,
                        duration: Self.trackpadOverlayFadeDuration
                    )
                }
            }
        }
    }

    /// A registered button-down only adds modest scratch expression. It does
    /// not retrigger or reinforce the kick; ordinary touch onset remains the
    /// sole strike gesture.
    private func handleTrackpadPhysicalClick(_ clicked: Bool) {
        trackpadPhysicalClickHeld = clicked
        debugLog("trackpad physical click = \(clicked ? "down" : "up") contacts=\(mtTouches.count)")
    }

    /// Trigger only newly entered articulations. Two bottom fingers hold the
    /// open hat; removing either closes it without firing the remaining pad.
    private func updateTrackpadPercussion(_ touches: [CGPoint],
                                          began: [CGPoint] = [],
                                          callbackTime: Double,
                                          performAudio: Bool = true) {
        let transition = TrackpadPercussionPad.transition(
            from: trackpadPercussionState, touches: touches, began: began
        )

        if performAudio {
            for voice in transition.exited {
                if let group = trackpadPercussionGroups.removeValue(forKey: voice) {
                    menuBand.percussionNoteOff(group)
                }
            }

            let hasArticulation = !transition.entered.isEmpty
                || !transition.exited.isEmpty
            if hasArticulation {
                menuBand.markTrackpadInput(at: callbackTime)
            }
            for voice in transition.entered {
                switch voice {
                case .kick:
                    trackpadPercussionGroups[voice] = menuBand.percussionNoteOn(
                        .kick, velocity: 112, pan: voice.pan
                    )
                case .reverseKick:
                    menuBand.trackpadReverseKick(velocity: 108, pan: voice.pan)
                case .snare:
                    trackpadPercussionGroups[voice] = menuBand.percussionNoteOn(
                        .snare, velocity: 104, pan: voice.pan
                    )
                case .hatClosed:
                    trackpadPercussionGroups[voice] = menuBand.percussionNoteOn(
                        .hatClosed, velocity: 92, pan: voice.pan
                    )
                case .hatOpen:
                    trackpadPercussionGroups[voice] = menuBand.percussionNoteOn(
                        .hatOpen, velocity: 96, pan: voice.pan
                    )
                }
            }
        }
        let hasArticulation = !transition.entered.isEmpty || !transition.exited.isEmpty
        trackpadPercussionState = transition.state
        trackpadTriggeredArticulations += transition.entered.count
        if hasArticulation { scheduleTrackpadLatencySample() }
    }

    private func releaseTrackpadPercussion() {
        #if !MAC_APP_STORE
        trackpadAudioLane.setMode(.off)
        #endif
        for group in trackpadPercussionGroups.values {
            menuBand.percussionNoteOff(group)
        }
        trackpadPercussionGroups.removeAll(keepingCapacity: true)
        trackpadPercussionState = TrackpadPercussionPad.State()
        trackpadScratchSpeed = nil
        menuBand.stopTrackpadDrumSkinScratch()
    }

    /// Existing contacts constrain the membrane; only newly added contacts
    /// strike it. Count-based matching avoids retriggering when a held finger
    /// moves to change the boundary shape.
    private func updateTrackpadSurface(_ touches: [CGPoint], timestamp: Double,
                                       callbackTime: Double,
                                       began explicitBegins: [CGPoint]? = nil,
                                       lifted explicitLifts: [CGPoint]? = nil,
                                       synthetic: Bool,
                                       performAudio: Bool = true) {
        let now = CACurrentMediaTime()
        trackpadMembrane.advance(to: now, touches: touches)
        let lifts = explicitLifts ?? TrackpadDrumSkinPad.liftedTouches(
            previous: trackpadSkinTouches, current: touches)
        if performAudio, !lifts.isEmpty {
            menuBand.markTrackpadInput(at: callbackTime)
        }
        for lift in lifts {
            let retained = trackpadSurfaceEnergy.energy(at: lift, now: now)
            let downVelocity = MenuBandPercussion.surfaceVelocity(
                at: lift, anchors: touches, inertia: retained
            )
            let upVelocity = UInt8(max(36, Int(Double(downVelocity) * 0.62)))
            if performAudio {
                menuBand.trackpadSurfaceLift(
                    at: lift, anchors: touches,
                    velocity: upVelocity, synthetic: synthetic
                )
            }
        }
        let strikes = explicitBegins ?? TrackpadDrumSkinPad.newStrikes(
            previous: trackpadSkinTouches, current: touches)
        for strike in strikes {
            if performAudio { menuBand.markTrackpadInput(at: callbackTime) }
            let anchors = touches.filter { $0 != strike }
            let retained = trackpadSurfaceEnergy.energy(at: strike, now: now)
            let velocity = MenuBandPercussion.surfaceVelocity(
                at: strike, anchors: anchors, inertia: retained
            )
            if performAudio {
                if synthetic {
                    menuBand.trackpadSynthSurface(
                        strike: strike, anchors: anchors, velocity: velocity
                    )
                } else {
                    menuBand.trackpadDrumSkin(
                        strike: strike, anchors: anchors, velocity: velocity
                    )
                }
            }
            trackpadSurfaceEnergy.energize(
                at: strike,
                amount: 0.22 + Double(velocity) / 127.0 * 0.34,
                now: now
            )
            trackpadMembrane.impulse(
                at: strike, amount: 0.28 + Double(velocity) / 127.0 * 0.54
            )
        }
        let contactChanged = !strikes.isEmpty || !lifts.isEmpty
            || touches.count != trackpadSkinTouches.count
        if contactChanged {
            trackpadScratchSpeed = nil
            trackpadScratchCandidateTravel = 0
            trackpadScratchCandidateFrames = 0
            trackpadScratchArmed = false
            menuBand.stopTrackpadDrumSkinScratch()
        }
        if touches.isEmpty {
            trackpadScratchSpeed = nil
            trackpadScratchCandidateTravel = 0
            trackpadScratchCandidateFrames = 0
            trackpadScratchArmed = false
            menuBand.stopTrackpadDrumSkinScratch()
        } else if !contactChanged, !trackpadSkinTouches.isEmpty,
                  trackpadSkinFrameTimestamp > 0 {
            let dt = max(1.0 / 240.0, min(0.050, timestamp - trackpadSkinFrameTimestamp))
            if let scratch = TrackpadDrumSkinPad.dominantScratch(
                previous: trackpadSkinTouches, current: touches
            ) {
                if !trackpadScratchArmed {
                    trackpadScratchCandidateFrames += 1
                    trackpadScratchCandidateTravel += scratch.movement
                    trackpadScratchArmed = Self.shouldArmTrackpadScratch(
                        frames: trackpadScratchCandidateFrames,
                        travel: trackpadScratchCandidateTravel
                    )
                }
                guard trackpadScratchArmed else {
                    trackpadSkinTouches = touches
                    trackpadSkinFrameTimestamp = timestamp
                    return
                }
                let measuredSpeed = Double(scratch.movement) / dt
                // A short time-constant removes frame quantization without
                // adding an accelerating ramp at gesture onset: the first
                // measured frame seeds the filter directly.
                let alpha = 1.0 - exp(-dt / 0.040)
                let speed = trackpadScratchSpeed.map {
                    $0 + alpha * (measuredSpeed - $0)
                } ?? measuredSpeed
                trackpadScratchSpeed = speed
                trackpadSurfaceEnergy.constrain(with: scratch.anchors,
                                                duration: dt, now: now)
                trackpadSurfaceEnergy.energize(
                    at: scratch.point, amount: min(0.035, speed * 0.008), now: now
                )
                let retained = trackpadSurfaceEnergy.energy(at: scratch.point,
                                                            now: now)
                let expressiveSpeed = speed * Self.physicalClickScratchMultiplier(
                    clicked: trackpadPhysicalClickHeld
                )
                menuBand.trackpadDrumSkinScratch(
                    at: scratch.point,
                    speed: expressiveSpeed,
                    anchors: scratch.anchors,
                    direction: scratch.delta,
                    surfaceEnergy: retained,
                    synthetic: synthetic
                )
            }
        }
        trackpadSkinTouches = touches
        trackpadSkinFrameTimestamp = timestamp
        trackpadTriggeredArticulations += strikes.count
        if !strikes.isEmpty || !lifts.isEmpty {
            scheduleTrackpadLatencySample()
        }
    }

    /// Collect a bounded, rolling callback→audio-render latency distribution.
    /// The delayed read occurs after even the former 512-frame buffer would
    /// have rendered, and does no work on the realtime audio thread.
    private func scheduleTrackpadLatencySample() {
        trackpadLatencyLogCounter += 1
        let sampleNumber = trackpadLatencyLogCounter
        DispatchQueue.main.asyncAfter(deadline: .now() + 0.020) { [weak self] in
            guard let self else { return }
            let inputMs = self.menuBand.trackpadInputToRenderMs()
            guard inputMs > 0 else { return }
            self.trackpadLatencySamples.append(inputMs)
            if self.trackpadLatencySamples.count > 64 {
                self.trackpadLatencySamples.removeFirst(
                    self.trackpadLatencySamples.count - 64
                )
            }
            guard sampleNumber % 8 == 0 else { return }
            let sorted = self.trackpadLatencySamples.sorted()
            guard !sorted.isEmpty else { return }
            let pressure = self.menuBand.percussionVoicePressure()
            func percentile(_ fraction: Double) -> Double {
                let index = min(sorted.count - 1,
                    Int((Double(sorted.count - 1) * fraction).rounded()))
                return sorted[index]
            }
            NSLog(String(format:
                "MenuBand trackpad latency: input→render p50/p95/max=%.2f/%.2f/%.2fms · stage→render=%.2fms · n=%d · contacts=%d triggers=%d replacements=%d untriggered=%d · voices=%d steals=%llu drops=%llu",
                percentile(0.50), percentile(0.95), sorted.last ?? 0,
                self.menuBand.percussionTriggerHandoffMs(), sorted.count,
                self.trackpadDetectedBegins,
                self.trackpadTriggeredArticulations,
                self.trackpadRecoveredReplacements,
                self.trackpadUntriggeredBeginFrames,
                pressure.active, pressure.steals, pressure.drops))
        }
    }

#if !MAC_APP_STORE
    /// `--mbscore <path>` test hook: auto-perform the score into a take so the
    /// whole record → trim → normalize → album-art → DMG pipeline can be
    /// exercised without a human playing. Skips the count-in; drives the synth
    /// directly on the note timeline, then stops + saves.
    private func runMBScoreIfRequested() {
        let args = CommandLine.arguments
        guard let i = args.firstIndex(of: "--mbscore"), i + 1 < args.count,
              let score = MBScore.load(URL(fileURLWithPath: args[i + 1])) else { return }
        NSLog("MenuBand mbscore: running '\(score.name)' — \(score.notes.count) notes, \(score.duration)s")
        // Let the audio engine warm up, then perform into a recording.
        DispatchQueue.main.asyncAfter(deadline: .now() + 1.5) { [weak self] in
            guard let self else { return }
            self.recordModeActive = true
            self.menuBand.startSynthOnlyRecording()
            self.updateIcon()
            for n in score.notes {
                DispatchQueue.main.asyncAfter(deadline: .now() + n.start) {
                    self.menuBand.playTestNote(midi: n.midi, velocity: n.velocity ?? 100, duration: n.dur)
                }
            }
            DispatchQueue.main.asyncAfter(deadline: .now() + score.duration) {
                self.stopRecordingAndSave()
                NSLog("MenuBand mbscore: take complete")
            }
        }
    }

    /// Both ⌘ held together → a ~3s count-in, then rolls tape. Holding the
    /// whole time is the commit; releasing a ⌘ or hitting Escape cancels.
    private func beginCountIn() {
        NSLog("MenuBand: beginCountIn (recordModeActive=\(recordModeActive) pending=\(countInWork.count) tapeRec=\(menuBand.isTapeRecording))")
        guard !menuBandIsFocused,
              !recordModeActive,
              countInWork.isEmpty,
              !menuBand.isTapeRecording else { return }
        let numbers = ["3", "2", "1"]
        let interval = 0.7
        let total = interval * Double(numbers.count)   // 2.1 s
        countInStartedAt = CACurrentMediaTime()
        countInDuration = total
        KeyboardIconRenderer.countInProgress = 0
        startIconAnimTimerIfNeeded()
        updateIcon()
        // Soft rising hush. The menubar keyboard itself carries the visual cue.
        CountInWhoosh.shared.play(duration: total)
        for (i, n) in numbers.enumerated() {
            let w = DispatchWorkItem {
                CountInVoice.shared.play(n)                 // jeffrey: 3… 2… 1…
            }
            countInWork.append(w)
            DispatchQueue.main.asyncAfter(deadline: .now() + interval * Double(i), execute: w)
        }
        let go = DispatchWorkItem { [weak self] in
            guard let self = self else { return }
            // Re-check at the commit point as well as on flagsChanged. This
            // makes the full-duration two-key hold the actual recording gate.
            guard self.bothCommandKeysAreDown, !self.menuBandIsFocused else {
                self.cancelCountIn()
                return
            }
            self.countInWork.removeAll()
            self.countInDuration = 0
            KeyboardIconRenderer.countInProgress = nil
            self.updateIcon()
            self.startRecordingMode()
        }
        countInWork.append(go)
        DispatchQueue.main.asyncAfter(deadline: .now() + total, execute: go)
    }

    /// Abort a count-in (a ⌘ released mid-hold, or Escape).
    private func cancelCountIn() {
        guard !countInWork.isEmpty else { return }
        NSLog("MenuBand: cancelCountIn (count-in aborted)")
        countInWork.forEach { $0.cancel() }
        countInWork.removeAll()
        countInDuration = 0
        CountInWhoosh.shared.stop()
        KeyboardIconRenderer.countInProgress = nil
        updateIcon()
    }

    /// Roll tape (audio-only, no mic). Arms the keyboard so keys play + record,
    /// starts the take IMMEDIATELY on the main thread (a background-thread start
    /// only captured a few buffers), with a Ping. Leading silence up to the
    /// first note is trimmed at eject.
    private func startRecordingMode() {
        guard !menuBand.isTapeRecording, !recordModeActive else { return }
        if !localCapture.isArmed {
            beginFocusCaptureFromShortcut(keepPopoverOpen: true, reason: .recordingAction)
        }
        recordModeActive = true
        menuBand.startPerformanceRecording()
        NSSound(named: "Ping")?.play()
        updateIcon()
        NSLog("MenuBand: RECORDING started")
    }

    /// Escape while rolling → stop and dump the WAV onto the Desktop, with a
    /// distinct "saved" chime.
    private func stopRecordingAndSave() {
        // INSTANT feedback: stop the transport + fire the cues right away.
        menuBand.stopTapeNow()
        recordModeActive = false
        NSSound(named: "Glass")?.play()
        updateIcon()                            // keys/chip back to normal color
        // The WAV render + album-art icon + Desktop copy are heavy — do them
        // off the main thread so Escape never blocks.
        DispatchQueue.global(qos: .userInitiated).async { [weak self] in
            let saved = self?.menuBand.saveStoppedTakeToDesktop()
            NSLog("MenuBand: recording dumped → \(saved?.path ?? "nothing captured")")
        }
    }
#endif

    private func startTrackpadEnergyDisplay() {
        trackpadEnergyTimer?.invalidate()
        let timer = Timer(timeInterval: 1.0 / 60.0, repeats: true) {
            [weak self] timer in
            guard let self, self.pitchBendModeLatched else {
                timer.invalidate()
                return
            }
            self.trackpadSurfaceEnergy.decay(to: CACurrentMediaTime())
            if self.trackpadPadMode == .skin || self.trackpadPadMode == .synth
                || self.trackpadPadMode == .split {
                let now = CACurrentMediaTime()
                // Quiet reference cues: distinct enough to follow, but well
                // below a played TrackDrum strike. The guide is a clock, not
                // an accompaniment.
                for rhythm in self.polyrhythmTrainer.tick(at: now) {
                    switch rhythm {
                    case 0: self.menuBand.engineDrum(.block, velocity: 18)
                    case 1: self.menuBand.engineDrum(.snap, velocity: 14)
                    default: self.menuBand.engineDrum(.cowbell, velocity: 12)
                    }
                }
                self.trackpadMembrane.advance(
                    to: now,
                    touches: self.trackpadPadMode == .split
                        ? self.trackpadSplitOwnership.drumTouches(
                            in: self.trackpadContactsByID)
                        : self.mtTouches
                )
                self.updateTrackpadOverlayIfDue()
            }
        }
        timer.tolerance = 1.0 / 240.0
        RunLoop.main.add(timer, forMode: .common)
        trackpadEnergyTimer = timer
    }

    /// Prepare the Tab-selected slide without showing it until movement.
    private func prepareFocusedLocalFXIdle() {
        if pitchBendModeLatched || pitchBendCursorPushed
            || pitchBendCursorLocked {
            endPitchBendSession()
        }
        #if MAC_APP_STORE
        focusedInputMode = .localFX
        trackDrumInstallPromptActive = false
        trackpadPluginCaptureActive = false
        trackpadPlugin.setCaptureEnabled(false)
        localCapture.keepsCaptureArmedOnResign = false
        #endif
        trackpadPadMode = .fx
        stopToneTrials()
        trackpadPerformanceSessionActive = false
        pitchBendModeLatched = false
        pitchBendCursorPushed = false
        popPitchBendChartCursor()
        menuBand.setTrackpadPerformanceActive(false)
        stopTrackpadPercussionLocalClickShield()
        showSystemCursorIfNeeded()
        if pitchBendCursorLocked {
            CGAssociateMouseAndMouseCursorPosition(1)
            pitchBendCursorLocked = false
        }
        pitchBendOverlay?.dismiss()
    }

    /// Enter focused mouse-driven FX, staying visually silent until the real
    /// pointer delta that called this method is applied below.
    private func activateFocusedLocalFX() {
        guard trackpadPadMode != .mouse else { return }
        #if MAC_APP_STORE
        focusedInputMode = .localFX
        trackDrumInstallPromptActive = false
        trackpadPluginCaptureActive = false
        trackpadPlugin.setCaptureEnabled(false)
        localCapture.keepsCaptureArmedOnResign = false
        #else
        stopTrackpadPercussionSystemClickShield()
        #endif
        stopTrackpadPercussionLocalClickShield()
        releaseTrackpadPercussion()
        trackpadSkinTouches.removeAll()
        trackpadFXPrimaryContact.reset()
        trackpadFXLastPrimaryPoint = nil
        trackpadEnergyTimer?.invalidate()
        trackpadEnergyTimer = nil
        trackpadPadMode = .fx
        trackpadPerformanceSessionActive = false
        pitchBendModeLatched = true
        pitchBendLockScreenPoint = NSEvent.mouseLocation
        menuBand.setTrackpadPerformanceActive(true)
        pitchBendOverlay?.dismiss()
    }

    /// Make the physical skin immediately playable after the explicit Tab
    /// handoff. The cursor lock is the boundary of the global drum:
    /// Escape/focus loss restores the ordinary pointer and ends percussion.
    private func activateDefaultTrackpadDrum(persistent: Bool = true) {
        guard trackpadFxAvailable else { return }
        if pianoWaveformWindowDelegate.isShown {
            activateKeymapPitchSlider()
            return
        }
        #if MAC_APP_STORE
        let useTrackDrum = trackpadPluginConnected
        if useTrackDrum {
            focusedInputMode = .trackDrum
            trackDrumInstallPromptActive = false
        }
        #else
        let useTrackDrum = true
        setTrackpadFighterSuppressed(true)
        #endif
        trackpadPadMode = useTrackDrum ? .skin : .fx
        stopPolyrhythmTrainer()
        stopToneTrials()
        #if MAC_APP_STORE
        trackpadPluginCaptureActive = useTrackDrum
        trackpadPlugin.setCaptureEnabled(useTrackDrum)
#endif
        localCapture.keepsCaptureArmedOnResign = useTrackDrum
        trackpadFXPrimaryContact.reset()
        trackpadFXLastPrimaryPoint = nil
        trackpadSurfaceEnergy.reset(at: CACurrentMediaTime())
        trackpadMembrane.reset(at: CACurrentMediaTime())
        trackpadScratchSpeed = nil
        startTrackpadEnergyDisplay()
        menuBand.setTrackpadPerformanceActive(true)
        releaseTrackpadPercussion()
        trackpadSkinTouches.removeAll()
        cancelFxRelease()
        stopBendEase()
        bendAmount = 0
        bendGestureTarget = 0
        fxXGestureTarget = 0
        spaceAmount = 0
        echoAmount = 0
        fxX = 0
        menuBand.setBend(amount: 0, allChannels: true)
        menuBand.setSpace(amount: 0)
        menuBand.setEcho(amount: 0)

        #if !MAC_APP_STORE
        if !pitchBendCursorLocked {
            CGAssociateMouseAndMouseCursorPosition(0)
            pitchBendCursorLocked = true
            pitchBendLockScreenPoint = NSEvent.mouseLocation
        }
        #endif
        pitchBendModeLatched = true
        // Shortcut/popover focus owns the surface until Escape/focus loss.
        // A surface opened implicitly by a hardware note is transient and
        // closes after the final note's short release grace.
        trackpadPerformanceSessionActive = persistent
        if !pitchBendCursorPushed {
            #if !MAC_APP_STORE
            pushPitchBendChartCursor()
            hideSystemCursorIfNeeded()
            #endif
            pitchBendCursorPushed = true
        }
        #if !MAC_APP_STORE
        trackpadAudioLane.setMode(.skin)
        #endif
        if useTrackDrum {
            startTrackpadPercussionLocalClickShield()
        }
        #if !MAC_APP_STORE
        let globalClickShield = startTrackpadPercussionSystemClickShield()
        #endif
        // TrackDrum stays visually quiet until the first strike. Without the
        // helper, make the fallback explicit immediately: its FX puck is the
        // available instrument and ordinary pointer motion can drive it.
        if useTrackDrum {
            pitchBendOverlay?.dismiss()
        } else {
            showPitchBendOverlay()
        }
        #if !MAC_APP_STORE
        debugLog("trackpad pad mode = skin (focus default) clickShieldGlobal=\(globalClickShield)")
        #else
        debugLog(useTrackDrum
            ? "trackpad pad mode = skin (TrackDrum helper path)"
            : "trackpad pad mode = fx (TrackDrum helper unavailable)")
        #endif
    }

    /// KeyMap keeps normal pointer and click behavior. While a hardware note
    /// is held, its trackpad defaults to the continuous pitch/space/echo page
    /// instead of percussion; direct contact frames drive the same absolute
    /// FX values without disassociating or hiding the system cursor.
    private func activateKeymapPitchSlider() {
        guard trackpadPadMode != .mouse, trackpadFxAvailable, pianoWaveformWindowDelegate.isShown else {
            return
        }
        #if !MAC_APP_STORE
        setTrackpadFighterSuppressed(true)
        stopTrackpadPercussionSystemClickShield()
        stopTrackpadPercussionLocalClickShield()
        trackpadAudioLane.setMode(.off)
        #endif
        releaseTrackpadPercussion()
        trackpadSkinTouches.removeAll()
        trackpadFXPrimaryContact.reset()
        trackpadFXLastPrimaryPoint = nil
        trackpadEnergyTimer?.invalidate()
        trackpadEnergyTimer = nil
        cancelFxRelease()
        trackpadPadMode = .fx
        pitchBendModeLatched = true
        trackpadPerformanceSessionActive = false
        pitchBendLockScreenPoint = NSEvent.mouseLocation
        pitchBendCursorPushed = true
        menuBand.setTrackpadPerformanceActive(true)
        debugLog("trackpad pad mode = fx (KeyMap pointer remains live)")
    }

    /// Toggle an open trackpad between physical percussion and pitch bend.
    /// The melodic FX remain latched when percussion takes the trackpad: the
    /// percussion bus is dry, so there is no reason to erase the instrument's
    /// pitch/space/echo state just to play the skin.
    /// Tab walks slider ↔ drum. ⇧Tab (`split`) bisects the pad instead,
    /// and a second ⇧Tab puts the whole pad back on the drum.
    private func toggleTrackpadPadMode(split: Bool = false) {
        #if MAC_APP_STORE
        focusedInputMode = Self.focusedInputModeAfterTab(focusedInputMode)
        UserDefaults.standard.set(
            focusedInputMode.rawValue,
            forKey: Self.focusedInputModeDefaultsKey
        )
        playPadSwitchCue(focusedInputMode == .trackDrum ? .drum : .slider)
        if focusedInputMode == .localFX {
            prepareFocusedLocalFXIdle()
            debugLog("trackpad pad mode = fx (local mouse idle)")
            return
        }
        guard trackpadPluginConnected else {
            showTrackDrumInstallPrompt()
            return
        }
        activateDefaultTrackpadDrum()
        showPitchBendOverlay()
        if !polyrhythmTrainer.isActive {
            pitchBendOverlay?.fadeOut(
                after: Self.trackpadOverlayIdleHold,
                duration: Self.trackpadOverlayFadeDuration
            )
        }
        debugLog("trackpad pad mode = skin (Tab handoff)")
        return
        #endif
        trackpadFXPrimaryContact.reset()
        trackpadFXLastPrimaryPoint = nil
        trackpadSplitOwnership.reset()
        stopPolyrhythmTrainer()
        stopToneTrials()
        let leavingMouse = trackpadPadMode == .mouse
        trackpadPadMode = split
            ? Self.trackpadPadModeAfterShiftTab(trackpadPadMode)
            : Self.trackpadPadModeAfterTab(trackpadPadMode)
        if leavingMouse, trackpadPadMode != .mouse, keyboardPerformanceFocusActive {
            // The pointer was freed for mouse mode; the pad pages need it
            // locked and hidden again or the fx slide drags the real cursor
            // across the screen (and into other apps).
            if !pitchBendCursorLocked {
                CGAssociateMouseAndMouseCursorPosition(0)
                pitchBendCursorLocked = true
            }
            hideSystemCursorIfNeeded()
            pitchBendCursorPushed = true
        }
        // The handoff cue speaks in the destination's own voice, and the
        // choice is remembered so regaining focus later reopens this page.
        playPadSwitchCue(Self.padSwitchCue(for: trackpadPadMode))
        UserDefaults.standard.set(
            (trackpadPadMode == .fx
                ? FocusedInputMode.localFX : .trackDrum).rawValue,
            forKey: Self.focusedInputModeDefaultsKey
        )
        if trackpadPadMode == .mouse {
            endPitchBendSession()
            #if !MAC_APP_STORE
            trackpadAudioLane.setMode(.off)
            #endif
            unlockSystemCursorIfNeeded()
            showSystemCursorIfNeeded()
            pitchBendOverlay?.dismiss()
            debugLog("trackpad pad mode = mouse (trackpad released)")
            return
        }
        // Tab is an explicit surface choice, including from KeyMap's
        // transient FX page. Arm the selected surface even with no key held.
        pitchBendModeLatched = true
        trackpadPerformanceSessionActive = true
        pitchBendCursorPushed = true
        menuBand.setTrackpadPerformanceActive(true)
        localCapture.keepsCaptureArmedOnResign = trackpadPadMode != .fx
        if Self.shouldKeepKeymapPointerLive(keymapShown: pianoWaveformWindowDelegate.isShown,
                                          mode: trackpadPadMode) {
            unlockSystemCursorIfNeeded()
            showSystemCursorIfNeeded()
        } else {
            lockSystemCursorIfNeeded()
            hideSystemCursorIfNeeded()
        }
        if trackpadPadMode != .fx {
            startTrackpadEnergyDisplay()
            pitchBendEndTimer?.invalidate()
            pitchBendEndTimer = nil
            pitchBendReleaseGraceUntil = nil
            stopBendEase()
            cancelFxRelease()
            // The percussion skin owns the surface now — cut any rub tail
            // so its noise can't linger under the first strike.
            menuBand.stopFXSurfaceRub()
            // Freeze the melodic gesture where the player left it. Re-entering
            // the FX page resumes from this exact sounding state; percussion
            // continues through its separate post-FX bus below.
            bendGestureTarget = bendAmount
            #if !MAC_APP_STORE
            _ = startTrackpadPercussionSystemClickShield()
            #endif
            startTrackpadPercussionLocalClickShield()
            if trackpadPadMode == .kit {
                #if !MAC_APP_STORE
                trackpadAudioLane.setMode(.kit)
                #endif
                trackpadSkinTouches.removeAll()
                updateTrackpadPercussion(mtTouches,
                                         callbackTime: CACurrentMediaTime(),
                                         performAudio: !trackpadAudioRunsOffMain)
            } else {
                releaseTrackpadPercussion()
                #if !MAC_APP_STORE
                trackpadAudioLane.setMode(
                    trackpadPadMode == .synth ? .synth
                        : trackpadPadMode == .split ? .split : .skin
                )
                #endif
                trackpadSkinTouches.removeAll()
                let now = CACurrentMediaTime()
                // Fingers already resting when the pad bisects belong to
                // nobody yet; the next frame assigns them by where they sit.
                updateTrackpadSurface(
                    trackpadPadMode == .split ? [] : mtTouches,
                    timestamp: now, callbackTime: now,
                    synthetic: trackpadPadMode == .synth,
                    performAudio: !trackpadAudioRunsOffMain)
            }
        } else {
            releaseTrackpadPercussion()
            trackpadSkinTouches.removeAll()
            #if !MAC_APP_STORE
            syncTrackpadClickShieldForPointerLock()
            #endif
            stopTrackpadPercussionLocalClickShield()
            if Self.shouldAutoEndTrackpadFX(
                performanceSessionActive: trackpadPerformanceSessionActive,
                keyboardNotesHeld: menuBand.keyboardNotesHeld
            ) {
                scheduleGraphicEndIfNoKeyHeld()
            }
        }
        // An explicit handoff must be visible even if the previous surface
        // faded out or KeyMap had not shown its FX overlay yet.
        showPitchBendOverlay()
        debugLog("trackpad pad mode = \(trackpadPadMode)")
    }

    #if MAC_APP_STORE
    private func preferredFocusedInputMode() -> FocusedInputMode {
        if let raw = UserDefaults.standard.string(
            forKey: Self.focusedInputModeDefaultsKey
        ), let stored = FocusedInputMode(rawValue: raw) {
            return stored
        }
        return trackpadPluginConnected ? .trackDrum : .localFX
    }

    private func showTrackDrumInstallPrompt() {
        if pitchBendModeLatched || pitchBendCursorPushed
            || pitchBendCursorLocked {
            endPitchBendSession()
        }
        trackpadPluginCaptureActive = false
        trackpadPlugin.setCaptureEnabled(false)
        localCapture.keepsCaptureArmedOnResign = false
        trackpadPadMode = .fx
        focusedInputMode = .trackDrum
        trackDrumInstallPromptActive = true
        showSystemCursorIfNeeded()
        if pitchBendCursorLocked {
            CGAssociateMouseAndMouseCursorPosition(1)
            pitchBendCursorLocked = false
        }
        let size = PitchBendCursorOverlayWindow.trackDrumInstallSize
        let overlay = ensurePitchBendOverlay()
        overlay.showTrackDrumInstall(
            atScreenPoint: trackpadOverlayAnchor(
                imageSize: size,
                fallback: NSEvent.mouseLocation
            )
        ) { [weak self] in
            guard let self else { return }
            self.trackDrumInstallPromptActive = false
            self.pitchBendOverlay?.dismiss()
            NSWorkspace.shared.open(Self.trackDrumWebURL)
        }
        overlay.fadeOut(after: 6.0,
                        duration: Self.trackpadOverlayFadeDuration)
        debugLog("trackpad pad mode = install TrackDrum")
    }
    #endif

    #if !MAC_APP_STORE
    /// Regained focus lands on whichever page Tab last chose. Runs right
    /// after `activateDefaultTrackpadDrum` has armed the session, so this
    /// only performs the drum→slider handoff — the same moves as the Tab
    /// branch above, without the chime.
    private func restoreFocusedPitchSlider() {
        trackpadFXPrimaryContact.reset()
        trackpadFXLastPrimaryPoint = nil
        stopPolyrhythmTrainer()
        stopToneTrials()
        trackpadPadMode = .fx
        releaseTrackpadPercussion()
        trackpadSkinTouches.removeAll()
        syncTrackpadClickShieldForPointerLock()
        updatePitchBendOverlayImage()
        debugLog("trackpad pad mode = fx (quiet handoff)")
    }

    /// The global click shield belongs to the hidden, locked pointer, not to
    /// one pad page. On every page but mouse (and the live keymap pointer) a
    /// physical pad press is a click at wherever the pointer was parked —
    /// the menu bar piano, another app. The 12:10 defocus on 2026-10-22 was
    /// exactly that on the fx page, which used to drop the shield. Physical
    /// clicks still reach `handleTrackpadPhysicalClick` through the tap's own
    /// callback, so the fx page keeps its click.
    private func syncTrackpadClickShieldForPointerLock() {
        let pointerLive = trackpadPadMode == .mouse
            || Self.shouldKeepKeymapPointerLive(
                keymapShown: pianoWaveformWindowDelegate.isShown,
                mode: trackpadPadMode)
        if keyboardPerformanceFocusActive, !pointerLive {
            let started = startTrackpadPercussionSystemClickShield()
            debugLog("click shield kept for locked pointer (padMode=\(trackpadPadMode)) global=\(started)")
        } else {
            stopTrackpadPercussionSystemClickShield()
        }
    }
    #endif

    /// What Tab's landing sounds like. Every page that puts a drum under
    /// the fingers — whole skin, kit, synth surface, or the split's right
    /// half — announces itself with the kick; the slider drips; handing
    /// the trackpad back to the mouse tocks.
    static func padSwitchCue(for mode: TrackpadPadMode) -> TrackpadPageCue {
        switch mode {
        case .fx: return .slider
        case .mouse: return .off
        case .kit, .skin, .synth, .split: return .drum
        }
    }

    /// Prefer the live engine — a real kick on the current kit, or the
    /// slider droplet bent and echoed like the next note. The isolated beep
    /// engine stands in while the synth is down, and always plays the off
    /// tock: that page leaves the fx behind, so its sound stays dry.
    private func playPadSwitchCue(_ cue: TrackpadPageCue) {
        if cue != .off, menuBand.playPadSwitchCue(cue) { return }
        FocusCueBeep.shared.padSwitch(cue)
    }

    static func trackpadPadModeAfterTab(_ mode: TrackpadPadMode) -> TrackpadPadMode {
        switch mode {
        case .fx: return .skin
        case .skin: return .mouse
        default: return .fx
        }
    }

    /// ⇧Tab cycles split → skin → mouse → split, so both trackpad takeovers
    /// (slide/fx and TrackDrum) can be parked and the pointer used normally.
    static func trackpadPadModeAfterShiftTab(_ mode: TrackpadPadMode) -> TrackpadPadMode {
        switch mode {
        case .split: return .skin
        case .skin: return .mouse
        default: return .split
        }
    }

    static func focusedInputModeAfterTab(_ mode: FocusedInputMode) -> FocusedInputMode {
        mode == .localFX ? .trackDrum : .localFX
    }

    static func commandFocusInputMode(
        trackDrumConnected: Bool
    ) -> FocusedInputMode {
        trackDrumConnected ? .trackDrum : .localFX
    }

    static func focusedReleasePadMode(
        for mode: FocusedInputMode
    ) -> TrackpadPadMode {
        mode == .localFX ? .fx : .skin
    }

    func setTrackpadTouchActive(_ active: Bool) {
        trackpadTouchActive = active
        guard !active else { return }
        // Last finger lifted off the trackpad. If no notes are held
        // either, this IS the end of the gesture — close out the cursor
        // lock and let the fx ramp naturally. If notes ARE still held,
        // the user is mid-phrase and just resting their finger; leave
        // bend/space/echo where they set them so pitch + ambience don't
        // drift on their own. The next finger touch (or note release)
        // is the right time to change them.
        if trackpadPadMode == .fx && Self.shouldAutoEndTrackpadFX(
            performanceSessionActive: trackpadPerformanceSessionActive,
            keyboardNotesHeld: menuBand.keyboardNotesHeld
        ) {
            endPitchBendSession()
        }
    }

    static func shouldAutoEndTrackpadFX(performanceSessionActive: Bool,
                                        keyboardNotesHeld: Bool) -> Bool {
        !performanceSessionActive && !keyboardNotesHeld
    }

    static func shouldOpenTransientTrackpadSurface(keyboardNotesHeld: Bool,
                                                   modeLatched: Bool) -> Bool {
        keyboardNotesHeld && !modeLatched
    }

    /// Whether a bare Shift may open the bend gesture with no note held.
    /// Shift is the "warp the still-ringing tails" move, so it only means
    /// that while Menu Band holds the keyboard: quiet focus armed (either
    /// half of the arming — the capture panel or the focus flag) or global
    /// TYPE mode. With none of those the app is escaped out and Shift
    /// belongs to whatever the user is really typing in.
    static func shouldEngageShiftBend(localCaptureArmed: Bool,
                                      keyboardPerformanceFocusActive: Bool,
                                      typeModeActive: Bool) -> Bool {
        localCaptureArmed || keyboardPerformanceFocusActive || typeModeActive
    }

    static func shouldLockPointerForKeyboardTrackpad(
        keymapShown: Bool
    ) -> Bool {
        !keymapShown
    }

    static func shouldKeepKeymapPointerLive(keymapShown: Bool,
                                             mode: TrackpadPadMode) -> Bool {
        keymapShown && mode == .fx
    }

    static func shouldPersistKeyboardOpenedTrackpadSurface(
        localCaptureArmed: Bool
    ) -> Bool {
        localCaptureArmed
    }

    static func shouldFadeTrackpadOverlayAfterLift(
        performanceSessionActive _: Bool
    ) -> Bool {
        true
    }

    static func shouldEndTrackpadSessionAfterNoteChange(
        isLatched: Bool,
        performanceSessionActive: Bool,
        keyboardNotesHeld: Bool
    ) -> Bool {
        isLatched && shouldAutoEndTrackpadFX(
            performanceSessionActive: performanceSessionActive,
            keyboardNotesHeld: keyboardNotesHeld
        )
    }

    /// One relative step of the FX-page slide. The slider is a held control,
    /// not a position sensor: values move by finger DELTAS, with full-pad
    /// travel still spanning the full range (2×bendRange vertically, the
    /// whole bipolar fx axis horizontally) so the gesture gain matches the
    /// old absolute surface. Clamping the accumulator inside the step means
    /// the edge is the cap — no dead travel unwinding overshoot.
    static func relativeTrackpadFXTargets(
        from previous: CGPoint, to point: CGPoint,
        bendTarget: Float, fxXTarget: Float,
        bendRange: Float, echoEnabled: Bool
    ) -> (bend: Float, fxX: Float) {
        let bend = max(-bendRange, min(bendRange,
            bendTarget + (Float(point.y) - Float(previous.y)) * 2 * bendRange
        ))
        let fxMax: Float = echoEnabled ? 1 : 0
        let fxX = max(Float(-1), min(fxMax,
            fxXTarget + (Float(point.x) - Float(previous.x)) * 2
        ))
        return (bend: bend, fxX: fxX)
    }

    /// The Tab-selected FX page rides the primary finger relatively:
    /// lifting holds pitch and fx exactly where they were left, and a
    /// fresh grab catches those held values and slides on from them —
    /// wherever the new finger happens to land. MultitouchSupport and the
    /// App Store NSTouch path both arrive here through
    /// `handleTrackpadFrame`, so neither build depends on mouse deltas.
    private func applyTrackpadFXSlide(to point: CGPoint) {
        cancelFxRelease()
        if trackpadFXLastPrimaryPoint == nil, bendEaseTimer == nil {
            // Fresh grab with the easer settled: sync the accumulators to
            // the sounding values so the catch is seamless (mirrors the
            // mouse-delta path's re-grab handling).
            bendGestureTarget = bendAmount
            fxXGestureTarget = fxX
        }
        let previous = trackpadFXLastPrimaryPoint ?? point
        trackpadFXLastPrimaryPoint = point
        // With no note held the pitch page is otherwise mute — rubbing it
        // sounds a soft friction cue through the live bend/echo/space, so
        // the surface previews its own state. Held notes already sonify
        // the gesture; the rub stays out of their way.
        if !menuBand.keyboardNotesHeld, !menuBand.isRewinding {
            let travel = hypot(Float(point.x - previous.x),
                               Float(point.y - previous.y))
            if travel > 0 {
                menuBand.rubFXSurface(
                    intensity: min(1, travel * Self.fxRubTrackpadGain)
                )
            }
        }
        let targets = Self.relativeTrackpadFXTargets(
            from: previous, to: point,
            bendTarget: bendGestureTarget, fxXTarget: fxXGestureTarget,
            bendRange: Self.bendRange, echoEnabled: Self.fxEchoEnabled
        )
        bendGestureTarget = targets.bend
        fxXGestureTarget = targets.fxX
        bendEaseAllChannels = false
        singerPerformance.stop()
        startBendEase()
    }

    private func handlePitchBendCursorMove(event: NSEvent) {
        let dy = Float(event.deltaY)
        let dx = Float(event.deltaX)
        guard dy != 0 || dx != 0 else { return }
        let focusedMouseSlide = Self.shouldHandleFocusedMouseSlide(
            keyboardPerformanceFocusActive: keyboardPerformanceFocusActive,
            localCaptureArmed: localCapture.isArmed,
            keymapShown: pianoWaveformWindowDelegate.isShown,
            localFXSelected: focusedInputMode == .localFX
        )
        // Focused pointer movement drives slide only when Tab selected it.
        // TrackDrum remains percussion until another Tab handoff. Outside
        // explicit focus, the held-note / Shift / release-grace gates apply.
        let shift = event.modifierFlags.contains(.shift)
        // Engage ONLY while the user is actively holding a KEYBOARD note
        // (or Shift, for warping still-ringing tails). This is the gesture:
        // hold a letter key → move the pointer → the cursor locks and the
        // slider appears → release the key → bend ends + cursor
        // unlocks. Gating on `keyboardNotesHeld` (NOT on a latched flag
        // that lingers after release) is what keeps the ORIGINAL bug fixed:
        // clicking the menubar piano keys with the MOUSE plays via the tap
        // channels — never `keyboardNotesHeld` — so a plain mouse move can
        // never hide the cursor or bend. (An earlier attempt gated on an
        // NSTouch `trackpadTouchActive` sensor, but indirect-touch delivery
        // proved unreliable through the popover's key window, so the bend
        // never engaged at all — confirmed in the field with touch=false on
        // every move while keyHeld=true.)
        // While the pitch graph is still up after a release, a short "catch"
        // window lets trackpad movement re-engage the bend with no key held
        // — so a quick release-then-swipe grabs the graph instead of the
        // gesture dropping. Gated on `pitchBendCursorPushed` (the overlay is
        // genuinely open) so a plain mouse move on the menubar piano — which
        // never opens the graph — still can't reactivate the bend.
        let inReleaseGrace = pitchBendCursorPushed
            && (pitchBendReleaseGraceUntil.map { $0.timeIntervalSinceNow > 0 } ?? false)
        // Shift alone only counts as a performance move while Menu Band
        // actually owns the keyboard. Escaped out, Shift is just Shift — and
        // every other gate here needs Menu Band to already be playing, so
        // this was the one door a bystander app could walk through: holding
        // ⇧ to select text in Google Docs locked the pointer and raised the
        // pitch pad (and, once `pitchBendCursorPushed` was set, the trackpad
        // drum surface behind it). Reported by @alexf, 2026-08-18.
        let shiftPerformance = shift && Self.shouldEngageShiftBend(
            localCaptureArmed: localCapture.isArmed,
            keyboardPerformanceFocusActive: keyboardPerformanceFocusActive,
            typeModeActive: menuBand.typeMode
        )
        // While the spacebar tape is reverse-playing, a mouse move bends + echoes
        // the playback itself (the fx route onto the rewind voice's own inserts),
        // so engage the gesture even with no key held.
        guard focusedMouseSlide || menuBand.keyboardNotesHeld || shiftPerformance
                || inReleaseGrace || menuBand.isRewinding else { return }
        // Shift momentarily puts a continuous surface onto the original
        // sliding FX; Tab selects FX persistently.
        let momentarySurfaceFx = (trackpadPadMode == .skin
            || trackpadPadMode == .synth) && shift
        if trackpadPadMode != .fx && !momentarySurfaceFx { return }
        // Idle-page rub, mirroring the trackpad path: only when nothing is
        // sounding by hand — a held key or Shift-warped tail is already the
        // audible version of this gesture.
        if !menuBand.keyboardNotesHeld, !shift, !menuBand.isRewinding {
            menuBand.rubFXSurface(
                intensity: min(1, hypot(dx, dy) * Self.fxRubPointerGain)
            )
        }
        if !pitchBendCursorLocked,
           !pianoWaveformWindowDelegate.isShown {
            CGAssociateMouseAndMouseCursorPosition(0)
            pitchBendCursorLocked = true
            pitchBendModeLatched = true
            pitchBendLockScreenPoint = NSEvent.mouseLocation
        }
        // Keep the catch window alive while the finger is still moving in the
        // post-release grace (no key, no Shift). Stopping past the window
        // lets `armPitchBendGraceCheck` tear the session down.
        if inReleaseGrace && !menuBand.keyboardNotesHeld && !shift {
            pitchBendReleaseGraceUntil = Date().addingTimeInterval(Self.pitchBendReleaseGrace)
        }
        // Negate so swipe UP on trackpad → pitch UP (NSEvent.deltaY
        // is positive when the cursor moves DOWN on screen).
        let bendDelta = -dy * Self.bendSensitivityPerPoint
        // Horizontal is a single BIPOLAR fx axis: center = 0 = no fx,
        // right = echo (trailing delay), left = space (reverb).
        // One swipe direction picks one effect; center kills both.
        // The puck's X position visualises this signed value directly.
        // ⌥Option lets you fine-tune the same axis at lower
        // sensitivity for precise hold-and-tweak.
        let xSens: Float = event.modifierFlags.contains(.option)
            ? Self.echoSensitivityPerPoint * Float(0.3)
            : Self.echoSensitivityPerPoint
        // [temp] When echo is disabled, cap the axis at 0 so a RIGHT
        // swipe can't wind up any echo (and the puck won't drift into a
        // dead right half); the LEFT/space half still runs normally.
        let fxMax: Float = Self.fxEchoEnabled ? 1 : 0
        cancelFxRelease()
        // Clamp the accumulator to ±bendRange so it can't wind up past the
        // edge: at the top/bottom, the instant you move the other way it
        // pulls straight back (no dead travel unwinding old overshoot). The
        // overlay puck normalizes against the same range, so the grid edge
        // IS the cap. ±bendRange = two octaves down / up.
        //
        // Accumulate onto the TARGET, not the applied value, and let the
        // ease timer slew `bendAmount` toward it (see `bendGestureTarget`).
        // When the easer isn't already running we're (re)starting a slide —
        // sync the target to the value currently sounding so the accumulator
        // continues from there (handles a fresh grab AND a re-grab during the
        // post-release spring-back, where `cancelFxRelease` above just froze
        // `bendAmount` mid-glide).
        if bendEaseTimer == nil {
            bendGestureTarget = bendAmount
            fxXGestureTarget = fxX
        }
        bendGestureTarget = max(-Self.bendRange,
                                min(Self.bendRange, bendGestureTarget + bendDelta))
        fxXGestureTarget = max(Float(-1),
                               min(fxMax, fxXGestureTarget + dx * xSens))
        bendEaseAllChannels = shift
        singerPerformance.stop() // a physical slide takes over the scored curve
        startBendEase()
        if !pitchBendCursorPushed {
            #if !MAC_APP_STORE
            // Ensure the Tab-suppression tap is live for this gesture (no-op if
            // already running; retries here in case Accessibility was granted
            // after launch).
            installMediaKeyGuard()
            _ = bendTabTap.start()
            #endif
            // Hide the real system cursor and show the floating
            // overlay wheel — the overlay paints over every app, so
            // there's nothing for other apps' cursorUpdate handlers
            // to flicker against. NSCursor.push of the neutral
            // cursor is kept as a fallback for any in-app surface
            // that does its own NSCursor stack manipulation.
            pushPitchBendChartCursor()
            pitchBendCursorPushed = true
            hideSystemCursorIfNeeded()
        }
        // Focus can own the cursor while the overlay is still hidden, and
        // the previous surface may have an idle fade pending. Every active
        // slide must reveal the chart and cancel that fade independently
        // of whether the cursor was already pushed.
        showPitchBendOverlay()
        // No idle timeout: a finger resting still on the trackpad
        // emits no .mouseMoved deltas, so any silence-based timer
        // would release the fx while the user is deliberately
        // holding them. The post-release sequence is driven solely
        // by keyboard note release (see onLitChanged →
        // startFxRelease), so the fx hold wherever they're left
        // until the note lifts.
    }

    static func shouldHandleFocusedMouseSlide(
        keyboardPerformanceFocusActive: Bool,
        localCaptureArmed: Bool,
        keymapShown: Bool,
        localFXSelected: Bool
    ) -> Bool {
        keyboardPerformanceFocusActive && localCaptureArmed
            && !keymapShown && localFXSelected
    }

    /// [v1 cutoff] Previously forwarded the effective pitch shift
    /// (octave + bend) into the popover's staff so it slid up/down.
    /// The staff was removed for v1; kept as a no-op so the bend /
    /// octave call sites stay intact for the post-v1 single-column
    /// pitch indicator.
    private func pushStaffPitchShift() {}

    /// 60Hz timer used to overwrite the floating panel's
    /// `cursorUpdate`-driven cursor sets while pitch-bend is locked.
    /// Without this the bend wheel visibly flickers because
    /// AppKit's cursor stack races our explicit `set()` calls.
    private var pitchBendCursorPinTimer: Timer?

    private func startPitchBendCursorPin() {
        pitchBendCursorPinTimer?.invalidate()
        let timer = Timer(timeInterval: 1.0 / 60.0,
                          repeats: true) { [weak self] _ in
            guard let self = self,
                  self.pitchBendCursorLocked,
                  self.pitchBendCursorPushed else { return }
            PitchBendCursor.cursor(forBend: self.displayBendAmount,
                                   echo: self.echoAmount).set()
        }
        timer.tolerance = 1.0 / 120.0
        RunLoop.main.add(timer, forMode: .common)
        pitchBendCursorPinTimer = timer
    }

    private func pushPitchBendChartCursor() {
        guard !pitchBendChartCursorStacked else { return }
        PitchBendCursor.neutral.push()
        pitchBendChartCursorStacked = true
    }

    private func popPitchBendChartCursor() {
        guard pitchBendChartCursorStacked else { return }
        NSCursor.pop()
        pitchBendChartCursorStacked = false
    }

    private func stopPitchBendCursorPin() {
        pitchBendCursorPinTimer?.invalidate()
        pitchBendCursorPinTimer = nil
    }

    private func hideSystemCursorIfNeeded() {
        guard !pitchBendSystemCursorHidden else { return }
        // Hiding a cursor does not emit mouseExited. Clear the last menu-bar
        // key explicitly so it cannot remain colored beneath an invisible
        // pointer or retain a hover-only focus surface.
        clearMenuBarPointerFocus()
        CGDisplayHideCursor(CGMainDisplayID())
        pitchBendSystemCursorHidden = true
    }

    private func showSystemCursorIfNeeded(caller: String = #function) {
        guard pitchBendSystemCursorHidden else { return }
        CGDisplayShowCursor(CGMainDisplayID())
        pitchBendSystemCursorHidden = false
        // The watchdog exits focus the moment this flag drops while armed,
        // so the show is worth attributing — it names whichever path
        // un-hid the cursor out from under a session.
        debugLog("system cursor shown by \(caller)")
    }

    /// Disassociate the pointer from the mouse so the trackpad drives only
    /// this app. Hiding the cursor stops it being *drawn*; it keeps moving
    /// underneath, and every app it crosses still gets mouseMoved — hover
    /// states light up in other windows while the user is playing a drum.
    /// Deltas still arrive while disassociated, so focused FX is unaffected.
    private func lockSystemCursorIfNeeded() {
        guard !pitchBendCursorLocked else { return }
        pitchBendLockScreenPoint = NSEvent.mouseLocation
        CGAssociateMouseAndMouseCursorPosition(0)
        pitchBendCursorLocked = true
    }

    private func unlockSystemCursorIfNeeded() {
        guard pitchBendCursorLocked else { return }
        CGAssociateMouseAndMouseCursorPosition(1)
        pitchBendCursorLocked = false
    }

    /// The hidden cursor is the proof Menu Band owns the pointer. If it comes
    /// back while focus is armed the focus is a lie: keys and the trackpad are
    /// still being read out from under a pointer the user can see moving.
    /// Re-hiding would paper over whatever showed it, so exit instead and let
    /// the state not persist.
    ///
    /// This watches our own hide, which is the case that actually arises —
    /// several focused paths (local FX idle, ending a bend session) call
    /// `showSystemCursorIfNeeded` mid-session. A show from outside this
    /// process cannot be seen: `CGCursorIsVisible` is unavailable now and has
    /// no public replacement, so there is nothing to poll. The helper's own
    /// hide is balanced against its capture flag on its side.
    private func startFocusCursorWatchdog() {
        stopFocusCursorWatchdog()
        // Arming hides the cursor across several call sites; let them settle
        // before the watchdog starts believing what it reads.
        focusCursorGraceUntil = CACurrentMediaTime() + 0.6
        let timer = Timer(timeInterval: 0.1, repeats: true) { [weak self] _ in
            guard let self else { return }
            guard self.localCapture.isArmed else {
                self.stopFocusCursorWatchdog()
                return
            }
            // In mouse mode the pointer is MEANT to be visible — the trackpad was
            // handed back on purpose, so a visible cursor is not a lost focus.
            guard self.trackpadPadMode != .mouse else { return }
            guard !Self.shouldKeepKeymapPointerLive(
                keymapShown: self.pianoWaveformWindowDelegate.isShown,
                mode: self.trackpadPadMode
            ) else { return }
            guard CACurrentMediaTime() >= self.focusCursorGraceUntil,
                  !self.pitchBendSystemCursorHidden else { return }
            debugLog("focus cursor watchdog: cursor visible while armed — exiting focus")
            self.exitPerformanceFocusFromEscape(reason: .cursorWatchdog)
        }
        RunLoop.main.add(timer, forMode: .common)
        focusCursorWatchdog = timer
    }

    private func stopFocusCursorWatchdog() {
        focusCursorWatchdog?.invalidate()
        focusCursorWatchdog = nil
    }

    private func ensurePitchBendOverlay() -> PitchBendCursorOverlayWindow {
        if let existing = pitchBendOverlay { return existing }
        let overlay = PitchBendCursorOverlayWindow()
        pitchBendOverlay = overlay
        return overlay
    }

    /// XY-pad image for the floating overlay. The chart is a
    /// frozen modulation pad at the lock point; the puck inside
    /// rides up/down with bend and right with echo. Both axes
    /// read at once and the chart never moves, so the user has
    /// a stable reference frame for the whole gesture and the
    /// post-release spring-back.
    private func currentFxCursorImage() -> NSImage {
        // Pass the bipolar fxX so the puck slides both sides of
        // center — positive (right) is echo, negative (left) is the
        // closer/tinier proximity filter. Normalize bend by bendRange so
        // the puck reaches the grid edge exactly at the ±bendRange cap
        // (PitchBendCursor clamps the normalized value to ±1 internally).
        let continuousSurface = trackpadPadMode == .skin || trackpadPadMode == .synth
        let energy = continuousSurface
            ? trackpadSurfaceEnergy.snapshot(at: CACurrentMediaTime()) : []
        let momentarySurfaceFx = continuousSurface
            && NSEvent.modifierFlags.contains(.shift)
        if trackpadPadMode == .kit {
            return TrackpadPercussionPad.image(touches: mtTouches,
                                                state: trackpadPercussionState)
        } else if trackpadPadMode == .skin && !momentarySurfaceFx {
            let dark = NSApp.effectiveAppearance
                .bestMatch(from: [.aqua, .darkAqua]) == .darkAqua
            return TrackpadDrumSkinPad.image(
                touches: mtTouches, energy: energy,
                membrane: trackpadMembrane.snapshot(),
                polyrhythmBands: polyrhythmTrainer.isActive
                    ? PolyrhythmTrainerView.circleColors(
                        accent: KeyboardIconRenderer.accent,
                        count: polyrhythmTrainer.pattern.counts.count,
                        dark: dark)
                    : []
            )
        } else if trackpadPadMode == .synth && !momentarySurfaceFx {
            return TrackpadSynthPad.image(touches: mtTouches, energy: energy)
        } else if trackpadPadMode == .split {
            return TrackpadSplitSurface.image(
                chart: PitchBendCursor.image(
                    forBend: displayBendAmount / Self.bendRange, echo: fxX,
                    keyDown: menuBand.keyboardNotesHeld
                ),
                skin: TrackpadDrumSkinPad.image(
                    touches: trackpadSplitOwnership.drumTouches(in: trackpadContactsByID),
                    energy: trackpadSurfaceEnergy.snapshot(at: CACurrentMediaTime()),
                    membrane: trackpadMembrane.snapshot()
                ),
                pitchTouches: trackpadSplitOwnership.pitchTouches(in: trackpadContactsByID)
            )
        }
        let chart = PitchBendCursor.image(
            forBend: displayBendAmount / Self.bendRange, echo: fxX,
            keyDown: menuBand.keyboardNotesHeld
        )
        return chart
    }

    /// Keep the puck attached to the bend that is actually sounding. Drawing
    /// the gesture target made the graphic snap ahead while the audio lagged
    /// behind like an elastic band.
    private var displayBendAmount: Float {
        bendAmount
    }

    private var showingTracktrampSkin: Bool {
        trackpadPadMode == .skin
            && !NSEvent.modifierFlags.contains(.shift)
    }

    private func stopPolyrhythmTrainer() {
        polyrhythmTrainer.stop()
    }

    private func togglePolyrhythmTrainer() {
        guard trackpadPadMode == .skin,
              pitchBendCursorPushed || keyboardPerformanceFocusActive else { return }
        polyrhythmTrainer.cyclePattern(at: CACurrentMediaTime())
        if trackpadEnergyTimer == nil { startTrackpadEnergyDisplay() }
        showPitchBendOverlay()
        debugLog(polyrhythmTrainer.isActive
            ? "TrackDrum polyrhythm trainer = \(polyrhythmTrainer.pattern.label)"
            : "TrackDrum polyrhythm trainer = off")
    }

    /// `/` is two keys sharing a cap. Mid-entry it is the division
    /// separator (the `/` in "7/4"); otherwise it walks the trainer's
    /// enable → presets → off loop. A doubled `/` falls through to the
    /// walk, so `//` right after typing still reaches off without waiting
    /// out the entry window.
    private func polyrhythmSlashKey() {
        let now = CACurrentMediaTime()
        if polyrhythmTrainer.isActive, polyrhythmEntryIsLive(at: now),
           polyrhythmEntryBuffer.last != "/" {
            polyrhythmEntryBuffer.append("/")
            polyrhythmEntryLastKeyAt = now
            return
        }
        polyrhythmEntryBuffer = ""
        togglePolyrhythmTrainer()
    }

    private func polyrhythmEntryIsLive(at now: CFTimeInterval) -> Bool {
        !polyrhythmEntryBuffer.isEmpty
            && now - polyrhythmEntryLastKeyAt < Self.polyrhythmEntryTimeout
    }

    /// Number keys while the circles are out type the divisions directly —
    /// each keystroke re-parses the whole buffer and applies it live, so
    /// "2", "2/3", "2/3/4" grow the circle row as they're typed. A stale
    /// buffer starts over: the first digit after a pause replaces the
    /// pattern rather than appending to a forgotten entry.
    private func handlePolyrhythmDigit(_ digit: Int) {
        guard trackpadPadMode == .skin, polyrhythmTrainer.isActive else { return }
        let now = CACurrentMediaTime()
        if !polyrhythmEntryIsLive(at: now) { polyrhythmEntryBuffer = "" }
        let segment = polyrhythmEntryBuffer
            .split(separator: "/", omittingEmptySubsequences: false).last ?? ""
        // Divisions clamp at 16, so a third digit in one division is noise.
        guard segment.count < 2 else { return }
        polyrhythmEntryBuffer.append(String(digit))
        polyrhythmEntryLastKeyAt = now
        let counts = polyrhythmEntryBuffer.split(separator: "/")
            .compactMap { Int($0) }
        polyrhythmTrainer.setPattern(counts, at: now)
        // Re-show rather than repaint: the panel's width follows the
        // circle count, so a new division needs a fresh anchor too.
        showPitchBendOverlay()
        debugLog("TrackDrum polyrhythm typed = \(polyrhythmTrainer.pattern.label)")
    }

    private func changePolyrhythmRate(by delta: Int) {
        polyrhythmTrainer.changeRate(by: delta, at: CACurrentMediaTime())
        updateTrackpadOverlayIfDue(force: true)
        debugLog("TrackDrum polyrhythm rate = \(polyrhythmTrainer.bpm) bpm")
    }

    /// `/` picks its trainer by what's on screen: the polyrhythm circles
    /// when the TrackDrum surface is actually up (or already training),
    /// ToneTrials anywhere else — including the skin page before its pad
    /// art has shown.
    private func handleTrainerSlash() {
        if trackpadPadMode == .skin,
           polyrhythmTrainer.isActive || pitchBendOverlay?.isVisible == true {
            polyrhythmSlashKey()
        } else {
            toneTrialsSlashKey()
        }
    }

    private func toneTrialsSlashKey() {
        if toneTrials.isActive { stopToneTrials() }
        else { startScaleTracks() }
    }

    /// `?` always begins at the first scale, including while practicing.
    private func startScaleTracks() {
        #if !MAC_APP_STORE
        if trackpadPadMode != .fx { restoreFocusedPitchSlider() }
        #endif
        stopPolyrhythmTrainer()
        toneTrials.start(at: 0)
        toneTrialsLitNotes = Set(menuBand.litNotes)
        startToneTrialsRepaint()
        updateScaleTracks()
    }

    private func updateScaleTracks() {
        var target: Int?
        if toneTrials.isActive, toneTrials.progress < toneTrials.trial.intervals.count,
           let range = KeyboardIconRenderer.activeRange {
            let midi = 60 + toneTrials.trial.root + toneTrials.trial.intervals[toneTrials.progress]
            target = range.contains(midi) ? midi : range.first { $0 % 12 == midi % 12 }
        }
        if KeyboardIconRenderer.practiceTargetMidi != target {
            KeyboardIconRenderer.practiceTargetMidi = target
            updateIcon()
        }
        guard let button = statusItem?.button else { return }
        toneTracks.update(trials: toneTrials, button: button,
                          now: CACurrentMediaTime())
    }

    private func stepToneTrial(by delta: Int) {
        toneTrials.step(by: delta)
        updateScaleTracks()
        debugLog("ToneTrials = trial \(toneTrials.index + 1) "
            + toneTrials.trial.title)
    }

    /// End the desktop overlay and note tracking when performance focus ends.
    private func stopToneTrials() {
        guard toneTrials.isActive || toneTrialsRepaintTimer != nil else {
            return
        }
        toneTrials.stop()
        toneTracks.hide()
        KeyboardIconRenderer.practiceTargetMidi = nil
        updateIcon()
        stopToneTrialsRepaint()
        toneTrialsLitNotes = []
    }

    private func startToneTrialsRepaint() {
        guard toneTrialsRepaintTimer == nil else { return }
        let timer = Timer(timeInterval: 1.0 / 30.0, repeats: true) {
            [weak self] _ in
            guard let self, self.toneTrials.isActive else { return }
            // The director owns the CLEAR-banner clock; ticking it here is
            // what makes a finished trial load the next one.
            self.toneTrials.update(at: CACurrentMediaTime())
            self.updateScaleTracks()
        }
        RunLoop.main.add(timer, forMode: .common)
        toneTrialsRepaintTimer = timer
    }

    private func stopToneTrialsRepaint() {
        toneTrialsRepaintTimer?.invalidate()
        toneTrialsRepaintTimer = nil
    }

    enum TrackDrumSlashAction: Equatable { case trainer, scales }

    static func isABCToggleShortcut(
        keyCode: UInt16,
        flags: NSEvent.ModifierFlags
    ) -> Bool {
        keyCode == UInt16(kVK_Tab)
            && flags.contains(.command)
            && !flags.contains(.option)
            && !flags.contains(.control)
            && !flags.contains(.shift)
    }

    static func trackDrumSlashAction(
        keyCode: UInt16,
        flags: NSEvent.ModifierFlags
    ) -> TrackDrumSlashAction? {
        guard keyCode == UInt16(kVK_ANSI_Slash),
              !flags.contains(.command), !flags.contains(.option),
              !flags.contains(.control) else { return nil }
        return flags.contains(.shift) ? .scales : .trainer
    }

    static func trackDrumRateDelta(
        keyCode: UInt16,
        flags: NSEvent.ModifierFlags
    ) -> Int? {
        guard !flags.contains(.command), !flags.contains(.option),
              !flags.contains(.control) else { return nil }
        if keyCode == UInt16(kVK_ANSI_Minus) { return -5 }
        // The same physical key produces = or shifted +; both increase rate.
        if keyCode == UInt16(kVK_ANSI_Equal) { return 5 }
        return nil
    }

    /// Unmodified number-row digits, for typed division entry. Captured
    /// only while the circles are showing — the moment the trainer cycles
    /// off (or focus ends and the pad fades), the number keys fall back to
    /// their ordinary meaning.
    static func trackDrumEntryDigit(
        keyCode: UInt16,
        flags: NSEvent.ModifierFlags
    ) -> Int? {
        guard !flags.contains(.command), !flags.contains(.option),
              !flags.contains(.control), !flags.contains(.shift) else {
            return nil
        }
        switch Int(keyCode) {
        case kVK_ANSI_0: return 0
        case kVK_ANSI_1: return 1
        case kVK_ANSI_2: return 2
        case kVK_ANSI_3: return 3
        case kVK_ANSI_4: return 4
        case kVK_ANSI_5: return 5
        case kVK_ANSI_6: return 6
        case kVK_ANSI_7: return 7
        case kVK_ANSI_8: return 8
        case kVK_ANSI_9: return 9
        default: return nil
        }
    }

    private func showPitchBendOverlay() {
        guard trackpadPadMode != .mouse else {
            pitchBendOverlay?.dismiss()
            return
        }
        #if MAC_APP_STORE
        guard !trackDrumInstallPromptActive else { return }
        #endif
        if (trackpadPadMode == .skin || trackpadPadMode == .synth
                || trackpadPadMode == .split),
           trackpadEnergyTimer == nil {
            trackpadSurfaceEnergy.reset(at: CACurrentMediaTime())
            trackpadMembrane.reset(at: CACurrentMediaTime())
            startTrackpadEnergyDisplay()
        }
        let overlay = ensurePitchBendOverlay()
        if showingTracktrampSkin {
            let rhythm = polyrhythmTrainer.snapshot(at: CACurrentMediaTime())
            overlay.showTracktramp(
                trackpadMembrane.snapshot(),
                touches: mtTouches,
                polyrhythm: rhythm,
                atScreenPoint: trackpadOverlayAnchor(
                    imageSize: PitchBendCursorOverlayWindow.tracktrampSurfaceSize(
                        polyrhythm: rhythm),
                    fallback: pitchBendLockScreenPoint
                )
            )
            return
        }
        let image = currentFxCursorImage()
        overlay.show(image: image, atScreenPoint: imageOverlayAnchor(image))
    }

    /// The bisected pad sits where TrackDrum does; every other image page
    /// keeps the slider's pointer-relative spot.
    private func imageOverlayAnchor(_ image: NSImage) -> NSPoint {
        trackpadPadMode == .split
            ? trackpadOverlayAnchor(imageSize: image.size,
                                    fallback: pitchBendLockScreenPoint)
            : focusedFXOverlayAnchor(imageSize: image.size,
                                     fallback: pitchBendLockScreenPoint)
    }

    /// Keep TrackDrum centered along the bottom of Menu Band's display.
    private func trackpadOverlayAnchor(imageSize: NSSize,
                                       fallback: NSPoint) -> NSPoint {
        guard let button = statusItem?.button,
              let buttonWindow = button.window else { return fallback }
        let screen = buttonWindow.screen ?? NSScreen.main
        guard let screen else { return fallback }
        return Self.bottomCenterOverlayAnchor(
            imageSize: imageSize,
            screenFrame: screen.frame,
            visibleFrame: screen.visibleFrame,
            mouse: NSEvent.mouseLocation,
            dockAtBottom: Self.dockIsAtBottom
        )
    }

    static func bottomCenterOverlayAnchor(
        imageSize: NSSize,
        screenFrame: NSRect,
        visibleFrame: NSRect,
        mouse: NSPoint,
        dockAtBottom: Bool,
        autoHiddenDockClearance: CGFloat = 96,
        gap: CGFloat = 16
    ) -> NSPoint {
        let halfHeight = imageSize.height / 2
        let halfWidth = imageSize.width / 2
        let fixedBottomInset = max(0, visibleFrame.minY - screenFrame.minY)
        let mouseIsRevealingBottomDock = dockAtBottom
            && fixedBottomInset < 1
            && screenFrame.contains(mouse)
            && mouse.y <= screenFrame.minY + autoHiddenDockClearance
        let revealedDockTop = mouseIsRevealingBottomDock
            ? screenFrame.minY + autoHiddenDockClearance
            : screenFrame.minY
        let safeBottom = max(visibleFrame.minY, revealedDockTop)
        let x = min(max(visibleFrame.midX, visibleFrame.minX + halfWidth),
                    visibleFrame.maxX - halfWidth)
        let y = min(max(safeBottom + halfHeight + gap,
                        safeBottom + halfHeight),
                    visibleFrame.maxY - halfHeight)
        return NSPoint(x: x, y: y)
    }

    private static var dockIsAtBottom: Bool {
        guard let orientation = CFPreferencesCopyAppValue(
            "orientation" as CFString,
            "com.apple.dock" as CFString
        ) as? String else { return true }
        return orientation == "bottom"
    }

    /// Keep the slider's near-menubar fallback beneath Menu Band.
    private func menuBandOverlayAnchor(imageSize: NSSize,
                                       fallback: NSPoint) -> NSPoint {
        guard let button = statusItem?.button,
              let buttonWindow = button.window else { return fallback }
        let buttonFrame = buttonWindow.convertToScreen(button.frame)
        let screen = buttonWindow.screen ?? NSScreen.main
        guard let screen else { return fallback }
        let visible = screen.visibleFrame
        let halfHeight = imageSize.height / 2
        let halfWidth = imageSize.width / 2
        let gap: CGFloat = 8
        let x = min(max(buttonFrame.midX, visible.minX + halfWidth),
                    visible.maxX - halfWidth)
        let y = max(visible.minY + halfHeight,
                    buttonFrame.minY - gap - halfHeight)
        return NSPoint(x: x, y: y)
    }

    /// The compact melodic FX slider appears exactly where the pointer was
    /// when the gesture began. Near the menu bar it falls back beneath Menu
    /// Band so it cannot cover the status controls or clip offscreen.
    private func focusedFXOverlayAnchor(imageSize: NSSize,
                                        fallback: NSPoint) -> NSPoint {
        let mouse = pitchBendLockScreenPoint == .zero
            ? NSEvent.mouseLocation : pitchBendLockScreenPoint
        let screen = NSScreen.screens.first {
            NSMouseInRect(mouse, $0.frame, false)
        } ?? NSScreen.main
        guard let screen else { return fallback }
        return Self.focusedFXOverlayAnchor(
            mouse: mouse,
            imageSize: imageSize,
            visibleFrame: screen.visibleFrame,
            topFallback: menuBandOverlayAnchor(
                imageSize: imageSize,
                fallback: fallback
            )
        )
    }

    static func focusedFXOverlayAnchor(
        mouse: NSPoint,
        imageSize: NSSize,
        visibleFrame: NSRect,
        topFallback: NSPoint
    ) -> NSPoint {
        let halfWidth = imageSize.width / 2
        let halfHeight = imageSize.height / 2
        let gap: CGFloat = 8
        let clampX: (CGFloat) -> CGFloat = {
            min(max($0, visibleFrame.minX + halfWidth + gap),
                visibleFrame.maxX - halfWidth - gap)
        }
        let clampY: (CGFloat) -> CGFloat = {
            min(max($0, visibleFrame.minY + halfHeight + gap),
                visibleFrame.maxY - halfHeight - gap)
        }
        let isNearTop = mouse.y >= visibleFrame.maxY - imageSize.height - gap
        let target = isNearTop ? topFallback : mouse
        return NSPoint(x: clampX(target.x), y: clampY(target.y))
    }

    private func updatePitchBendOverlayImage() {
        guard trackpadPadMode != .mouse else {
            pitchBendOverlay?.dismiss()
            return
        }
        #if MAC_APP_STORE
        guard !trackDrumInstallPromptActive else { return }
        #endif
        guard let overlay = pitchBendOverlay, overlay.isVisible else { return }
        trackpadOverlayLastDraw = CACurrentMediaTime()
        if showingTracktrampSkin {
            let rhythm = polyrhythmTrainer.snapshot(at: CACurrentMediaTime())
            overlay.updateTracktramp(
                trackpadMembrane.snapshot(),
                touches: mtTouches,
                polyrhythm: rhythm,
                atScreenPoint: trackpadOverlayAnchor(
                    imageSize: PitchBendCursorOverlayWindow.tracktrampSurfaceSize(
                        polyrhythm: rhythm),
                    fallback: pitchBendLockScreenPoint
                )
            )
            return
        }
        let image = currentFxCursorImage()
        overlay.update(image: image, atScreenPoint: imageOverlayAnchor(image))
    }

    /// Touch frames remain at the hardware's full 125 Hz for sound, while the
    /// small chart coalesces to display cadence. This prevents image drawing
    /// from delaying the next input callback by a complete 8 ms touch frame.
    private func updateTrackpadOverlayIfDue(force: Bool = false) {
        let now = CACurrentMediaTime()
        // Keep WindowServer work at a stable 60 Hz even though input and audio
        // remain at 125 Hz. Motion is elapsed-time based and tap scoring uses
        // callback timestamps, so this changes neither speed nor accuracy.
        guard force || now - trackpadOverlayLastDraw >= 1.0 / 60.0 else { return }
        updatePitchBendOverlayImage()
    }

    /// Cancel any in-flight post-release sequence (hold OR ramp),
    /// freezing the fx wherever they currently sit. Called both when
    /// the gesture resumes and when a fresh note is replayed.
    private func cancelFxRelease() {
        fxHoldTimer?.invalidate()
        fxHoldTimer = nil
        fxRampTimer?.invalidate()
        fxRampTimer = nil
        fxRampStart = nil
    }

    /// Apply one time-based, non-overshooting response to both dimensions.
    /// Keeping X and Y in the same integrator makes diagonal gestures remain
    /// diagonal instead of letting ambience jump ahead of pitch.
    private func startBendEase() {
        guard bendEaseTimer == nil else { return }
        bendEaseLastTick = CACurrentMediaTime()
        let interval = 1.0 / Self.bendEaseHz
        let timer = Timer(timeInterval: interval, repeats: true) { [weak self] t in
            guard let self = self else { t.invalidate(); return }
            let now = CACurrentMediaTime()
            let prior = self.bendEaseLastTick ?? now - interval
            let elapsed = max(1.0 / 240.0, min(1.0 / 30.0, now - prior))
            self.bendEaseLastTick = now
            let response = Self.fxGestureResponse
            let alpha = Float(1 - exp(-elapsed / response))
            let bendDiff = self.bendGestureTarget - self.bendAmount
            let xDiff = self.fxXGestureTarget - self.fxX
            self.bendAmount += bendDiff * alpha
            self.fxX += xDiff * alpha
            let settled = abs(bendDiff) < 0.0005 && abs(xDiff) < 0.0005
            if settled {
                self.bendAmount = self.bendGestureTarget
                self.fxX = self.fxXGestureTarget
            }
            self.spaceAmount = max(0, -self.fxX)
            self.echoAmount = Self.fxEchoEnabled ? max(0, self.fxX) : 0
            self.menuBand.setBend(amount: self.bendAmount,
                                  allChannels: self.bendEaseAllChannels)
            self.menuBand.setSpace(amount: self.spaceAmount)
            self.menuBand.setEcho(amount: self.echoAmount)
            self.pushStaffPitchShift()
            self.updateTrackpadOverlayIfDue()
            if settled {
                t.invalidate()
                self.bendEaseTimer = nil
                self.bendEaseLastTick = nil
            }
        }
        timer.tolerance = 0
        RunLoop.main.add(timer, forMode: .common)
        bendEaseTimer = timer
    }

    /// Stop the bend easer and snap the target to wherever the applied bend
    /// currently sits — used when the post-release ramp takes over driving
    /// `bendAmount` so the two don't fight over it.
    private func stopBendEase() {
        bendEaseTimer?.invalidate()
        bendEaseTimer = nil
        bendEaseLastTick = nil
        bendGestureTarget = bendAmount
        fxXGestureTarget = fxX
    }

    /// Ping MacPal's star so it opens its mouth + floats a note. Two paths,
    /// both fire-and-forget:
    ///
    ///  1. Write "<seq> <noteName>" to the desktop-badge note signal file (the
    ///     original protocol, polled by the fuser-profile badges on neo/blueberry).
    ///     No-op on machines without the badge dir — and the SANDBOXED App Store
    ///     build can't write there at all (its container forbids ~/.local writes).
    ///
    ///  2. Post a distributed notification. This is the ONLY path the App Store
    ///     build has (distributed notifications cross the sandbox; the file write
    ///     doesn't). MacPal switches to this source on the first ping it hears,
    ///     so the DMG build doing both never double-sings the star.
    private func emitBadgeNote(_ name: String) {
        badgeNoteSeq &+= 1
        let seq = badgeNoteSeq
        // The note name rides in `object` (a sandboxed sender's userInfo is
        // dropped by distnoted, so we don't rely on it). MacPal sings with a
        // neutral tint if the object arrives nil.
        DistributedNotificationCenter.default().postNotificationName(
            NSNotification.Name("computer.aestheticcomputer.menuband.badgeNote"),
            object: name.isEmpty ? nil : name,
            userInfo: nil, deliverImmediately: true)
        let dir = NSString(string: "~/.local/share/desktop-badge").expandingTildeInPath
        DispatchQueue.global(qos: .utility).async {
            var isDir: ObjCBool = false
            guard FileManager.default.fileExists(atPath: dir, isDirectory: &isDir),
                  isDir.boolValue else { return }
            try? "\(seq) \(name)".write(toFile: dir + "/note",
                                        atomically: true, encoding: .utf8)
        }
    }

    /// Tear down the pitch-bend cursor lock + floating overlay and
    /// start the post-release catch→smooth-return on the fx. Shared by
    /// the two end-of-gesture triggers: all keyboard notes released
    /// with no finger on the trackpad, or the trackpad finger
    /// lifting. Idempotent.
    /// Arm (or re-arm) the short grace timer that tears the pitch-bend
    /// graphic down once the last keyboard note has lifted. Cancelled if a
    /// note comes back (see onLitChanged). Shift is the deliberate
    /// exception — it keeps bending still-ringing notes with no key down.
    private func scheduleGraphicEndIfNoKeyHeld() {
        pitchBendReleaseGraceUntil = Date().addingTimeInterval(Self.pitchBendReleaseGrace)
        armPitchBendGraceCheck()
    }

    /// Fires when the post-release catch window elapses with no further
    /// trackpad movement — movement (see `handlePitchBendCursorMove`) pushes
    /// `pitchBendReleaseGraceUntil` forward, so the check reschedules itself
    /// for the remainder. A held note or Shift cancels the teardown.
    private func armPitchBendGraceCheck() {
        pitchBendEndTimer?.invalidate()
        let remaining = max(0.05, pitchBendReleaseGraceUntil?.timeIntervalSinceNow ?? 0)
        let t = Timer(timeInterval: remaining, repeats: false) { [weak self] _ in
            guard let self = self else { return }
            let shift = NSEvent.modifierFlags.contains(.shift)
            if self.menuBand.keyboardNotesHeld || shift {
                self.pitchBendEndTimer = nil
                return
            }
            // A move during the window pushed the deadline out — wait the
            // remainder before tearing the graph down.
            if let until = self.pitchBendReleaseGraceUntil,
               until.timeIntervalSinceNow > 0 {
                self.armPitchBendGraceCheck()
                return
            }
            self.pitchBendEndTimer = nil
            self.pitchBendReleaseGraceUntil = nil
            self.endPitchBendSession()
        }
        RunLoop.main.add(t, forMode: .common)
        pitchBendEndTimer = t
    }

    private func endPitchBendSession() {
        // The release grace ends one strike's visual/audio tail, not the
        // focused TrackDrum session. Keep its cursor lock and both click
        // shields alive between hits; Escape/focus loss clears
        // keyboardPerformanceFocusActive before returning here and performs
        // the full teardown below.
        if keyboardPerformanceFocusActive,
           trackpadPadMode == .skin || trackpadPadMode == .split {
            releaseTrackpadPercussion()
            trackpadSkinTouches.removeAll()
            // The guide owns a continuous clock even when the player's hands
            // lift. Keep its display timer and panel alive between strikes.
            if polyrhythmTrainer.isActive {
                showPitchBendOverlay()
                return
            }
            trackpadEnergyTimer?.invalidate()
            trackpadEnergyTimer = nil
            startFxRelease()
            return
        }
        #if MAC_APP_STORE
        trackpadPluginCaptureActive = false
        trackpadPlugin.setCaptureEnabled(false)
        localCapture.keepsCaptureArmedOnResign = false
        #endif
        pitchBendEndTimer?.invalidate()
        pitchBendEndTimer = nil
        pitchBendReleaseGraceUntil = nil
        trackpadFXPrimaryContact.reset()
        trackpadFXLastPrimaryPoint = nil
        trackpadSplitOwnership.reset()
        // Stop the bend easer so it can't keep nudging pitch after teardown;
        // the fx spring-back (startFxRelease below) owns `bendAmount` now.
        stopBendEase()
        menuBand.stopFXSurfaceRub()
        // Clear the latched mode regardless of cursor-lock state so an
        // Esc / focus-loss always fully exits, even if the lock flag was
        // somehow already cleared.
        pitchBendModeLatched = false
        trackpadPerformanceSessionActive = false
        stopPolyrhythmTrainer()
        stopToneTrials()
        #if !MAC_APP_STORE
        setTrackpadFighterSuppressed(pianoWaveformWindowDelegate.isShown)
        #endif
        releaseTrackpadPercussion()
        trackpadSkinTouches.removeAll()
        trackpadEnergyTimer?.invalidate()
        trackpadEnergyTimer = nil
        menuBand.setTrackpadPerformanceActive(false)
        #if !MAC_APP_STORE
        stopTrackpadPercussionSystemClickShield()
        #endif
        stopTrackpadPercussionLocalClickShield()
        // Keep the selected visual through the return-to-center animation.
        // Resetting this to skin here repainted the last slide frames as a
        // brief TrackDrum flash. The next focus activation chooses its mode.
        #if MAC_APP_STORE
        trackpadPadMode = Self.focusedReleasePadMode(for: focusedInputMode)
        #else
        // OFF is a selection, not a temporary gesture. Key releases and
        // focus changes must not turn the slider back on.
        if trackpadPadMode != .mouse { trackpadPadMode = .skin }
        #endif
        guard pitchBendCursorLocked else {
            // Mode was latched but cursor not currently locked — still
            // make sure the fx and their visible puck settle back.
            pitchBendCursorPushed = false
            popPitchBendChartCursor()
            startFxRelease()
            return
        }
        stopPitchBendCursorPin()
        pitchBendCursorPushed = false
        popPitchBendChartCursor()
        // Restore the real cursor immediately, but leave the chart visible
        // for the brief settle so the puck and audio return together.
        showSystemCursorIfNeeded()
        CGAssociateMouseAndMouseCursorPosition(1)
        pitchBendCursorLocked = false
        startFxRelease()
    }

    #if !MAC_APP_STORE
    /// Prefer the lower-latency session event tap. If macOS has not granted
    /// Accessibility, put a clear non-activating panel above the wallpaper so
    /// the same physical click still terminates inside Menu Band.
    @discardableResult
    private func startTrackpadPercussionSystemClickShield() -> Bool {
        let globalStarted = trackpadPercussionGestureTap.start()
        if globalStarted {
            trackpadPercussionClickShield.stop()
        } else {
            trackpadPercussionClickShield.start()
        }
        return globalStarted
    }

    private func stopTrackpadPercussionSystemClickShield() {
        trackpadPercussionGestureTap.stop()
        trackpadPercussionClickShield.stop()
    }

    #endif

    private func startTrackpadPercussionLocalClickShield() {
        guard trackpadPercussionLocalClickShield == nil else { return }
        let clickEvents: NSEvent.EventTypeMask = [
            .leftMouseDown, .leftMouseUp, .leftMouseDragged,
            .rightMouseDown, .rightMouseUp, .rightMouseDragged,
            .otherMouseDown, .otherMouseUp, .otherMouseDragged,
        ]
        trackpadPercussionLocalClickShield = NSEvent.addLocalMonitorForEvents(
            matching: clickEvents
        ) { [weak self] event in
            guard let self, self.pitchBendModeLatched else { return event }
            // Trackpad percussion already receives contact/lift from MTouch.
            // A mouse button event here is only the mechanical click leaking
            // through at the locked cursor position; never let it play a
            // second menubar piano note (often W on Blueberry).
            return nil
        }
    }

    private func stopTrackpadPercussionLocalClickShield() {
        if let shield = trackpadPercussionLocalClickShield {
            NSEvent.removeMonitor(shield)
            trackpadPercussionLocalClickShield = nil
        }
    }

    #if !MAC_APP_STORE
    /// Cross-process ownership signal for the fleet Trackpad Fighter watcher.
    /// The watcher validates this PID, so a crash cannot leave its four-corner
    /// launch gesture permanently disabled.
    private func setTrackpadFighterSuppressed(_ suppressed: Bool) {
        let directory = FileManager.default.homeDirectoryForCurrentUser
            .appendingPathComponent(".local/share/menuband", isDirectory: true)
        let owner = directory.appendingPathComponent("trackpad-owner")
        let pid = String(ProcessInfo.processInfo.processIdentifier)
        if suppressed {
            try? FileManager.default.createDirectory(at: directory,
                                                     withIntermediateDirectories: true)
            try? pid.write(to: owner, atomically: true, encoding: .utf8)
        } else if (try? String(contentsOf: owner, encoding: .utf8)
            .trimmingCharacters(in: .whitespacesAndNewlines)) == pid {
            try? FileManager.default.removeItem(at: owner)
        }
        DistributedNotificationCenter.default().postNotificationName(
            NSNotification.Name("computer.aestheticcomputer.menuband.performance-focus"),
            object: nil,
            userInfo: ["focused": suppressed],
            deliverImmediately: true
        )
    }
    #endif

    /// Begin the post-release sequence: a tiny `fxHoldDuration` catch
    /// where bend/space/echo stay fully engaged (so resuming play
    /// keeps the sound intact), then a smooth glide to neutral.
    /// Replaying cancels the whole thing via `cancelFxRelease`
    /// (from `onLitChanged` on a fresh note, and from the gesture
    /// handler when the swipe resumes).
    private func startFxRelease() {
        cancelFxRelease()
        // Nothing engaged → no fade needed, stay idle. The overlay
        // (kept alive through `endPitchBendSession` for the ramp
        // visualisation) has nothing to animate, so tear it down now.
        if bendAmount == 0 && spaceAmount == 0 && echoAmount == 0 && fxX == 0 {
            pitchBendOverlay?.dismiss()
            return
        }
        let hold = Timer(timeInterval: Self.fxHoldDuration, repeats: false) {
            [weak self] _ in self?.startFxRamp()
        }
        RunLoop.main.add(hold, forMode: .common)
        fxHoldTimer = hold
    }

    /// Smooth, non-overshooting glide of bend/space/echo to neutral. A fresh
    /// note mid-ramp cancels it, freezing the fx wherever the glide reached.
    private func startFxRamp() {
        fxHoldTimer?.invalidate()
        fxHoldTimer = nil
        // The ramp drives `bendAmount` directly from here on; hand it off so
        // the gesture easer (which may still be settling toward the target)
        // doesn't fight the glide to neutral.
        stopBendEase()
        fxRampFromBend = bendAmount
        fxRampFromSpace = spaceAmount
        fxRampFromEcho = echoAmount
        fxRampFromX = fxX
        fxRampStart = Date()
        let timer = Timer(timeInterval: 1.0 / Self.bendEaseHz,
                          repeats: true) { [weak self] timer in
            guard let self = self, let start = self.fxRampStart else {
                timer.invalidate(); return
            }
            // start is in the past, so -timeIntervalSinceNow = elapsed.
            let elapsed = -start.timeIntervalSinceNow
            let p = Float(min(1, elapsed / Self.fxRampDuration))
            let eased = p * p * (3 - 2 * p)
            let k = 1 - eased
            self.bendAmount = self.fxRampFromBend * k
            self.spaceAmount = self.fxRampFromSpace * k
            self.echoAmount = self.fxRampFromEcho * k
            self.fxX = self.fxRampFromX * k
            // allChannels so lingering / shift-bent voices on other
            // channels un-bend with everything else, not just held.
            self.menuBand.setBend(amount: self.bendAmount, allChannels: true)
            self.menuBand.setSpace(amount: self.spaceAmount)
            self.menuBand.setEcho(amount: self.echoAmount)
            self.pushStaffPitchShift()
            // Floating overlay follows the glide so the wheel
            // un-stretches in lockstep with the audio.
            self.updateTrackpadOverlayIfDue()
            if p >= 1 {
                self.bendAmount = 0
                self.spaceAmount = 0
                self.echoAmount = 0
                self.fxX = 0
                self.bendGestureTarget = 0
                self.fxXGestureTarget = 0
                self.menuBand.setBend(amount: 0, allChannels: true)
                self.menuBand.setSpace(amount: 0)
                self.menuBand.setEcho(amount: 0)
                self.pushStaffPitchShift()
                self.updateTrackpadOverlayIfDue(force: true)
                timer.invalidate()
                self.fxRampTimer = nil
                self.fxRampStart = nil
                // Ramp completed → tear down the chart (kept
                // alive by endPitchBendSession purely so the user
                // could watch the puck slide back to center).
                self.pitchBendOverlay?.dismiss()
            }
        }
        timer.tolerance = 0
        RunLoop.main.add(timer, forMode: .common)
        fxRampTimer = timer
    }

    @objc private func systemAppearanceChangedNotification(_ note: Notification) {
        // The distributed notification can land on a background
        // thread; bounce to main before hitting any AppKit state.
        DispatchQueue.main.async { [weak self] in
            self?.systemAppearanceChanged()
        }
    }

    @objc private func systemDidWake(_ note: Notification) {
        menuBand.recoverAudioAfterWake()
        // After sleep/wake the polling timer + KVO observers can
        // miss the theme flip that happened while we were
        // suspended, leaving the popover painted in the old theme.
        // Reset our cached `lastObservedDarkMode` so the next poll
        // tick treats the current state as fresh, and run a retint
        // immediately in case the theme changed during sleep.
        DispatchQueue.main.async { [weak self] in
            guard let self = self else { return }
            let nowDark = NSApp.effectiveAppearance.bestMatch(
                from: [.aqua, .darkAqua]) == .darkAqua
            self.lastObservedDarkMode = nowDark
            self.systemAppearanceChanged()
        }
    }

    /// Coalesce + propagate a full retint pass after the system
    /// flips dark↔light. Touches every surface that caches
    /// theme-aware colors: the menubar status item, the popover
    /// (if visible), the floating panel, and any open auxiliary
    /// windows (About / AC web). Idempotent — safe to call from
    /// both the KVO and the distributed-notification path.
    private func systemAppearanceChanged() {
        let isDark = NSApp.effectiveAppearance.bestMatch(
            from: [.aqua, .darkAqua]) == .darkAqua
        debugLog("systemAppearanceChanged → isDark=\(isDark)")
        // Re-render the menubar status item so the keyboard's
        // off-white / slate body, the chromatic stripes, and the
        // labels all swap to the new theme atomically.
        updateIcon()
        // Popover background — NSVisualEffectView with `.popover`
        // material can latch onto the appearance it had at
        // construction time. Nudge the chrome's visual-effect
        // view explicitly so the glass tint flips with the system
        // theme even if the panel is currently showing.
        popoverPanel?.appearance = nil
        popoverPanel?.contentView?.appearance = nil
        popoverPanel?.chrome.refreshAppearance()
        // Force the popover's MenuBandPopoverRootView through its
        // explicit retint path (rebuilds layer-painted CGColors
        // that don't auto-track NSColor changes).
        if let popoverVC, popoverVC.isViewLoaded {
            popoverVC.forceAppearanceRetint()
            invalidateDisplayRecursively(from: popoverVC.view)
        }
        // Floating panel — refresh its cached gradients + glass
        // tints, plus force a full needsDisplay so any subview
        // that draws via NSColor names gets re-evaluated.
        pianoWaveformWindowDelegate.refreshAppearance()
        // Walk every open NSWindow's content view so layer-backed
        // child views (About chips, AC web glass, etc) repaint
        // even when their parent didn't propagate the change.
        for window in NSApp.windows {
            window.appearance = nil   // re-inherit from NSApp
            if let root = window.contentView {
                invalidateDisplayRecursively(from: root)
            }
            // Belt + suspenders: explicit display() so layer-backed
            // CALayers redraw this runloop pass, not next frame.
            window.contentView?.displayIfNeeded()
        }
    }

    /// Walk a view tree, marking every NSView dirty so layer-
    /// backed and dynamic-NSColor draws re-resolve on the new
    /// effectiveAppearance. Cheaper than `display()` (defers to
    /// the next runloop pass) but exhaustive enough that no
    /// stale-tinted child can hide.
    private func invalidateDisplayRecursively(from view: NSView) {
        view.needsDisplay = true
        for sub in view.subviews {
            invalidateDisplayRecursively(from: sub)
        }
    }

    private func updatePianoWaveformWindow() {
        pianoWaveformWindowDelegate.refresh()
        guard pianoWaveformWindowDelegate.isCollapsedState else { return }
        // Show is intentionally NOT triggered here — `onChange`
        // fires for every menubar piano tap, and auto-opening on
        // a click was the source of the surprise pop-up. The panel
        // stays a deliberate-trigger surface (LED chip, gear
        // popover, typed-key showIfNeeded). All this path does is
        // manage hide-timer state for an already-visible panel.
        if menuBand.litNotes.isEmpty && !isPopoverPanelShown {
            // Auto-hide the collapsed strip only when it's
            // standalone. While the popover is up the panel is
            // paired with it and must stay visible.
            pianoWaveformWindowDelegate.scheduleHide()
        } else {
            pianoWaveformWindowDelegate.cancelPendingHide()
        }
    }

    private func updatePianoWaveformWindowSuppression() {
        pianoWaveformWindowDelegate.isCollapsedPresentationSuppressed =
            pianoWaveformWindowDelegate.isDocked && (isPopoverPanelShown || pianoWaveformWindowDelegate.isShown)
    }

    // [v1 cutoff] KidLisp TV chooser (currentSynthAmp / KidLispChooserItem /
    // showKidLispChooser / buildKidLispChooserMenu / loadKidLispPiece /
    // resetKidLispPiece / applyKidLisp / reloadKidLispChooser /
    // fetchKidLispChooserPieces) removed with the TV panel. The shared
    // KidLispState + the About-opened aesthetic.computer web window remain.
}
