import Foundation
import AVFoundation
import AudioToolbox
import CoreAudio

/// Built-in soft-synth using Apple's bundled GM DLS sound bank
/// (`gs_instruments.dls`).
///
/// Architecture: two backends, one chosen at startup.
///
/// 1. **Multi-timbral (fast)** — Apple's MIDISynth audio unit
///    (`kAudioUnitSubType_MIDISynth`) with the GS DLS bank loaded once
///    and every program preloaded via `kAUMIDISynthProperty_EnablePreload`.
///    Program switches are instant MIDI Program Change messages — no disk
///    I/O, no DSP rebuild — so dragging across the instrument grid sounds
///    each cell with zero swap latency.
///
/// 2. **Single-timbral (fallback)** — `AVAudioUnitSampler` with the same
///    bank loaded one program at a time. Program switches re-load the
///    bank (~100 ms blocking + AU silences scheduled notes during the
///    swap). Used only if the MIDISynth path fails to instantiate or
///    produce audio.
///
/// MIDISynth instantiation is asynchronous (Apple's AU framework needs a
/// callback round-trip before the AU is usable). Until it's ready,
/// `noteOn`/`setMelodicProgram` route to the sampler so the user always
/// hears something. Once MIDISynth is up and primed, subsequent calls
/// flip over silently — no audible glitch.
final class MenuBandSynth {
    private let performance: PerformanceExecutor

    init(performance: PerformanceExecutor = PerformanceExecutor()) {
        self.performance = performance
        rewindVoice = MenuBandRewindVoice(controlQueue: performance.queue)
    }

    private let engine = AVAudioEngine()
    private let outputGuard = MenuBandOutputGuard()
    private let audioTelemetry = MenuBandAudioTelemetry()
    private var idleSuspended = false

    /// Preferred backend, asynchronously created. Nil until ready.
    private var midiSynth: AVAudioUnit?
    /// Fallback backend, always available immediately.
    private let melodic = AVAudioUnitSampler()
    private let drums = AVAudioUnitSampler()
    /// Continuous internet-radio side of CDJ Radio, with stalls fading into
    /// AM-style static driven by real-time NIC byte counters.
    private let radio = KPBJRadioStream()
    /// Headless Spotify audio re-emitted inside Menu Band's pre-FX graph for
    /// the standalone Spotify side of CDJ Radio.
    private let spotifyDeck = MenuBandCDJSpotifyDeck()
    /// Gesture-driven grain voice for the little spinning status-item disc.
    /// Fed only from the active deck's ring while the pointer is held.
    private let cdjScratch = MenuBandCDJScratchVoice()
    /// Microphone-sampled "voice": user holds backtick to record a clip,
    /// then plays it back as a duration-preserving pitch-shifted piano
    /// voice (TimePitch). Same
    /// melodic-only routing semantics as the radio backend (channel 9
    /// drums always pass through to GM).
    private let sampleVoice = MenuBandSampleVoice()
    private let inputMonitor = MenuBandInputMonitor()
    /// Mirror of the controller's persisted monitoring toggle (its
    /// `MBInputMonitoring` default), seeded here so bootstrap can decide
    /// the duplex attach before the controller's post-start
    /// `setInputMonitoringEnabled` call arrives.
    private var inputMonitoringWanted =
        UserDefaults.standard.bool(forKey: "MBInputMonitoring")
    /// Speaks a language's own name (About-window easter egg) through the
    /// same pre-limiter fx bus, so the spoken voice picks up bend/space/echo.
    private let speechVoice = MenuBandSpeechVoice()
    /// Sung `.play` lines (MenuBandSinger) sound through this node.
    let singerVoice = MenuBandSingerVoice()
    /// The simulator's extra singers: one node per `sim=i/n` slot, so the
    /// whole band can sing at once (a "both" line) from one machine. Made
    /// on first use, on the main thread, panned across the stage.
    private var simSingers: [Int: MenuBandSingerVoice] = [:]
    func simSingerVoice(_ slot: SingerFace.SimSlot) -> MenuBandSingerVoice {
        if let v = simSingers[slot.index] { v.pan = slot.pan; return v }
        let v = MenuBandSingerVoice()
        v.face = SingerFace.at(slot)
        v.pan = slot.pan
        v.attach(to: engine, output: tonesBus)
        simSingers[slot.index] = v
        NSLog("🎤 sim: singer %d/%d attached, pan %.2f", slot.index + 1, slot.count, slot.pan)
        return v
    }
    /// Drop every queued sung line, the shared singer's and the sim slots'.
    func stopAllSingers() { singerVoice.stop(); simSingers.values.forEach { $0.stop() } }
    /// Tab handoff chime + FX-page rub, on the fx bus so both preview the
    /// live bend/space/echo. See `MenuBandSurfaceCue`.
    private let surfaceCue = MenuBandSurfaceCue()
    /// ⇧Space air: a tuned noise bed on the fx bus. See `MenuBandAirVoice`.
    private let airVoice = MenuBandAirVoice()
    /// Unpitched listening noise, controlled only by the Air slider.
    let ambientAir = MenuBandAmbientAir()
    /// Right-hand percussion split — the AC-native 12-drum kit, synthesized
    /// live. Always attached; only sounds when the controller fires hits.
    let percussion = MenuBandPercussion()
    /// Aesthetic Computer GM voices, synthesized live by the native
    /// `gm_synth` core (CGMSynth). When `useACMIDI` is on AND the current
    /// melodic program has a bespoke gm_synth voice, melodic notes route
    /// here instead of MIDISynth — letting us audition the real AC OS
    /// instruments locally, just like the percussion kit. Programs gm_synth
    /// doesn't implement fall back to MIDISynth. Always attached; silent
    /// until a note is routed to it.
    let gmSynth = MenuBandGMSynth()
    /// The Fluoddity voice — aphid91/Fluoddity's physarum particle system
    /// as an instrument (CFluoddity core + scanned synthesis). Melodic-only
    /// experimental backend: when `usingFluoddityVoice` is on, melodic notes
    /// route here; drums keep flowing to GM. Always attached; silent until
    /// a note is routed to it. Enabled/seeded/mutated via the
    /// `…menuband.fluoddity` distributed notification (no picker cell yet).
    let fluodVoice = MenuBandFluoddityVoice()
    /// The AC grand piano — AC OS's Salamander anchor bank played the way
    /// audio.c plays it. First custom instrument (` then 1). Melodic-only
    /// like Fluoddity; drums keep flowing to GM. Always attached; silent
    /// until a note is routed to it.
    let acPiano = MenuBandACPianoVoice()
    /// The AC whistle — custom instrument `79, a human whistle model.
    let whistle = MenuBandWhistleVoice()
    /// Composite — ~2, notepat's five-oscillator shimmer wave.
    let composite = MenuBandCompositeVoice()
    /// Spacebar reverse-replay. Continuously records the post-FX master into
    /// a rolling ring (fed from the same `mainMixerNode` tap the visualizer
    /// + tape use — see `ingestWaveformBuffer`), and on `playReverse()` plays
    /// the most-recent few seconds backwards. Plays DRY straight into
    /// mainMixerNode; capture self-gates during playback so the reversed
    /// audio isn't recaptured (notepat's `setCapturePaused` behaviour).
    private let rewindVoice: MenuBandRewindVoice
    /// Sums every backend before the limiter so simultaneous voices share one
    /// gain stage. Without this, each backend would feed `mainMixerNode`
    /// directly and a chord across melodic + drums + midiSynth could exceed
    /// 0 dBFS at the output (audible clipping/crackle).
    private let preLimiterMixer = AVAudioMixerNode()
    /// Raw stem buses. Every instrument joins `tonesBus`; the drum sampler
    /// and the synthesized kit join `percBus`. Each bus feeds a FADER mixer
    /// that carries the user's trim (headset menu), so a tap on the bus is
    /// pre-fader, dry "raw" audio for the tape's stems while the fader still
    /// shapes what is heard. `tonesFader` → `preLimiterMixer` (fx chain);
    /// `percFader` → `postFxMixer` (dry, as percussion always was).
    /// Mixers in front of the echo and space units so a second source (the
    /// live voice monitor) can join the wet sends without touching the
    /// dry path — effects have a single input bus, mixers have many.
    private let echoInMixer = AVAudioMixerNode()
    private let reverbInMixer = AVAudioMixerNode()
    private let tonesBus = AVAudioMixerNode()
    private let tonesFader = AVAudioMixerNode()
    private let percBus = AVAudioMixerNode()
    private let percFader = AVAudioMixerNode()
    /// Raw stem consumers (the tape). Installed with the waveform tap.
    var onTonesBuffer: ((AVAudioPCMBuffer) -> Void)?
    var onPercussionBuffer: ((AVAudioPCMBuffer) -> Void)?
    private var stemTapsInstalled = false
    /// Realtime gain stage after melodic compression. Percussion-triggered
    /// automation moves this node without disturbing the proximity EQ's own
    /// user-controlled makeup gain.
    private let melodicDuckMixer = AVAudioMixerNode()
    /// Sums the compressed/ducked melodic bus with the DRY percussion bus
    /// immediately before the final limiter. Percussion routes here instead of through
    /// echo/reverb, so the trackpad fx (and pitch-bend) never
    /// touch the drums — they still get master volume + final limiting and
    /// are captured by the tape (which taps `mainMixerNode`, downstream).
    private let postFxMixer = AVAudioMixerNode()
    /// Sum AFTER the limiter: the mastered synth plus the live voice's dry
    /// path (which must not pay the limiter's lookahead). The reverse tape
    /// is fed from here, so a rewind carries the voice too.
    private let postBus = AVAudioMixerNode()
    /// What the tape and the visualizer hear: the mastered instruments
    /// (limiter out) plus the reverse playback, but NOT the live voice's dry
    /// monitor. The voice reaches the tape as its own raw stem instead, so
    /// the Mic fader sets only what the player hears in the room or the
    /// headphones and never how loud the room is on the recording.
    /// `tapeBus` sums the branches; `tapeSink` (silent) keeps it pulled
    /// without sounding the instruments a second time.
    private let tapeBus = AVAudioMixerNode()
    private let tapeSink = AVAudioMixerNode()
    /// Apple PeakLimiter on the master path. Catches transient peaks from
    /// chords or stacked sustains and holds output below 0 dBFS regardless
    /// of how many notes are pressed simultaneously. Parameters tuned for
    /// transparency on instrument samples (fast attack, gentle release).
    private let limiter: AVAudioUnitEffect = {
        var desc = AudioComponentDescription(
            componentType: kAudioUnitType_Effect,
            componentSubType: kAudioUnitSubType_PeakLimiter,
            componentManufacturer: kAudioUnitManufacturer_Apple,
            componentFlags: 0,
            componentFlagsMask: 0)
        return AVAudioUnitEffect(audioComponentDescription: desc)
    }()
    /// "Glued master" bus compressor (Apple AUDynamicsProcessor) on the
    /// master path, sitting AFTER the reverb and BEFORE the PeakLimiter.
    /// Its job is loudness normalization: it evens out level across quiet
    /// single notes and loud chords, then makeup-gains the whole bus up so
    /// playing always lands near 0 dBFS ("max" within the app's own
    /// headroom — it never touches the macOS system volume). The PeakLimiter
    /// downstream stays the inviolable brick wall that catches whatever the
    /// compressor's makeup gain pushes past 0 dBFS, so this can drive hard
    /// without ever clipping. Tuned for a glued-but-musical feel (soft knee,
    /// transient-friendly attack, slow release to avoid pumping).
    private let compressor: AVAudioUnitEffect = {
        var desc = AudioComponentDescription(
            componentType: kAudioUnitType_Effect,
            componentSubType: kAudioUnitSubType_DynamicsProcessor,
            componentManufacturer: kAudioUnitManufacturer_Apple,
            componentFlags: 0,
            componentFlagsMask: 0)
        return AVAudioUnitEffect(audioComponentDescription: desc)
    }()
    /// The melodic bus is fanned into a permanently dry lane plus two
    /// 100%-wet sends. Trackpad motion changes only mixer gain, whose Audio
    /// Unit parameter is rampable; the delay and reverb algorithms never
    /// receive stepped parameter changes while rendering.
    private let dryFxMixer = AVAudioMixerNode()
    private let echoSendMixer = AVAudioMixerNode()
    private let reverbSendMixer = AVAudioMixerNode()
    private let fxSumMixer = AVAudioMixerNode()

    /// Dense, natural room behind both the left-side space gesture and a
    /// small portion of the right-side echo. Keeping this 100% wet makes it
    /// a true parallel send: the original transient stays phase-stable in
    /// the dry lane while the room can bloom independently.
    private let spaceReverb: AVAudioUnitReverb = {
        let r = AVAudioUnitReverb()
        r.loadFactoryPreset(.mediumHall)
        r.wetDryMix = 100
        return r
    }()
    /// Tape-style echo used as a fixed 100%-wet send. AUDelay's wet/feedback
    /// parameters cannot ramp, so changing them for every trackpad frame
    /// produces zipper transients. Its sound is fixed here; `setEcho` moves
    /// only `echoSendMixer.outputVolume`.
    private let echo: AVAudioUnitDelay = {
        let d = AVAudioUnitDelay()
        d.delayTime = 0.30
        d.feedback = 58
        d.lowPassCutoff = 3_600
        d.wetDryMix = 100
        return d
    }()
    /// Third-party AU instrument hosted via the Plugins picker. When non-nil
    /// and `usingPluginInstrument` is true, melodic notes route through this
    /// AU instead of MIDISynth/sampler. Drums (channel 9) still go to GM —
    /// the picker is intentionally a melodic-only override.
    private var pluginUnit: AVAudioUnit?
    private var pluginConnected = false
    private(set) var usingPluginInstrument: Bool = false
    private var started = false
    private var melodicConnected = false
    private var drumsConnected = false
    private var midiSynthConnected = false
    private var limiterConnected = false
    private var waveformCaptureEnabled = false
    private let activeNotes = PerformanceSnapshot(Set<UInt16>())
    /// Note keys currently sounding on the AC `gmSynth` node (vs. MIDISynth).
    /// Recorded on note-on so `noteOff` releases the GM voice even if the
    /// melodic program changed or the toggle flipped between press and
    /// release — without this a held GM note could hang or a MIDISynth
    /// note-off could be misrouted.
    private var gmRoutedNotes: Set<UInt16> = []
    /// Same press-time routing record for the Fluoddity voice, so a held
    /// note releases correctly even if the backend toggle flips mid-hold.
    private var fluodRoutedNotes: Set<UInt16> = []
    /// Notes routed to the AC grand piano on press, so their release goes
    /// there whatever the backend is by then.
    private var acPianoRoutedNotes: Set<UInt16> = []
    private var whistleRoutedNotes: Set<UInt16> = []
    private var compositeRoutedNotes: Set<UInt16> = []
    private var idleSuspendWorkItem: DispatchWorkItem?
    /// 60 s instead of 2 s so a short pause between phrases never trips
    /// `engine.pause()`. The pause itself is cheap, but `engine.start()`
    /// to bring the graph back online costs ~50–100 ms and that cost
    /// lands on the FIRST note after the pause — directly observable
    /// as the "sometimes the piano is slow on the first hit" feeling.
    /// With 60 s, normal playing keeps the engine continuously warm so
    /// every keystroke pays only the realtime buffer latency. The power
    /// saving still kicks in if the user walks away from the keyboard.
    private let idleSuspendDelay: TimeInterval = 60.0
    /// Audio I/O frames the device renders per cycle — the render-thread
    /// deadline budget. macOS uses `max(all clients)` in shared mode, so on a
    /// real system this request is observed but typically ignored (something
    /// else holds the device at 512). When Menu Band IS the sole client the
    /// device drops to this size.
    ///
    /// 256 @ 96 kHz ≈ 2.7 ms (5.8 ms at 44.1 kHz). The full
    /// synth stack (GM C core + DLS MIDISynth + per-note sample voices +
    /// percussion + fx + limiter) must finish WITHIN this window every cycle
    /// or CoreAudio underruns and you hear a click/pop, in any playback. On a
    /// memory-constrained / few-core machine an ultra-low buffer (we used to
    /// dive to the device minimum, 32 frames / 0.33 ms) can't survive normal
    /// scheduling jitter, so it popped constantly. TrackDrum stages sound
    /// off-main; 256 keeps useful scheduler headroom without accepting the
    /// 11.6 ms buffer delay of 512 frames at 44.1 kHz.
    private static let targetIOBufferFrames: UInt32 = 256
    /// IO cycle while the mic monitor is wired — live-tunable from the
    /// headset menu (persisted; 64 by default). See `setMonitorIOBufferFrames`.
    static let monitorIOBufferKey = "notepat.monitorIOBufferFrames"
    static var monitorIOBufferFrames: UInt32 {
        let v = UserDefaults.standard.integer(forKey: monitorIOBufferKey)
        return v > 0 ? UInt32(max(16, v)) : 64
    }

    /// Pick the monitor's IO cycle and apply it NOW (up or down) when the
    /// monitor is live — no relaunch, so 16/32/64 can be A/B'd by ear.
    func setMonitorIOBufferFrames(_ frames: UInt32) {
        UserDefaults.standard.set(Int(frames), forKey: Self.monitorIOBufferKey)
        engineLock.lock(); defer { engineLock.unlock() }
        guard started, inputMonitor.isAttached, !interfaceResetting else { return }
        // Increasing the device slice while the graph is rendering can leave
        // its units allocated for the old size (-10874 on every callback).
        // Stop output across the resize, reopen input, and prepare the graph
        // again before resuming. Do not reset the shared device's sample rate.
        interfaceFaultRecovery.suspend(at: ProcessInfo.processInfo.systemUptime)
        let wasRunning = engine.isRunning
        engine.stop()
        inputMonitor.preferredIOBufferFrames = frames
        forceIOBufferFrames(frames)
        inputMonitor.restartInput()
        engine.reset()
        engine.prepare()
        outputGuard.health.begin()
        if wasRunning {
            do { try engine.start() }
            catch { NSLog("MenuBand: engine restart after buffer resize failed: \(error)") }
        }
        audioTelemetry.event("buffer_resize", ["requestedFrames": frames])
    }

    /// Exact-size write (clamped to the device's range) on the output AU and
    /// the device — the raise-or-lower cousin of `lowerOutputBufferSizeIfNeeded`.
    private func forceIOBufferFrames(_ requested: UInt32) {
        guard let outAU = engine.outputNode.audioUnit else { return }
        var deviceID = AudioDeviceID(0)
        var devSize = UInt32(MemoryLayout<AudioDeviceID>.size)
        guard AudioUnitGetProperty(outAU, kAudioOutputUnitProperty_CurrentDevice,
                                   kAudioUnitScope_Global, 0, &deviceID, &devSize) == noErr,
              deviceID != 0 else { return }
        var rangeAddr = AudioObjectPropertyAddress(
            mSelector: kAudioDevicePropertyBufferFrameSizeRange,
            mScope: kAudioObjectPropertyScopeGlobal,
            mElement: kAudioObjectPropertyElementMain)
        var range = AudioValueRange(mMinimum: 0, mMaximum: 0)
        var rangeSize = UInt32(MemoryLayout<AudioValueRange>.size)
        var target = requested
        if AudioObjectGetPropertyData(deviceID, &rangeAddr, 0, nil, &rangeSize, &range) == noErr {
            target = min(UInt32(range.mMaximum), max(UInt32(range.mMinimum), requested))
        }
        var addr = AudioObjectPropertyAddress(
            mSelector: kAudioDevicePropertyBufferFrameSize,
            mScope: kAudioObjectPropertyScopeGlobal,
            mElement: kAudioObjectPropertyElementMain)
        let auStatus = AudioUnitSetProperty(
            outAU, AudioUnitPropertyID(kAudioDevicePropertyBufferFrameSize),
            kAudioUnitScope_Global, 0, &target, UInt32(MemoryLayout<UInt32>.size))
        let devStatus = AudioObjectSetPropertyData(
            deviceID, &addr, 0, nil, UInt32(MemoryLayout<UInt32>.size), &target)
        NSLog("MenuBand: monitor IO buffer → \(target) frames (requested \(requested); au=\(auStatus) dev=\(devStatus))")
    }
    /// True once we've successfully taken hog mode on the active
    /// output device. Tracks the device ID alongside so we can
    /// release the right one on shutdown / device switch.
    private var hogModeDeviceID: AudioDeviceID = 0
    private var hogModeAcquired = false

    /// When true the idle-suspend never pauses the engine — kept warm so
    /// the next note has zero engine-resume latency. Armed while the
    /// percussion split is on (drumming is bursty and silent between hits,
    /// so otherwise the engine would pause and the first hit would lag).
    var keepEngineWarm = false {
        didSet {
            guard keepEngineWarm != oldValue, started else { return }
            if keepEngineWarm {
                _ = resumeAudioEngineIfNeeded()  // warm it immediately on arm
            } else {
                scheduleIdleSuspendIfNeeded()
            }
        }
    }
    /// True once MIDISynth has loaded its bank, preloaded all programs,
    /// and successfully attached to the engine. `noteOn` and
    /// `setMelodicProgram` route through the MIDISynth when this flips.
    private(set) var midiSynthReady = false
    /// Set whenever an audio-engine configuration change (device switch /
    /// aux pull) fires — the MIDISynth can silently reset to its default
    /// sine preset across the reconfig, and the reset may land AFTER our
    /// immediate recovery runs. We therefore also re-assert the soundbank
    /// LAZILY before the next note, which is guaranteed to be after the
    /// reconfig has fully settled. This is the self-healing path.
    private var midiSynthBankDirty = false

    /// Monotonic counter bumped on every `AVAudioEngineConfigurationChange`
    /// (device switch / aux pull / rate change). The MIDISynth rebuild is
    /// debounced against this: the heavy tear-down + sample-preload only runs
    /// once the epoch has stopped advancing for a full settle window, so the
    /// preload sweep never lands mid-reconfiguration (see
    /// `scheduleMIDISynthRebuild`).
    private var audioConfigEpoch = 0
    /// The epoch the currently-armed rebuild timer was scheduled against, or
    /// nil when no rebuild is pending. Used to coalesce a burst of switches
    /// into one rebuild and to re-arm if a newer switch lands mid-wait.
    private var rebuildArmedForEpoch: Int?
    /// How long the audio device must stay quiet (no new config change) before
    /// the MIDISynth is rebuilt. Long enough for CoreAudio's IO thread to
    /// finish negotiating the new device/rate, short enough to feel instant.
    private let midiSynthRebuildSettleDelay: TimeInterval = 0.30

    /// Serializes engine run-state (`start`/`pause`/`stop`) and graph
    /// mutations (`attach`/`connect`/`disconnect`) plus the one-shot
    /// MIDISynth preload sweep. These run from TWO threads: the main
    /// thread (synth `start`, the async `configureMIDISynth`, popover
    /// actions) and the dedicated `MenuBand-KeyTap` background thread
    /// (key-driven `noteOn` → `resumeAudioEngineIfNeeded`). Without
    /// serialization, an eager keypress during the ~1.5 s startup
    /// preload window calls `engine.start()` mid-sweep, which (see the
    /// note in `configureMIDISynth`) makes the remaining program-change
    /// events queue for the render thread while `EnablePreload(false)`
    /// lands first — programs silently fail to fault in, and the next
    /// `selectMelodicProgram` switches to a program with no samples, so
    /// MIDISynth plays its empty-state sine ("beep") instead of the
    /// chosen instrument. Recursive because the configure critical
    /// section calls graph helpers that re-acquire it.
    private let engineLock = NSRecursiveLock()

    /// Observer for `AVAudioEngineConfigurationChange`. The engine posts
    /// this whenever the output/input hardware changes — e.g. plugging in
    /// an aux cable or headphones, switching to AirPods, or a sample-rate
    /// change. On that event AVAudioEngine STOPS and uninitializes itself
    /// (nodes stay attached/connected, but rendering halts and MIDISynth's
    /// per-channel active program reverts). Nothing used to restart it or
    /// re-assert the programs, so the next note played MIDISynth's
    /// empty-state sine ("beep") on the user's voice — the exact "it
    /// desyncs from the MIDI instrument when the audio device changes"
    /// symptom. We restart + `reapplyCurrentPrograms` on receipt.
    private var configChangeObserver: NSObjectProtocol?

    /// Master output gain on the pre-limiter sum bus, 0.0…1.0. Applied
    /// to `postFxMixer.outputVolume` so every backend (MIDISynth,
    /// sampler, radio, sample voice, plugin) scales together. Sitting
    /// BEFORE the limiter means lowering the slider also pulls the
    /// peak-limit threshold down proportionally — the slider is the
    /// user's "max volume" knob in a literal sense.
    /// Baseline joined-output trim; percussion sidechain automation moves the
    /// independent melodic bus beneath it.
    private var masterVolume: Float = 1.0
    private var melodicDuckGain: Float = 1
    private var melodicDuckTarget: Float = 1
    private var melodicDuckHoldUntil: CFTimeInterval = 0
    private var melodicDuckTimer: DispatchSourceTimer?
    private let melodicHeadroom = MelodicHeadroom()
    private var melodicHeadroomTimer: DispatchSourceTimer?

    /// External callers (the controller's hover-preview path) read this
    /// to decide whether they need to wait for the bank-swap settle delay
    /// before issuing a noteOn after a setMelodicProgram. When MIDISynth
    /// is the active backend, swaps are sub-millisecond and the delay
    /// can be zero.
    var supportsInstantProgramChange: Bool { midiSynthReady }
    private var currentMelodicProgram: UInt8 = 0

    /// UserDefaults key for the "Use AC OS MIDI" toggle (About window). When
    /// true, melodic notes whose GM program has a native `gm_synth` voice
    /// route through `gmSynth` (the real AC OS instruments) instead of
    /// MIDISynth; unimplemented programs still fall back to MIDISynth.
    static let useACMIDIDefaultsKey = "menuband.useACMIDI"

    /// Live mirror of `useACMIDIDefaultsKey`. Read on the noteOn/noteOff hot
    /// path. Seeded from UserDefaults at init and refreshed by
    /// `setUseACMIDI` when the About checkbox flips.
    private var useACMIDI: Bool =
        UserDefaults.standard.bool(forKey: MenuBandSynth.useACMIDIDefaultsKey)

    /// Flip the AC-OS-MIDI routing. Called from the About checkbox handler
    /// (via notification). Silences any in-flight GM voices on disable so a
    /// held note doesn't hang on the now-bypassed node.
    func setUseACMIDI(_ on: Bool) {
        useACMIDI = on
        if gmSynthEnabled, !on { gmSynth.panic() }
    }

    /// True while the Fluoddity backend owns melodic notes. Flipped by the
    /// `…menuband.fluoddity` distributed-notification hook (AppDelegate);
    /// silences in-flight ecosystem voices on disable like the GM toggle.
    private(set) var usingFluoddityVoice = false

    func setFluoddityVoice(_ on: Bool) {
        usingFluoddityVoice = on
        if !on { fluodVoice.panic() }
    }

    /// True while the AC grand piano owns melodic notes.
    private(set) var usingACPianoVoice = false

    func setACPianoVoice(_ on: Bool) {
        if on { acPiano.ensureLoaded() }
        usingACPianoVoice = on
        if !on { acPiano.panic() }
    }

    func selectPianoSource(_ source: PianoSource) -> Bool {
        acPiano.selectSource(source)
    }

    /// True while the AC whistle owns melodic notes.
    private(set) var usingWhistleVoice = false

    func setWhistleVoice(_ on: Bool) {
        usingWhistleVoice = on
        if !on { whistle.panic() }
    }

    /// True while composite owns melodic notes.
    private(set) var usingCompositeVoice = false

    func setCompositeVoice(_ on: Bool) {
        usingCompositeVoice = on
        if !on { composite.panic() }
    }

    /// Feature flag: the AC OS native GM synth (`gmSynth`). Re-enabled now
    /// that the render-thread `EXC_BAD_ACCESS (code=2)` is fixed at its root:
    /// it was an audio-thread STACK OVERFLOW from constructing a `Voice`
    /// (whose `core: GMVoice` inlines ~80 KB of ks_buf/fx_delay/bore_buf/
    /// ss_chorus_buf) as a `var v = Voice()` local on the IOThread stack, then
    /// copying it into the pool — ~160 KB the deep AudioUnit pull chain could
    /// not afford. `MenuBandGMSynth.noteOn` now inits the C voice IN PLACE in
    /// the heap pool (`withUnsafeMutablePointer(to: &voices[slot].core)`), and
    /// the render loop only ever touches `core` via pointer — no by-value
    /// `Voice` copy on the audio thread. Set false to fall everything back to
    /// MIDISynth if a new render-path issue ever appears.
    private let gmSynthEnabled = true

    /// True when a melodic note for `program` should route to `gmSynth`:
    /// the feature is enabled, the toggle is on, and the GM core actually
    /// implements that program.
    private func gmRoutable(_ program: UInt8) -> Bool {
        gmSynthEnabled && useACMIDI && MenuBandGMSynth.programImplemented(program)
    }

    /// Attach an external `MenuBandTape` to this synth's audio graph.
    /// Connects the tape's `playerNode` to `preLimiterMixer` so tape
    /// playback shares the same limiter + master volume + waveform
    /// tap as the live synth. Called once from the controller after
    /// `start()`.
    func attachTape(_ tape: MenuBandTape) {
        tape.attach(to: engine, output: preLimiterMixer)
    }

    func setInputMonitoringEnabled(_ enabled: Bool) {
        engineLock.lock(); defer { engineLock.unlock() }
        inputMonitoringWanted = enabled
        let needsAttach = enabled && !inputMonitor.isAttached && duplexMonitorEligible()
        // Explicit OFF releases capture. Focus changes use the separate mute
        // path and must never close/reopen the device.
        // A rolling tape is capturing through this graph: turning the
        // monitor off then only mutes it, the mic stays open for the take.
        let needsDetach = !enabled && inputMonitor.isAttached && !captureWanted
        NSLog("MenuBand monitor: set \(enabled) — attached=\(inputMonitor.isAttached) eligible=\(duplexMonitorEligible()) started=\(started) running=\(engine.isRunning) capturing=\(captureWanted) → attach=\(needsAttach) detach=\(needsDetach)")
        if needsAttach || needsDetach {
            if started { bounceMonitorGraph(why: "monitor \(enabled ? "on" : "off")") }
            // Pre-start the wish is applied by bootstrap's own
            // syncInputMonitorGraph — nothing to do here.
        }
        if enabled && !inputMonitor.isAttached {
            NSLog("MenuBand: monitoring on but no input device could be opened")
        }
        if enabled {
            // Cold launch can now suspend the output engine. An explicit
            // monitor request must wake it before its new source can render.
            _ = resumeAudioEngineIfNeeded()
        }
        inputMonitor.setEnabled(enabled && !monitorFocusMuted)
        // SampleVoice's own monitoring flag wakes its record engine (a second
        // duplex client on the interface) — only let it while the direct
        // duplex path is NOT carrying the monitor.
        sampleVoice.setInputMonitoringEnabled(enabled && !inputMonitor.isAttached)
    }

    /// Stop the engine, attach or detach the monitor graph to match the
    /// current wishes (`syncInputMonitorGraph`), and start it again.
    private func bounceMonitorGraph(why: String) {
        NSLog("MenuBand monitor: graph bounce — \(why)")
        interfaceFaultRecovery.suspend(at: ProcessInfo.processInfo.systemUptime)
        let wasRunning = engine.isRunning
        engine.stop()
        syncInputMonitorGraph()
        applyInputChannelMap()
        lowerOutputBufferSizeIfNeeded()
        engine.prepare()
        outputGuard.health.begin()
        if wasRunning {
            do {
                try engine.start()
                reapplyCurrentPrograms()
            } catch { NSLog("MenuBand: monitor graph restart failed: \(error)") }
            midiSynthBankDirty = true
            scheduleMIDISynthRebuild()
        }
    }

    /// The direct duplex monitor is only wired when the engine's output
    /// device and the system default input resolve to the SAME hardware
    /// (the Scarlett-as-mic-and-headphone-amp setup it was built for).
    /// When they differ, AVAudioEngine silently hosts the duplex graph on
    /// a private aggregate device — and `applyOutputDeviceOverride`'s
    /// raw-device bind then fights that aggregate: the CurrentDevice write
    /// returns -10851, the engine stops, and the configuration-change
    /// recovery spins forever with no sound (reproduced in isolation).
    /// Skipping the input side keeps the engine a pure output graph that
    /// binds anywhere happily — and the microphone is never opened unless
    /// the user is actually monitoring or recording, so the macOS
    /// mic-mode HUD stays away.
    /// Same-hardware is judged by UID, not AudioDeviceID: IDs renumber on
    /// every USB re-enumeration, and mid-replug the dying and fresh entries
    /// for one interface coexist in the device list — a raw-ID compare then
    /// calls the same Scarlett two different devices and refuses a monitor
    /// toggle that should succeed.
    private func duplexMonitorEligible() -> Bool {
        // The monitor no longer rides the engine's inputNode, so it needs no
        // same-device pairing — only an input device to open.
        if let uid = MenuBandAudioDevices.pinnedInputUID,
           let pinned = MenuBandAudioDevices.device(uid: uid),
           pinned.inputChannels > 0 { return true }
        return MenuBandAudioDevices.systemDefaultInputID() != nil
    }

    /// Attach or detach the duplex monitor to match `inputMonitoringWanted`
    /// and current device eligibility. Callers run this while the engine is
    /// stopped (bootstrap pre-start, a configuration-change recovery, or an
    /// explicit bounce) and hold `engineLock` where one is live.
    private func syncInputMonitorGraph() {
        NSLog("MenuBand monitor: sync — wanted=\(inputMonitoringWanted) eligible=\(duplexMonitorEligible()) attached=\(inputMonitor.isAttached) running=\(engine.isRunning)")
        // Explicit monitoring OFF releases capture, including after a route
        // change. Performance focus changes only its gain, not this wish.
        if Self.shouldKeepMonitorOpen(wanted: inputMonitoringWanted,
                                      attached: inputMonitor.isAttached,
                                      eligible: duplexMonitorEligible(),
                                      capturing: captureWanted) {
            inputMonitor.preferredIOBufferFrames = Self.monitorIOBufferFrames
            if inputMonitor.isAttached {
                // Already wired: this is a device-change recovery or a
                // bounce — reopen the input unit on the current device.
                inputMonitor.restartInput()
            } else {
                // Straight to the output mixer: the master chain's limiter
                // alone looks ahead ~12 ms, which a live voice can't afford.
                // The tape does NOT hear this dry path (its mix tap sits on
                // tapeBus); it records the voice from the raw stem instead.
                inputMonitor.attach(to: engine, output: postBus,
                                    wet: [echoInMixer, reverbInMixer])
            }
            inputMonitor.setEnabled(inputMonitoringWanted && !monitorFocusMuted)
        } else {
            removeDuplexMicTapIfNeeded()
            if inputMonitor.isAttached {
                NSLog("MenuBand: duplex monitor detached (devices diverged or monitoring off)")
            }
            inputMonitor.detach(from: engine)
        }
        reconcileMicSource()
    }

    /// The graph is open when the mic is to be HEARD (monitoring on) or
    /// CAPTURED (a take is rolling). Hearing is then a separate matter: the
    /// dry and wet voice stay muted unless monitoring is on.
    static func shouldKeepMonitorOpen(wanted: Bool, attached: Bool, eligible: Bool,
                                      capturing: Bool = false) -> Bool {
        eligible && (wanted || capturing)
    }

    func ingestMonitoredInput(_ buffer: AVAudioPCMBuffer) {
        inputMonitor.ingest(buffer)
    }

    /// Pin the hot mic running for a named reason (the tape uses
    /// "tape-record" while REC is engaged). Forwards to the sample
    /// voice's pin mechanism. Returns true if the mic stream is now
    /// flowing.
    /// While the DUPLEX monitor is wired, pins are served by a tap on this
    /// engine's own `inputNode` instead of SampleVoice's record engine. Two
    /// AVAudioEngines each running input+output on the same USB interface
    /// (two private aggregates pulling one Scarlett) skipped audibly in the
    /// monitor (frisbee, 2026-09-25). With the duplex attached the interface
    /// has ONE client, and the tape's dry voice stem rides the same pull.
    private var micPins: Set<String> = []
    private var duplexMicTapInstalled = false
    private var lastDuplexInputLog: TimeInterval = 0

    @discardableResult
    func pinHotMic(reason: String) -> Bool {
        engineLock.lock(); defer { engineLock.unlock() }
        micPins.insert(reason)
        // A take with monitoring off used to fall to SampleVoice's record
        // engine, which needs mic and output on ONE device. A headset whose
        // mic and earcups are two USB devices sent it round a rebuild loop
        // ("input format still unusable") and the voice stem came out
        // silent. Open the monitor's own direct input instead, muted: the
        // take gets the mic, the ears get nothing.
        if !inputMonitor.isAttached, captureWanted, started, duplexMonitorEligible() {
            bounceMonitorGraph(why: "capture for \(reason)")
            _ = resumeAudioEngineIfNeeded()
        }
        if inputMonitor.isAttached {
            installDuplexMicTapIfNeeded()
            return duplexMicTapInstalled
        }
        return sampleVoice.addHotMicPin(reason)
    }
    func unpinHotMic(reason: String) {
        engineLock.lock(); defer { engineLock.unlock() }
        micPins.remove(reason)
        sampleVoice.removeHotMicPin(reason)
        if micPins.isEmpty { removeDuplexMicTapIfNeeded() }
        // The take is over and nobody is listening: close the mic again.
        if inputMonitor.isAttached, !inputMonitoringWanted, !captureWanted, started {
            bounceMonitorGraph(why: "capture released")
        }
    }
    /// True while something needs the mic captured, not merely heard.
    private var captureWanted: Bool { micPins.contains { $0 != "input-monitor" } }

    private func installDuplexMicTapIfNeeded() {
        guard !duplexMicTapInstalled, inputMonitor.isAttached else { return }
        let ok = inputMonitor.installDryTap { [weak self] buffer in
            guard let self else { return }
            self.sampleVoice.onInputBuffer?(buffer)
            self.logDuplexInputLevel(buffer)
        }
        if ok {
            duplexMicTapInstalled = true
            NSLog("MenuBand: voice stem tapped off the duplex dry bus")
        } else {
            NSLog("MenuBand: duplex mic tap skipped — monitor graph not ready")
        }
    }

    private func removeDuplexMicTapIfNeeded() {
        guard duplexMicTapInstalled else { return }
        inputMonitor.removeDryTap()
        duplexMicTapInstalled = false
    }

    /// After the duplex graph attaches or detaches, move live pins to the
    /// matching source so the tape never loses its voice stem.
    private func reconcileMicSource() {
        if inputMonitor.isAttached {
            // One client on the interface: park the record engine now (not
            // after its idle grace) and re-tap the duplex input so the tap's
            // format follows whatever device the engine just moved to.
            sampleVoice.setInputMonitoringEnabled(false)
            for reason in micPins { sampleVoice.removeHotMicPin(reason) }
            sampleVoice.stopUnpinnedHotMicNow()
            removeDuplexMicTapIfNeeded()
            if !micPins.isEmpty { installDuplexMicTapIfNeeded() }
        } else {
            removeDuplexMicTapIfNeeded()
            // Only a rolling tape needs the record engine (a second, duplex
            // engine that builds an aggregate device); the monitor's own pin
            // must not wake it just because the interface blinked away.
            sampleVoice.setInputMonitoringEnabled(false)
            for reason in micPins where reason != "input-monitor" { _ = sampleVoice.addHotMicPin(reason) }
        }
    }

    /// 1 Hz input level on the duplex path — the same observability the
    /// record engine's tap used to give while it owned the mic.
    private func logDuplexInputLevel(_ buffer: AVAudioPCMBuffer) {
        let now = ProcessInfo.processInfo.systemUptime
        guard now - lastDuplexInputLog >= 5 else { return }
        lastDuplexInputLog = now
        guard let data = buffer.floatChannelData else { return }
        let frames = Int(buffer.frameLength)
        guard frames > 0 else { return }
        var levels: [String] = []
        for ch in 0..<Int(buffer.format.channelCount) {
            var sum: Float = 0
            for i in 0..<frames { let v = data[ch][i]; sum += v * v }
            let rms = sqrt(sum / Float(frames))
            levels.append(String(format: "ch%d=%.1fdB", ch + 1, rms > 0 ? 20 * log10(rms) : -120))
        }
        NSLog("MenuBand duplex input: \(levels.joined(separator: " "))")
    }
    func stopUnpinnedHotMicNow() {
        sampleVoice.stopUnpinnedHotMicNow()
    }

    // Tap-driven ring buffer for the popover's live waveform display.
    private static let waveformRingSize = 4096
    private var waveformRing = [Float](repeating: 0, count: waveformRingSize)
    private var waveformWriteIdx: Int = 0
    private let waveformLock = NSLock()
    private var waveformTapInstalled = false
    /// Additional consumers of the mainMixer tap buffer. AVAudioEngine
    /// only allows one tap per bus, so anyone else who wants the
    /// realtime synth output (the tape recorder) subscribes here and
    /// gets buffers forwarded synchronously from the audio thread.
    var onWaveformBuffer: ((AVAudioPCMBuffer) -> Void)?
    /// Bridge for the tape recorder: forward to the sample-voice's
    /// mic-tap fork. Controller sets this on init so the tape can
    /// subscribe without the synth importing `MenuBandTape`.
    var onMicInputBuffer: ((AVAudioPCMBuffer) -> Void)? {
        get { sampleVoice.onInputBuffer }
        set { sampleVoice.onInputBuffer = newValue }
    }
    /// Capture consumers share permanent taps. Only delivery is gated;
    /// entering/leaving a UI surface must not reconfigure the audio graph.
    private var waveformTapPinReasons: Set<String> = []
    private let outputCaptureLock = NSLock()
    private var outputCaptureActive = false

    /// Apple's DLS bank — present on every macOS install since 10.x.
    private static let bankURL = URL(
        fileURLWithPath: "/System/Library/Components/CoreAudio.component/Contents/Resources/gs_instruments.dls"
    )

    func start() {
        guard !started else { return }
        engine.attach(preLimiterMixer)
        engine.attach(dryFxMixer)
        engine.attach(echo)
        engine.attach(echoSendMixer)
        engine.attach(spaceReverb)
        engine.attach(reverbSendMixer)
        engine.attach(fxSumMixer)
        engine.attach(melodicDuckMixer)
        engine.attach(postFxMixer)
        engine.attach(compressor)
        engine.attach(limiter)
        engine.attach(melodic)
        engine.attach(drums)
        connectLimiterIfNeeded()
        connectMelodicSamplerIfNeeded()
        connectDrumsSamplerIfNeeded()
        // CDJ Radio shares the pre-limiter FX bus but stays silent until a
        // listening source is selected.
        radio.attach(to: engine, output: tonesBus)
        spotifyDeck.attach(to: engine, output: tonesBus)
        cdjScratch.attach(
            to: engine,
            output: preLimiterMixer,
            format: AVAudioFormat(
                commonFormat: .pcmFormatFloat32,
                sampleRate: 44_100,
                channels: 2,
                interleaved: false)!)
        // Sample voice: same pre-limiter sum bus. Master gate stays
        // closed until the user records a clip and `setSampleBackend`
        // opens it. Voice nodes attach lazily on first noteOn.
        sampleVoice.attach(to: engine, output: tonesBus)
        // Duplex monitor: attached only when monitoring is actually wanted
        // AND the input/output resolve to the same interface — see
        // `duplexMonitorEligible` for why an unconditional attach kills
        // the whole engine when they differ. Attaching unconditionally also
        // made CoreAudio hold audio-in (orange privacy indicator) on a
        // menu-bar instrument that was never monitoring.
        syncInputMonitorGraph()
        debugLog("synth.start: post-syncInputMonitorGraph")
        // Speech easter egg: same pre-limiter sum bus, so spoken language
        // names ride the bend/space/echo fx. Idle (no player) until `speak`.
        speechVoice.attach(
            to: engine, output: preLimiterMixer, dryOutput: postFxMixer
        )
        // Sung lines: same pre-limiter bus, so a voice conducted over the
        // fleet is bent and spaced like the instrument it sings with.
        singerVoice.attach(to: engine, output: tonesBus)
        // Surface cues: same pre-limiter sum bus, so the Tab chime and the
        // pitch-page rub bloom with whatever space/echo the gesture holds.
        surfaceCue.attach(to: engine, output: tonesBus)
        // Air: same bus, so the woosh is echoed and spaced with the notes.
        airVoice.attach(to: engine, output: tonesBus)
        // Listening Air shares the instrument's output without the gesture FX,
        // rewind capture, or a second device/tap that could mute playback.
        ambientAir.attach(to: engine, output: engine.mainMixerNode)
        ambientAir.onActiveChange = { [weak self] active in
            guard let self else { return }
            self.engineLock.lock()
            defer { self.engineLock.unlock() }
            if active {
                self.idleSuspendWorkItem?.cancel()
                self.idleSuspendWorkItem = nil
                // Air joining an already-running mix must not enter recovery
                // or touch a device. The independent watchdog owns faults.
                if !self.engine.isRunning { _ = self.resumeAudioEngineIfNeeded() }
            } else {
                self.scheduleIdleSuspendIfNeeded()
            }
        }
        // Percussion: same pre-limiter sum bus. Renders silence until the
        // right-hand split fires a drum, so it's free while inactive.
        // Percussion routes to the DRY post-fx mixer, NOT preLimiterMixer —
        // so trackpad echo/reverb (and pitch-bend) never hit the
        // drums. Still compressed + limited + tape-captured downstream.
        percussion.attach(to: engine, output: percBus)
        // The kit renders at unity; `percFader` is the one percussion trim.
        percussion.setOutputLevel(1)
        // AC GM synth: melodic backend, so it joins the pre-limiter fx bus
        // alongside MIDISynth / sampler / radio / sample — picking up the
        // trackpad space/echo exactly like every other melodic
        // voice. (Its own pitch-bend is routed in-process; the fx are the
        // master ones.) Silent until a note is routed here.
        // Disabled for now (see `gmSynthEnabled`): leaving the node UNATTACHED
        // means its render callback never runs, so the crashing audio-thread
        // path can't be entered at all.
        if gmSynthEnabled {
            gmSynth.attach(to: engine, output: tonesBus)
            gmSynth.setProgram(currentMelodicProgram)
        }
        // Fluoddity ecosystem voice: same pre-limiter melodic bus, same
        // silent-until-routed contract as the GM node.
        fluodVoice.attach(to: engine, output: tonesBus)
        // AC grand piano: same bus, same silent-until-routed contract.
        acPiano.attach(to: engine, output: tonesBus)
        whistle.attach(to: engine, output: tonesBus)
        composite.attach(to: engine, output: tonesBus)
        // Spacebar reverse-replay voice. Plays DRY into mainMixerNode (NOT
        // the pre-limiter bus) so the already-effected captured audio isn't
        // re-processed. Its rolling capture ring is fed from a dedicated tap
        // on the `limiter` (installed below) — which is UPSTREAM of where the
        // reverse player joins (mainMixerNode), so the reverse playback is
        // NOT recaptured and the ring can keep recording continuously
        // (including notes played WHILE reversing) without a feedback loop.
        rewindVoice.attach(to: engine, capture: tapeBus)
        outputGuard.telemetry = audioTelemetry
        outputGuard.attach(to: engine)
        // Bind before starting IO so a Scarlett starts on its actual output,
        // without first opening AVAudioEngine's private aggregate device.
        applyOutputDeviceOverride()
        engine.prepare()
        // Request a smaller hardware IO buffer BEFORE the engine starts,
        // so the first render cycle is already at the low-latency size.
        // Setting it after engine.start() works too but causes a brief
        // restart on the underlying AU.
        lowerOutputBufferSizeIfNeeded()
        // Pre-start is the one moment the input AUHAL reliably honours a
        // channel-map write, so the persisted monitor-channel pick lands
        // here (no-op unless the user ever picked one).
        applyInputChannelMap()
        installWaveformTapIfNeeded()
        do {
            try engine.start()
            started = true
        } catch {
            NSLog("MenuBand synth engine start failed: \(error)")
            return
        }
        debugLog("synth.start: engine started")
        // Mono mode rides the output unit as a post-render notify, so the
        // persisted pick is honoured from the first buffer without touching
        // the graph. Idempotent per unit.
        MenuBandMonoFold.enabled = UserDefaults.standard.bool(forKey: "notepat.monoOutput")
        MenuBandMonoFold.install(on: engine, label: "synth")
        audioTelemetry.attachHardwareProbe(to: engine)
        audioTelemetry.start { [weak self] in self?.audioDiagnosticSnapshot() ?? [:] }
        // Dedicated rewind-capture tap on the limiter (pre-mainMixer, so the
        // reverse playback is excluded). Always-on: the ring keeps recording
        // everything the user plays, even while a reverse is sounding.
        // Tap format MUST be nil, not outputFormat(forBus:): when the duplex
        // monitor joins inputNode to the graph, engine.start() renegotiates
        // this bus to the hardware rate (44.1k → 48k on the Scarlett) while
        // outputFormat(forBus:) still reports the stale connection format.
        // Installing with that mismatched format throws an NSException that
        // unwinds clean out of applicationDidFinishLaunching — the app comes
        // up headless (audio alive, no status item). nil adopts the live bus
        // format; feed() already handles tap-format changes.
        debugLog("synth.start: pre-rewind-tap fmt=\(postBus.outputFormat(forBus: 0).sampleRate)/\(postBus.outputFormat(forBus: 0).channelCount)")
        postBus.installTap(onBus: 0, bufferSize: 256, format: nil) { [weak self] buffer, _ in
            self?.rewindVoice.feed(buffer)
        }
        debugLog("synth.start: rewind tap installed")
        applyOutputDeviceOverride()
        debugLog("synth.start: output override applied")
        // Hog mode + buffer-size lowering on AVAudioEngine doesn't pan
        // out on macOS: even with `kAudioDevicePropertyHogMode` held by
        // us (verified via external query) and our 64-frame set call
        // returning noErr, the device reports back 512 frames. The
        // engine re-asserts its preferred buffer size on each render
        // cycle and there's no public API to override that — would
        // need a from-scratch AUHAL setup. So we get all the cost of
        // hog (other apps can't share the device) with none of the
        // latency win. Stay on the shared-device floor instead. The
        // acquire/release helpers are kept available in case a future
        // backend bypasses AVAudioEngine and can actually benefit.
        lowerOutputBufferSizeIfNeeded()
        debugLog("synth.start: second buffer-lower done")
        loadDefaultPatches()
        debugLog("synth.start: patches loaded")
        primeForLowLatency()
        debugLog("synth.start: primed")
        // Report the output-latency budget once the device has settled.
        DispatchQueue.main.asyncAfter(deadline: .now() + 1.5) { [weak self] in
            self?.measuredOutputLatency()
        }
        // Apply the persisted master volume now that the joined output bus is
        // attached + connected (setting outputVolume before attach is a
        // silent no-op on AVAudioMixerNode).
        postFxMixer.outputVolume = masterVolume

        // Recover from audio-device changes (aux cable, headphones,
        // AirPods, sample-rate switch). See `configChangeObserver`.
        observeEngineConfigurationChanges()

        // Try to bring up the multi-timbral MIDISynth in the background.
        // If it works, we'll route notes through it for instant program
        // switching. If it doesn't, the user keeps the sampler fallback.
        startMIDISynthBackend()
        scheduleIdleSuspendIfNeeded()
        debugLog("synth.start: end")
    }

    private func observeEngineConfigurationChanges() {
        guard configChangeObserver == nil else { return }
        configChangeObserver = NotificationCenter.default.addObserver(
            forName: .AVAudioEngineConfigurationChange,
            object: engine,
            queue: .main
        ) { [weak self] _ in
            SessionDiagnostics.shared.record(.audioConfigurationChanged, source: .audio)
            self?.handleEngineConfigurationChange()
        }
    }

    /// React to a hardware output/input change. The engine has already
    /// stopped itself by the time this fires; restart it, re-point at the
    /// (possibly new) default device, and re-assert the MIDISynth bank+PC
    /// so the next note plays the user's chosen instrument instead of the
    /// empty-state sine. Serialized + idempotent — safe alongside a
    /// concurrent `resumeAudioEngineIfNeeded` from the KeyTap thread.
    private func handleEngineConfigurationChange() {
        engineLock.lock()
        defer { engineLock.unlock() }
        guard started else { return }
        if interfaceResetting {
            audioTelemetry.event("configuration_change_deferred")
            configurationChangeDeferredForReset = true
            return
        }
        audioConfigEpoch &+= 1
        audioTelemetry.event("configuration_change", ["epoch": audioConfigEpoch])
        idleSuspended = false
        NSLog("MenuBand: audio engine configuration changed (device switch \(audioConfigEpoch)) — recovering")
        // Mark the bank dirty no matter which recovery branch runs below —
        // the immediate reapply can be overwritten as the reconfig settles,
        // so the next note re-asserts the bank as a guaranteed backstop.
        midiSynthBankDirty = true
        // Make sure the engine is live so we can re-point + rebuild on the
        // new device.
        if !engine.isRunning {
            // The device that moved may have made the duplex monitor
            // eligible (Scarlett plugged, picked for both sides) or
            // ineligible (Scarlett yanked, input fell back to the built-in
            // mic) — re-decide the graph while the engine is down, then
            // re-assert the monitor-channel map, which the (possibly new)
            // input AUHAL only accepts in this stopped window.
            syncInputMonitorGraph()
            applyInputChannelMap()
            applyOutputDeviceOverride()
            outputGuard.health.begin()
            do { try engine.start() }
            catch { NSLog("MenuBand: engine start after device change failed: \(error)") }
            SessionDiagnostics.shared.record(.audioRecoveryResult, source: .audio, state: engine.isRunning)
        }
        applyOutputDeviceOverride()
        lowerOutputBufferSizeIfNeeded()
        logAudioBindings(context: "after device switch \(audioConfigEpoch)")
        // The MIDISynth can't be coaxed back from its reset sine state by a
        // bank re-set OR an engine stop→start (both observed to no-op after
        // a device switch). The only reliable recovery is to REBUILD it —
        // tear the AU down and instantiate a fresh one, exactly like launch
        // (fresh bank + program preload).
        //
        // But the rebuild MUST NOT run now: the `applyOutputDeviceOverride` +
        // `lowerOutputBufferSizeIfNeeded` writes above can each emit their OWN
        // configuration-change, and CoreAudio's IO thread keeps negotiating
        // the new device/rate for a beat after this notification fires.
        // Rebuilding into that churn runs the sample preload while the engine
        // is being re-paused/restarted underneath it — the program-change
        // events miss the `EnablePreload` window and every instrument collapses
        // to MIDISynth's empty-state sine (silent). That's the "instruments
        // died after switching headphones" bug. So debounce: rebuild only once
        // the device has been quiet for a full settle window. The lazy
        // `reassertMIDISynthBankIfDirty` keeps the EXISTING AU limping on the
        // right bank for any notes played during the wait.
        scheduleMIDISynthRebuild()
        reassertActiveBackend()
    }

    /// Arm (or, if a burst of switches is in flight, re-arm) the debounced
    /// MIDISynth rebuild. Called under `engineLock` from
    /// `handleEngineConfigurationChange`. Idempotent within a burst — the
    /// first switch arms the timer; later switches just bump `audioConfigEpoch`
    /// and the fire handler notices it advanced and re-arms, so the rebuild
    /// slides out to land only after the device finally goes quiet.
    private func scheduleMIDISynthRebuild() {
        guard rebuildArmedForEpoch == nil else { return }
        armMIDISynthRebuildTimer()
    }

    private func armMIDISynthRebuildTimer() {
        rebuildArmedForEpoch = audioConfigEpoch
        DispatchQueue.main.asyncAfter(deadline: .now() + midiSynthRebuildSettleDelay) { [weak self] in
            self?.fireMIDISynthRebuildTimer()
        }
    }

    private func fireMIDISynthRebuildTimer() {
        engineLock.lock()
        defer { engineLock.unlock() }
        guard let armedEpoch = rebuildArmedForEpoch else { return }
        // Another switch landed while we waited — the device is still moving.
        // Re-arm for the newer epoch so the preload only runs once a full
        // settle window passes with no further change.
        if interfaceResetting || armedEpoch != audioConfigEpoch {
            armMIDISynthRebuildTimer()
            return
        }
        rebuildArmedForEpoch = nil
        guard started else { return }
        if !engine.isRunning {
            syncInputMonitorGraph()
            applyInputChannelMap()
            applyOutputDeviceOverride()
            do { try engine.start() }
            catch { NSLog("MenuBand: engine start before MIDISynth rebuild failed: \(error)") }
        }
        // Re-assert the output binding against the NOW-settled default
        // device. The immediate recovery in `handleEngineConfigurationChange`
        // can run while CoreAudio still reports the OLD device as default
        // (the notification races the default-device flip), pinning the
        // engine to a stale device and skipping the buffer lowering — the
        // epochs whose logs miss "lowered IO buffer" are exactly those.
        // After the settle window the default is trustworthy.
        applyOutputDeviceOverride()
        lowerOutputBufferSizeIfNeeded()
        NSLog("MenuBand: device settled (epoch \(armedEpoch)) — rebuilding MIDISynth")
        // Runs the heavy bring-up async, after this lock releases, so it can't
        // deadlock on `engineLock`.
        rebuildMIDISynth()
    }

    /// Tear down the (reset) MIDISynth and build a fresh one — the reliable
    /// recovery after a device switch leaves it stuck on its sine default.
    /// The synchronous part (detach the dead AU) runs under the caller's
    /// `engineLock`; the bring-up (`configureMIDISynth`, which takes the
    /// lock itself) is kicked off asynchronously by `startMIDISynthBackend`,
    /// so it runs only after this lock is released.
    private func rebuildMIDISynth() {
        NSLog("MenuBand: rebuilding MIDISynth after device switch")
        midiSynthReady = false   // notes fall back to the sampler meanwhile
        if let old = midiSynth {
            engine.disconnectNodeOutput(old)
            engine.detach(old)
            midiSynth = nil
        }
        // CRITICAL: the old AU is now detached, so the graph no longer has a
        // MIDISynth wired into `preLimiterMixer`. `connectMIDISynthIfNeeded`
        // is guarded by this flag and would otherwise skip connecting the
        // FRESH AU built below — leaving it attached but floating (output to
        // nowhere). That is the silent-after-device-switch bug: the rebuilt
        // synth reports "ready", program changes apply, but no note is audible
        // because the node never reaches the mixer (and `midiSynthReady=true`
        // then disconnects the sampler fallback too). Clear it so the new AU
        // actually gets connected.
        midiSynthConnected = false
        startMIDISynthBackend()
    }

    // MARK: - MIDISynth (multi-timbral, instant switching)

    private func startMIDISynthBackend() {
        // Snapshot the device epoch this build is for. Instantiation +
        // configure run async; if a NEW device switch lands during that gap
        // the samples we're about to preload are already for the wrong device,
        // so `configureMIDISynth` re-arms a rebuild instead of trusting them.
        let builtForEpoch = audioConfigEpoch
        let desc = AudioComponentDescription(
            componentType: kAudioUnitType_MusicDevice,
            componentSubType: kAudioUnitSubType_MIDISynth,
            componentManufacturer: kAudioUnitManufacturer_Apple,
            componentFlags: 0,
            componentFlagsMask: 0
        )
        AVAudioUnit.instantiate(with: desc, options: []) { [weak self] avUnit, error in
            DispatchQueue.main.async {
                guard let self = self, let avUnit = avUnit, error == nil else {
                    NSLog("MenuBand: MIDISynth instantiate failed: \(String(describing: error)) — staying on sampler fallback")
                    return
                }
                self.configureMIDISynth(avUnit, builtForEpoch: builtForEpoch)
            }
        }
    }

    private func configureMIDISynth(_ avUnit: AVAudioUnit, builtForEpoch: Int = 0) {
        let au = avUnit.audioUnit

        // Hold the engine lock across the ENTIRE bring-up (bank set →
        // preload → program select → restart → `midiSynthReady = true`).
        // A key-driven `noteOn` on the KeyTap thread calls
        // `resumeAudioEngineIfNeeded`, which also takes this lock; without
        // it, that resume could `engine.start()` mid-preload and corrupt
        // the sweep (see `engineLock`). Blocking the keypress for the
        // ~tens-of-ms sweep is the right trade: the user might miss one
        // note's onset at launch, but MIDISynth comes up correct and never
        // beeps afterward. By the time the blocked resume proceeds,
        // `midiSynthReady` is true so its `noteOn` routes to the freshly
        // loaded MIDISynth voice, not the unconfigured one.
        engineLock.lock()
        defer { engineLock.unlock() }

        guard !interfaceResetting else {
            scheduleMIDISynthRebuild()
            return
        }

        // 1. Set the GS DLS bank URL. Must be CFURL — passing a Swift `URL`
        //    fails the NSURL selector dispatch inside CoreAudio.
        var bankURL: CFURL = MenuBandSynth.bankURL as CFURL
        let bankStatus = withUnsafePointer(to: &bankURL) { ptr -> OSStatus in
            AudioUnitSetProperty(
                au,
                AudioUnitPropertyID(kMusicDeviceProperty_SoundBankURL),
                kAudioUnitScope_Global,
                0,
                ptr,
                UInt32(MemoryLayout<CFURL>.size)
            )
        }
        guard bankStatus == noErr else {
            NSLog("MenuBand: MIDISynth bank URL set failed status=\(bankStatus) — staying on sampler fallback")
            return
        }

        // 2. Attach + connect to the engine. It may be running or paused
        //    for hidden idle; AVAudioEngine handles graph reconfig.
        engine.attach(avUnit)
        connectMIDISynthIfNeeded(avUnit)

        // 3. Preload every GM program (and the drum kit) while the engine
        //    is paused. MIDISynth's EnablePreload→PC→disable dance only
        //    actually faults samples in when the PC events are processed
        //    during the preload-enabled window. With the engine running,
        //    MusicDeviceMIDIEvent gets queued for the next render cycle
        //    and the preload-disable on the main thread can land before
        //    that render runs — programs would silently fail to load and
        //    noteOn would play MIDISynth's default sine fallback instead
        //    of the chosen instrument. Pausing the engine around the
        //    preload turns the PC handling synchronous on the main
        //    thread and matches the original (pre-engine-start) sweep
        //    that worked. Cost: a ~few-hundred-ms gap in sampler audio
        //    once per launch; afterwards every program switch is an
        //    instant PC with no further loading.
        let engineWasRunning = engine.isRunning
        if engineWasRunning {
            interfaceFaultRecovery.suspend(at: ProcessInfo.processInfo.systemUptime)
            engine.pause()
        }
        let sweepStart = CACurrentMediaTime()
        preloadAllMelodicPrograms(au)
        preloadDrumKit(au)
        let sweepMs = (CACurrentMediaTime() - sweepStart) * 1000.0
        // Always restart the engine after preload — selectMelodicProgram
        // below (and every subsequent noteOn) needs the render thread
        // alive to actually process the queued bank+PC MIDI events.
        // The old `if engineWasRunning` guard stranded us in a paused
        // state when configureMIDISynth happened during a graph-reconfig
        // window (engine.attach/engine.connect can transiently pause the
        // engine), with the symptom that the user's picked instrument
        // never lands on the AU — first noteOn after launch plays
        // MIDISynth's empty-state fallback (a sine tone) regardless of
        // which program the UI shows as selected.
        if !engine.isRunning {
            do { try engine.start() } catch {
                NSLog("MenuBand: engine restart after MIDISynth preload failed: \(error)")
            }
        }

        // After preload-disable the AU's *active* program on each channel
        // is unset — send a fresh bank-select + PC so the very first
        // noteOn lands on the user's chosen voice (and the drum kit on
        // channel 9) without an extra audible swap.
        selectMelodicProgram(au, program: currentMelodicProgram)
        selectDrumKit(au)
        announceBendRange(au)

        midiSynth = avUnit
        midiSynthReady = true
        midiSynthBankDirty = false   // fresh AU has the bank loaded
        updateSamplerRoutingForActiveBackend()
        scheduleIdleSuspendIfNeeded()
        NSLog(String(format: "MenuBand: MIDISynth ready — instant program switching enabled (preload sweep %.1f ms)", sweepMs))

        // If the device switched again while this AU was instantiating +
        // preloading, the samples we just faulted in are for the OLD device
        // and may be silent on the new one. Re-arm the debounced rebuild so a
        // fresh AU is built once the device finally settles. (builtForEpoch is
        // 0 at launch, which only mismatches if a switch raced startup — also
        // correct to rebuild then.)
        if builtForEpoch != audioConfigEpoch {
            NSLog("MenuBand: device switched during MIDISynth bring-up (built \(builtForEpoch), now \(audioConfigEpoch)) — re-arming rebuild")
            scheduleMIDISynthRebuild()
        }

        // The MIDISynth stays connected so keyboard input remains playable
        // while the popover is hidden. The inactive sampler outputs are
        // disconnected from the render graph until a fallback or GarageBand
        // patch needs them again.
    }

    /// Wire preLimiterMixer → limiter → mainMixerNode and tune the limiter
    /// for transparent peak control on instrument samples. Called once from
    /// `start()` before any backend is connected so backends can route
    /// straight to `preLimiterMixer`.
    private func connectLimiterIfNeeded() {
        guard !limiterConnected else { return }
        // preLimiterMixer fans out to dry, echo, and reverb lanes. The wet
        // effects stay at fixed settings while their mixer sends provide
        // click-free, sample-ramped gesture control. fxSumMixer rejoins them
        // before the existing compressor/duck/master/limiter chain. Dry
        // percussion still joins downstream and remains unaffected.
        engine.attach(echoInMixer)
        engine.attach(reverbInMixer)
        let destinations = [
            AVAudioConnectionPoint(node: dryFxMixer, bus: 0),
            AVAudioConnectionPoint(node: echoInMixer, bus: 0),
            AVAudioConnectionPoint(node: reverbInMixer, bus: 0),
        ]
        engine.connect(preLimiterMixer, to: destinations,
                       fromBus: 0, format: nil)
        engine.connect(echoInMixer, to: echo, format: nil)
        engine.connect(reverbInMixer, to: spaceReverb, format: nil)
        // Stem buses → faders → their historical join points. Explicit
        // stereo at the engine rate so the buses have a real format (and a
        // tappable one) before any instrument connects.
        let busRate = engine.outputNode.outputFormat(forBus: 0).sampleRate
        let busFormat = AVAudioFormat(standardFormatWithSampleRate: busRate > 0 ? busRate : 48_000,
                                      channels: 2)
        for node in [tonesBus, tonesFader, percBus, percFader] { engine.attach(node) }
        engine.connect(tonesBus, to: tonesFader, format: busFormat)
        engine.connect(tonesFader, to: preLimiterMixer, format: busFormat)
        engine.connect(percBus, to: percFader, format: busFormat)
        engine.connect(percFader, to: postFxMixer, format: busFormat)
        engine.connect(dryFxMixer, to: fxSumMixer,
                       fromBus: 0, toBus: 0, format: nil)
        engine.connect(echo, to: echoSendMixer, format: nil)
        engine.connect(echoSendMixer, to: fxSumMixer,
                       fromBus: 0, toBus: 1, format: nil)
        engine.connect(spaceReverb, to: reverbSendMixer, format: nil)
        engine.connect(reverbSendMixer, to: fxSumMixer,
                       fromBus: 0, toBus: 2, format: nil)
        engine.connect(fxSumMixer, to: compressor, format: nil)
        engine.connect(compressor, to: melodicDuckMixer, format: nil)
        engine.connect(melodicDuckMixer, to: postFxMixer, format: nil)
        engine.connect(postFxMixer, to: limiter, format: nil)
        engine.attach(postBus)
        engine.attach(tapeBus)
        engine.attach(tapeSink)
        engine.connect(limiter, to: [
            AVAudioConnectionPoint(node: postBus, bus: 0),
            AVAudioConnectionPoint(node: tapeBus, bus: 0),
        ], fromBus: 0, format: nil)
        engine.connect(postBus, to: engine.mainMixerNode, format: nil)
        engine.connect(tapeBus, to: tapeSink, format: nil)
        engine.connect(tapeSink, to: engine.mainMixerNode, format: nil)
        tapeBus.outputVolume = 1
        tapeSink.outputVolume = 0
        dryFxMixer.outputVolume = 1
        echoSendMixer.outputVolume = 0
        reverbSendMixer.outputVolume = 0

        // "Glued master" compressor: pull quiet notes up and tame loud
        // chords toward a common level, then makeup-gain the whole bus so
        // ordinary playing stays controlled. Soft knee (HeadRoom) keeps it
        // musical rather than slammed. Makeup remains neutral because this
        // compressor now belongs only to the melodic bus; boosting it here
        // would overwhelm the dry percussion that joins downstream.
        // Expansion left at defaults (ExpansionThreshold ≈ -100 dB) so the
        // low-end expander never acts as a noise gate on soft tails.
        let cAU = compressor.audioUnit
        // dB. Everything above this is compressed.
        AudioUnitSetParameter(cAU, kDynamicsProcessorParam_Threshold,
                              kAudioUnitScope_Global, 0, -18.0, 0)
        // dB soft-knee width above threshold — wider = gentler ratio.
        AudioUnitSetParameter(cAU, kDynamicsProcessorParam_HeadRoom,
                              kAudioUnitScope_Global, 0, 8.0, 0)
        // 8 ms attack lets note transients punch through before the
        // gain reduction clamps down (keeps attacks crisp).
        AudioUnitSetParameter(cAU, kDynamicsProcessorParam_AttackTime,
                              kAudioUnitScope_Global, 0, 0.008, 0)
        // 180 ms release recovers smoothly between phrases without
        // audible pumping on sustained pads/chords.
        AudioUnitSetParameter(cAU, kDynamicsProcessorParam_ReleaseTime,
                              kAudioUnitScope_Global, 0, 0.18, 0)
        // Gentle solo normalization. The percussion-triggered duck downstream
        // still makes room when both buses play, while a lone key/voice no
        // longer feels recessed against the system output.
        AudioUnitSetParameter(cAU, kDynamicsProcessorParam_OverallGain,
                              kAudioUnitScope_Global, 0, 1.5, 0)

        let au = limiter.audioUnit
        // Fast attack catches chord/transient peaks; medium release avoids
        // pumping on sustained notes. Pre-gain stays at 0 — the compressor
        // already supplies makeup gain, so the limiter only has to catch
        // the residual peaks the compressor lets through.
        AudioUnitSetParameter(au, kLimiterParam_AttackTime,
                              kAudioUnitScope_Global, 0, 0.002, 0)
        AudioUnitSetParameter(au, kLimiterParam_DecayTime,
                              kAudioUnitScope_Global, 0, 0.050, 0)
        AudioUnitSetParameter(au, kLimiterParam_PreGain,
                              kAudioUnitScope_Global, 0, 0.0, 0)
        limiterConnected = true
    }

    /// Parallel hall send, 0…1, on the LEFT half of the X gesture. A gently
    /// convex curve preserves a precise dry area around center, then lets the
    /// room bloom as the finger travels outward.
    func setSpace(_ amount: Float) {
        let p = max(0, min(1, amount))
        guard abs(p - spaceAmount) >= 0.0005 else { return }
        spaceAmount = p
        updateReverbSend()
    }

    /// Parallel echo send, 0…1. The delay algorithm is deliberately fixed;
    /// only the rampable send gain moves, eliminating zipper pops while
    /// retaining an immediate response to the trackpad.
    func setEcho(_ amount: Float) {
        let a = max(0, min(1, amount))
        guard abs(a - echoAmount) >= 0.0005 else { return }
        echoAmount = a
        echoSendMixer.outputVolume = pow(a, 1.12) * 0.42
        updateReverbSend()
    }

    /// The left side owns the hall. Echo also receives a restrained room
    /// wash so its taps decay into a diffuse tail instead of sounding like a
    /// bare digital repeat. `max` keeps the two gestures from summing loudly
    /// during the brief center crossing.
    private func updateReverbSend() {
        // The live voice hears only its effected self as the wheel comes up.
        inputMonitor.setEffectsAmount(max(spaceAmount, echoAmount))
        let hall = pow(spaceAmount, 1.10) * 0.52
        let echoBloom = pow(echoAmount, 1.15) * 0.14
        reverbSendMixer.outputVolume = max(hall, echoBloom)
    }
    private var echoAmount: Float = 0
    private var spaceAmount: Float = 0
    var currentEcho: Float { echoAmount }

    /// Speak a short phrase through the fx bus (About-window language
    /// easter egg). The voice rides whatever bend/space/echo is engaged.
    func speak(_ text: String, languageCode: String) {
        speechVoice.say(text, languageCode: languageCode)
    }

    /// Speak one key-cap letter without replacing the active instrument.
    func speakLetter(_ letter: String) {
        speechVoice.spell(letter)
    }

    /// Debounced number-row feedback from the bundled Jeffrey voice bank.
    func playSpokenNumber(_ number: Int) {
        speechVoice.playNumber(number)
    }

    /// Spacebar reverse-replay: play the master-output tape backwards from
    /// the session anchor (first press anchors "now"; repeated presses dive
    /// from that same point until a real note re-anchors it). Returns false if there
    /// wasn't enough captured audio to rewind (caller can cue a fallback).
    @discardableResult
    func playReverse() -> Bool {
        engineLock.lock(); defer { engineLock.unlock() }
        return rewindVoice.playReverse()
    }

    /// Spacebar released — fade and stop the voice, lifting the playhead back
    /// to the session anchor so the next press repeats the dive. Playing a
    /// note resets that anchor to the live head
    /// (see the `resetReverseAnchor` call in `noteOn`).
    func releaseReverse() {
        engineLock.lock(); defer { engineLock.unlock() }
        rewindVoice.release()
    }

    /// The fixed reverse-window length, so the waveform strip can scrub
    /// exactly that span in sync with the one-shot reverse playback.
    var rewindWindowSeconds: Double { rewindVoice.captureSeconds }

    /// Reverse playback progress (0…1), or nil if not reversing — for the
    /// strip's exact, drift-free playhead.
    func rewindProgress() -> Double? { rewindVoice.reverseProgress() }
    func rewindClipProgress() -> Double? { rewindVoice.currentClipProgress() }
    func rewindPreviewLevels() -> [Float] { rewindVoice.reversePreviewLevels() }
    func rewindLiveInputPeak() -> Float { rewindVoice.takeLiveInputPeak() }

    /// Route the trackpad pitch-bend / echo onto the spacebar tape playback
    /// (its own DRY inserts — see MenuBandRewindVoice), so moving the mouse
    /// while space is held warps the reverse audio just like a live note.
    func setRewindBend(amount: Float) { rewindVoice.setBend(amount: amount) }
    func setRewindEcho(amount: Float) { rewindVoice.setEcho(amount: amount) }

    /// Play one random drum hit — the About-window card-flip easter egg
    /// pairs this with the sparkle chord so repeated flips build a little
    /// beat. Uses the live percussion kit (already attached to the bus).
    func playEasterEggDrum() {
        let kit: [MenuBandPercussion.Drum] =
            [.kick, .snare, .hatClosed, .clap, .tambo, .block, .cowbell, .snap, .ride]
        let drum = kit.randomElement() ?? .kick
        percussion.play(drum, velocity: 102, pan: 0)
    }

    /// Short wood-block tick for each octave step of the two-finger swipe —
    /// gives the gesture a tactile detent. Panned by direction (up → right,
    /// down → left) so a fast swipe reads as a little rising/falling clave run.
    /// Dry (percussion bypasses the fx bus) so it stays crisp under any bend.
    func playOctaveTick(up: Bool) {
        percussion.play(.block, velocity: 88, pan: up ? 0.28 : -0.28)
    }

    /// The , / . octave ratchet — rim clicks on the dry percussion bus.
    func playOctaveClick(up: Bool) {
        percussion.playOctaveClick(up: up)
    }

    /// Route the trackpad pitch-bend into the spoken-language easter-egg
    /// voice (AVAudioUnitTimePitch — ignores MIDI bend), so the TTS slides
    /// in pitch alongside every other voice.
    func setSpeechPitchBend(amount: Float) {
        speechVoice.setBend(amount: amount)
        singerVoice.setBend(amount: amount)
        simSingers.values.forEach { $0.setBend(amount: amount) }
    }

    /// Keep the surface cues speaking at the sounding pitch — fed from the
    /// controller's single bend funnel alongside the other bus voices.
    func setSurfaceCueBend(amount: Float) {
        surfaceCue.setBend(amount: amount)
        airVoice.setBend(amount: amount)
    }

    /// ⇧Space down: woosh air in around these pitches.
    func pushAir(pitches: [UInt8]) {
        airVoice.push(pitches: pitches)
    }

    /// ⇧Space up: let the air drift out.
    func releaseAir() {
        airVoice.release()
    }

    func stopAir() {
        airVoice.stop()
    }

    /// Tab handoff cue in the live engine's own voices: TrackDrum answers
    /// with a real center kick on the current kit, the slider with its
    /// droplet through the fx bus at the bent pitch. False when the engine isn't
    /// sounding yet — the caller falls back to the isolated `FocusCueBeep`
    /// so the handoff always says something. Off never comes here: its
    /// tock stays dry by design, so the caller plays it on the beep engine.
    func playPadSwitchCue(_ cue: TrackpadPageCue) -> Bool {
        switch cue {
        case .drum:
            guard started else { return false }
            playDrumSkin(strike: TrackpadPageCue.drumStrike, anchors: [],
                         velocity: TrackpadPageCue.drumVelocity)
            return true
        case .slider:
            return surfaceCue.playSliderDroplet()
        case .off:
            return false
        }
    }

    /// One movement's worth of idle-page friction, 0…1.
    func rubSurface(intensity: Float) {
        surfaceCue.rub(intensity: intensity)
    }

    func stopSurfaceRub() {
        surfaceCue.stopRub()
    }

    private func connectMelodicSamplerIfNeeded() {
        engineLock.lock(); defer { engineLock.unlock() }
        guard !melodicConnected else { return }
        engine.connect(melodic, to: tonesBus, format: nil)
        melodicConnected = true
    }

    private func disconnectMelodicSamplerIfNeeded() {
        engineLock.lock(); defer { engineLock.unlock() }
        guard melodicConnected else { return }
        stopAllSamplerNotes(melodic)
        engine.disconnectNodeOutput(melodic)
        melodicConnected = false
    }

    private func connectDrumsSamplerIfNeeded() {
        engineLock.lock(); defer { engineLock.unlock() }
        guard !drumsConnected else { return }
        engine.connect(drums, to: percBus, format: nil)
        drumsConnected = true
    }

    private func disconnectDrumsSamplerIfNeeded() {
        engineLock.lock(); defer { engineLock.unlock() }
        guard drumsConnected else { return }
        stopAllSamplerNotes(drums)
        engine.disconnectNodeOutput(drums)
        drumsConnected = false
    }

    private func connectMIDISynthIfNeeded(_ avUnit: AVAudioUnit) {
        guard !midiSynthConnected else { return }
        engine.connect(avUnit, to: tonesBus, format: nil)
        midiSynthConnected = true
    }

    private func updateSamplerRoutingForActiveBackend() {
        guard started else { return }
        if midiSynthReady {
            if usingGarageBandPatch {
                connectMelodicSamplerIfNeeded()
            } else {
                disconnectMelodicSamplerIfNeeded()
            }
            disconnectDrumsSamplerIfNeeded()
        } else {
            connectMelodicSamplerIfNeeded()
            connectDrumsSamplerIfNeeded()
        }
    }

    private func stopAllSamplerNotes(_ sampler: AVAudioUnitSampler) {
        for note: UInt8 in 0...127 {
            sampler.stopNote(note, onChannel: 0)
        }
    }

    @discardableResult
    private func resumeAudioEngineIfNeeded() -> Bool {
        guard started else { return false }
        // Serialize against `configureMIDISynth`'s preload sweep and the
        // idle-suspend pause. This call runs on the KeyTap background
        // thread for key-driven notes; without the lock it could
        // `engine.start()` while the main thread is mid-preload (see
        // `engineLock`). If configure is in flight, we block here until
        // it finishes — by then the engine is running and `midiSynthReady`
        // is true, so `engine.isRunning` short-circuits below.
        engineLock.lock()
        defer { engineLock.unlock() }
        guard !interfaceResetting else { return engine.isRunning }
        idleSuspendWorkItem?.cancel()
        idleSuspendWorkItem = nil
        if !idleSuspended { recoverPlaybackIfNeeded() }
        idleSuspended = false
        if engine.isRunning {
            return true
        }
        do {
            applyOutputDeviceOverride()
            outputGuard.health.begin()
            try engine.start()
            // MIDISynth's per-channel program is unreliable across an
            // engine pause→start cycle — coming back from idle-suspend
            // (or any other engine restart) can leave each channel
            // pointing at the AU's default program 0 (Acoustic Grand
            // Piano) instead of the user's picked voice. Re-asserting
            // bank+PC here means the next noteOn lands on the right
            // instrument, no matter how long the user was idle.
            // Cost: two MIDI bytes × 8 channels — sub-millisecond.
            reapplyCurrentPrograms()
            return true
        } catch {
            NSLog("MenuBand synth engine resume failed: \(error)")
            return false
        }
    }

    /// Re-send bank+PC for the active melodic program and the GM drum
    /// kit on channel 9. Called after every engine restart so the
    /// MIDISynth AU doesn't silently revert to default Piano on
    /// melodic channels (and the standard kit on drums).
    private func reapplyCurrentPrograms() {
        guard midiSynthReady, let au = midiSynth?.audioUnit else { return }
        // An audio-device / engine reconfig can DROP the MIDISynth's loaded
        // DLS soundbank — after which a bare program change selects into an
        // empty bank and every voice plays as a sine, no matter the number.
        // Re-set the bank URL first so the program lands on a real patch.
        reloadMIDISynthBank(au)
        selectMelodicProgram(au, program: currentMelodicProgram)
        selectDrumKit(au)
    }

    /// Lazy self-heal: if a config change marked the bank dirty, reload the
    /// soundbank + re-select the program right before the next note (after
    /// the reconfig has fully settled). Cheap no-op when clean — the flag is
    /// checked before taking the lock so the common note path pays nothing.
    private func reassertMIDISynthBankIfDirty() {
        guard midiSynthBankDirty else { return }
        engineLock.lock()
        defer { engineLock.unlock() }
        guard midiSynthBankDirty else { return }   // re-check under lock
        midiSynthBankDirty = false
        guard midiSynthReady, let au = midiSynth?.audioUnit else { return }
        NSLog("MenuBand: re-asserting MIDISynth bank after device switch")
        reloadMIDISynthBank(au)
        selectMelodicProgram(au, program: currentMelodicProgram)
        selectDrumKit(au)
    }

    /// Re-assert the GS DLS soundbank URL on the MIDISynth (idempotent).
    /// Used by recovery after a device switch so the kit doesn't fall back
    /// to sine. Bank-URL only — the one-time per-program preload from
    /// `configureMIDISynth` isn't repeated (it's a latency optimization,
    /// not a correctness one).
    private func reloadMIDISynthBank(_ au: AudioUnit) {
        var bankURL: CFURL = MenuBandSynth.bankURL as CFURL
        let status = withUnsafePointer(to: &bankURL) { ptr -> OSStatus in
            AudioUnitSetProperty(
                au,
                AudioUnitPropertyID(kMusicDeviceProperty_SoundBankURL),
                kAudioUnitScope_Global, 0, ptr,
                UInt32(MemoryLayout<CFURL>.size))
        }
        if status != noErr {
            NSLog("MenuBand: MIDISynth bank reload failed status=\(status)")
        }
    }

    /// After an engine restart (e.g. an audio-device / aux switch) the GM
    /// program is re-asserted by `reapplyCurrentPrograms`, but a non-GM
    /// backend would otherwise fall silent or read as reverting to a plain
    /// voice. Re-point whichever backend is actually active so the device
    /// switch doesn't change the instrument out from under the user.
    private func reassertActiveBackend() {
        guard started else { return }
        if usingRadioBackend {
            // Re-open the radio's master gate and make sure the stream is
            // still pulling (both idempotent); its graph nodes survive the
            // reconfig, they just need the gate + stream re-asserted.
            radio.setOutputEnabled(true)
            radio.startStreaming()
        }
        // Sample voice + GB/plugin keep their attached nodes across a config
        // change and re-arm on the next note, so no extra work is needed.
    }

    private func scheduleIdleSuspendIfNeeded() {
        guard started, !waveformCaptureEnabled, waveformTapPinReasons.isEmpty,
              !keepEngineWarm, activeNotes.read().isEmpty,
              !sampleRecordingActive, !inputMonitor.isAttached, !ambientAir.isActive else { return }
        idleSuspendWorkItem?.cancel()
        let workItem = DispatchWorkItem { [weak self] in
            self?.suspendAudioEngineForHiddenIdleIfNeeded()
        }
        idleSuspendWorkItem = workItem
        performance.queue.asyncAfter(deadline: .now() + idleSuspendDelay, execute: workItem)
    }

    private func suspendAudioEngineForHiddenIdleIfNeeded() {
        engineLock.lock(); defer { engineLock.unlock() }
        idleSuspendWorkItem = nil
        // A live mic monitor is never idle: pausing the engine here would
        // stop the voice and leave every player node facing a paused engine
        // (AVAudioPlayerNode.play() then throws — two crashes on 2026-09-25).
        guard started, engine.isRunning, !waveformCaptureEnabled,
              waveformTapPinReasons.isEmpty, activeNotes.read().isEmpty,
              !sampleRecordingActive, !keepEngineWarm, !inputMonitor.isAttached,
              !ambientAir.isActive else { return }
        interfaceFaultRecovery.suspend(at: ProcessInfo.processInfo.systemUptime)
        engine.pause()
        idleSuspended = true
    }

    /// True between `startSampleRecording` and `stopSampleRecording` —
    /// keeps the engine awake during a held backtick even when no
    /// notes are sounding so the input tap keeps delivering frames.
    private var sampleRecordingActive: Bool = false

    private func noteKey(_ midi: UInt8, channel: UInt8) -> UInt16 {
        (UInt16(channel) << 8) | UInt16(midi)
    }

    /// Fault in every GM melodic program (0-127) on the GM Melodic bank
    /// (MSB 0x79). Must be called with the audio engine paused — the
    /// preload protocol relies on MusicDeviceMIDIEvent's PC messages
    /// being processed synchronously while EnablePreload is true, and
    /// a running engine queues them for the render thread instead.
    private func preloadAllMelodicPrograms(_ au: AudioUnit) {
        setMIDISynthPreload(au, enable: true)
        // Bank select once per channel (the MSB+LSB pair sticks until
        // overridden), then issue a PC for every program. We preload on
        // the controller's melodic channels (live 0-3 and 10-15, doppler
        // 4-7); channel 9 is drums and 8 is spare, so we skip them.
        let melodic = MenuBandController.melodicChannels
        for ch in melodic {
            sendMIDIEvent(au, status: 0xB0 | ch, data1: 0,  data2: 0x79)
            sendMIDIEvent(au, status: 0xB0 | ch, data1: 32, data2: 0x00)
        }
        for program: UInt8 in 0...127 {
            for ch in melodic {
                sendMIDIEvent(au, status: 0xC0 | ch, data1: program)
            }
            loadedPrograms.insert((UInt16(0x79) << 8) | UInt16(program))
        }
        setMIDISynthPreload(au, enable: false)
    }

    /// Fault in the standard GM drum kit on channel 9 (bank MSB 0x78).
    /// Same preload-with-engine-paused requirement as the melodic sweep.
    private func preloadDrumKit(_ au: AudioUnit) {
        setMIDISynthPreload(au, enable: true)
        sendMIDIEvent(au, status: 0xB9, data1: 0,  data2: 0x78)
        sendMIDIEvent(au, status: 0xB9, data1: 32, data2: 0x00)
        sendMIDIEvent(au, status: 0xC9, data1: 0)
        setMIDISynthPreload(au, enable: false)
        loadedPrograms.insert((UInt16(0x78) << 8) | 0)
    }

    /// Set of (bankMSB << 8 | program) keys faulted in by the startup
    /// preload sweep. Retained so the `selectMelodicProgram` /
    /// `selectDrumKit` callers can assert their program landed in the
    /// preload set, and so an unexpected slot (e.g. a future
    /// non-GM bank) can re-enter a one-shot preload if needed.
    private var loadedPrograms: Set<UInt16> = []

    /// Switch the active melodic program on the broadcast channels.
    /// With the startup preload sweep every GM program is already
    /// resident in the AU, so this is just a bank-select + PC pair —
    /// sub-millisecond, no disk I/O, no DSP rebuild. The broadcast
    /// covers the controller's voice allocator (live 0-3 and 10-15,
    /// doppler 4-7) so a noteOn lands on the user's instrument no
    /// matter which channel it picked.
    private func selectMelodicProgram(_ au: AudioUnit, program: UInt8) {
        for ch in MenuBandController.melodicChannels {
            sendMIDIEvent(au, status: 0xB0 | ch, data1: 0,  data2: 0x79)
            sendMIDIEvent(au, status: 0xB0 | ch, data1: 32, data2: 0x00)
            sendMIDIEvent(au, status: 0xC0 | ch, data1: program)
        }
    }

    /// Switch channel 9 back to the standard GM drum kit. The kit is
    /// preloaded once at startup so this is a bank-select + PC pair.
    private func selectDrumKit(_ au: AudioUnit) {
        sendMIDIEvent(au, status: 0xB9, data1: 0,  data2: 0x78)
        sendMIDIEvent(au, status: 0xB9, data1: 32, data2: 0x00)
        sendMIDIEvent(au, status: 0xC9, data1: 0)
    }

    private func setMIDISynthPreload(_ au: AudioUnit, enable: Bool) {
        var flag: UInt32 = enable ? 1 : 0
        let status = AudioUnitSetProperty(
            au,
            AudioUnitPropertyID(kAUMIDISynthProperty_EnablePreload),
            kAudioUnitScope_Global,
            0,
            &flag,
            UInt32(MemoryLayout<UInt32>.size)
        )
        if status != noErr {
            NSLog("MenuBand: MIDISynth EnablePreload(\(enable)) status=\(status)")
        }
    }

    /// RPN 0 on every melodic channel: the same bend span MenuBandMIDI
    /// announces to external receivers. Without it the AU keeps the GM
    /// default of ±2 semitones, and the whole wheel is a small wobble.
    private func announceBendRange(_ au: AudioUnit) {
        for ch: UInt8 in 0..<16 where ch != 9 {
            let cc: UInt8 = 0xB0 | ch
            sendMIDIEvent(au, status: cc, data1: 101, data2: 0)
            sendMIDIEvent(au, status: cc, data1: 100, data2: 0)
            sendMIDIEvent(au, status: cc, data1: 6,
                          data2: MenuBandController.bendRangeSemitones)
            sendMIDIEvent(au, status: cc, data1: 38, data2: 0)
            sendMIDIEvent(au, status: cc, data1: 101, data2: 127)
            sendMIDIEvent(au, status: cc, data1: 100, data2: 127)
        }
    }

    @inline(__always)
    private func sendMIDIEvent(_ au: AudioUnit, status: UInt8, data1: UInt8, data2: UInt8 = 0) {
        MusicDeviceMIDIEvent(au, UInt32(status), UInt32(data1), UInt32(data2), 0)
    }

    // MARK: - Output device

    /// AVAudioEngine's AUHAL layer bypasses Multi-Output / Aggregate devices
    /// and connects directly to the underlying clock-source hardware device,
    /// so audio never reaches secondary members (e.g. BlackHole). Explicitly
    /// setting CurrentDevice before startup and after recovery forces the engine to
    /// honour the full virtual device and its routing. The device is the
    /// user's pinned output pick when one is set, otherwise the system
    /// default (the original behavior).
    private func applyOutputDeviceOverride() {
        // Monitoring has its own input-only AUHAL. Playback can bind directly
        // to the selected output without a private input/output aggregate.
        guard let au = engine.outputNode.audioUnit else { return }
        guard var deviceID = MenuBandAudioDevices.preferredOutputID() else { return }
        // Skip the write when the AU is already bound to the default device —
        // a redundant CurrentDevice set can still emit a configuration-change
        // notification, and this is called from the settle-window rebuild
        // path, where that echo would re-arm the rebuild forever.
        var current = AudioDeviceID(0)
        var curSize = UInt32(MemoryLayout<AudioDeviceID>.size)
        if AudioUnitGetProperty(
            au, kAudioOutputUnitProperty_CurrentDevice,
            kAudioUnitScope_Global, 0, &current, &curSize
        ) == noErr, current == deviceID { return }
        let status = AudioUnitSetProperty(
            au, kAudioOutputUnitProperty_CurrentDevice,
            kAudioUnitScope_Global, 0,
            &deviceID, UInt32(MemoryLayout<AudioDeviceID>.size))
        if status != noErr {
            NSLog("MenuBand: output device override failed: \(status)")
        } else {
            NSLog("MenuBand: output device override — engine re-bound \(current) → \(deviceID)")
        }
    }

    /// Check both device existence and the current route. A USB blink can
    /// leave a ghost ID, or a valid speaker fallback after the interface
    /// returns. Both need the normal device-switch recovery.
    private var bindingAuditTimer: DispatchSourceTimer?
    private var interfaceFaultTimer: DispatchSourceTimer?
    /// Device polling (list, clock, rate) blocks for seconds while a USB
    /// interface is dying — the HAL waits on the dead device. Keep every
    /// such read off the main thread so the keyboard never freezes with it.
    private let hardwareQueue = DispatchQueue(label: "menuband.hardware-watch", qos: .utility)
    private var interfaceFaultRecovery = InterfaceFaultRecovery()
    var onInterfaceFault: ((AudioDeviceID, String) -> Void)?
    private var bindingAuditStrikes = 0
    private var interfaceResetting = false
    private var configurationChangeDeferredForReset = false

    func setInterfaceResetting(_ active: Bool) {
        engineLock.lock(); defer { engineLock.unlock() }
        guard active != interfaceResetting else { return }
        audioTelemetry.event("interface_reset", ["active": active])
        SessionDiagnostics.shared.record(.audioInterfaceReset, source: .audio, state: active)
        interfaceFaultRecovery.suspend(at: ProcessInfo.processInfo.systemUptime)
        if active {
            interfaceResetting = true
            outputGuard.health.setInterfaceResetting(true)
            audioConfigEpoch &+= 1
            idleSuspendWorkItem?.cancel()
            idleSuspendWorkItem = nil
            engine.stop()
            inputMonitor.suspendForInterfaceReset()
            return
        }
        // A rate flip need not emit AVAudioEngineConfigurationChange when
        // the output is bound to the raw device. Always reopen both sides.
        configurationChangeDeferredForReset = false
        if started {
            applyOutputDeviceOverride()
            inputMonitor.preferredIOBufferFrames = Self.monitorIOBufferFrames
            if inputMonitor.isAttached {
                forceIOBufferFrames(Self.monitorIOBufferFrames)
                inputMonitor.restartInput()
            }
            engine.reset()
            engine.prepare()
            idleSuspended = false
            do {
                try engine.start()
                reapplyCurrentPrograms()
            } catch { NSLog("MenuBand: engine restart after interface reset failed: \(error)") }
            midiSynthBankDirty = true
            scheduleMIDISynthRebuild()
        }
        interfaceResetting = false
        outputGuard.health.setInterfaceResetting(false)
        logAudioBindings(context: "interface reset completed")
    }
    /// A device-list or default-output change gives the audit its tries back.
    func resetBindingAudit() {
        engineLock.lock(); defer { engineLock.unlock() }
        bindingAuditStrikes = 0
        outputGuard.health.begin(renewBudget: true)
        inputMonitor.resetRecoveryForDeviceChange()
    }

    /// Wake can leave a valid device binding with stopped or stale IO. Allow
    /// hardware to settle, then verify real render callbacks with the audit.
    func systemDidWake() {
        engineLock.lock(); defer { engineLock.unlock() }
        guard started else { return }
        resetBindingAudit()
        auditBindings()
        if !idleSuspended && !engine.isRunning { handleEngineConfigurationChange() }
    }

    private func recoverPlaybackIfNeeded() {
        guard started, let reason = outputGuard.health.recoveryReason(
            shouldRun: !idleSuspended, isRunning: engine.isRunning) else { return }
        NSLog("MenuBand: playback unhealthy — \(reason); restarting audio on the current output")
        audioTelemetry.event("playback_recovery", ["reason": reason])
        SessionDiagnostics.shared.record(.audioRecovery,
            reason: reason.contains("non-finite") ? .invalidOutput
                : reason.hasPrefix("output callbacks") ? .stalledOutput : .engineStopped,
            source: .audio)
        interfaceFaultRecovery.suspend(at: ProcessInfo.processInfo.systemUptime)
        engine.stop()
        // Clear poisoned effect history as well as the stopped hardware IO.
        // Custom source-node voices own their state outside AVAudioEngine.
        panic()
        rewindVoice.release()
        engine.reset()
        audioConfigEpoch &+= 1
        midiSynthBankDirty = true
        applyOutputDeviceOverride()
        do {
            try engine.start()
            reapplyCurrentPrograms()
        } catch {
            NSLog("MenuBand: playback recovery failed: \(error)")
        }
        SessionDiagnostics.shared.record(.audioRecoveryResult, source: .audio, state: engine.isRunning)
        scheduleMIDISynthRebuild()
        logAudioBindings(context: "playback recovery")
    }

    /// After a plug-in/unplug: if the monitor is open on a device that the
    /// automatic/pinned pick no longer resolves to (the laptop mic while a
    /// Scarlett just arrived), reopen it on the right one.
    func refreshMonitorDevice() {
        engineLock.lock(); defer { engineLock.unlock() }
        guard started, !interfaceResetting, inputMonitor.isAttached, !inputMonitor.boundDeviceIsCurrent else { return }
        NSLog("MenuBand monitor: input device pick changed — reopening on the current pick")
        inputMonitor.restartInput()
        applyInputChannelMap()
    }

    private func checkInterfaceFault() {
        engineLock.lock(); defer { engineLock.unlock() }
        let now = ProcessInfo.processInfo.systemUptime
        guard started, !idleSuspended, !interfaceResetting,
              !MenuBandAudioDevices.interfaceResetInProgress, engine.isRunning,
              let au = engine.outputNode.audioUnit else {
            interfaceFaultRecovery.suspend(at: now)
            return
        }
        var id = AudioDeviceID(0)
        var size = UInt32(MemoryLayout<AudioDeviceID>.size)
        guard AudioUnitGetProperty(au, kAudioOutputUnitProperty_CurrentDevice,
            kAudioUnitScope_Global, 0, &id, &size) == noErr,
              let device = MenuBandAudioDevices.all().first(where: { $0.id == id }),
              device.name.localizedCaseInsensitiveContains("scarlett") ||
              device.name.localizedCaseInsensitiveContains("focusrite") else {
            interfaceFaultRecovery.suspend(at: now)
            return
        }
        var clock = AudioTimeStamp()
        clock.mFlags = [.sampleTimeValid, .hostTimeValid]
        let status = AudioDeviceGetCurrentTime(id, &clock)
        let sample: Double? = status == noErr && clock.mFlags.contains(.sampleTimeValid)
            ? clock.mSampleTime : nil
        guard let reason = interfaceFaultRecovery.observe(device: id,
            rate: MenuBandAudioDevices.nominalRate(of: id), sampleTime: sample,
            active: true, at: now) else { return }
        audioTelemetry.event("interface_fault", ["device": id, "reason": reason])
        DispatchQueue.main.async { [weak self] in self?.onInterfaceFault?(id, reason) }
    }

    func startBindingAudit() {
        interfaceFaultTimer?.cancel()
        let clockTimer = DispatchSource.makeTimerSource(queue: hardwareQueue)
        clockTimer.schedule(deadline: .now() + 1, repeating: 1)
        clockTimer.setEventHandler { [weak self] in self?.checkInterfaceFault() }
        interfaceFaultTimer = clockTimer
        clockTimer.resume()
        bindingAuditTimer?.cancel()
        let t = DispatchSource.makeTimerSource(queue: hardwareQueue)
        t.schedule(deadline: .now() + 5, repeating: 5)
        t.setEventHandler { [weak self] in self?.auditBindingsNow() }
        t.resume()
        bindingAuditTimer = t
    }
    /// Route-change entry point: hops to the hardware queue so a device-list
    /// read on a vanishing interface cannot stall the caller's thread.
    func auditBindings() {
        hardwareQueue.async { [weak self] in self?.auditBindingsNow() }
    }

    private func auditBindingsNow() {
        engineLock.lock(); defer { engineLock.unlock() }
        guard !interfaceResetting else { return }
        recoverPlaybackIfNeeded()
        guard started, let au = engine.outputNode.audioUnit else { return }
        var outID = AudioDeviceID(0)
        var size = UInt32(MemoryLayout<AudioDeviceID>.size)
        guard AudioUnitGetProperty(au, kAudioOutputUnitProperty_CurrentDevice,
                                   kAudioUnitScope_Global, 0, &outID, &size) == noErr else { return }
        let live = MenuBandAudioDevices.all()
        guard !live.isEmpty else { return } // CoreAudio may be restarting.
        let target = MenuBandAudioDevices.outputTargetID(
            devices: live, pinnedUID: MenuBandAudioDevices.pinnedOutputUID,
            systemDefaultID: MenuBandAudioDevices.systemDefaultOutputID())
        let wrongOutput = target.map { $0 != outID } ?? false
        let ghost = !live.contains { $0.id == outID }
        let monitorGhost = inputMonitor.isAttached && !live.contains { $0.id == inputMonitor.boundDeviceID }
        if wrongOutput || ghost || monitorGhost {
            bindingAuditStrikes += 1
            // Three tries, then stop hammering: a recovery that can't shake
            // the ghost restarts the engine every 5 s forever (4,857 times
            // one morning). The next real device-list change resets this.
            guard bindingAuditStrikes <= 3 else {
                if bindingAuditStrikes == 4 {
                    NSLog("MenuBand audit: binding mismatch persists after 3 recoveries — backing off until the route changes")
                }
                return
            }
            NSLog("MenuBand audit: binding mismatch (output \(outID), target \(target ?? 0), ghost=\(ghost); monitor \(inputMonitor.boundDeviceID) ghost=\(monitorGhost)); strike \(bindingAuditStrikes) — running device-switch recovery")
            handleEngineConfigurationChange()
        } else {
            bindingAuditStrikes = 0
        }
    }

    /// Which device the engine's output AU is bound to right now, by id and
    /// name, plus the monitor's input device — the first thing to read when
    /// the interface flaps and the app goes quiet.
    func logAudioBindings(context: String) {
        hardwareQueue.async { [weak self] in self?.logAudioBindingsNow(context: context) }
    }

    private func logAudioBindingsNow(context: String) {
        engineLock.lock(); defer { engineLock.unlock() }
        var outID = AudioDeviceID(0)
        var renderError: OSStatus = noErr
        var size = UInt32(MemoryLayout<AudioDeviceID>.size)
        if let au = engine.outputNode.audioUnit {
            AudioUnitGetProperty(au, kAudioOutputUnitProperty_CurrentDevice,
                                 kAudioUnitScope_Global, 0, &outID, &size)
            var errorSize = UInt32(MemoryLayout<OSStatus>.size)
            AudioUnitGetProperty(au, kAudioUnitProperty_LastRenderError,
                                 kAudioUnitScope_Global, 0, &renderError, &errorSize)
        }
        let outName = MenuBandAudioDevices.all().first { $0.id == outID }?.name ?? "(not in device list)"
        let sysOut = MenuBandAudioDevices.systemDefaultOutputID() ?? 0
        NSLog("MenuBand bindings \(context): engine output → \(outID) \(outName); system default output \(sysOut); running=\(engine.isRunning); renderError=\(renderError); rate=\(MenuBandAudioDevices.nominalRate(of: outID)); monitor input → \(inputMonitor.boundDeviceDescription)")
        audioTelemetry.event("bindings", ["context": context, "outputDevice": outID,
            "defaultOutput": sysOut, "running": engine.isRunning, "renderError": renderError])
    }

    private func audioDiagnosticSnapshot() -> [String: Any] {
        guard engineLock.try() else { return ["controlBusy": true] }
        defer { engineLock.unlock() }
        var output: AudioDeviceID = 0
        var error: OSStatus = noErr
        var size = UInt32(MemoryLayout<AudioDeviceID>.size)
        if let au = engine.outputNode.audioUnit {
            AudioUnitGetProperty(au, kAudioOutputUnitProperty_CurrentDevice,
                kAudioUnitScope_Global, 0, &output, &size)
            size = UInt32(MemoryLayout<OSStatus>.size)
            AudioUnitGetProperty(au, kAudioUnitProperty_LastRenderError,
                kAudioUnitScope_Global, 0, &error, &size)
        }
        let gains: [String: Float] = ["master": postFxMixer.outputVolume,
            "tones": tonesFader.outputVolume, "percussion": percFader.outputVolume,
            "duck": melodicDuckMixer.outputVolume, "headroom": preLimiterMixer.outputVolume,
            "dry": dryFxMixer.outputVolume, "echoSend": echoSendMixer.outputVolume,
            "reverbSend": reverbSendMixer.outputVolume, "air": ambientAir.level]
        return ["outputDevice": output, "running": engine.isRunning,
            "idleSuspended": idleSuspended, "renderError": error,
            "resetting": interfaceResetting, "epoch": audioConfigEpoch,
            "monitorInputDevice": inputMonitor.boundDeviceID,
            "monitorWanted": inputMonitoringWanted, "monitorFocusMuted": monitorFocusMuted,
            "program": currentMelodicProgram,
            "backend": usingACPianoVoice ? "acPiano" : usingWhistleVoice ? "whistle" :
                usingCompositeVoice ? "composite" : usingFluoddityVoice ? "fluoddity" :
                usingSampleBackend ? "sample" : usingPluginInstrument ? "plugin" :
                gmRoutable(currentMelodicProgram) ? "acGM" : "midiSynth",
            "gains": gains.mapValues { $0.isFinite ? Double($0) as Any : String(describing: $0) as Any }]
    }

    // MARK: - Device picks (headphone icon right-click menu)

    /// Bind playback to `uid` (nil = follow the system default output, the
    /// launch behavior). Persisted; the live re-bind emits a configuration
    /// change that the existing recovery machinery absorbs exactly like a
    /// headphone switch.
    func setPreferredOutputDevice(uid: String?) {
        MenuBandAudioDevices.pinnedOutputUID = uid
        engineLock.lock()
        defer { engineLock.unlock() }
        guard started else { return }
        applyOutputDeviceOverride()
        lowerOutputBufferSizeIfNeeded()
    }

    /// Pin the capture device (nil = automatic: prefer a Focusrite/Scarlett
    /// when attached). Both directions re-resolve through the record path's
    /// device preference — it owns the set-default-input + reassert-outputs
    /// dance, and the duplex monitor engine follows the default-input flip
    /// through its configuration-change recovery.
    func setPreferredInputDevice(uid: String?) {
        MenuBandAudioDevices.pinnedInputUID = uid
        sampleVoice.reassertPreferredHardwareInput()
    }

    /// Monitor/record channel: 0 = mix all input channels, k = device
    /// channel k only. Applied to BOTH input AUs (duplex monitor + record
    /// engine) so what the user hears in the headset is exactly what lands
    /// on the tape's dry stem.
    func setMonitorInputChannel(_ channel: Int) {
        MenuBandAudioDevices.monitorChannel = channel
        engineLock.lock()
        if started {
            // The AUHAL only honours a channel-map write while it is
            // uninitialized, so bounce the engine around the write. A
            // self-initiated stop → start does not post
            // AVAudioEngineConfigurationChange, so this never enters the
            // device-switch recovery path.
            interfaceFaultRecovery.suspend(at: ProcessInfo.processInfo.systemUptime)
            engine.stop()
            applyInputChannelMap()
            do { try engine.start() } catch {
                NSLog("MenuBand: engine restart after channel-map change failed: \(error)")
            }
            applyOutputDeviceOverride()
            lowerOutputBufferSizeIfNeeded()
        }
        engineLock.unlock()
        sampleVoice.applyMonitorInputChannelMap()
    }

    /// Re-assert the persisted monitor-channel pick onto the duplex input
    /// AU. Must run while the engine is stopped (bootstrap pre-start, or a
    /// configuration-change recovery before the restart) — see
    /// `MenuBandAudioDevices.applyChannelMap`.
    private func applyInputChannelMap() {
        // The monitor owns its own AUHAL input; the pick is applied on its
        // ring reader, live, with no engine bounce and no `engine.inputNode`
        // (merely touching that property would build the private aggregate).
        guard inputMonitor.isAttached else { return }
        inputMonitor.setMonitorChannel(
            MenuBandAudioDevices.monitorChannelWasEverSet ? MenuBandAudioDevices.monitorChannel : 0)
    }

    /// Drive the engine's output AU toward a 128-frame IO buffer so
    /// keystroke → sound latency drops from the macOS default (~11.6 ms
    /// at 512 frames / 44.1 kHz, ~5.3 ms at 96 kHz) to ~2.9 ms / ~1.3 ms
    /// respectively.
    ///
    /// Two coordinated property writes:
    ///
    /// 1. Set `kAudioDevicePropertyBufferFrameSize` on the OUTPUT AU —
    ///    this is the request the AU uses when negotiating IO size with
    ///    the device. If we only set it on the device directly,
    ///    AVAudioEngine re-asserts its own preferred size on the next
    ///    render cycle and our value evaporates.
    /// 2. Also set it directly on the device — handles the case where
    ///    no other client has the device open yet and the device hasn't
    ///    been told what cycle to run at.
    ///
    /// Both writes are clamped to the device's supported range and only
    /// LOWER the existing value; if a pro-audio app already set it
    /// tighter (e.g. Ableton at 64), we leave it alone.
    private func lowerOutputBufferSizeIfNeeded() {
        guard let outAU = engine.outputNode.audioUnit else { return }
        var deviceID = AudioDeviceID(0)
        var devSize = UInt32(MemoryLayout<AudioDeviceID>.size)
        let devStatus = AudioUnitGetProperty(
            outAU, kAudioOutputUnitProperty_CurrentDevice,
            kAudioUnitScope_Global, 0, &deviceID, &devSize)
        guard devStatus == noErr, deviceID != 0 else {
            NSLog("MenuBand: low-latency buffer — could not resolve output device: \(devStatus)")
            return
        }

        var rangeAddr = AudioObjectPropertyAddress(
            mSelector: kAudioDevicePropertyBufferFrameSizeRange,
            mScope:    kAudioObjectPropertyScopeGlobal,
            mElement:  kAudioObjectPropertyElementMain)
        var range = AudioValueRange(mMinimum: 0, mMaximum: 0)
        var rangeSize = UInt32(MemoryLayout<AudioValueRange>.size)
        let rangeStatus = AudioObjectGetPropertyData(
            deviceID, &rangeAddr, 0, nil, &rangeSize, &range)

        // Aim for `targetIOBufferFrames` — a deadline budget the synth stack
        // can actually meet every cycle — clamped into the device's supported
        // range. We deliberately do NOT dive to the device MINIMUM: that floor
        // (typically 32 frames / 0.33 ms at 96 kHz) leaves no slack for
        // scheduling jitter on a constrained machine and underruns into
        // constant pops. Clamp the target UP to the device min only if the
        // hardware can't go as small as our target.
        // With the duplex monitor pulling inputNode inside the same render
        // cycle, the input side occasionally delivers one frame over the IO
        // size (drift compensation), and any node whose maxFramesPerSlice
        // equals the IO size then fails EVERY such cycle with -10874
        // (observed as constant kAudioUnitErr_TooManyFramesToProcess spam,
        // inFramesToProcess=257 vs mMaxFramesPerSlice=256). Double the
        // budget while monitoring so the occasional long pull still fits.
        // (The former ×2 while monitoring guarded the engine-hosted duplex
        // input's one-frame-over pulls; the monitor now has its own AUHAL
        // and a ring, so the same target applies with or without it.)
        // While the mic monitor is live, chase a much tighter IO cycle: the
        // software path stacks input + ring + output buffers, so 64 frames
        // (1.3 ms each at 48 kHz) keeps voice-in-headphones near the feel of
        // a hardware direct monitor. Without the monitor the synth alone
        // keeps its usual target.
        let desired: UInt32 = inputMonitor.isAttached ? Self.monitorIOBufferFrames : Self.targetIOBufferFrames
        var target = desired
        if rangeStatus == noErr {
            let lo = UInt32(range.mMinimum)
            let hi = UInt32(range.mMaximum)
            target = min(hi, max(lo, desired))
        }

        var currAddr = AudioObjectPropertyAddress(
            mSelector: kAudioDevicePropertyBufferFrameSize,
            mScope:    kAudioObjectPropertyScopeGlobal,
            mElement:  kAudioObjectPropertyElementMain)
        var current: UInt32 = 0
        var currSize = UInt32(MemoryLayout<UInt32>.size)
        let currStatus = AudioObjectGetPropertyData(
            deviceID, &currAddr, 0, nil, &currSize, &current)
        // While monitoring, `target` is a FLOOR, not just a ceiling: a
        // buffer left at the non-monitor 256 makes the duplex input's
        // occasional one-frame-over pull fail every cycle (-10874 fuzz),
        // so a smaller current buffer must be RAISED. Without monitoring,
        // keep the old lower-only semantics.
        if currStatus == noErr, current > 0, current <= target {
            return  // already at-or-below target, leave it alone
        }

        // Write on the AU first so the engine's own negotiation
        // honours our preferred size.
        let auStatus = AudioUnitSetProperty(
            outAU,
            AudioUnitPropertyID(kAudioDevicePropertyBufferFrameSize),
            kAudioUnitScope_Global,
            0,
            &target,
            UInt32(MemoryLayout<UInt32>.size))

        // Then write on the device directly to cover the case where
        // the engine isn't yet driving the device.
        let devSetStatus = AudioObjectSetPropertyData(
            deviceID, &currAddr, 0, nil,
            UInt32(MemoryLayout<UInt32>.size), &target)

        if auStatus != noErr && devSetStatus != noErr {
            NSLog("MenuBand: low-latency buffer set to \(target) frames failed (auStatus=\(auStatus), devStatus=\(devSetStatus), current=\(current))")
        } else {
            NSLog("MenuBand: lowered IO buffer to \(target) frames (was \(current))")
        }
    }

    /// The audio side of the keypress→sound budget: the live IO buffer
    /// size + the engine's reported output presentation latency. Logged at
    /// startup and callable from a test/CLI to verify we're near the
    /// hardware floor. (A full keypress→audible measurement needs a
    /// loopback capture; this reports the deterministic output latency.)
    @discardableResult
    func measuredOutputLatency() -> (frames: UInt32, sampleRate: Double,
                                     bufferMs: Double, presentationMs: Double, totalMs: Double) {
        let sr = engine.outputNode.outputFormat(forBus: 0).sampleRate
        let presentation = engine.outputNode.presentationLatency  // seconds
        var frames: UInt32 = 0
        if let outAU = engine.outputNode.audioUnit {
            var dev = AudioDeviceID(0)
            var ds = UInt32(MemoryLayout<AudioDeviceID>.size)
            if AudioUnitGetProperty(outAU, kAudioOutputUnitProperty_CurrentDevice,
                                    kAudioUnitScope_Global, 0, &dev, &ds) == noErr {
                var addr = AudioObjectPropertyAddress(
                    mSelector: kAudioDevicePropertyBufferFrameSize,
                    mScope: kAudioObjectPropertyScopeGlobal,
                    mElement: kAudioObjectPropertyElementMain)
                var f: UInt32 = 0
                var fs = UInt32(MemoryLayout<UInt32>.size)
                if AudioObjectGetPropertyData(dev, &addr, 0, nil, &fs, &f) == noErr { frames = f }
            }
        }
        let bufferMs = sr > 0 ? Double(frames) / sr * 1000.0 : 0
        let presentationMs = presentation * 1000.0
        let totalMs = bufferMs + presentationMs
        NSLog(String(format:
            "MenuBand latency: buffer=%u frames (%.2f ms) @ %.0f Hz · presentation %.2f ms · output ≈ %.2f ms",
            frames, bufferMs, sr, presentationMs, totalMs))
        return (frames, sr, bufferMs, presentationMs, totalMs)
    }

    /// Take exclusive ownership of the engine's current output device.
    /// Hog mode is what lets us push the IO buffer below the shared-
    /// device floor (typically 512 frames). When we own the device,
    /// macOS no longer aggregates other clients' buffer requests, so
    /// our 64-frame target actually takes effect.
    ///
    /// Trade-off: while hogged, Music.app / Safari / system sounds /
    /// other audio apps go silent on this device — they can't share
    /// it with us. We release the moment Menu Band shuts down so the
    /// user's system isn't stranded.
    ///
    /// If another app already hogs the device (rare — usually only
    /// pro audio apps in low-latency sessions do this), we skip
    /// silently and stay on the shared-device floor.
    private func acquireHogModeIfNeeded() {
        guard !hogModeAcquired,
              let outAU = engine.outputNode.audioUnit else { return }
        var deviceID = AudioDeviceID(0)
        var devSize = UInt32(MemoryLayout<AudioDeviceID>.size)
        let devStatus = AudioUnitGetProperty(
            outAU, kAudioOutputUnitProperty_CurrentDevice,
            kAudioUnitScope_Global, 0, &deviceID, &devSize)
        guard devStatus == noErr, deviceID != 0 else { return }

        // Read current hog owner. -1 means no hog.
        var hogAddr = AudioObjectPropertyAddress(
            mSelector: kAudioDevicePropertyHogMode,
            mScope:    kAudioObjectPropertyScopeGlobal,
            mElement:  kAudioObjectPropertyElementMain)
        var currentOwner: pid_t = -1
        var ownerSize = UInt32(MemoryLayout<pid_t>.size)
        let readStatus = AudioObjectGetPropertyData(
            deviceID, &hogAddr, 0, nil, &ownerSize, &currentOwner)
        if readStatus == noErr, currentOwner != -1, currentOwner != getpid() {
            NSLog("MenuBand: hog mode skipped — device already owned by pid \(currentOwner)")
            return
        }
        if readStatus == noErr, currentOwner == getpid() {
            // Already ours from a prior start() — record + done.
            hogModeAcquired = true
            hogModeDeviceID = deviceID
            return
        }

        var us: pid_t = getpid()
        let setStatus = AudioObjectSetPropertyData(
            deviceID, &hogAddr, 0, nil,
            UInt32(MemoryLayout<pid_t>.size), &us)
        if setStatus == noErr {
            hogModeAcquired = true
            hogModeDeviceID = deviceID
            NSLog("MenuBand: acquired hog mode on device \(deviceID) (pid=\(us))")
        } else {
            NSLog("MenuBand: hog mode acquire failed status=\(setStatus)")
        }
    }

    /// Release exclusive ownership so other audio apps can use the
    /// device again. Always called from `stop()` (engine teardown)
    /// and indirectly from `applicationWillTerminate` via
    /// `MenuBandController.shutdown()`. Idempotent.
    private func releaseHogModeIfNeeded() {
        guard hogModeAcquired, hogModeDeviceID != 0 else { return }
        var hogAddr = AudioObjectPropertyAddress(
            mSelector: kAudioDevicePropertyHogMode,
            mScope:    kAudioObjectPropertyScopeGlobal,
            mElement:  kAudioObjectPropertyElementMain)
        var release: pid_t = -1
        let status = AudioObjectSetPropertyData(
            hogModeDeviceID, &hogAddr, 0, nil,
            UInt32(MemoryLayout<pid_t>.size), &release)
        if status == noErr {
            NSLog("MenuBand: released hog mode on device \(hogModeDeviceID)")
        } else {
            NSLog("MenuBand: hog mode release failed status=\(status)")
        }
        hogModeAcquired = false
        hogModeDeviceID = 0
    }

    // MARK: - Audio tap for visualizer

    func setWaveformCaptureEnabled(_ enabled: Bool) {
        engineLock.lock(); defer { engineLock.unlock() }
        guard started else { return }
        waveformCaptureEnabled = enabled
        updateOutputCaptureGate()
        if enabled {
            guard resumeAudioEngineIfNeeded() else {
                waveformCaptureEnabled = false
                updateOutputCaptureGate()
                return
            }
        } else if waveformTapPinReasons.isEmpty {
            scheduleIdleSuspendIfNeeded()
        }
    }

    /// Keep output delivery active for recording, playback, or room audio,
    /// independently of any visible waveform. The taps themselves stay put.
    func addWaveformTapPin(_ reason: String) {
        engineLock.lock(); defer { engineLock.unlock() }
        guard started else { return }
        let wasEmpty = waveformTapPinReasons.isEmpty
        waveformTapPinReasons.insert(reason)
        updateOutputCaptureGate()
        if wasEmpty {
            _ = resumeAudioEngineIfNeeded()
        }
    }

    func removeWaveformTapPin(_ reason: String) {
        engineLock.lock(); defer { engineLock.unlock() }
        waveformTapPinReasons.remove(reason)
        updateOutputCaptureGate()
        if waveformTapPinReasons.isEmpty && !waveformCaptureEnabled {
            scheduleIdleSuspendIfNeeded()
        }
    }

    private func updateOutputCaptureGate() {
        outputCaptureLock.lock()
        outputCaptureActive = waveformCaptureEnabled || !waveformTapPinReasons.isEmpty
        outputCaptureLock.unlock()
    }

    private func shouldDeliverOutputCapture() -> Bool {
        // Never block rendering. A coincident UI change may deliver one
        // extra buffer; recording consumers still apply their own gates.
        guard outputCaptureLock.try() else { return true }
        defer { outputCaptureLock.unlock() }
        return outputCaptureActive
    }

    private func installWaveformTapIfNeeded() {
        guard !waveformTapInstalled else { return }
        let mixer = tapeBus
        // 256 frames ≈ 5.8 ms at 44.1 kHz — small buffer = fresh samples
        // for the visualizer without burning the audio thread.
        mixer.installTap(onBus: 0, bufferSize: 256, format: nil) { [weak self] buffer, _ in
            guard let self else { return }
            if self.audioTelemetry.enabled { self.audioTelemetry.mix.observe(buffer) }
            guard self.shouldDeliverOutputCapture() else { return }
            self.ingestWaveformBuffer(buffer)
        }
        waveformTapInstalled = true
        installStemTapsIfNeeded()
    }

    private func removeWaveformTapIfNeeded() {
        guard waveformTapInstalled else { return }
        tapeBus.removeTap(onBus: 0)
        waveformTapInstalled = false
        removeStemTapsIfNeeded()
    }

    /// Pre-fader taps on the tones + percussion buses — the tape's raw stems.
    private func installStemTapsIfNeeded() {
        guard !stemTapsInstalled else { return }
        tonesBus.installTap(onBus: 0, bufferSize: 256, format: nil) { [weak self] buffer, _ in
            guard let self else { return }
            if self.audioTelemetry.enabled { self.audioTelemetry.tones.observe(buffer) }
            guard self.shouldDeliverOutputCapture() else { return }
            self.onTonesBuffer?(buffer)
        }
        percBus.installTap(onBus: 0, bufferSize: 256, format: nil) { [weak self] buffer, _ in
            guard let self else { return }
            if self.audioTelemetry.enabled { self.audioTelemetry.percussion.observe(buffer) }
            guard self.shouldDeliverOutputCapture() else { return }
            self.onPercussionBuffer?(buffer)
        }
        stemTapsInstalled = true
    }

    private func removeStemTapsIfNeeded() {
        guard stemTapsInstalled else { return }
        tonesBus.removeTap(onBus: 0)
        percBus.removeTap(onBus: 0)
        stemTapsInstalled = false
    }

    private func ingestWaveformBuffer(_ buffer: AVAudioPCMBuffer) {
        // Fork the audio thread buffer to any extra consumers (the
        // tape recorder) BEFORE we lock the visualizer ring. Avoids
        // delivering to consumers AFTER we've returned from this
        // call — that's the whole point of the shared tap.
        if let extra = onWaveformBuffer {
            extra(buffer)
        }
        // (The rewind ring is fed by its own dedicated `limiter` tap — see
        // `start()` — not this mainMixer tap, so the reverse playback isn't
        // recaptured.)
        guard let data = buffer.floatChannelData?[0] else { return }
        let frames = Int(buffer.frameLength)
        waveformLock.lock()
        let ringSize = Self.waveformRingSize
        var idx = waveformWriteIdx
        for i in 0..<frames {
            waveformRing[idx] = data[i]
            idx += 1
            if idx >= ringSize { idx = 0 }
        }
        waveformWriteIdx = idx
        waveformLock.unlock()
    }

    func snapshotWaveform(into dest: inout [Float]) {
        let count = Swift.min(dest.count, Self.waveformRingSize)
        waveformLock.lock()
        let ringSize = Self.waveformRingSize
        var readIdx = (waveformWriteIdx - count + ringSize) % ringSize
        for i in 0..<count {
            dest[i] = waveformRing[readIdx]
            readIdx += 1
            if readIdx >= ringSize { readIdx = 0 }
        }
        waveformLock.unlock()
    }

    // MARK: - Sampler fallback setup

    private func loadDefaultPatches() {
        let url = MenuBandSynth.bankURL
        guard FileManager.default.fileExists(atPath: url.path) else {
            NSLog("MenuBand: gs_instruments.dls not found")
            return
        }
        let melodicMSB: UInt8 = 0x79
        let percussionMSB: UInt8 = 0x78
        do {
            try melodic.loadSoundBankInstrument(at: url, program: 0, bankMSB: melodicMSB, bankLSB: 0)
        } catch {
            NSLog("MenuBand: melodic patch load failed: \(error)")
        }
        do {
            try drums.loadSoundBankInstrument(at: url, program: 0, bankMSB: percussionMSB, bankLSB: 0)
        } catch {
            NSLog("MenuBand: drum kit load failed: \(error)")
        }
    }

    private func primeForLowLatency() {
        let melodicWarmup: [UInt8] = [60, 64, 67, 72]
        let drumWarmup: [UInt8] = [36, 38, 42, 46]
        for n in melodicWarmup {
            melodic.startNote(n, withVelocity: 1, onChannel: 0)
        }
        for n in drumWarmup {
            drums.startNote(n, withVelocity: 1, onChannel: 0)
        }
        DispatchQueue.main.asyncAfter(deadline: .now() + 0.05) { [weak self] in
            guard let self = self else { return }
            for n in melodicWarmup { self.melodic.stopNote(n, onChannel: 0) }
            for n in drumWarmup { self.drums.stopNote(n, onChannel: 0) }
        }
    }

    // MARK: - Public API

    /// Master output gain, 0.0…1.0. Stored on the joined post-FX bus
    /// so every backend scales together. Idempotent — safe to call
    /// before or after `start()`. Clamped to [0, 1].
    func setMasterVolume(_ value: Float) {
        let clamped = max(0, min(1, value))
        masterVolume = clamped
        // outputVolume is realtime-safe — AVAudioEngine ramps it to
        // the new target rather than snapping, so dragging the slider
        // doesn't click.
        postFxMixer.outputVolume = clamped
    }

    /// Independent percussion trim before the joined master bus. Lives on
    /// `percFader`, AFTER the raw stem tap, so the tape's percussion stem
    /// is unity while the mix follows the slider.
    func setPercussionVolume(_ value: Float) {
        percFader.outputVolume = max(0, min(1, value))
    }

    /// Tones trim (every instrument) — same pre-tap/post-fader split.
    func setTonesVolume(_ value: Float) {
        tonesFader.outputVolume = max(0, min(1, value))
    }

    /// Reserve headroom before dry/wet summing and compression, independently
    /// of the user's tones trim and the percussion sidechain. Mixer parameter
    /// ramps smooth attenuation; the model supplies a slower gain recovery.
    private func updateMelodicHeadroom() {
        performance.perform { [weak self] in
            guard let self, self.started else { return }
            self.preLimiterMixer.outputVolume = self.melodicHeadroom.nextGain(at: CACurrentMediaTime())
            guard self.melodicHeadroomTimer == nil else { return }
            let timer = DispatchSource.makeTimerSource(queue: self.performance.queue)
            timer.schedule(deadline: .now(), repeating: 1.0 / 120, leeway: .milliseconds(1))
            timer.setEventHandler { [weak self] in
                guard let self else { return }
                self.preLimiterMixer.outputVolume = self.melodicHeadroom.nextGain(at: CACurrentMediaTime())
                if !self.started || self.melodicHeadroom.isIdle {
                    self.melodicHeadroomTimer?.cancel()
                    self.melodicHeadroomTimer = nil
                }
            }
            self.melodicHeadroomTimer = timer
            timer.resume()
        }
    }

    /// The monitor is audible only while Menu Band has performance focus:
    /// defocus (Esc) mutes it, the Command gesture / focus shortcut brings it
    /// back. The graph stays wired and the tape keeps its dry stem.
    private var monitorFocusMuted = false   // audible at launch; Esc (defocus) mutes, focus unmutes
    func setMonitorFocusMute(_ muted: Bool) {
        monitorFocusMuted = muted
        inputMonitor.setEnabled(inputMonitoringWanted && !muted)
        NSLog("MenuBand monitor: focus \(muted ? "lost → muted" : "gained → audible") (wanted=\(inputMonitoringWanted) attached=\(inputMonitor.isAttached))")
    }

    /// Mic monitor gain, 0…2 (unity = 1). Only what the duplex monitor
    /// feeds into the mix; the tape's voice stem stays the dry input.
    func setMonitorGain(_ value: Float) {
        inputMonitor.setGain(max(0, min(2, value)))
    }

    /// Fast musical sidechain on the melodic bus. Kick-like events make the
    /// deepest pocket; brighter percussion makes a lighter one. A held
    /// chord makes the pocket shallower, not deeper: someone blasting
    /// chords over kicks wants the chords to stay the loud thing, and the
    /// kick already has its own level to cut through with. Four or more
    /// notes take a third off the dip.
    private func triggerMelodicDuck(depth: Float, velocity: UInt8,
                                    hold: TimeInterval,
                                    floor: Float = 0.48) {
        let velocityScale = Float(velocity) / 127
        let polyphony = max(0, activeNotes.read().count - 1)
        let chordRelief = 1 - min(Float(0.33), Float(polyphony) * 0.11)
        let scaledDepth = depth * (0.55 + 0.45 * velocityScale) * chordRelief
        let target = max(floor, 1 - scaledDepth)
        let apply = { [weak self] in
            guard let self else { return }
            self.melodicDuckTarget = min(self.melodicDuckTarget, target)
            self.melodicDuckHoldUntil = max(
                self.melodicDuckHoldUntil, CACurrentMediaTime() + hold
            )
            // Drop the gain NOW, not on the next timer tick. Waiting for the
            // 120 Hz timer plus its three-tick attack left the first 15–30 ms
            // after a hit at full level — exactly the attack of a note struck
            // in the same instant (a hammer re-strike on the kick), so that
            // note sounded unducked. The mixer ramps the parameter over a
            // render cycle, so a snap here does not click.
            if target < self.melodicDuckGain {
                self.melodicDuckGain = target
                self.melodicDuckMixer.outputVolume = target
            }
            self.startMelodicDuckTimerIfNeeded()
        }
        performance.perform(apply)
    }

    /// The keyboard kit's sidechain. The melodic bus (and the air, which
    /// rides it) pumps under the drums the way a sidechained pad does, but
    /// audibly: a kick pockets the voices about 4.5 dB at ordinary
    /// velocity and never past 5, back to full within ~150 ms. Brighter
    /// percussion makes a shallower dip. The old floors (0.10 for a kick,
    /// 20 dB down) buried the voices under any steady pattern, and 3 dB
    /// was too polite to hear; this is the pump you notice without the
    /// chords stopping being the music. The air bed also takes its own cut
    /// so it breathes against the hits.
    private func sidechainDuck(drum: MenuBandPercussion.Drum, velocity: UInt8) {
        let depth: Float, hold: TimeInterval, floor: Float
        switch drum {
        case .kick: depth = 0.46; hold = 0.08; floor = 0.56
        case .snare, .clap: depth = 0.32; hold = 0.06; floor = 0.68
        case .snap, .cowbell, .block, .tambo: depth = 0.18; hold = 0.05; floor = 0.80
        default: depth = 0.10; hold = 0.04; floor = 0.88
        }
        triggerMelodicDuck(depth: depth, velocity: velocity, hold: hold, floor: floor)
        airVoice.cut(depth * 0.9 * (0.6 + 0.4 * Float(velocity) / 127))
    }

    /// The TrackDrum skin's sidechain, zone for zone the same weight as
    /// the keyboard kit's so a pad kick and a key kick pocket alike.
    private func sidechainDuck(zone: MenuBandPercussion.DrumSkinZone, velocity: UInt8) {
        let depth: Float, hold: TimeInterval, floor: Float
        switch zone {
        case .kick: depth = 0.46; hold = 0.08; floor = 0.56
        case .tom: depth = 0.32; hold = 0.06; floor = 0.68
        case .snare: depth = 0.28; hold = 0.06; floor = 0.70
        default: depth = 0.10; hold = 0.04; floor = 0.88
        }
        triggerMelodicDuck(depth: depth, velocity: velocity, hold: hold, floor: floor)
        airVoice.cut(depth * 0.9 * (0.6 + 0.4 * Float(velocity) / 127))
    }

    /// Seconds for the duck to climb the full way from silence back to
    /// unity once the hold lapses. A kick pocket (~0.58) clears in about
    /// 65 ms, a hat pocket (~0.9) in 15 ms, so with the 80 ms kick hold the
    /// voices are back at full level ~145 ms after the hit — a pump that
    /// snaps back inside a sixteenth at 120 BPM, not a swell.
    private static let melodicDuckReleaseSeconds: Float = 0.15

    private func startMelodicDuckTimerIfNeeded() {
        guard melodicDuckTimer == nil else { return }
        let tick: TimeInterval = 1.0 / 120.0
        let timer = DispatchSource.makeTimerSource(queue: performance.queue)
        timer.schedule(deadline: .now() + tick, repeating: tick, leeway: .milliseconds(1))
        timer.setEventHandler { [weak self] in
            guard let self else { return }
            let held = CACurrentMediaTime() < self.melodicDuckHoldUntil
            if !held { self.melodicDuckTarget = 1 }
            let target: Float = held ? self.melodicDuckTarget : 1
            if target < self.melodicDuckGain {
                // Near-instant attack: within ~3 ticks of the hit.
                self.melodicDuckGain += (target - self.melodicDuckGain) * 0.48
            } else {
                // Release as a straight ramp that actually arrives. The old
                // one-pole recovery (5.5 %/tick) crawled through its last
                // few dB for most of a second, so any steady drum pattern
                // retriggered before it got home and the voices sat
                // permanently a few dB under — pumping, but never unity.
                let step = Float(tick) / Self.melodicDuckReleaseSeconds
                self.melodicDuckGain = min(target, self.melodicDuckGain + step)
            }
            self.melodicDuckMixer.outputVolume = self.melodicDuckGain
            if !held, self.melodicDuckGain >= 1 {
                self.melodicDuckGain = 1
                self.melodicDuckTarget = 1
                self.melodicDuckMixer.outputVolume = 1
                self.melodicDuckTimer?.cancel()
                self.melodicDuckTimer = nil
            }
        }
        melodicDuckTimer = timer
        timer.resume()
    }

    /// Read the current master volume (last persisted or set value).
    var currentMasterVolume: Float { masterVolume }

    /// Switch the current melodic program. Instant when MIDISynth is ready
    /// (sub-millisecond MIDI Program Change); blocks ~100 ms otherwise
    /// (sampler bank reload).
    func setMelodicProgram(_ program: UInt8) {
        currentMelodicProgram = program
        // Keep the AC GM node's program in sync so a note-on routed there
        // synthesizes the selected instrument. (Sounding voices keep their
        // own; this only affects future note-ons.)
        if gmSynthEnabled { gmSynth.setProgram(program) }
        // Leaving GarageBand mode: route melodic through MIDISynth/sampler
        // again. Reload the GM bank into `melodic` since the GB patch
        // load replaced its instrument data.
        usingGarageBandPatch = false
        // Picking any GM voice exits radio mode. Goes silent immediately
        // (master gate closed) but keeps the stream warm for the linger
        // window so a quick flip back avoids a reconnect.
        if usingRadioBackend {
            leaveRadioWithLinger()
        }
        // Same exit story for the sample backend — picking a GM voice
        // means "the voice picker takes over again."
        if usingSampleBackend {
            leaveSampleBackend()
        }
        // And for the Fluoddity ecosystem voice.
        if usingFluoddityVoice {
            setFluoddityVoice(false)
        }
        // And the AC grand piano.
        if usingACPianoVoice {
            setACPianoVoice(false)
        }
        if usingWhistleVoice {
            setWhistleVoice(false)
        }
        if usingCompositeVoice {
            setCompositeVoice(false)
        }
        if midiSynthReady, let au = midiSynth?.audioUnit {
            selectMelodicProgram(au, program: program)
            updateSamplerRoutingForActiveBackend()
            return
        }
        guard started else { return }
        connectMelodicSamplerIfNeeded()
        let url = MenuBandSynth.bankURL
        guard FileManager.default.fileExists(atPath: url.path) else { return }
        try? melodic.loadSoundBankInstrument(at: url, program: program, bankMSB: 0x79, bankLSB: 0)
    }

    // MARK: - GarageBand patch backend

    /// True while a GarageBand `.exs` patch is loaded into `melodic`. In
    /// that mode all melodic noteOn/Off route through the sampler instead
    /// of MIDISynth, even when MIDISynth is otherwise ready. Drum kit
    /// (channel 9) still uses MIDISynth so percussion keys stay GM.
    private(set) var usingGarageBandPatch: Bool = false

    /// Load a GarageBand `.exs` patch as the active melodic instrument.
    /// `loadInstrument(at:)` is synchronous on the calling thread but
    /// fast (typical 2–20 ms in our benchmark across the loadable patch
    /// set) so we don't bother with a delayed-playback dance.
    @discardableResult
    func setGarageBandPatch(at url: URL) -> Bool {
        guard started else { return false }
        do {
            try melodic.loadInstrument(at: url)
            usingGarageBandPatch = true
            // GB and radio are mutually exclusive — the GB sampler eats
            // the melodic note path that radio would otherwise take.
            if usingRadioBackend {
                leaveRadioWithLinger()
            }
            if usingSampleBackend {
                leaveSampleBackend()
            }
            updateSamplerRoutingForActiveBackend()
            return true
        } catch {
            NSLog("MenuBand: failed to load GB patch \(url.lastPathComponent): \(error)")
            return false
        }
    }

    // MARK: - KPBJ radio backend

    // MARK: CDJ Radio deck

    /// Start an internet-radio station as a continuous CDJ deck. This is
    /// independent from `usingRadioBackend`, the retired key-pitched mode,
    /// so piano notes continue using their selected instrument.
    func startCDJRadio(station: RadioStation) {
        guard started else { return }
        _ = resumeAudioEngineIfNeeded()
        spotifyDeck.stop()
        radio.setStation(station)
        radio.setOutputEnabled(true)
        radio.startStreaming()
    }

    func stopCDJInternetRadio() {
        radio.setOutputEnabled(false)
        radio.stopStreaming()
    }

    func startCDJSpotify(processID: pid_t,
                         onError: @escaping (String) -> Void) {
        guard started else { return }
        _ = resumeAudioEngineIfNeeded()
        radio.setOutputEnabled(false)
        radio.stopStreaming()
        spotifyDeck.onError = onError
        spotifyDeck.start(processID: processID)
    }

    func stopCDJSpotify() { spotifyDeck.stop() }
    func silenceCDJSpotify() { spotifyDeck.setOutputEnabled(false) }

    /// Lift the live deck off the bus and put the gesture grain voice on its
    /// rolling audio. Returns false until enough current-CD audio exists.
    @discardableResult
    func beginCDJScratch(source: CDJRadioSource) -> Bool {
        let audio: AVAudioPCMBuffer?
        switch source {
        case .station:
            audio = radio.copyRecentAudio(seconds: 8)
        case .spotify:
            audio = spotifyDeck.copyRecentAudio(seconds: 8)
        }
        guard cdjScratch.begin(with: audio) else { return false }
        switch source {
        case .station:
            radio.setOutputEnabled(false)
        case .spotify:
            spotifyDeck.setOutputEnabled(false)
        }
        return true
    }

    func scratchCDJ(deltaPoints: Double, velocity: Double) {
        cdjScratch.scrub(deltaPoints: deltaPoints, velocity: velocity)
    }

    /// Drop the scratch grain, restore the live edge, and explicitly return
    /// every rate control to unity. This is the platter's mouse-up snap.
    func endCDJScratch(source: CDJRadioSource) {
        cdjScratch.end()
        switch source {
        case .station:
            radio.setOutputEnabled(true)
        case .spotify:
            spotifyDeck.resumeLiveOutput()
        }
    }

    /// Seconds of deck audio buffered for the given CDJ source — the
    /// panel's buffer meter reads this at refresh time.
    func cdjBufferedSeconds(source: CDJRadioSource) -> Double {
        switch source {
        case .station: return radio.bufferedSeconds
        case .spotify: return spotifyDeck.bufferedSeconds
        }
    }

    /// Copy a short rolling slice into the global Piano Sampler. The caller
    /// switches the piano backend only after a successful import.
    @discardableResult
    func sampleCDJRadioToPiano(
        source: CDJRadioSource, seconds: Double = 2.5
    ) -> Bool {
        let audio: AVAudioPCMBuffer?
        switch source {
        case .station:
            audio = radio.copyRecentAudio(seconds: seconds)
        case .spotify:
            audio = spotifyDeck.copyRecentAudio(seconds: seconds)
        }
        guard let audio else { return false }
        return sampleVoice.loadRecording(from: audio)
    }

    /// True while the live KPBJ stream is the active melodic source.
    /// Drum keys (channel 9) still go to GM — drums never go through
    /// the radio path.
    private(set) var usingRadioBackend: Bool = false

    /// Shared "leaving radio mode" helper used by setRadioBackend(false)
    /// and any other path that picks a non-radio voice. Closes the master
    /// gate immediately so the user hears silence the instant they pick
    /// a GM/GB voice, but keeps the AVPlayer streaming for the linger
    /// window so a quick flip back is instant (no reconnect).
    private func leaveRadioWithLinger() {
        usingRadioBackend = false
        radio.setOutputEnabled(false)
        radio.panic()
        radioLingerWorkItem?.cancel()
        let work = DispatchWorkItem { [weak self] in
            self?.radio.stopStreaming()
        }
        radioLingerWorkItem = work
        DispatchQueue.main.asyncAfter(deadline: .now() + radioLingerSeconds,
                                      execute: work)
    }

    /// Pending radio teardown. We keep the AVPlayer streaming for ~15 s
    /// after leaving voice −1 so toggling back in is instant — no
    /// reconnect, no buffer rewarm. Coming back within the window cancels
    /// this and reopens the master gate.
    private var radioLingerWorkItem: DispatchWorkItem?
    private let radioLingerSeconds: TimeInterval = 15.0

    /// Compatibility shim for older controller builds. Radio is now a
    /// continuous CDJ deck and never becomes the melodic key backend.
    func setRadioBackend(_ enabled: Bool) {
        if enabled {
            if started {
                _ = resumeAudioEngineIfNeeded()
                radio.setOutputEnabled(true)
                radio.startStreaming()
            }
        } else {
            radio.setOutputEnabled(false)
            radio.stopStreaming()
        }
    }

    /// Retune the radio backend to a different station. Safe to call while
    /// the radio is active (it reconnects) or inactive (takes effect when
    /// next enabled).
    func setRadioStation(_ station: RadioStation) {
        radio.setStation(station)
    }

    // MARK: - Third-party AU instrument backend

    /// Install (or clear) a third-party AU as the active melodic instrument.
    /// Pass `nil` to unload. The plugin sits on the same `preLimiterMixer`
    /// bus as every other backend, so master limiter + waveform tap apply.
    /// Mutually exclusive with radio/sample/GB — picking a plugin exits
    /// those, identical to `setMelodicProgram`'s mutex semantics.
    func setPluginInstrument(_ avUnit: AVAudioUnit?) {
        // Tear down any previously-loaded plugin first.
        if let prev = pluginUnit {
            if pluginConnected {
                engine.disconnectNodeOutput(prev)
                pluginConnected = false
            }
            engine.detach(prev)
            pluginUnit = nil
        }

        guard let avUnit = avUnit else {
            usingPluginInstrument = false
            updateSamplerRoutingForActiveBackend()
            return
        }

        // Same exit dance as setMelodicProgram — these backends share the
        // melodic note path with the plugin.
        usingGarageBandPatch = false
        if usingRadioBackend { leaveRadioWithLinger() }
        if usingSampleBackend { leaveSampleBackend() }

        engine.attach(avUnit)
        engine.connect(avUnit, to: tonesBus, format: nil)
        pluginConnected = true
        pluginUnit = avUnit
        usingPluginInstrument = true
        announceBendRange(avUnit.audioUnit)
        // Drop the sampler off the bus while the plugin is the melodic
        // voice — drums (ch 9) still need their sampler/MIDISynth path.
        disconnectMelodicSamplerIfNeeded()
        if started {
            _ = resumeAudioEngineIfNeeded()
        }
    }

    /// Live AU handle so callers (e.g. the picker) can request its UI
    /// view controller via `auAudioUnit.requestViewController`.
    var pluginInstrument: AVAudioUnit? { pluginUnit }

    // MARK: - Sample voice recording control

    /// Begin recording into the sample voice's buffer. Wakes the audio
    /// engine first if it was suspended for idle, since the input-node
    /// tap won't deliver frames against a paused graph.
    func startSampleRecording(chromatic: Bool = false) { startSampleRecording(forKey: nil, chromatic: chromatic) }

    /// Start recording. `forKey` non-nil commits into that key's per-key slot
    /// (the ~+key gesture); nil records the global sample (the ` gesture).
    /// `chromatic` picks the global-sample playback mode: false = normal
    /// (C4 = raw), true = chromatic (pitch-corrected via detected fundamental).
    func startSampleRecording(forKey midi: UInt8?, chromatic: Bool = false) {
        guard started else { return }
        NSLog("MenuBand SampleVoice: synth startSampleRecording forKey=\(midi.map(String.init) ?? "global") chromatic=\(chromatic) (playbackEngineRunning=\(engine.isRunning))")
        _ = resumeAudioEngineIfNeeded()
        sampleRecordingActive = true
        sampleVoice.chromaticSample = chromatic
        sampleVoice.setOutputEnabled(false)
        sampleVoice.panic()
        sampleVoice.startRecording(forKey: midi)
    }

    /// Clear all per-key custom samples (the ` "Home" gesture).
    func clearPerKeySamples() { sampleVoice.clearPerKeySamples() }

    /// Stop recording. Returns true iff a usable buffer (≥100 ms) was
    /// captured; the caller flips the active backend to `.sample` only
    /// in that case.
    @discardableResult
    func stopSampleRecording() -> Bool {
        NSLog("MenuBand SampleVoice: synth stopSampleRecording")
        let ok = sampleVoice.stopRecording()
        sampleRecordingActive = false
        onSampleLevel?(0)
        if usingSampleBackend {
            sampleVoice.setOutputEnabled(true)
        }
        NSLog("MenuBand SampleVoice: synth stopSampleRecording result usable=\(ok)")
        scheduleIdleSuspendIfNeeded()
        return ok
    }

    /// Public read of the underlying sample voice's recording flag —
    /// used by the AppDelegate to drive the menubar icon's red
    /// "recording" tint.
    var sampleRecording: Bool { sampleRecordingActive || sampleVoice.isRecording }

    /// Forwarded RMS callback. Set by the AppDelegate so the menubar
    /// VU meter can pulse with the user's voice during recording. The
    /// underlying tap fires this on the main queue (see
    /// `MenuBandSampleVoice.ingestInput`).
    var onSampleLevel: ((Float) -> Void)? {
        get { sampleVoice.onLevel }
        set { sampleVoice.onLevel = newValue }
    }

    // MARK: - Sample voice backend

    /// True while microphone-recorded samples are the active melodic
    /// source. Drum keys (channel 9) still go to GM, identical to the
    /// radio-backend path.
    private(set) var usingSampleBackend: Bool = false

    /// True after the microphone sampler has captured a playable buffer.
    var hasSampleRecording: Bool { sampleVoice.hasRecording }

    /// Leave the sample backend, restoring whichever GM/sampler voice
    /// was last selected. Mirrors `leaveRadioWithLinger` minus the
    /// linger window — there's no expensive resource (network stream)
    /// to keep warm here, so we just close the gate and let the GM
    /// path take over.
    private func leaveSampleBackend() {
        guard usingSampleBackend else { return }
        usingSampleBackend = false
        sampleVoice.setOutputEnabled(false)
        sampleVoice.panic()
    }

    /// Switch the active melodic source between the local synth and
    /// the user-recorded sample voice. Enabling silences any in-flight
    /// MIDISynth / sampler notes so we don't double-trigger; disabling
    /// closes the master gate immediately.
    func setSampleBackend(_ enabled: Bool) {
        if enabled {
            usingSampleBackend = true
            usingGarageBandPatch = false
            // Sample + radio are mutually exclusive — same melodic
            // note path.
            if usingRadioBackend {
                leaveRadioWithLinger()
            }
            for unit in [melodic, drums] {
                stopAllSamplerNotes(unit)
            }
            if midiSynthReady, let au = midiSynth?.audioUnit {
                for ch: UInt8 in 0..<16 {
                    sendMIDIEvent(au, status: 0xB0 | ch, data1: 123, data2: 0)
                }
            }
            if started {
                _ = resumeAudioEngineIfNeeded()
                sampleVoice.setOutputEnabled(true)
            }
        } else {
            leaveSampleBackend()
        }
    }

    func stop() {
        engineLock.lock(); defer { engineLock.unlock() }
        bindingAuditTimer?.cancel()
        bindingAuditTimer = nil
        interfaceFaultTimer?.cancel()
        interfaceFaultTimer = nil
        ambientAir.onActiveChange = nil
        ambientAir.setLevel(0)
        // The microphone uses SampleVoice's separate input-only engine, so it
        // must be torn down even if the synth output engine never started or
        // has already stopped. This is synchronous: application termination
        // returns only after CoreAudio input ownership has been released.
        sampleVoice.shutdown()
        // Below 64 frames, hand the interface back at a comfortable size
        // before any stream closes: quitting at 32/16 left the Scarlett
        // wedged (every later open blocked) until a replug.
        if Self.monitorIOBufferFrames < 64 { forceIOBufferFrames(512) }
        // The monitor's own AUHAL input runs independently of the engine,
        // so close it FIRST and unconditionally: when the engine had been
        // parked by the idle suspend, the `started` guard below skipped
        // this and the process exited with the Scarlett input still open —
        // the interface then wedged for every client until a replug.
        removeDuplexMicTapIfNeeded()
        if inputMonitor.isAttached {
            inputMonitor.detach(from: engine)
            NSLog("MenuBand: monitor input closed at shutdown")
        }
        guard started else { return }
        if let obs = configChangeObserver {
            NotificationCenter.default.removeObserver(obs)
            configChangeObserver = nil
        }
        idleSuspendWorkItem?.cancel()
        idleSuspendWorkItem = nil
        // Release the device BEFORE stopping the engine so other apps
        // see the unhog event before they try to recover. Stopping the
        // engine first would leave a brief window where the device is
        // ours-but-idle, and Music.app etc. tend to give up retrying.
        releaseHogModeIfNeeded()
        engine.stop()
        audioTelemetry.stop()
        removeWaveformTapIfNeeded()
        melodicHeadroomTimer?.cancel()
        melodicHeadroomTimer = nil
        melodicDuckTimer?.cancel()
        melodicDuckTimer = nil
        melodicHeadroom.reset()
        preLimiterMixer.outputVolume = 1
        // Unwire the duplex input before the engine goes away so the private
        // aggregate is torn down deliberately, not by process exit — a
        // dangling input registration wedges the Scarlett for every client.
        NSLog("MenuBand: audio engine stopped — interface released")
        started = false
        midiSynthReady = false
        waveformCaptureEnabled = false
        activeNotes.update { $0.removeAll() }
    }

    /// Send a CC#10 (pan) message on the given channel. Only takes
    /// effect when the MIDISynth backend is the audible path —
    /// AVAudioUnitSampler's pan is per-unit, not per-channel, so we
    /// no-op the sampler fallback rather than yanking the entire
    /// melodic mix.
    func setPan(_ pan: UInt8, channel: UInt8 = 0) {
        // Mirror the pan into per-channel state regardless of the audible path,
        // so the tape's note hook can stamp CC10 onto captured MIDI note-ons.
        channelPanState.update { $0[Int(channel & 0x0F)] = pan & 0x7F }
        acPiano.setPan(pan, channel: channel)
        whistle.setPan(pan, channel: channel)
        composite.setPan(pan, channel: channel)
        guard started, midiSynthReady, let au = midiSynth?.audioUnit else { return }
        sendMIDIEvent(au, status: 0xB0 | (channel & 0x0F),
                      data1: 10, data2: pan & 0x7F)
    }

    /// Fire a right-hand-split drum. `pan` is the 0–127 CC10 convention the
    /// keyboard uses (64 = center); converted to the −1…1 the percussion
    /// node wants.
    /// Fires on every drum hit — keys, keycaps, the trackpad membrane, cues
    /// — with (drum, velocity, pan 0–127). The jam wall and the desktop beat
    /// bus ride this. Called on whichever thread struck the drum.
    var onPercussionHit: ((MenuBandPercussion.Drum, UInt8, UInt8) -> Void)?

    func playPercussion(_ drum: MenuBandPercussion.Drum, velocity: UInt8, pan: UInt8) {
        guard started else { return }
        audioTelemetry.trigger(percussion: true)
        onPercussionHit?(drum, velocity, pan)
        // Drums don't register in `activeNotes`, so the idle-suspend logic
        // would otherwise leave the engine paused and the hit silent. Wake
        // it (and cancel any pending suspend) before staging the voices.
        _ = resumeAudioEngineIfNeeded()
        // Percussion prints to the same tape as melodic notes (it joins the
        // pre-limiter sum), so it re-syncs the reverse clock the same way —
        // a Space press after drumming dives into the drums just played,
        // not whatever tape an older session anchored.
        rewindVoice.resetReverseAnchor()
        let p = max(-1.0, min(1.0, (Double(pan) - 64.0) / 63.0))
        let depth: Float
        let hold: TimeInterval
        switch drum {
        case .kick: depth = 0.34; hold = 0.08
        case .snare, .clap: depth = 0.22; hold = 0.06
        case .snap, .cowbell, .block: depth = 0.12; hold = 0.05
        default: depth = 0.07; hold = 0.040
        }
        triggerMelodicDuck(depth: depth, velocity: velocity, hold: hold)
        percussion.play(drum, velocity: velocity, pan: p)
        performance.markInputSubmitted()
        // Keep the engine awake long enough for the drum tail to ring out,
        // since `activeNotes` stays empty. Re-arm the idle suspend timer so
        // it can't fire mid-tail.
        if !keepEngineWarm { scheduleIdleSuspendAfterPercussion() }
    }

    /// A rising, suction-like bass-drum envelope for the trackpad's
    /// two-finger upper-half gesture.
    func playReverseKick(velocity: UInt8, pan: UInt8) {
        guard started else { return }
        audioTelemetry.trigger(percussion: true)
        onPercussionHit?(.kick, velocity, pan)
        _ = resumeAudioEngineIfNeeded()
        rewindVoice.resetReverseAnchor()
        let p = max(-1.0, min(1.0, (Double(pan) - 64.0) / 63.0))
        triggerMelodicDuck(depth: 0.30, velocity: velocity, hold: 0.10)
        percussion.playReverseKick(velocity: velocity, pan: p)
        if !keepEngineWarm { scheduleIdleSuspendAfterPercussion() }
    }

    /// Key and trackpad strikes alike pump the melodic bus by zone (see
    /// `sidechainDuck`), so a finger on the kick ducks the notes as hard as
    /// the keyboard kit's kick does.
    func playDrumSkin(strike: CGPoint, anchors: [CGPoint], velocity: UInt8) {
        guard started else { return }
        audioTelemetry.trigger(percussion: true)
        _ = resumeAudioEngineIfNeeded()
        rewindVoice.resetReverseAnchor()
        let zone = MenuBandPercussion.drumSkinZone(at: strike)
        // The membrane's five zones, on the kit's twelve pads.
        let pad: MenuBandPercussion.Drum
        switch zone {
        case .kick: pad = .kick
        case .tom: pad = .block
        case .snare: pad = .snare
        case .hat: pad = .hatClosed
        case .click: pad = .snap
        }
        onPercussionHit?(pad, velocity, UInt8(max(0, min(127, Int(strike.x * 127)))))
        sidechainDuck(zone: zone, velocity: velocity)
        percussion.playDrumSkin(strike: strike, anchors: anchors, velocity: velocity)
        if !keepEngineWarm { scheduleIdleSuspendAfterPercussion() }
    }

    func playSynthSurface(strike: CGPoint, anchors: [CGPoint], velocity: UInt8) {
        guard started else { return }
        audioTelemetry.trigger(percussion: true)
        _ = resumeAudioEngineIfNeeded()
        rewindVoice.resetReverseAnchor()
        let zone = MenuBandPercussion.drumSkinZone(at: strike)
        triggerMelodicDuck(depth: zone == .kick ? 0.30 : 0.12,
                           velocity: velocity, hold: 0.07)
        percussion.playSynthSurface(strike: strike, anchors: anchors, velocity: velocity)
        if !keepEngineWarm { scheduleIdleSuspendAfterPercussion() }
    }

    func playSurfaceLift(at point: CGPoint, anchors: [CGPoint],
                         velocity: UInt8, synthetic: Bool) {
        guard started else { return }
        audioTelemetry.trigger(percussion: true)
        _ = resumeAudioEngineIfNeeded()
        rewindVoice.resetReverseAnchor()
        triggerMelodicDuck(depth: 0.10, velocity: velocity, hold: 0.04)
        percussion.playSurfaceLift(at: point, anchors: anchors,
                                   velocity: velocity, synthetic: synthetic)
        if !keepEngineWarm { scheduleIdleSuspendAfterPercussion() }
    }

    func setDrumSkinScratch(at point: CGPoint, speed: Double,
                            anchors: [CGPoint] = [],
                            direction: CGVector = .zero,
                            surfaceEnergy: Double = 0,
                            synthetic: Bool = false) {
        guard started else { return }
        percussion.setDrumSkinScratch(at: point, speed: speed,
                                      anchors: anchors,
                                      direction: direction,
                                      surfaceEnergy: surfaceEnergy,
                                      synthetic: synthetic)
    }

    func stopDrumSkinScratch() {
        percussion.stopDrumSkinScratch()
    }

    /// Key-down for a split drum. Returns a group token the caller passes to
    /// `percussionNoteOff` on key-up (hi-hat foot-pedal down/up sounds).
    @discardableResult
    func percussionNoteOn(_ drum: MenuBandPercussion.Drum, velocity: UInt8, pan: UInt8,
                          accent: Bool = false) -> UInt64 {
        guard started else { return 0 }
        audioTelemetry.trigger(percussion: true)
        // Warm path (split armed): the engine is already running and won't
        // idle-suspend, so skip the resume lock AND the idle reschedule —
        // the only work on a hit is staging the voices. Cold path keeps the
        // safety net for cues fired while the split is off.
        if keepEngineWarm {
            if !engine.isRunning { _ = resumeAudioEngineIfNeeded() }
        } else {
            _ = resumeAudioEngineIfNeeded()
        }
        let p = max(-1.0, min(1.0, (Double(pan) - 64.0) / 63.0))
        onPercussionHit?(drum, velocity, pan)
        // Key and keycap drums sidechain the voices: the hand on the drum
        // half pumps the hand on the notes.
        sidechainDuck(drum: drum, velocity: velocity)
        let g = percussion.noteOn(drum, velocity: velocity, pan: p, accent: accent)
        if g != 0 { performance.markInputSubmitted() }
        // Roomward: a TrackDrum hit flashes its own pars (no-op without a
        // widget) — routed apart from the keys, see DMXOut.fixtures.
        DMXOut.shared.drum(drum, velocity: Int(velocity))
        if !keepEngineWarm { scheduleIdleSuspendAfterPercussion() }
        return g
    }

    /// Most recent percussion trigger→render handoff (ms) — the drum-
    /// specific latency, ≤ one IO buffer.
    func percussionTriggerHandoffMs() -> Double { percussion.triggerHandoffMs() }

    /// Mark the raw MultitouchSupport callback that produced the next staged
    /// percussion voice, preserving the complete input→render measurement.
    func markTrackpadInput(at callbackTime: Double) {
        percussion.markTrackpadInput(at: callbackTime)
    }

    func trackpadInputToRenderMs() -> Double {
        percussion.trackpadInputToRenderMs()
    }

    func percussionVoicePressure() -> MenuBandPercussion.VoicePressure {
        percussion.voicePressure()
    }

    /// Key-up for a split drum — damps held voices (open hat) and fires the
    /// release burst (closed hat). Harmless for one-shot drums.
    func percussionNoteOff(_ group: UInt64) {
        guard started, group != 0 else { return }
        percussion.noteOff(group)
        if !keepEngineWarm { scheduleIdleSuspendAfterPercussion() }
    }

    /// Live per-pitch-class drum hit pulses, for the menubar key vibe.
    func percussionPulses() -> [MenuBandPercussion.DrumPulse] {
        percussion.pulseSnapshot()
    }

    /// Re-arm the hidden-idle suspend after a drum hit so the engine stays
    /// up through the tail (crashes ring ~1.4 s) instead of pausing the
    /// instant the staging call returns.
    private func scheduleIdleSuspendAfterPercussion() {
        idleSuspendWorkItem?.cancel()
        let workItem = DispatchWorkItem { [weak self] in
            self?.suspendAudioEngineForHiddenIdleIfNeeded()
        }
        idleSuspendWorkItem = workItem
        performance.queue.asyncAfter(deadline: .now() + max(idleSuspendDelay, 2.0),
                                      execute: workItem)
    }

    /// Fires on every note-on/off (note, velocity, on, channel, pan) — the tape
    /// subscribes to capture a MIDI performance (incl. CC10 pan) alongside the
    /// audio. `pan` is the channel's current CC10 value (64 = center).
    var onNoteEvent: ((UInt8, UInt8, Bool, UInt8, UInt8) -> Void)?

    /// Per-channel CC10 pan (0–127, 64 = center), mirrored from `setPan` so the
    /// note hook can stamp each note-on with the pan it was played at.
    private let channelPanState = PerformanceSnapshot([UInt8](repeating: 64, count: 16))
    var channelPan: [UInt8] { channelPanState.read() }

    func noteOn(_ midi: UInt8, velocity: UInt8 = 100, channel: UInt8 = 0) {
        guard started else { return }
        guard resumeAudioEngineIfNeeded() else { return }
        defer { performance.markInputSubmitted() }
        audioTelemetry.trigger(percussion: channel == 9)
        onNoteEvent?(midi, velocity, true, channel, channelPan[Int(channel & 0x0F)])
        // Roomward: every sounding note also pulses the DMX fixture (no-op
        // without a widget). Hooked here, past the guards, so the light
        // mirrors exactly what the audio does — live keys and .mbscore alike.
        DMXOut.shared.noteOn(midi: Int(midi), velocity: Int(velocity))
        // A fresh note re-syncs the spacebar reverse clock with the record
        // head: the next Space press rewinds from the new "now" (including
        // this note) instead of resuming the previous session's cursor.
        rewindVoice.resetReverseAnchor()
        // Self-heal after a device switch: reload the soundbank before the
        // first note so it can't sound as the default sine.
        reassertMIDISynthBankIfDirty()
        activeNotes.update { $0.insert(noteKey(midi, channel: channel)) }
        melodicHeadroom.noteOn(midi, velocity: velocity, channel: channel, at: CACurrentMediaTime())
        updateMelodicHeadroom()
        // A struck note puffs more air into the held bed (no-op when the
        // air isn't sounding), so the weather answers the playing.
        if channel != 9 { airVoice.gust(Float(velocity) / 127) }
        // Plugin instrument wins on melodic — picked deliberately via the
        // About → Plugins picker, so it overrides every other melodic
        // backend. Drums (ch 9) still flow to GM below.
        if usingPluginInstrument && channel != 9, let au = pluginUnit?.audioUnit {
            sendMIDIEvent(au, status: 0x90 | (channel & 0x0F), data1: midi, data2: velocity)
            return
        }
        // Sample backend is melodic-only. CDJ Radio is a separate continuous
        // deck and therefore never appears in this note-routing switch.
        if usingSampleBackend && channel != 9 {
            // Per-key/global sample plays it; if this key has no sample, fall
            // through to the GM instrument (hybrid kit — instruments per key).
            if sampleVoice.noteOn(midi, velocity: velocity, channel: channel) { return }
        }
        // Fluoddity ecosystem voice — melodic-only, like the sample backend;
        // drums (ch 9) still flow to GM below.
        if usingFluoddityVoice && channel != 9 {
            fluodVoice.noteOn(midi, velocity: velocity, channel: channel)
            fluodRoutedNotes.insert(noteKey(midi, channel: channel))
            return
        }
        // AC grand piano — melodic-only, same as the two above.
        if usingACPianoVoice && channel != 9 {
            acPiano.noteOn(midi, velocity: velocity, channel: channel)
            acPianoRoutedNotes.insert(noteKey(midi, channel: channel))
            return
        }
        if usingWhistleVoice && channel != 9 {
            whistle.noteOn(midi, velocity: velocity, channel: channel)
            whistleRoutedNotes.insert(noteKey(midi, channel: channel))
            return
        }
        if usingCompositeVoice && channel != 9 {
            composite.noteOn(midi, velocity: velocity, channel: channel)
            compositeRoutedNotes.insert(noteKey(midi, channel: channel))
            return
        }
        // Drums (channel 9) always route through MIDISynth/drums sampler
        // — drum kits are GM regardless of melodic backend choice.
        if channel == 9 {
            if midiSynthReady, let au = midiSynth?.audioUnit {
                sendMIDIEvent(au, status: 0x99, data1: midi, data2: velocity)
                return
            }
            connectDrumsSamplerIfNeeded()
            drums.startNote(midi, withVelocity: velocity, onChannel: 0)
            return
        }
        // Melodic — sampler if a GB patch is loaded, MIDISynth if ready,
        // sampler-with-DLS otherwise.
        if usingGarageBandPatch {
            connectMelodicSamplerIfNeeded()
            melodic.startNote(midi, withVelocity: velocity, onChannel: 0)
            return
        }
        // AC OS MIDI: when the toggle is on and gm_synth implements the
        // current program, synthesize the note with the real AC voices and
        // do NOT also fire MIDISynth. `noteOn` returns false if the program
        // turns out unimplemented (defensive) so we fall through to the
        // soundfont path for it.
        if gmRoutable(currentMelodicProgram),
           gmSynth.noteOn(midi, velocity: velocity, channel: channel,
                          program: currentMelodicProgram) {
            gmRoutedNotes.insert(noteKey(midi, channel: channel))
            return
        }
        if midiSynthReady, let au = midiSynth?.audioUnit {
            // Honor the channel argument so same-note voices on
            // different channels stay independent (essential for the
            // doppler retrigger tail to layer with a fresh live press).
            sendMIDIEvent(au, status: 0x90 | (channel & 0x0F), data1: midi, data2: velocity)
            return
        }
        connectMelodicSamplerIfNeeded()
        melodic.startNote(midi, withVelocity: velocity, onChannel: 0)
    }

    /// Send a 14-bit pitch-bend value to the active synth on the
    /// given channel. `value` is signed: -8192 (full down) to +8191
    /// (full up); 0 = center. Only the MIDISynth path supports
    /// pitch-bend natively; the AVAudioUnitSampler fallback is a
    /// no-op (and the trackpad gesture caller checks midiMode).
    func sendPitchBend(value: Int16, channel: UInt8 = 0) {
        guard started else { return }
        let v = max(-8192, min(8191, Int(value))) + 8192   // 0…16383
        let lsb = UInt8(v & 0x7F)
        let msb = UInt8((v >> 7) & 0x7F)
        let status: UInt8 = 0xE0 | (channel & 0x0F)
        if usingPluginInstrument && channel != 9, let au = pluginUnit?.audioUnit {
            sendMIDIEvent(au, status: status, data1: lsb, data2: msb)
            return
        }
        if midiSynthReady, let au = midiSynth?.audioUnit {
            sendMIDIEvent(au, status: status, data1: lsb, data2: msb)
        }
    }

    /// Pass a hardware controller's generic MIDI CC through to synth backends
    /// that understand channel messages (notably CC1 modulation). Sustain is
    /// implemented in MenuBandController so it also works for sample/radio/GM
    /// backends that do not consume CC64 themselves.
    func sendControlChange(_ controller: UInt8, value: UInt8, channel: UInt8 = 0) {
        guard started else { return }
        let status: UInt8 = 0xB0 | (channel & 0x0F)
        if usingPluginInstrument && channel != 9, let au = pluginUnit?.audioUnit {
            sendMIDIEvent(au, status: status,
                          data1: controller & 0x7F, data2: value & 0x7F)
            return
        }
        if midiSynthReady, let au = midiSynth?.audioUnit {
            sendMIDIEvent(au, status: status,
                          data1: controller & 0x7F, data2: value & 0x7F)
        }
    }

    /// Trackpad pitch-bend passthrough for the sample voice backend.
    /// `amount` is the same -1...+1 signed value the controller
    /// hands to `sendPitchBend` — sample voice multiplies it by one
    /// octave (12 semitones) to drive its AVAudioUnitTimePitch nodes'
    /// `.pitch` (cents). AVAudio's time-pitch doesn't respond to MIDI
    /// pitch-bend so we have to route this signal in-process.
    func setSamplePitchBend(amount: Float) {
        sampleVoice.setBend(amount: amount)
    }

    /// Route the trackpad pitch-bend into the AC GM synth. gm_synth
    /// re-derives its phase increments from the live frequency we pass each
    /// sample, so (like the varispeed backends) it doesn't see MIDI
    /// pitch-bend — we route the signed amount in-process instead.
    func setGMPitchBend(amount: Float) {
        if gmSynthEnabled { gmSynth.setPitchBend(amount: amount) }
        // The Fluoddity scanner re-derives phase from the live per-sample
        // frequency exactly like gm_synth, so it rides the same in-process
        // bend signal.
        fluodVoice.setPitchBend(amount: amount)
        acPiano.setPitchBend(amount: amount)
        whistle.setPitchBend(amount: amount)
        composite.setPitchBend(amount: amount)
    }

    /// Route the trackpad pitch-bend into the KPBJ radio backend. Like
    /// the sample voice, the radio plays through AVAudioUnitVarispeed and
    /// ignores MIDI pitch-bend, so the signed amount is routed in-process
    /// — the live stream slides in pitch alongside every other voice.
    func setRadioPitchBend(amount: Float) {
        radio.setBend(amount: amount)
        spotifyDeck.setPitch(semitones: amount * 12)
    }

    /// The live voice monitor's wet sends (echo/space) follow the wheel's
    /// pitch bend through a time-pitch stage; the dry voice stays unshifted
    /// so it keeps its direct-monitor latency.
    private var lastMonitorBendLog: TimeInterval = 0
    /// After an interface reset (rate flip) the device comes back at its own
    /// default IO size; put the user's pick back on it.
    func reassertMonitorIOBuffer() {
        engineLock.lock(); defer { engineLock.unlock() }
        guard started, inputMonitor.isAttached,
              !MenuBandAudioDevices.interfaceResetInProgress else { return }
        forceIOBufferFrames(Self.monitorIOBufferFrames)
        inputMonitor.preferredIOBufferFrames = Self.monitorIOBufferFrames
        inputMonitor.assertDeviceBuffer()
    }

    func setMonitorPitchBend(amount: Float) {
        inputMonitor.setPitchBend(amount: amount)
        let now = ProcessInfo.processInfo.systemUptime
        if now - lastMonitorBendLog > 0.5 {
            lastMonitorBendLog = now
            NSLog(String(format: "MenuBand monitor: wet pitch %+.0f cents", amount * 1200))
        }
    }

    /// Per-channel Expression (CC 11), 0–127. Used by the linger
    /// fade so sustained patches (organ, pad, brass) ramp down
    /// audibly over the tail instead of holding at full volume and
    /// then snapping silent at the cleanup noteOff.
    func sendExpression(value: UInt8, channel: UInt8 = 0) {
        guard started else { return }
        // These backends do not receive this CC; don't release their
        // headroom as if their voices had audibly faded.
        if !usingPluginInstrument && !usingFluoddityVoice && !usingACPianoVoice && !usingWhistleVoice && !usingCompositeVoice
            && !gmRoutable(currentMelodicProgram),
           midiSynthReady || usingSampleBackend {
            melodicHeadroom.setExpression(value, channel: channel)
        }
        guard midiSynthReady, let au = midiSynth?.audioUnit else { return }
        sendMIDIEvent(au, status: 0xB0 | (channel & 0x0F),
                      data1: 11, data2: value & 0x7F)
    }

    /// Per-voice volume hook for the sample backend. Used by the
    /// linger fade — CC 11 doesn't reach AVAudioPlayerNode, so we
    /// ramp the per-note player volume directly.
    func setSampleNoteVolume(midi: UInt8, channel: UInt8, value: UInt8) {
        sampleVoice.setNoteVolume(midi: midi, channel: channel, value: value)
    }

    /// Snap every sample voice on `channel` back to full volume so a
    /// new noteOn isn't dragged under by a leftover linger fade.
    func resetSampleChannelVolumes(channel: UInt8) {
        sampleVoice.resetChannelVolumes(channel: channel)
    }

    func noteOff(_ midi: UInt8, channel: UInt8 = 0) {
        guard started else { return }
        onNoteEvent?(midi, 0, false, channel, channelPan[Int(channel & 0x0F)])
        DMXOut.shared.noteOff(midi: Int(midi))
        let key = noteKey(midi, channel: channel)
        activeNotes.update { $0.remove(key) }
        melodicHeadroom.noteOff(midi, channel: channel, at: CACurrentMediaTime())
        defer { scheduleIdleSuspendIfNeeded() }
        // Release an AC GM voice if this exact note was routed there on
        // press — independent of the current toggle / program so it can't
        // hang or steal MIDISynth's note-off.
        if gmRoutedNotes.remove(key) != nil {
            gmSynth.noteOff(midi, channel: channel)
            return
        }
        if fluodRoutedNotes.remove(key) != nil {
            fluodVoice.noteOff(midi, channel: channel)
            return
        }
        if acPianoRoutedNotes.remove(key) != nil {
            acPiano.noteOff(midi, channel: channel)
            return
        }
        if whistleRoutedNotes.remove(key) != nil {
            whistle.noteOff(midi, channel: channel)
            return
        }
        if compositeRoutedNotes.remove(key) != nil {
            composite.noteOff(midi, channel: channel)
            return
        }
        if usingPluginInstrument && channel != 9, let au = pluginUnit?.audioUnit {
            sendMIDIEvent(au, status: 0x80 | (channel & 0x0F), data1: midi)
            return
        }
        if usingSampleBackend && channel != 9 {
            // Release the sample voice, then DON'T return — fall through to
            // also send a GM note-off, so keys that fell back to GM (no sample)
            // don't get stuck. Both are no-ops for notes they don't own.
            sampleVoice.noteOff(midi, channel: channel)
        }
        if channel == 9 {
            if midiSynthReady, let au = midiSynth?.audioUnit {
                sendMIDIEvent(au, status: 0x89, data1: midi)
                return
            }
            drums.stopNote(midi, onChannel: 0)
            return
        }
        if usingGarageBandPatch {
            melodic.stopNote(midi, onChannel: 0)
            return
        }
        if midiSynthReady, let au = midiSynth?.audioUnit {
            sendMIDIEvent(au, status: 0x80 | (channel & 0x0F), data1: midi)
            return
        }
        melodic.stopNote(midi, onChannel: 0)
    }

    func panic() {
        guard started else { return }
        DMXOut.shared.blackout()
        melodicHeadroom.reset()
        preLimiterMixer.outputVolume = 1
        activeNotes.update { $0.removeAll() }
        gmRoutedNotes.removeAll()
        if gmSynthEnabled { gmSynth.panic() }
        fluodRoutedNotes.removeAll()
        fluodVoice.panic()
        acPianoRoutedNotes.removeAll()
        acPiano.panic()
        whistleRoutedNotes.removeAll()
        whistle.panic()
        compositeRoutedNotes.removeAll()
        composite.panic()
        defer { scheduleIdleSuspendIfNeeded() }
        if midiSynthReady, let au = midiSynth?.audioUnit {
            for ch: UInt8 in 0..<16 {
                // CC 123 = All Notes Off.
                sendMIDIEvent(au, status: 0xB0 | ch, data1: 123, data2: 0)
            }
        }
        for unit in [melodic, drums] {
            stopAllSamplerNotes(unit)
        }
        if usingPluginInstrument, let au = pluginUnit?.audioUnit {
            for ch: UInt8 in 0..<16 {
                sendMIDIEvent(au, status: 0xB0 | ch, data1: 123, data2: 0)
            }
        }
        radio.panic()
        sampleVoice.panic()
        // NOTE: the sung voice is NOT stopped here. panic() fires routinely
        // mid-performance — releasing held keys, arming percussion, shifting
        // octave — and a conducted sung sequence must survive those. Only an
        // explicit stopScore stops it (it calls singerVoice.stop() directly).
    }
}
