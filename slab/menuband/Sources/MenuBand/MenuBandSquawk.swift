import AVFoundation
import AppKit
import Speech

extension Notification.Name {
    /// Posted by the About-window checkbox when voice squawk is switched
    /// on or off; AppDelegate registers/unregisters the ⌘⌃⌥` hotkey and the
    /// popover shows/hides its MIC cell.
    static let menuBandSquawkEnabledChanged =
        Notification.Name("MenuBandSquawkEnabledChanged")
    /// Posted by any UI affordance (e.g. the popover MIC cell) that wants to
    /// start/stop squawk without owning the engine. AppDelegate toggles.
    static let menuBandSquawkToggleRequested =
        Notification.Name("MenuBandSquawkToggleRequested")
    /// Posted by AppDelegate when listening starts (`object: true`) or stops
    /// (`object: false`) so UI can reflect the live state.
    static let menuBandSquawkStateChanged =
        Notification.Name("MenuBandSquawkStateChanged")
}

/// Squawk — on-device voice dictation for Menu Band.
///
/// Press the squawk hotkey (⌘⌃⌥`) → this starts listening, transcribes
/// your speech locally with Apple's `Speech` framework, and — when you
/// press again or pause — types the finished text into whatever app is
/// frontmost. Built so you can talk into a terminal / Claude Code without
/// lifting your hands to the trackpad, but it types into any focused text
/// field the same way.
///
/// It is deliberately self-contained: the recognizer, its own audio
/// engine, and the keystroke injector all live here so nothing else in the
/// app has to know how squawk works. The rest of Menu Band only calls
/// `toggle()` and reads `onStateChange` for a status cue.
///
/// ```
/// mic ──► AVAudioEngine (own instance) ──tap──► SFSpeechRecognitionRequest
///                                                      │
///                                        partial + final transcriptions
///                                                      │
///                                            onFinalText (default: type
///                                            into the focused app)
/// ```
///
/// **Why a separate `AVAudioEngine`.** `MenuBandSampleVoice` already taps
/// the mic `inputNode` on bus 0 for the sampler; running squawk on its
/// own engine keeps the two from fighting over the same tap.
///
/// **Sandbox note.** Keystroke injection (`CGEvent`) is forbidden in the
/// App Store sandbox, exactly like the Notepat/Ableton typing modes, so the
/// type-into-focused-app path is gated `#if !MAC_APP_STORE`. The MAS build
/// still transcribes; it just can't type into other apps.
final class MenuBandSquawk {

    /// Off by default. The About-window "Advanced" checkbox flips this and
    /// the hotkey only registers while it's true, so the mic stays dormant
    /// for anyone who doesn't want it.
    static let enabledDefaultsKey = "MenuBandVoiceSquawkEnabled"

    static var isEnabled: Bool {
        // Squawk needs keystroke injection to be useful (it types the
        // transcription into the frontmost app), which the App Store sandbox
        // forbids. Rather than ship a Speech-Recognition capability that can
        // transcribe but do nothing, Squawk is direct-download only: force it
        // off in the MAS build so the hotkey never registers, the 🦜 cell
        // never shows, and the recognizer is never invoked.
        #if MAC_APP_STORE
        return false
        #else
        return UserDefaults.standard.bool(forKey: enabledDefaultsKey)
        #endif
    }

    /// Fired on the main thread whenever listening starts (`true`) or stops
    /// (`false`). Drives any status cue (menubar glyph, beep, mic-cell fill).
    var onStateChange: ((Bool) -> Void)?

    /// Fired on the main thread with the finished transcript. Defaults to
    /// typing it into the focused app; swap it to route the text somewhere
    /// else — e.g. queue it as a prompt for the LLM window. Empty
    /// transcripts are never delivered.
    var onFinalText: ((String) -> Void)?

    /// Fired on the main thread with the transcript so far, as it grows.
    var onPartialText: ((String) -> Void)?
    /// Fired on the main thread with the mic level of each buffer, 0…1.
    var onLevel: ((Float) -> Void)?
    /// Fired on the main thread when a take ends with nothing to deliver.
    var onEmpty: (() -> Void)?

    private(set) var isListening = false

    // MARK: - Recognition state (recreated per session)

    private let recognizer: SFSpeechRecognizer?
    private var request: SFSpeechAudioBufferRecognitionRequest?
    private var task: SFSpeechRecognitionTask?
    private let engine = AVAudioEngine()

    /// The most recent transcription seen this session. On stop we inject
    /// this immediately rather than waiting for the (sometimes slow) final
    /// callback, so the text lands the instant you release.
    private var latestTranscript = ""
    private var didDeliver = false
    /// Desired state, set the instant `start()`/`stop()` are called. Push-to-
    /// talk releases can arrive before the async auth callback opens the
    /// session; this lets a release that lands mid-authorization cancel the
    /// pending start instead of stranding a live mic.
    private var wantsListening = false

    init(localeIdentifier: String = "en-US") {
        recognizer = SFSpeechRecognizer(locale: Locale(identifier: localeIdentifier))
        onFinalText = { text in MenuBandSquawk.typeIntoFocusedApp(text) }
    }

    // MARK: - Public control

    /// Start if idle, finalize + inject if already listening. This is what
    /// the global hotkey calls.
    func toggle() {
        if isListening { stop() } else { start() }
    }

    /// Ask for the two permissions squawk needs (speech + mic), then
    /// begin a fresh recognition session. Safe to call when already
    /// listening (no-op).
    func start() {
        guard !isListening else { return }
        guard recognizer != nil else {
            NSLog("MenuBand Squawk: no recognizer for locale — is the language pack installed?")
            return
        }
        wantsListening = true
        authorize { [weak self] granted in
            guard let self, granted else {
                NSLog("MenuBand Squawk: permission denied (speech or mic)")
                return
            }
            // The user may have already released (push-to-talk) while the
            // permission round-trip was in flight — honor that.
            guard self.wantsListening else { return }
            self.beginSession()
        }
    }

    /// Stop listening and deliver the transcript once the recognizer has
    /// caught up. The partial result trails the voice by a few words, so
    /// delivering it the instant the key goes up cut the end off: the mic
    /// stays open a moment for the last syllable, then the recognizer gets
    /// time to hand back its final result.
    func stop() {
        wantsListening = false
        guard isListening else { return }
        isListening = false
        DispatchQueue.main.async { self.onStateChange?(false) }

        let session = sessionID
        finishing = true
        DispatchQueue.main.asyncAfter(deadline: .now() + Self.tailSeconds) { [weak self] in
            guard let self, self.finishing, self.sessionID == session else { return }
            self.closeMic()
            // The final result arrives through the task callback; this is
            // the fallback when it never does.
            DispatchQueue.main.asyncAfter(deadline: .now() + Self.finalWaitSeconds) { [weak self] in
                guard let self, self.finishing, self.sessionID == session else { return }
                self.finishSession()
            }
        }
    }

    /// Press a key `count` times in the frontmost app, with no modifiers:
    /// Return to send a take, Delete to take back a revised word.
    static func pressKey(_ keyCode: CGKeyCode, count: Int = 1) {
        #if !MAC_APP_STORE
        guard count > 0 else { return }
        let source = CGEventSource(stateID: .combinedSessionState)
        for _ in 0..<count {
            for keyDown in [true, false] {
                guard let event = CGEvent(keyboardEventSource: source,
                                          virtualKey: keyCode, keyDown: keyDown) else { continue }
                event.flags = []
                event.post(tap: .cghidEventTap)
            }
        }
        #endif
    }

    /// Mic kept open after the key, for a word still being said.
    private static let tailSeconds = 0.35
    /// Longest wait for the recognizer's final result after the mic closes.
    private static let finalWaitSeconds = 1.2

    private var finishing = false
    private var micOpen = false
    private var sessionID = 0

    private func closeMic() {
        guard micOpen else { return }
        micOpen = false
        menuBandNoteInputNodeAccess("squawk")
        engine.inputNode.removeTap(onBus: 0)
        engine.stop()
        request?.endAudio()
    }

    /// Deliver what there is and drop the session.
    private func finishSession() {
        closeMic()
        deliverIfNeeded()
        if !didDeliver { onEmpty?() }
        task?.cancel()
        task = nil
        request = nil
        finishing = false
    }

    // MARK: - Session

    // Tap-thread state for the mic rider (reset at each take).
    private var tapGain: Float = 1
    private var tapPeakHold: Float = 0
    private var tapPeakSeen: Float = 0

    private func beginSession() {
        // Two starts can both clear authorization (a double tap while the
        // first is still waiting on it). A second tap on bus 0 raises.
        guard !isListening else { return }
        guard let recognizer, recognizer.isAvailable else {
            NSLog("MenuBand Squawk: recognizer unavailable")
            return
        }

        // A new take while the last one is still finalizing: settle it now.
        if finishing { finishSession() }
        sessionID += 1
        let session = sessionID
        latestTranscript = ""
        didDeliver = false

        let request = SFSpeechAudioBufferRecognitionRequest()
        request.shouldReportPartialResults = true
        // Prefer offline transcription when the on-device model is present —
        // no network, no account, nothing leaves the machine. Falls back to
        // Apple's servers only if the local model isn't installed.
        request.requiresOnDeviceRecognition = recognizer.supportsOnDeviceRecognition
        self.request = request

        menuBandNoteInputNodeAccess("squawk")
        let input = engine.inputNode
        let format = input.outputFormat(forBus: 0)
        // Mid device change the input reports no channels or no rate, and a
        // tap in that format raises an Objective-C exception Swift cannot
        // catch (it took the app down, 2026-11-28). So does a second tap on
        // the bus, which a take that ended badly can leave behind.
        guard format.channelCount > 0, format.sampleRate > 0 else {
            NSLog("MenuBand Squawk: mic not ready (ch=\(format.channelCount) sr=\(format.sampleRate)) — try again")
            self.request = nil
            return
        }
        input.removeTap(onBus: 0)
        tapGain = 1
        tapPeakHold = 0
        tapPeakSeen = 0
        input.installTap(onBus: 0, bufferSize: 1024, format: format) { [weak self] buffer, _ in
            guard let self else { return }
            // A headset mic can arrive 30 dB under full scale, too faint for
            // the recognizer. Ride it up toward a -10 dBFS peak (at most
            // +36 dB) before it is heard; the gain only ever eases, so words
            // are not chopped.
            let frames = Int(buffer.frameLength)
            if frames > 0, let channels = buffer.floatChannelData {
                var peak: Float = 0
                for i in 0..<frames { peak = max(peak, abs(channels[0][i])) }
                self.tapPeakSeen = max(self.tapPeakSeen, peak)
                self.tapPeakHold = max(peak, self.tapPeakHold * 0.97)
                if self.tapPeakHold > 0.0005 {
                    let want = max(1, min(63, 0.3 / self.tapPeakHold))
                    self.tapGain += (want - self.tapGain) * (want < self.tapGain ? 0.6 : 0.15)
                }
                if self.tapGain > 1.01 {
                    for c in 0..<Int(buffer.format.channelCount) {
                        for i in 0..<frames { channels[c][i] = max(-1, min(1, channels[c][i] * self.tapGain)) }
                    }
                }
            }
            self.request?.append(buffer)
            guard self.onLevel != nil, let data = buffer.floatChannelData?[0] else { return }
            guard frames > 0 else { return }
            var sum: Float = 0
            for i in 0..<frames { sum += data[i] * data[i] }
            // Speech sits near 0.05 RMS; the square root lifts it into view.
            let level = min(1, sqrt(sqrt(sum / Float(frames))) * 1.6)
            DispatchQueue.main.async { self.onLevel?(level) }
        }

        engine.prepare()
        do {
            // Pin to the raw device only when one interface is both the mic
            // and the output. With a separate mic (built-in mic + headphones)
            // the output has no input: the bind fails and leaves the I/O unit
            // unable to start (-10867).
            if let out = MenuBandAudioDevices.preferredOutputID(),
               out == MenuBandAudioDevices.systemDefaultInputID() {
                MenuBandAudioDevices.bindToRawOutput(engine, label: "MenuBandSquawk")
            }
            try engine.start()
        } catch {
            NSLog("MenuBand Squawk: engine start failed: \(error)")
            input.removeTap(onBus: 0)
            self.request = nil
            return
        }

        // Mark the take open before the task exists: a task that fails at
        // once must find a listening take to close, and its "stopped" must
        // queue behind this "started", or Escape stays claimed with no take.
        micOpen = true
        isListening = true
        DispatchQueue.main.async { self.onStateChange?(true) }

        task = recognizer.recognitionTask(with: request) { [weak self] result, error in
            DispatchQueue.main.async {
                guard let self, self.sessionID == session else { return }
                if let result {
                    self.latestTranscript = result.bestTranscription.formattedString
                    self.onPartialText?(self.latestTranscript)
                }
                // Final result, or the error the recognizer raises when it
                // has nothing more: either way the transcript is complete.
                if result?.isFinal == true || error != nil {
                    // Say what the take amounted to, so a take that types
                    // nothing can be told from one that never heard the mic.
                    NSLog(String(format: "MenuBand Squawk: take ended — %d chars, mic peak %.1f dBFS, gain ×%.1f%@",
                                 self.latestTranscript.count,
                                 20 * log10(max(self.tapPeakSeen, 1e-6)), self.tapGain,
                                 error.map { ", \($0.localizedDescription)" } ?? ""))
                    if self.finishing {
                        self.finishSession()
                    } else if self.isListening {
                        // Ended on its own (silence, time limit): deliver
                        // and close as if the key had been pressed.
                        self.isListening = false
                        self.wantsListening = false
                        self.onStateChange?(false)
                        self.finishSession()
                    }
                }
            }
        }

        NSLog("MenuBand Squawk: listening (onDevice=\(request.requiresOnDeviceRecognition))")
    }

    /// Hand the transcript to `onFinalText` exactly once per session.
    private func deliverIfNeeded() {
        guard !didDeliver else { return }
        let text = latestTranscript.trimmingCharacters(in: .whitespacesAndNewlines)
        guard !text.isEmpty else { return }
        didDeliver = true
        NSLog("MenuBand Squawk: delivering \"\(text)\"")
        DispatchQueue.main.async { self.onFinalText?(text) }
    }

    // MARK: - Authorization

    /// Speech recognition and microphone are separate grants; we need both.
    private func authorize(_ completion: @escaping (Bool) -> Void) {
        SFSpeechRecognizer.requestAuthorization { speechStatus in
            guard speechStatus == .authorized else {
                DispatchQueue.main.async { completion(false) }
                return
            }
            switch AVCaptureDevice.authorizationStatus(for: .audio) {
            case .authorized:
                DispatchQueue.main.async { completion(true) }
            case .notDetermined:
                AVCaptureDevice.requestAccess(for: .audio) { micOK in
                    DispatchQueue.main.async { completion(micOK) }
                }
            default:
                DispatchQueue.main.async { completion(false) }
            }
        }
    }

    // MARK: - Text injection

    /// Type `text` into the frontmost app as synthesized Unicode key events —
    /// the same mechanism the Notepat/Ableton typing modes use, so it lands
    /// in any focused text field (terminal included) without touching the
    /// pasteboard.
    ///
    /// No-op in the App Store sandbox, which forbids posting events to other
    /// apps. There the transcript can still be routed in-app (e.g. to the
    /// LLM window) via a custom `onFinalText`.
    static func typeIntoFocusedApp(_ text: String) {
        #if MAC_APP_STORE
        NSLog("MenuBand Squawk: keystroke injection unavailable in sandbox")
        #else
        let source = CGEventSource(stateID: .combinedSessionState)
        // Post in small UTF-16 chunks — long single-event strings are
        // dropped by some apps.
        let units = Array(text.utf16)
        let chunkSize = 16
        var i = 0
        while i < units.count {
            let slice = Array(units[i..<min(i + chunkSize, units.count)])
            for keyDown in [true, false] {
                guard let event = CGEvent(keyboardEventSource: source,
                                          virtualKey: 0, keyDown: keyDown) else { continue }
                event.keyboardSetUnicodeString(stringLength: slice.count, unicodeString: slice)
                // The hotkey's ⌥⌘ are often still down when the text lands;
                // without this the terminal reads the letters as shortcuts.
                event.flags = []
                event.post(tap: .cghidEventTap)
            }
            i += chunkSize
        }
        #endif
    }
}
