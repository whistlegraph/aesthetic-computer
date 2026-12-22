import AppKit
import AVFoundation

/// Rax awareness. Jeffrey sings the players and their actions from local clips.
///
/// Off until switched on from the menu (Paths.raxAwarenessFlag): a downloaded
/// Slab does not ask rax.ac anything. On, it reads the game's public people
/// page every few seconds on its own queue, never the main thread, and keeps
/// what the menu shows behind a lock so opening the menu waits on nothing.
///
/// Guests are announced by the public names assigned by Rax.
final class RaxAwareness: NSObject, AVSpeechSynthesizerDelegate {
    static let shared = RaxAwareness()

    static let feed = URL(string: "https://rax.ac/people?actions=1")!
    static let geography = URL(string: "https://rax.ac/geography")!
    static let home = URL(string: "https://rax.ac/")!
    /// Seconds between readings. The game moves a body many times a second;
    /// three is quick enough to feel live and slow enough to cost nothing.
    static let interval: TimeInterval = 3
    /// With no reading for this long, what was known is dropped and the next
    /// reading starts over quietly (a sleep, a lost network, a long deploy).
    static let staleAfter: TimeInterval = 45
    static let kept = 14

    struct View {
        var on = false
        var speaks = true
        var reachable = false
        var here: [RaxTracker.Present] = []
        var scheme: String?
        var watchers = 0
        var recent: [(at: Date, line: String)] = []
    }

    private let queue = DispatchQueue(label: "computer.slab.rax-awareness", qos: .utility)
    private let session: URLSession = {
        let config = URLSessionConfiguration.ephemeral
        config.timeoutIntervalForRequest = 5
        config.timeoutIntervalForResource = 8
        config.requestCachePolicy = .reloadIgnoringLocalCacheData
        config.httpAdditionalHeaders = ["User-Agent": "slab-menubar"]
        return URLSession(configuration: config)
    }()
    private var timer: DispatchSourceTimer?
    private var tracker = RaxTracker()
    private var inFlight = false
    private var lastReading: Date?
    private var handleReadAt = Date.distantPast
    private let lock = NSLock()
    private var held = View()
    private lazy var voice: AVSpeechSynthesizer = {
        let voice = AVSpeechSynthesizer()
        voice.delegate = self
        return voice
    }()
    private var pending: [RaxEvent] = []
    private var singing: [(player: AVAudioPlayer, until: Date)] = []
    private var asked = Set<String>()
    private var waiting = false
    private let renders = DispatchQueue(label: "computer.slab.rax-voice", qos: .utility)

    /// What the menu draws. Safe from any thread.
    var view: View {
        lock.lock()
        defer { lock.unlock() }
        return held
    }

    private func edit(_ change: (inout View) -> Void) {
        lock.lock()
        change(&held)
        lock.unlock()
    }

    /// Read the two switches and start or stop the readings to match. Called
    /// at launch and after either menu toggle.
    func sync() {
        let fm = FileManager.default
        let on = fm.fileExists(atPath: Paths.raxAwarenessFlag)
        let speaks = !fm.fileExists(atPath: Paths.raxSpeechDisabledFlag)
        edit { $0.on = on; $0.speaks = speaks }
        if !on || !speaks {
            DispatchQueue.main.async {
                self.pending.removeAll()
                self.voice.stopSpeaking(at: .immediate)
                self.singing.forEach { $0.player.stop() }
                self.singing.removeAll()
            }
        }
        queue.async {
            if on, self.timer == nil {
                let timer = DispatchSource.makeTimerSource(queue: self.queue)
                timer.schedule(deadline: .now(), repeating: Self.interval, leeway: .milliseconds(400))
                timer.setEventHandler { [weak self] in self?.read() }
                self.timer = timer
                timer.resume()
            } else if !on, let timer = self.timer {
                timer.cancel()
                self.timer = nil
                self.tracker.forget()
                self.lastReading = nil
                self.clearRoster()
            }
        }
    }

    private func clearRoster() {
        edit {
            $0.reachable = false; $0.here = []; $0.watchers = 0
            $0.scheme = nil
        }
    }

    private func read() {
        guard !inFlight else { return }
        inFlight = true
        session.dataTask(with: Self.feed) { [weak self] data, response, _ in
            guard let self else { return }
            let ok = (response as? HTTPURLResponse)?.statusCode == 200
            let result = ok ? data.flatMap { RaxRoster.parse($0, requireActions: true) } : nil
            guard let roster = result, roster.needsGeography else {
                self.finishReading(result)
                return
            }
            self.session.dataTask(with: Self.geography) { [weak self] data, response, _ in
                let ok = (response as? HTTPURLResponse)?.statusCode == 200
                self?.finishReading(ok ? roster.includingGeography(data) : nil)
            }.resume()
        }.resume()
    }

    private func finishReading(_ roster: RaxRoster?) {
        queue.async {
            self.inFlight = false
            guard self.timer != nil else { return }
            self.took(roster, now: Date())
        }
    }

    private func took(_ roster: RaxRoster?, now: Date) {
        if let last = lastReading, now.timeIntervalSince(last) > Self.staleAfter {
            tracker.forget()
            lastReading = nil
            clearRoster()
        }
        guard let roster else { return }
        // The signed-in handle can change under us (ac-login); the file is
        // small, but one look a minute is plenty.
        if now.timeIntervalSince(handleReadAt) > 60 {
            handleReadAt = now
            tracker.mine = ACSession.shared.handle?
                .trimmingCharacters(in: CharacterSet(charactersIn: "@")).lowercased()
        }
        lastReading = now
        let events = tracker.observe(roster, now: now)
        let here = tracker.present
        edit { view in
            view.reachable = true
            view.here = here
            view.scheme = roster.scheme
            view.watchers = roster.watchers
            for event in events { view.recent.insert((now, event.line), at: 0) }
            if view.recent.count > Self.kept { view.recent.removeLast(view.recent.count - Self.kept) }
        }
        guard !events.isEmpty else { return }
        log(events, at: now)
        var cues: [RaxSound.Cue] = []
        for event in events {
            let cue: RaxSound.Cue
            switch event {
            case .entered: cue = .enter
            case .walking: cue = .walk
            case .action: cue = .action
            case .left: cue = .exit
            }
            if !cues.contains(cue) { cues.append(cue) }
        }
        RaxSound.play(cues.sorted())
        if view.speaks { aloud(events, after: RaxSound.length(cues)) }
    }

    /// Coalesce anything arriving during the song into one more call.
    /// The menu and log still receive every action.
    private func aloud(_ events: [RaxEvent], after delay: TimeInterval) {
        DispatchQueue.main.asyncAfter(deadline: .now() + delay) {
            guard self.view.on && self.view.speaks else { return }
            self.pending = RaxEvent.call(self.pending + events)
            self.drain()
        }
    }

    private func drain() {
        guard !pending.isEmpty, !voice.isSpeaking, view.on, view.speaks, !waiting else { return }
        if let remaining = singing.last?.until.timeIntervalSinceNow, remaining > 0 {
            waiting = true
            DispatchQueue.main.asyncAfter(deadline: .now() + remaining) {
                self.waiting = false
                self.drain()
            }
            return
        }
        let events = pending
        pending.removeAll()
        if song(events, after: 0) { return }

        // Compatibility with the first set of complete presence lines.
        let files = events.compactMap { event -> URL? in
            guard let clip = event.clip else { return nil }
            let path = "\(Paths.raxVoiceDir)/\(clip)"
            if FileManager.default.fileExists(atPath: path) { return URL(fileURLWithPath: path) }
            if !hasBank { render(RaxEvent.voiceName(event.who), legacy: true) }
            return nil
        }
        if files.count == events.count, sing(files, after: 0, overlap: 0.70) { return }
        say(events, after: 0)
    }

    private var bank: URL { URL(fileURLWithPath: Paths.raxVoiceDir).appendingPathComponent("song-v1") }
    private var hasBank: Bool { FileManager.default.fileExists(atPath: bank.appendingPathComponent("player.wav").path) }

    /// The singer can name any action immediately. While a new handle's
    /// take is being made, sing "a player" on the same notes.
    private func song(_ events: [RaxEvent], after delay: TimeInterval) -> Bool {
        guard hasBank else { return false }
        let keys = RaxEvent.song(for: events) { key in
            FileManager.default.fileExists(atPath: self.bank.appendingPathComponent(key + ".wav").path)
        }
        let files = keys.map { key -> URL in
            let file = bank.appendingPathComponent(key + ".wav")
            if key.hasPrefix("name-") && !FileManager.default.fileExists(atPath: file.path) {
                render(String(key.dropFirst(5)))
                return bank.appendingPathComponent("player.wav")
            }
            return file
        }
        return sing(files, after: delay, overlap: 0.32)
    }

    /// Load the whole call before playing its first note. Overlap just the
    /// reverberation, using a single device clock for all the syllables.
    @discardableResult
    private func sing(_ files: [URL], after delay: TimeInterval, overlap: TimeInterval) -> Bool {
        let players = files.compactMap { try? AVAudioPlayer(contentsOf: $0) }
        guard players.count == files.count, let first = players.first,
              players.allSatisfy({ $0.prepareToPlay() }) else { return false }
        let now = Date()
        singing.removeAll { $0.until < now }
        let start = first.deviceCurrentTime
        var at = max(0.04, delay, singing.last?.until.timeIntervalSince(now) ?? 0)
        for player in players {
            player.volume = 0.85
            player.play(atTime: start + at)
            singing.append((player, now.addingTimeInterval(at + player.duration)))
            at += max(0.1, player.duration - overlap)
        }
        return true
    }

    /// Preview uses the same words and timing without adding a fake log entry.
    func preview() {
        let cues = RaxSound.Cue.allCases
        RaxSound.play(cues)
        let delay = RaxSound.length(cues)
        let sample = [
            RaxAction(["id": 1, "who": "guest 2", "name": "milo", "type": "start", "detail": "obby"]),
            RaxAction(["id": 2, "who": "guest 2", "name": "milo", "type": "pickup", "detail": "butterfly-wings"])
        ].compactMap { $0 }.map(RaxEvent.action)
        if song(sample, after: delay) { return }
        let lines = ["enter", "walk", "exit"].map { "\(Paths.raxVoiceDir)/\($0)-guest.wav" }
            .filter { FileManager.default.fileExists(atPath: $0) }
        sing(lines.map { URL(fileURLWithPath: $0) }, after: delay, overlap: 0.70)
        say(sample, after: delay)
    }

    /// Only one paid take per missing handle, once per run even on failure.
    private func render(_ name: String, legacy: Bool = false) {
        guard asked.insert(name).inserted,
              FileManager.default.isExecutableFile(atPath: Paths.raxVoiceHelper) else { return }
        renders.async {
            let helper = Process()
            helper.executableURL = URL(fileURLWithPath: Paths.raxVoiceHelper)
            helper.arguments = legacy ? [name] : ["--name", name]
            var environment = ProcessInfo.processInfo.environment
            environment["PATH"] = "\(NSHomeDirectory())/.local/bin:/opt/homebrew/bin:/usr/local/bin:/usr/bin:/bin:" + (environment["PATH"] ?? "")
            helper.environment = environment
            helper.standardOutput = FileHandle.nullDevice
            helper.standardError = FileHandle.nullDevice
            do {
                try helper.run()
                helper.waitUntilExit()
            } catch { return }
        }
    }


    private func say(_ events: [RaxEvent], after delay: TimeInterval) {
        guard let words = RaxEvent.speech(for: events) else { return }
        let utterance = AVSpeechUtterance(string: words)
        utterance.preUtteranceDelay = max(delay, singing.last?.until.timeIntervalSinceNow ?? 0)
        utterance.volume = 0.9
        voice.speak(utterance)
    }

    func speechSynthesizer(_ synthesizer: AVSpeechSynthesizer, didFinish utterance: AVSpeechUtterance) {
        DispatchQueue.main.async { self.drain() }
    }

    /// One line per event, with the time: the answer to "and when".
    private func log(_ events: [RaxEvent], at now: Date) {
        let stamp = ISO8601DateFormatter.string(from: now, timeZone: .current,
                                                formatOptions: [.withInternetDateTime])
        let text = events.map { "\(stamp)\t\($0.line)\n" }.joined()
        let path = Paths.raxAwarenessLog
        let fm = FileManager.default
        if !fm.fileExists(atPath: path) {
            try? fm.createDirectory(atPath: (path as NSString).deletingLastPathComponent,
                                    withIntermediateDirectories: true)
            fm.createFile(atPath: path, contents: nil)
        }
        guard let file = FileHandle(forWritingAtPath: path), let bytes = text.data(using: .utf8) else { return }
        file.seekToEndOfFile()
        file.write(bytes)
        file.closeFile()
    }
}

/// Four cues in one voice, a note that bends as it sounds — a body on a
/// trampoline — so none of them can be taken for a prompt's status cue:
///
///   enter  — a hop up a fifth and a bright note where it lands.
///   walk   — two low, dry taps. Footsteps.
///   action — one short rising note.
///   exit   — the bright note first, then the hop back down, fading.
enum RaxSound {
    enum Cue: Int, CaseIterable, Comparable {
        case enter
        case walk
        case action
        case exit
        static func < (a: Cue, b: Cue) -> Bool { a.rawValue < b.rawValue }
    }

    private static let sampleRate = 44_100.0
    private static let gain = 0.2
    private static let tail = 0.12

    private static let queue = DispatchQueue(label: "computer.slab.rax-sound", qos: .userInitiated)
    private static let engine = AVAudioEngine()
    private static let player = AVAudioPlayerNode()
    private static let format = AVAudioFormat(standardFormatWithSampleRate: sampleRate, channels: 1)
    private static var configured = false
    private static var running = false
    private static var routeObserver: NSObjectProtocol?

    private static func seconds(_ cue: Cue) -> Double {
        switch cue {
        case .enter: return 0.62
        case .walk: return 0.34
        case .action: return 0.16
        case .exit: return 0.66
        }
    }

    /// How long these cues take to play in a row, for speech that follows.
    static func length(_ cues: [Cue]) -> TimeInterval {
        cues.reduce(0.1) { $0 + seconds($1) + tail }
    }

    static func play(_ cues: [Cue]) {
        guard !cues.isEmpty else { return }
        queue.async {
            guard start() else { return }
            for cue in cues {
                guard let buffer = render(cue) else { continue }
                player.scheduleBuffer(buffer, at: nil, options: [])
            }
            player.play()
        }
    }

    /// Lazy, and restarted after a route change, as PromptStatusSound is.
    private static func start() -> Bool {
        if !configured {
            guard let format else { return false }
            engine.attach(player)
            engine.connect(player, to: engine.mainMixerNode, format: format)
            routeObserver = NotificationCenter.default.addObserver(
                forName: .AVAudioEngineConfigurationChange, object: engine, queue: nil
            ) { _ in queue.async { running = false } }
            configured = true
        }
        if running && engine.isRunning { return true }
        do {
            try engine.start()
        } catch {
            running = false
            NSLog("slab rax sounds: audio engine failed to start: \(error)")
            return false
        }
        running = true
        return true
    }

    private static func render(_ cue: Cue) -> AVAudioPCMBuffer? {
        guard let format else { return nil }
        let frames = AVAudioFrameCount(sampleRate * (seconds(cue) + tail))
        guard let buffer = AVAudioPCMBuffer(pcmFormat: format, frameCapacity: frames),
              let samples = buffer.floatChannelData?[0] else { return nil }
        buffer.frameLength = frames
        let count = Int(frames)
        for i in 0..<count { samples[i] = 0 }
        switch cue {
        case .enter:
            bend(samples, count, at: 0.00, from: 440.00, to: 659.25, duration: 0.20, decay: 2.2, level: gain)
            bend(samples, count, at: 0.19, from: 880.00, to: 880.00, duration: 0.42, decay: 4.2, level: gain)
        case .walk:
            bend(samples, count, at: 0.00, from: 233.08, to: 196.00, duration: 0.11, decay: 7.0, level: gain * 1.25)
            bend(samples, count, at: 0.17, from: 207.65, to: 174.61, duration: 0.13, decay: 7.0, level: gain * 1.1)
        case .action:
            bend(samples, count, at: 0, from: 493.88, to: 659.25, duration: 0.15, decay: 3.0, level: gain)
        case .exit:
            bend(samples, count, at: 0.00, from: 880.00, to: 880.00, duration: 0.24, decay: 4.6, level: gain)
            bend(samples, count, at: 0.20, from: 659.25, to: 440.00, duration: 0.44, decay: 3.4, level: gain * 0.9)
        }
        return buffer
    }

    /// One note sliding from one pitch to another by equal ratios, with a
    /// quiet fifth above it that dies sooner. The slide is the voice.
    private static func bend(_ samples: UnsafeMutablePointer<Float>, _ count: Int, at start: Double,
                             from: Double, to: Double, duration: Double, decay: Double, level: Double) {
        let startFrame = Int(start * sampleRate)
        let frames = Int(duration * sampleRate)
        var phase = 0.0
        var fifth = 0.0
        for i in 0..<frames where startFrame + i < count {
            let t = Double(i) / Double(frames)
            let f = from * pow(to / from, min(1.0, t / 0.6))
            phase += 2 * .pi * f / sampleRate
            fifth += 2 * .pi * f * 1.5 / sampleRate
            let attack = min(1.0, t / 0.02)
            let release = min(1.0, (1 - t) / 0.08)
            let body = exp(-decay * t)
            let tone = sin(phase) + sin(fifth) * 0.22 * exp(-decay * 2.0 * t)
            samples[startFrame + i] += Float(tone * attack * release * body * level)
        }
    }
}

extension AppDelegate {
    /// Off by default; the marker exists only once switched on. Turning it on
    /// plays the enter cue so the switch is heard.
    @objc func toggleRaxAwareness() {
        let nowOn = flip(Paths.raxAwarenessFlag)
        RaxAwareness.shared.sync()
        if nowOn { RaxSound.play([.enter]) }
    }

    /// The words on their own switch: tones without speech is a fine way to
    /// keep company with a busy room.
    @objc func toggleRaxSpeech() {
        _ = flip(Paths.raxSpeechDisabledFlag)
        RaxAwareness.shared.sync()
    }

    @objc func previewRaxSounds() {
        RaxAwareness.shared.preview()
    }

    @objc func openRax() {
        NSWorkspace.shared.open(RaxAwareness.home)
    }

    @objc func openRaxLog() {
        let path = Paths.raxAwarenessLog
        if !FileManager.default.fileExists(atPath: path) {
            FileManager.default.createFile(atPath: path, contents: nil)
        }
        NSWorkspace.shared.open(URL(fileURLWithPath: path))
    }

    /// Make the marker if it is missing, remove it if it is there. True when
    /// it exists afterwards.
    private func flip(_ path: String) -> Bool {
        let fm = FileManager.default
        if fm.fileExists(atPath: path) {
            try? fm.removeItem(atPath: path)
            return false
        }
        try? fm.createDirectory(atPath: (path as NSString).deletingLastPathComponent,
                                withIntermediateDirectories: true)
        fm.createFile(atPath: path, contents: nil)
        return true
    }
}
