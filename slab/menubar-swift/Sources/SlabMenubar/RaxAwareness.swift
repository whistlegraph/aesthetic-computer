import AppKit
import AVFoundation

/// Rax awareness: slab knows when someone comes into Rax, starts to walk, or
/// leaves, and says so — a tone for each, then the words.
///
/// Off until switched on from the menu (Paths.raxAwarenessFlag): a downloaded
/// Slab does not ask rax.ac anything. On, it reads the game's public people
/// page every few seconds on its own queue, never the main thread, and keeps
/// what the menu shows behind a lock so opening the menu waits on nothing.
///
/// The page is the one the game's map already reads. No account, no token and
/// nothing about this machine is sent; a guest is known only by a seat number.
final class RaxAwareness {
    static let shared = RaxAwareness()

    static let feed = URL(string: "https://rax.ac/people")!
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
    private let voice = AVSpeechSynthesizer()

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
                self.edit { $0.reachable = false; $0.here = []; $0.watchers = 0 }
            }
        }
    }

    private func read() {
        guard !inFlight else { return }
        inFlight = true
        session.dataTask(with: Self.feed) { [weak self] data, response, _ in
            guard let self else { return }
            let ok = (response as? HTTPURLResponse)?.statusCode == 200
            let roster = ok ? data.flatMap(RaxRoster.parse) : nil
            self.queue.async {
                self.inFlight = false
                guard self.timer != nil else { return }
                self.took(roster, now: Date())
            }
        }.resume()
    }

    private func took(_ roster: RaxRoster?, now: Date) {
        guard let roster else {
            if let last = lastReading, now.timeIntervalSince(last) > Self.staleAfter {
                tracker.forget()
                lastReading = nil
                edit { $0.reachable = false; $0.here = []; $0.watchers = 0 }
            } else if lastReading == nil {
                edit { $0.reachable = false }
            }
            return
        }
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
            case .left: cue = .exit
            }
            if !cues.contains(cue) { cues.append(cue) }
        }
        RaxSound.play(cues.sorted())
        if view.speaks, let words = RaxEvent.speech(for: events) { say(words, after: RaxSound.length(cues)) }
    }

    /// Words wait for the tone to finish, and queue behind words still being
    /// said, so two arrivals a few seconds apart are both heard whole.
    private func say(_ words: String, after delay: TimeInterval) {
        DispatchQueue.main.async {
            let utterance = AVSpeechUtterance(string: words)
            utterance.preUtteranceDelay = delay
            utterance.volume = 0.9
            self.voice.speak(utterance)
        }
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

/// Three cues in one voice, a note that bends as it sounds — a body on a
/// trampoline — so none of them can be taken for a prompt's status cue:
///
///   enter  — a hop up a fifth and a bright note where it lands.
///   walk   — two low, dry taps. Footsteps.
///   exit   — the bright note first, then the hop back down, fading.
enum RaxSound {
    enum Cue: Int, CaseIterable, Comparable {
        case enter
        case walk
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
        RaxSound.play(RaxSound.Cue.allCases)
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
