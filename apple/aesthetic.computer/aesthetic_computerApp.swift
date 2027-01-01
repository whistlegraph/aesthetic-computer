import SwiftUI
import UserNotifications
import WebKit
#if os(macOS)
import AppKit
import GameController
import CoreHaptics
import IOKit.hid
import OSLog
import Speech
import AVFoundation
import UniformTypeIdentifiers
#endif

@main
struct aesthetic_computerApp: App {
    #if os(macOS)
    @NSApplicationDelegateAdaptor(AppDelegate.self) var delegate
    #else
    @UIApplicationDelegateAdaptor(AppDelegate.self) var delegate
    #endif

    var body: some Scene {
        #if os(macOS)
        WindowGroup("Aesthetic.Computer", id: "prompt") {
            if BowlComparison.probe != nil {
                BowlComparisonView()
            } else {
                ContentView()
                    .frame(width: MacPromptLatencyProbe.enabled ? 640 : nil,
                           height: MacPromptLatencyProbe.enabled ? 480 : nil)
                    .frame(minWidth: 0, minHeight: 0)
            }
        }
        .windowResizability(MacPromptLatencyProbe.enabled ? .contentSize : .contentMinSize)
        .defaultSize(width: 900, height: 700)
        .commands { ComputerWindowCommands() }
        Window("Compare Rax Runtimes", id: "bowl-benchmark") {
            BowlComparisonView()
        }
        .defaultSize(width: 920, height: 600)
        .windowResizability(.contentMinSize)
        #else
        WindowGroup { ContentView() }
        #endif
    }

}

#if os(macOS)
/// ⚡ Full screen at once. macOS's own full screen moves the window to a Space of its own and takes most of
/// a second animating there and back. This is the other kind, as games have it: the window loses its title
/// bar and is put over the whole of the screen it is on, with the menu bar and the Dock hidden while this
/// app is in front, in the same frame it was asked for. Leaving puts back the frame and the title bar it
/// had. (Not borderless outright: a window with no title bar and no resize bar cannot be the key window,
/// and the page would hear no keys. With the resize bar alone it can, and has no chrome and square corners.)
@MainActor enum FastFullscreen {
    private struct Was { let frame: NSRect; let mask: NSWindow.StyleMask; let movable: Bool; let closing: NSObjectProtocol }
    private static var was: [ObjectIdentifier: Was] = [:]
    private static var options: NSApplication.PresentationOptions = []

    static func isOn(_ window: NSWindow) -> Bool { was[ObjectIdentifier(window)] != nil }

    static func toggle(_ window: NSWindow, focus: NSResponder? = nil) {
        let id = ObjectIdentifier(window)
        if let w = was.removeValue(forKey: id) {
            NotificationCenter.default.removeObserver(w.closing)
            if was.isEmpty { NSApp.presentationOptions = options }
            window.styleMask = w.mask
            window.isMovable = w.movable
            window.setFrame(w.frame, display: true, animate: false)
        } else {
            guard let screen = window.screen ?? NSScreen.main else { return }
            if was.isEmpty { options = NSApp.presentationOptions }
            // (A window closed while it is full gives the menu bar and the Dock back.)
            let closing = NotificationCenter.default.addObserver(forName: NSWindow.willCloseNotification, object: window, queue: .main) { _ in
                Task { @MainActor in
                    if let gone = was.removeValue(forKey: id) { NotificationCenter.default.removeObserver(gone.closing) }
                    if was.isEmpty { NSApp.presentationOptions = options }
                }
            }
            was[id] = Was(frame: window.frame, mask: window.styleMask, movable: window.isMovable, closing: closing)
            NSApp.presentationOptions = [.hideMenuBar, .hideDock]
            window.styleMask = [.resizable]
            window.isMovable = false
            window.setFrame(screen.frame, display: true, animate: false)
        }
        window.makeKeyAndOrderFront(nil)
        if let focus { window.makeFirstResponder(focus) } // (the title bar going or coming takes the keys from the page)
    }
}

/// 🎮 One controller per window. WebKit hands controllers only to the page in
/// the key window, so with two windows open the second could never be played.
/// While two or more windows are open the app reads the controllers itself and
/// gives each window the pads that are its own (`window.acPads`, read back by
/// the page as `navigator.getGamepads`: PadRouter.script). A pad belongs to the
/// window that was in front when it was first pressed, or, if that window has
/// one already, to the frontmost window that has none. With one window open
/// nothing is routed and WebKit's own controllers are used as before.
@MainActor final class PadRouter {
    static let shared = PadRouter()
    private var timer: Timer?
    private var owners: [ObjectIdentifier: ObjectIdentifier] = [:]  // controller → its window's web view
    private var indexes: [ObjectIdentifier: Int] = [:]              // controller → its number, kept while it is connected
    private var sent: [ObjectIdentifier: String] = [:]              // web view → what it was last told
    private var routing = false

    /// 🏠 System Settings › Game Controllers can bring an app forward on a long press of a controller's Home
    /// button (`homeButtonLongPressAction` in com.apple.GameController: an app's bundle identifier). Where that
    /// app is this one, every page is told (`window.acFocusButton`), so a page that is not in front can say
    /// which button brings it back (rax: "hold home to play"). Read through the shared-preference exception
    /// in Mac.entitlements; where it cannot be read nothing is said, and the page asks for a click.
    static var focusScript: String {
        let action = CFPreferencesCopyAppValue("homeButtonLongPressAction" as CFString, "com.apple.GameController" as CFString) as? String
        return action != nil && action == Bundle.main.bundleIdentifier ? "window.acFocusButton = 'home';" : ""
    }

    /// The page's half. Every frame: the world (rax) runs in a frame under the prompt.
    static let script = """
        (() => {
          if (window.__acPadsInstalled) return;
          window.__acPadsInstalled = true;
          const real = navigator.getGamepads ? navigator.getGamepads.bind(navigator) : () => [];
          const realFocus = document.hasFocus.bind(document);
          const feed = () => { try { return window.top.__acPadFeed || null; } catch (e) { return null; } };
          if (window === window.top) {
            window.__acPadFeed = null;
            window.acPads = (list) => {
              if (!list) { window.__acPadFeed = null; return; }
              const was = window.__acPadFeed || [], now = performance.now();
              const pads = list.map((p) => ({ id: p.id, index: p.index, connected: true, mapping: 'standard', timestamp: now, axes: p.axes,
                buttons: p.buttons.map((v) => ({ pressed: v > 0.5, touched: v > 0, value: v })) }));
              window.__acPadFeed = pads;
              for (const pad of pads) if (!was.some((w) => w.index === pad.index)) {
                const e = new Event('gamepadconnected'); e.gamepad = pad; window.dispatchEvent(e);
              }
            };
          }
          try { Object.defineProperty(navigator, 'getGamepads', { configurable: true, value: () => feed() || real() }); } catch (e) {}
          // A window with a pad of its own is played though it is not in front.
          document.hasFocus = () => realFocus() || !!(feed() && feed().length);
        })();
        """

    func start() {
        guard timer == nil else { return }
        let timer = Timer(timeInterval: 1.0 / 90.0, repeats: true) { _ in
            Task { @MainActor in PadRouter.shared.tick() }
        }
        RunLoop.main.add(timer, forMode: .common)
        self.timer = timer
    }

    /// The open windows' web views, front to back.
    private func views() -> [ACNativeWebView] {
        func find(in view: NSView?) -> ACNativeWebView? {
            if let webView = view as? ACNativeWebView { return webView }
            for child in view?.subviews ?? [] { if let found = find(in: child) { return found } }
            return nil
        }
        return NSApp.orderedWindows.filter { $0.isVisible }.compactMap { find(in: $0.contentView) }
    }

    private func tick() {
        let pads = GCController.controllers().filter { $0.extendedGamepad != nil }
        let views = pads.isEmpty ? [] : views()
        guard views.count >= 2 else {
            if routing {
                routing = false
                owners.removeAll(); sent.removeAll()
                for view in self.views() { view.evaluateJavaScript("window.acPads && window.acPads(null)", completionHandler: nil) }
            }
            return
        }
        routing = true
        let live = Set(pads.map { ObjectIdentifier($0) })
        indexes = indexes.filter { live.contains($0.key) }
        owners = owners.filter { pair in live.contains(pair.key) && views.contains { ObjectIdentifier($0) == pair.value } }
        let key = (NSApp.keyWindow ?? NSApp.mainWindow).flatMap { window in views.first { $0.window === window } }
        var lists: [ObjectIdentifier: [String]] = [:]
        for pad in pads {
            guard let g = pad.extendedGamepad else { continue }
            let id = ObjectIdentifier(pad)
            if indexes[id] == nil { indexes[id] = (0...).first { n in !indexes.values.contains(n) } ?? 0 }
            let buttons: [Float] = [
                g.buttonA.value, g.buttonB.value, g.buttonX.value, g.buttonY.value,
                g.leftShoulder.value, g.rightShoulder.value, g.leftTrigger.value, g.rightTrigger.value,
                g.buttonOptions?.value ?? 0, g.buttonMenu.value,
                g.leftThumbstickButton?.value ?? 0, g.rightThumbstickButton?.value ?? 0,
                g.dpad.up.value, g.dpad.down.value, g.dpad.left.value, g.dpad.right.value,
                g.buttonHome?.value ?? 0,
            ]
            let axes: [Float] = [g.leftThumbstick.xAxis.value, -g.leftThumbstick.yAxis.value,
                                 g.rightThumbstick.xAxis.value, -g.rightThumbstick.yAxis.value]
            if owners[id] == nil, buttons.contains(where: { $0 > 0.5 }) || axes.contains(where: { abs($0) > 0.5 }) {
                let taken = Set(owners.values)
                let free = views.first { !taken.contains(ObjectIdentifier($0)) }
                let mine = key.flatMap { taken.contains(ObjectIdentifier($0)) ? nil : $0 } ?? free ?? key ?? views[0]
                owners[id] = ObjectIdentifier(mine)
            }
            guard let owner = owners[id] else { continue }
            let name = (pad.vendorName ?? "Controller").replacingOccurrences(of: "\\", with: "").replacingOccurrences(of: "\"", with: "")
            let numbers = { (list: [Float]) in list.map { String(format: "%.3f", $0) }.joined(separator: ",") }
            lists[owner, default: []].append("{\"id\":\"\(name) (STANDARD GAMEPAD)\",\"index\":\(indexes[id] ?? 0),\"buttons\":[\(numbers(buttons))],\"axes\":[\(numbers(axes))]}")
        }
        for view in views {
            let id = ObjectIdentifier(view)
            let json = "[" + (lists[id] ?? []).joined(separator: ",") + "]"
            if sent[id] == json { continue }
            sent[id] = json
            view.evaluateJavaScript("window.acPads && window.acPads(\(json))", completionHandler: nil)
        }
        sent = sent.filter { pair in views.contains { ObjectIdentifier($0) == pair.key } }
    }

    /// The controllers a page may move: its own while windows are routed, else every one.
    func pads(for view: WKWebView?) -> [GCController] {
        let all = GCController.controllers().filter { $0.extendedGamepad != nil }
        guard routing, let view else { return all }
        return all.filter { owners[ObjectIdentifier($0)] == ObjectIdentifier(view) }
    }
}

// This BLE profile exposes its handle motors as HID output report 5 even when
// GameController supplies no GCDeviceHaptics. All I/O and pulse expiry share a serial queue.
private final class Ultimate2Rumble: @unchecked Sendable {
    static let name = "8BitDo Ultimate 2 Wireless"
    private let queue = DispatchQueue(label: "computer.aesthetic.ultimate2-rumble")
    private let manager: IOHIDManager
    private var active: IOHIDDevice?
    private var generation = 0
    private var lastStatus = ""
    private let logger = Logger(subsystem: "aesthetic.computer", category: "controller-rumble")

    private func status(_ message: String) {
        if lastStatus != message { logger.notice("\(message, privacy: .public)"); lastStatus = message }
    }

    init() {
        manager = IOHIDManagerCreate(kCFAllocatorDefault, 0)
        let match: [String: Any] = [kIOHIDVendorIDKey: 0x2dc8, kIOHIDProductIDKey: 0x6012,
                                    kIOHIDTransportKey: "Bluetooth Low Energy",
                                    kIOHIDPrimaryUsagePageKey: 1, kIOHIDPrimaryUsageKey: 5]
        IOHIDManagerSetDeviceMatching(manager, match as CFDictionary)
        IOHIDManagerScheduleWithRunLoop(manager, CFRunLoopGetMain(), CFRunLoopMode.commonModes.rawValue)
    }

    private func write(_ pad: IOHIDDevice, _ strong: UInt8, _ weak: UInt8) -> IOReturn {
        let report: [UInt8] = [5, strong, weak, 0, 0]
        return IOHIDDeviceSetReport(pad, kIOHIDReportTypeOutput, 5, report, report.count)
    }

    private func stop() {
        if let pad = active {
            _ = write(pad, 0, 0)
            IOHIDDeviceClose(pad, 0)
            active = nil
        }
    }

    func stopForQuit() { queue.sync { stop() } }

    func play(_ strong: Float, _ weak: Float, seconds: Double) {
        queue.async { [self] in
            guard let devices = IOHIDManagerCopyDevices(manager) as? Set<IOHIDDevice>,
                  devices.count == 1, let pad = devices.first else { stop(); status("No unique Ultimate 2 HID device"); return }
            if active != pad {
                stop()
                let opened = IOHIDDeviceOpen(pad, 0)
                guard opened == kIOReturnSuccess else { status("Ultimate 2 HID open failed (\(opened))"); return }
                active = pad
            }
            generation += 1
            let pulse = generation
            let result = write(pad, UInt8((strong * 100).rounded()), UInt8((weak * 100).rounded()))
            status(result == kIOReturnSuccess ? "Ultimate 2 Bluetooth rumble sent" : "Ultimate 2 Bluetooth write failed (\(result))")
            guard result == kIOReturnSuccess else { stop(); return }
            queue.asyncAfter(deadline: .now() + seconds) { [self] in
                if generation == pulse { stop() }
            }
        }
    }
}

/// The page's rumble bridge plays on the pads assigned to its window.
@MainActor final class Rumble {
    static let shared = Rumble()
    private let ultimate2 = Ultimate2Rumble()
    func stopForQuit() { ultimate2.stopForQuit() }
    private var engines: [ObjectIdentifier: [GCHapticsLocality: CHHapticEngine]] = [:]
    private var players: [ObjectIdentifier: [GCHapticsLocality: CHHapticPatternPlayer]] = [:]

    func handle(_ message: WKScriptMessage) {
        guard let body = message.body as? [String: Any] else { return }
        let n = { (key: String) in
            let value = Float(truncating: (body[key] as? NSNumber) ?? 0)
            return value.isFinite ? value.clamped(0, 1) : 0
        }
        let ms = Double(truncating: (body["ms"] as? NSNumber) ?? 120).clamped(10, 2000)
        guard ms.isFinite else { return }
        play(strong: n("strong"), weak: n("weak"), left: n("left"), right: n("right"), seconds: ms / 1000, on: PadRouter.shared.pads(for: message.webView))
    }

    func play(strong: Float, weak: Float, left: Float, right: Float, seconds: Double, on pads: [GCController]) {
        for pad in pads {
            guard let haptics = pad.haptics else {
                if pad.vendorName == Ultimate2Rumble.name {
                    ultimate2.play(max(strong, left * 0.5), max(weak, right * 0.5), seconds: seconds)
                }
                continue
            }
            let has = haptics.supportedLocalities
            // Handles apart where they can be, both together where they cannot.
            var parts: [(GCHapticsLocality, Float)] = has.contains(.leftHandle) && has.contains(.rightHandle)
                ? [(.leftHandle, strong), (.rightHandle, weak)]
                : [(.handles, max(strong, weak))]
            if has.contains(.leftTrigger) { parts.append((.leftTrigger, left)) }
            if has.contains(.rightTrigger) { parts.append((.rightTrigger, right)) }
            for (locality, level) in parts where level > 0 { buzz(pad, locality, level, seconds) }
        }
    }

    private func buzz(_ pad: GCController, _ locality: GCHapticsLocality, _ level: Float, _ seconds: Double) {
        let id = ObjectIdentifier(pad)
        guard let engine = engine(pad, locality) else { return }
        let event = CHHapticEvent(eventType: .hapticContinuous, parameters: [
            CHHapticEventParameter(parameterID: .hapticIntensity, value: level),
            CHHapticEventParameter(parameterID: .hapticSharpness, value: 0.5),
        ], relativeTime: 0, duration: seconds)
        do {
            try? players[id]?[locality]?.stop(atTime: CHHapticTimeImmediate) // A new kick takes the place of one still going.
            let player = try engine.makePlayer(with: CHHapticPattern(events: [event], parameters: []))
            try player.start(atTime: CHHapticTimeImmediate)
            players[id, default: [:]][locality] = player
        } catch {
            engines[id]?[locality] = nil // Started again on the next kick (a controller that slept stops its engine).
        }
    }

    private func engine(_ pad: GCController, _ locality: GCHapticsLocality) -> CHHapticEngine? {
        let id = ObjectIdentifier(pad)
        if let engine = engines[id]?[locality] { return engine }
        guard let engine = pad.haptics?.createEngine(withLocality: locality) else { return nil }
        engine.stoppedHandler = { [weak self] _ in Task { @MainActor in self?.engines[id]?[locality] = nil } }
        engine.resetHandler = { [weak self] in Task { @MainActor in self?.engines[id]?[locality] = nil } }
        guard (try? engine.start()) != nil else { return nil }
        engines[id, default: [:]][locality] = engine
        return engine
    }
}

/// 🗣️ Captions. rax's mic meter asks (`webkit.messageHandlers.acCaptions.postMessage({on})`,
/// rax/client.mjs) and the app listens with the Speech framework, on the device where it
/// can, and tells the page each guess as it changes: an `ac:caption` event with
/// `{ text, final }`. WebKit's own SpeechRecognition asks nothing of the app and is not
/// used. A recognition task lasts about a minute, so each is ended after 50 s, or at a
/// final result, and the next begins on the same microphone tap.
@MainActor final class Captions {
    static let shared = Captions()
    private let engine = AVAudioEngine()
    private var recognizer: SFSpeechRecognizer?
    private var request: SFSpeechAudioBufferRecognitionRequest?
    private var task: SFSpeechRecognitionTask?
    private var listeners: [ObjectIdentifier: WeakView] = [:]
    private var pendingRax: [ObjectIdentifier: UUID] = [:]
    private var renewal: Timer?
    private var tapped = false
    private let live = LiveRequest() // (the request the audio thread hands buffers to)

    private struct WeakView { weak var view: WKWebView? }
    /// The request the audio thread hands buffers to, but only while someone is speaking: the
    /// recogniser works on every buffer it is given, silence too, and on an 8 GB Mac that cost
    /// rax half its frames (2026-11-30). A buffer louder than VOICE_DB opens the gate, which stays
    /// open HOLD seconds after the last one; the few buffers before it are sent first, so the
    /// start of a word is not lost.
    private final class LiveRequest: @unchecked Sendable {
        private let lock = NSLock()
        private var request: SFSpeechAudioBufferRecognitionRequest?
        private var lead: [AVAudioPCMBuffer] = []
        private var lastVoice: TimeInterval = 0
        private static let VOICE_DB: Float = -48, HOLD: TimeInterval = 1.2, LEAD = 6
        func set(_ r: SFSpeechAudioBufferRecognitionRequest?) { lock.lock(); request = r; lead.removeAll(); lock.unlock() }
        func append(_ b: AVAudioPCMBuffer) {
            let now = ProcessInfo.processInfo.systemUptime, loud = Self.level(b) > Self.VOICE_DB
            lock.lock(); defer { lock.unlock() }
            guard let request else { return }
            if loud { lastVoice = now }
            if now - lastVoice < Self.HOLD {
                for kept in lead { request.append(kept) }
                lead.removeAll(keepingCapacity: true)
                request.append(b)
            } else {
                // (Copied: the tap hands the same buffer back each time.)
                if let copy = AVAudioPCMBuffer(pcmFormat: b.format, frameCapacity: b.frameLength) {
                    copy.frameLength = b.frameLength
                    if let from = b.floatChannelData, let to = copy.floatChannelData {
                        for c in 0..<Int(b.format.channelCount) { to[c].update(from: from[c], count: Int(b.frameLength)) }
                        lead.append(copy)
                        if lead.count > Self.LEAD { lead.removeFirst() }
                    }
                }
            }
        }
        /// The buffer's loudness in dB below full scale, from its first channel.
        private static func level(_ b: AVAudioPCMBuffer) -> Float {
            guard let data = b.floatChannelData?[0], b.frameLength > 0 else { return -120 }
            var power: Float = 0
            for i in 0..<Int(b.frameLength) { power += data[i] * data[i] }
            return 10 * log10(max(1e-12, power / Float(b.frameLength)))
        }
    }

    func handle(_ message: WKScriptMessage) {
        guard let body = message.body as? [String: Any], let view = message.webView else { return }
        let id = ObjectIdentifier(view)
        pendingRax[id] = nil
        if (body["on"] as? Bool) == true, let endpoint = RaxMicAccess.endpoint(message.frameInfo) {
            let attempt = UUID(), frame = message.frameInfo
            pendingRax[id] = attempt
            Task { @MainActor [weak view] in
                guard let view, await RaxMicAccess.allows(view, frame, endpoint),
                      self.pendingRax[id] == attempt else { return }
                self.pendingRax[id] = nil
                self.listeners[id] = WeakView(view: view)
                self.start()
            }
            return
        }
        if (body["on"] as? Bool) == true { listeners[id] = WeakView(view: view) } else { listeners[id] = nil }
        listeners = listeners.filter { $0.value.view != nil }
        listeners.isEmpty ? stop() : start()
    }

    private func tell(_ text: String, final: Bool) {
        guard let data = try? JSONSerialization.data(withJSONObject: ["text": text, "final": final]),
              let json = String(data: data, encoding: .utf8) else { return }
        for listener in listeners.values {
            listener.view?.evaluateJavaScript("window.dispatchEvent(new CustomEvent('ac:caption', { detail: \(json) }))", completionHandler: nil)
        }
    }

    private func start() {
        guard task == nil else { return }
        SFSpeechRecognizer.requestAuthorization { status in
            Task { @MainActor in
                guard status == .authorized else { self.tell("", final: true); NSLog("AC captions: speech not authorized (%d)", status.rawValue); return }
                self.begin()
            }
        }
    }

    private func begin() {
        guard !listeners.isEmpty, task == nil else { return }
        if recognizer == nil { recognizer = SFSpeechRecognizer(locale: Locale(identifier: "en-US")) ?? SFSpeechRecognizer() }
        guard let recognizer, recognizer.isAvailable else { NSLog("AC captions: no recognizer"); return }
        let request = SFSpeechAudioBufferRecognitionRequest()
        request.shouldReportPartialResults = true
        if recognizer.supportsOnDeviceRecognition { request.requiresOnDeviceRecognition = true }
        self.request = request
        live.set(request)
        if !tapped {
            let input = engine.inputNode
            let live = self.live
            input.installTap(onBus: 0, bufferSize: 1024, format: input.outputFormat(forBus: 0)) { buffer, _ in
                live.append(buffer) // (on the audio thread)
            }
            tapped = true
            engine.prepare()
            do { try engine.start() } catch { NSLog("AC captions: mic would not start: %@", "\(error)"); stop(); return }
        }
        task = recognizer.recognitionTask(with: request) { [weak self] result, error in
            let text = result?.bestTranscription.formattedString
            let final = result?.isFinal ?? false
            Task { @MainActor in
                guard let self else { return }
                if let text { self.tell(text, final: final) }
                if final || error != nil { self.renew() }
            }
        }
        renewal?.invalidate()
        renewal = Timer.scheduledTimer(withTimeInterval: 50, repeats: false) { _ in Task { @MainActor in Captions.shared.renew() } }
    }

    private func renew() {
        task?.cancel(); task = nil
        live.set(nil); request?.endAudio(); request = nil
        if !listeners.isEmpty { begin() }
    }

    private func stop() {
        renewal?.invalidate(); renewal = nil
        task?.cancel(); task = nil
        live.set(nil); request?.endAudio(); request = nil
        if tapped { engine.inputNode.removeTap(onBus: 0); engine.stop(); tapped = false }
    }
}

private extension Comparable {
    func clamped(_ low: Self, _ high: Self) -> Self { min(max(self, low), high) }
}
#endif

#if os(macOS)
private final class RunningDockIcon: NSView {
    private let tile: NSDockTile
    private let still = DockIcon.pals(in: .main)
    private let sheet = Bundle.main.url(forResource: "sheet-3x", withExtension: "png")
        .flatMap(NSImage.init(contentsOf:))
    private var watcher: DockIconWatcher?
    private var look: DockIcon.Look?
    private var timer: Timer?
    private var frameIndex = 0
    private let frameCount = 60

    init(tile: NSDockTile) {
        self.tile = tile
        super.init(frame: NSRect(origin: .zero, size: tile.size))
        tile.contentView = self
        watcher = DockIconWatcher { [weak self] look in
            self?.look = look
            self?.tile.display()
        }
        NSWorkspace.shared.notificationCenter.addObserver(
            self, selector: #selector(updateMotion), name: NSWorkspace.accessibilityDisplayOptionsDidChangeNotification,
            object: nil)
        updateMotion()
    }

    required init?(coder: NSCoder) { nil }

    @objc private func updateMotion() {
        if NSWorkspace.shared.accessibilityDisplayShouldReduceMotion || sheet == nil {
            timer?.invalidate()
            timer = nil
        } else if timer == nil {
            let clock = Timer(timeInterval: 1.0 / 15, repeats: true) { [weak self] _ in
                guard let self else { return }
                self.frameIndex = (self.frameIndex + 1) % self.frameCount
                self.tile.display()
            }
            timer = clock
            RunLoop.main.add(clock, forMode: .common)
        }
        tile.display()
    }

    override func draw(_ dirtyRect: NSRect) {
        guard let look else { return }
        guard timer != nil, let sheet else {
            DockIcon.draw(in: bounds, look: look, pals: still)
            return
        }
        DockIcon.draw(in: bounds, look: look, pals: nil)
        let frameWidth = sheet.size.width / CGFloat(frameCount)
        let source = NSRect(x: CGFloat(frameIndex) * frameWidth, y: 0,
                            width: frameWidth, height: sheet.size.height)
        let width = min(bounds.width, bounds.height) * 0.67
        let height = width * source.height / source.width
        let art = NSRect(x: bounds.midX - width / 2, y: bounds.midY - height / 2,
                         width: width, height: height)
        sheet.draw(in: art, from: source, operation: .sourceOver, fraction: 1)
    }
}

/// 📐 The front window held to a shape. A ratio keeps the window's height and takes the width that fits it;
/// a phone takes the phone's own size in points, made smaller only where the screen is too small for it.
/// The window then keeps the shape as it is resized, until Free. Nothing is done to a window that is full screen.
@MainActor enum WindowShape {
    struct Shape { let name: String; let size: NSSize; var exact = false }
    static let ratios = [("16:9", 16, 9), ("4:3", 4, 3), ("1:1", 1, 1), ("3:4", 3, 4), ("9:16", 9, 16)]
        .map { Shape(name: $0.0, size: NSSize(width: $0.1, height: $0.2)) }
    static let phones = [("iPhone SE", 375, 667), ("iPhone 16", 393, 852), ("iPhone 17 and 17 Pro", 402, 874),
                         ("iPhone Air", 420, 912), ("iPhone 17 Pro Max", 440, 956)]
        .map { Shape(name: "\($0.0)  \($0.1) × \($0.2)", size: NSSize(width: $0.1, height: $0.2), exact: true) }

    private static var window: NSWindow? {
        guard let window = AppNavigation.active?.webView?.window ?? NSApp.keyWindow,
              !window.styleMask.contains(.fullScreen), !FastFullscreen.isOn(window) else { return nil }
        return window
    }

    static func free() { window?.contentResizeIncrements = NSSize(width: 1, height: 1) } // (this takes the ratio off)

    static func apply(_ shape: Shape) {
        guard let window else { return }
        let now = window.contentRect(forFrameRect: window.frame).size
        fit(window, to: shape.exact ? shape.size : NSSize(width: now.height * shape.size.width / shape.size.height, height: now.height))
    }

    static func rotate() {
        guard let window else { return }
        let now = window.contentRect(forFrameRect: window.frame).size
        fit(window, to: NSSize(width: now.height, height: now.width), lock: window.contentAspectRatio != .zero)
    }

    /// The content at this size, or as near as the screen has room for, about the point the window's top middle is at.
    private static func fit(_ window: NSWindow, to wanted: NSSize, lock: Bool = true) {
        let room = (window.screen ?? NSScreen.main)?.visibleFrame ?? window.frame
        let chrome = window.frame.height - window.contentRect(forFrameRect: window.frame).height
        let scale = min(1, room.width / wanted.width, (room.height - chrome) / wanted.height)
        let size = NSSize(width: (wanted.width * scale).rounded(), height: (wanted.height * scale).rounded())
        if lock { window.contentAspectRatio = size }
        var frame = window.frameRect(forContentRect: NSRect(origin: .zero, size: size))
        frame.origin = NSPoint(x: window.frame.midX - frame.width / 2, y: window.frame.maxY - frame.height)
        frame.origin.x = max(room.minX, min(frame.origin.x, room.maxX - frame.width))
        frame.origin.y = max(room.minY, min(frame.origin.y, room.maxY - frame.height))
        window.setFrame(frame, display: true, animate: false)
    }
}

private struct ComputerWindowCommands: Commands {
    @Environment(\.openWindow) private var openWindow
    @FocusedObject private var navigation: AppNavigation?
    @AppStorage(ClaudeIn.doorSetting) private var door = ClaudeIn.doorDefault
    @AppStorage(ClaudeIn.relaySetting) private var relay = false

    var body: some Commands {
        // 🪟 The delegate's way to a new window, given here as well as by a window's own view: the menus exist
        // before any window does, and a launch that restores none had no way to open one (AppDelegate.windowAtLaunch).
        let _ = { if AppDelegate.shared?.openPromptWindow == nil { AppDelegate.shared?.openPromptWindow = { openWindow(id: "prompt") } } }()
        CommandGroup(replacing: .newItem) {
            Button("New Window") { openWindow(id: "prompt") }
                .keyboardShortcut("n")
            Button("Prompt") { navigation?.prompt() }
                .keyboardShortcut("l").disabled(navigation == nil)
            Button("Reload") { navigation?.reload() }
                .keyboardShortcut("r").disabled(navigation == nil)
            Button("Hard Reload") { navigation?.hardReload() }
                .keyboardShortcut("r", modifiers: [.command, .shift]).disabled(navigation == nil)
            Button("Open Audio…") {
                let panel = NSOpenPanel()
                panel.allowedContentTypes = [.audio]
                panel.begin { response in
                    if response == .OK, let url = panel.url { PopPlayer.shared.openFile(url) }
                }
            }.keyboardShortcut("o")
        }
        // 📐 View › Aspect Ratio, over the system's Enter Full Screen (`WindowShape`).
        CommandGroup(after: .toolbar) {
            Menu("Aspect Ratio") {
                Button("Free") { WindowShape.free() }
                Divider()
                ForEach(WindowShape.ratios, id: \.name) { shape in Button(shape.name) { WindowShape.apply(shape) } }
                Divider()
                ForEach(WindowShape.phones, id: \.name) { shape in Button(shape.name) { WindowShape.apply(shape) } }
                Divider()
                Button("Rotate") { WindowShape.rotate() }
            }
        }
        if MacBrowser.launcher != nil {
            CommandMenu("Runtime") { BrowserMenu(navigation: navigation) }
        }
        // 🦀 The two ways an agent may drive this app (ContentView.swift `ClaudeIn`).
        // A menu, so that only someone at this Mac can open one: no page can.
        CommandMenu("Agents") {
            Toggle("Door on This Mac", isOn: Binding(get: { door }, set: { door = $0; ClaudeIn.shared.applyDoors() }))
            Toggle("Relay through Aesthetic Computer", isOn: Binding(get: { relay }, set: { relay = $0; ClaudeIn.shared.applyDoors() }))
            Button("Copy Relay Key") {
                NSPasteboard.general.clearContents()
                NSPasteboard.general.setString(ClaudeIn.relayKey, forType: .string)
            }.disabled(!relay)
            Divider()
            Button("How Agents Connect…") {
                if let url = URL(string: ClaudeIn.docs) { NSWorkspace.shared.open(url) }
            }
        }
    }
}
#endif

// Push permission is requested by `notifs` or a one-time offer after sign-in. Native opt-out also stops APNs
// immediately; the web bridge retries server cleanup if the device is offline.
@MainActor
class AppDelegate: NSObject, ACApplicationDelegate {
    static var shared: AppDelegate?
    weak var appWebView: WKWebView?
    #if os(macOS)
    var openPromptWindow: (() -> Void)?
    private var awaitingPromptWindow = false

    func applicationWillTerminate(_ notification: Notification) { Rumble.shared.stopForQuit() }

    func promptWindowAttached() { awaitingPromptWindow = false }

    private func showPromptWindow() {
        if let window = AppNavigation.active?.webView?.window ?? NSApp.orderedWindows.first(where: {
            $0.canBecomeMain && !($0 is NSPanel) && ($0.isVisible || $0.isMiniaturized)
        }) {
            window.deminiaturize(nil)
            window.makeKeyAndOrderFront(nil)
        } else if !awaitingPromptWindow, let openPromptWindow {
            awaitingPromptWindow = true
            openPromptWindow()
        }
    }

    private var dockIcon: RunningDockIcon?
    #endif
    private let webViews = NSHashTable<WKWebView>.weakObjects()
    private let optedInKey = "acNotificationsOptedIn"
    private let tokenKey = "acNotificationToken"
    private let offeredKey = "acNotificationsOffered"
    private var revision = 0
    private var pendingSubscribe: Int?
    private var optedIn: Bool {
        get { UserDefaults.standard.bool(forKey: optedInKey) }
        set { UserDefaults.standard.set(newValue, forKey: optedInKey) }
    }
    private var apnsToken: String? {
        get { UserDefaults.standard.string(forKey: tokenKey) }
        set { UserDefaults.standard.set(newValue, forKey: tokenKey) }
    }

    override init() {
        super.init()
        #if os(macOS)
        LaunchTrace.mark("delegate:init")
        #endif
        AppDelegate.shared = self
    }

    #if os(macOS)
    func applicationDidFinishLaunching(_ notification: Notification) {
        LaunchTrace.mark("didFinishLaunching")
        if BowlComparison.probe != nil { return }
        startNotifications()
        NotificationCenter.default.addObserver(self, selector: #selector(controllerConnected(_:)),
                                               name: .GCControllerDidConnect, object: nil)
        for pad in GCController.controllers() { bindFrameChart(to: pad) }
        PadRouter.shared.start()
        dockIcon = RunningDockIcon(tile: NSApp.dockTile)
        NSApp.activate(ignoringOtherApps: true)
        windowAtLaunch()
    }

    /// 🪟 A launch always ends with a window. The scene is a plain WindowGroup, so macOS restores what was open
    /// at the last quit, and after a quit with every window closed that is nothing: the app came up as a Dock
    /// icon and menus alone, every launch, until someone found New Window (2026-12-06, five launches of five).
    /// Asked twice, a moment apart, in case the menus (which hold the way to a new window) are not up at the first.
    private func windowAtLaunch(tries: Int = 2) {
        DispatchQueue.main.asyncAfter(deadline: .now() + 0.6) { [weak self] in
            guard let self else { return }
            let has = NSApp.windows.contains { $0.canBecomeMain && !($0 is NSPanel) && ($0.isVisible || $0.isMiniaturized) }
            if has || self.awaitingPromptWindow { return }
            if self.openPromptWindow != nil { self.showPromptWindow() }
            else if tries > 1 { self.windowAtLaunch(tries: tries - 1) }
        }
    }

    @objc private func controllerConnected(_ note: Notification) {
        if let pad = note.object as? GCController { bindFrameChart(to: pad) }
    }

    private func bindFrameChart(to pad: GCController) {
        pad.extendedGamepad?.rightThumbstickButton?.pressedChangedHandler = { _, _, pressed in
            guard pressed else { return }
            DispatchQueue.main.async {
                guard NSApp.isActive, let webView = AppNavigation.active?.webView,
                      webView.url?.host == "aesthetic.computer" else { return }
                // The open Rax sheet handles R3 in its own renderer.
                webView.evaluateJavaScript("""
                    if (!window.acRaxSheet?.up && typeof window.acFpsHud === 'function') {
                        window.acFpsHud(localStorage.getItem('ac:fps-hud') !== '1');
                    }
                    """, completionHandler: nil)
            }
        }
    }

    func applicationShouldHandleReopen(_ sender: NSApplication, hasVisibleWindows flag: Bool) -> Bool {
        showPromptWindow()
        return false
    }

    func application(_ application: NSApplication, open urls: [URL]) {
        for url in urls {
            if url.isFileURL { PopPlayer.shared.openFile(url) }
            else { openDestination(url) }
        }
        if let window = application.keyWindow ?? application.mainWindow {
            window.deminiaturize(nil)
            window.makeKeyAndOrderFront(nil)
        }
        application.activate(ignoringOtherApps: true)
    }
    #else
    func application(
        _ application: UIApplication,
        didFinishLaunchingWithOptions launchOptions: [UIApplication.LaunchOptionsKey: Any]?
    ) -> Bool {
        startNotifications()
        ACDevices.report(.open)
        return true
    }
    #endif

    private func openDestination(_ url: URL) {
        #if os(macOS)
        if let navigation = AppNavigation.active { navigation.open(url) }
        else if AppRoute.destination(for: url) != nil {
            AppNavigation.pendingURL = url
            showPromptWindow()
        }
        #else
        AppNavigation.shared.open(url)
        #endif
    }

    private func startNotifications() {
        UNUserNotificationCenter.current().delegate = self
        if optedIn {
            // Refresh an existing opt-in silently. Never request permission here.
            let current = revision
            Task {
                let settings = await UNUserNotificationCenter.current().notificationSettings()
                guard revision == current, optedIn else { return }
                if settings.authorizationStatus == .authorized || settings.authorizationStatus == .provisional {
                    ACApplication.shared.registerForRemoteNotifications()
                }
            }
        } else {
            // Includes upgrades from the former automatic launch-time subscription.
            ACApplication.shared.unregisterForRemoteNotifications()
        }
    }

    func application(_ application: ACApplication, didFailToRegisterForRemoteNotificationsWithError error: Error) {
        finishSubscribe(ok: false)
    }

    func application(_ application: ACApplication, didRegisterForRemoteNotificationsWithDeviceToken deviceToken: Data) {
        apnsToken = deviceToken.map { String(format: "%02x", $0) }.joined()
        if optedIn, let apnsToken { ACDevices.report(.push, push: ACDevices.apns(apnsToken)) }
        if let webView = appWebView { synchronizePush(in: webView) }
    }

    func pushBridgeReady(in webView: WKWebView) {
        webViews.add(webView)
        appWebView = webView
        synchronizePush(in: webView)
    }

    func triggerSubscribe(in webView: WKWebView) {
        guard pendingSubscribe == nil else { return }
        webViews.add(webView)
        appWebView = webView
        revision += 1
        let current = revision
        pendingSubscribe = current
        Task {
            let center = UNUserNotificationCenter.current()
            let settings = await center.notificationSettings()
            guard revision == current else { return }
            var granted = settings.authorizationStatus == .authorized || settings.authorizationStatus == .provisional
            if settings.authorizationStatus == .notDetermined {
                do { granted = try await center.requestAuthorization(options: [.alert, .badge, .sound]) }
                catch { finishSubscribe(ok: false); return }
            }
            guard revision == current else { return }
            guard granted else {
                optedIn = false
                pendingSubscribe = nil
                ACApplication.shared.unregisterForRemoteNotifications()
                for view in webViews.allObjects { synchronizePush(in: view) }
                notificationAlert("Notifications are off", "Allow notifications in system settings, then enter ‘notifs’ again.", settings: true)
                return
            }
            optedIn = true
            ACApplication.shared.registerForRemoteNotifications()
            // A missing APNs callback must not leave the command stuck forever.
            // Long enough for the web bridge's retried registration.
            try? await Task.sleep(nanoseconds: 35_000_000_000)
            if pendingSubscribe == current { finishSubscribe(ok: false) }
        }
    }

    // Asked once per install, after sign-in, and only while iOS hasn't asked
    // yet. "Not now" leaves `notifs` as the way in; nothing re-prompts.
    func offerNotifications(in webView: WKWebView) {
        #if os(iOS)
        guard !optedIn, pendingSubscribe == nil, !UserDefaults.standard.bool(forKey: offeredKey) else { return }
        Task {
            let settings = await UNUserNotificationCenter.current().notificationSettings()
            guard settings.authorizationStatus == .notDetermined else {
                UserDefaults.standard.set(true, forKey: offeredKey)
                return
            }
            // Let the signed-in page settle before interrupting it.
            try? await Task.sleep(nanoseconds: 3_000_000_000)
            guard !optedIn, pendingSubscribe == nil, !UserDefaults.standard.bool(forKey: offeredKey) else { return }
            UserDefaults.standard.set(true, forKey: offeredKey)
            let alert = UIAlertController(title: "Turn on notifications?",
                message: "Get a note when someone sends you mail, a mood or a scream. You can turn them off anytime with ‘nonotifs’.",
                preferredStyle: .alert)
            alert.addAction(UIAlertAction(title: "Not now", style: .cancel))
            alert.addAction(UIAlertAction(title: "Turn on", style: .default) { _ in
                self.triggerSubscribe(in: webView)
            })
            var controller = webView.window?.rootViewController
            while let presented = controller?.presentedViewController { controller = presented }
            controller?.present(alert, animated: true)
        }
        #endif
    }

    func triggerUnsubscribe(in webView: WKWebView) {
        webViews.add(webView)
        appWebView = webView
        revision += 1
        let current = revision
        pendingSubscribe = nil
        optedIn = false
        ACApplication.shared.unregisterForRemoteNotifications()
        ACDevices.report(.push, push: NSNull())
        Task {
            var cleaned = true
            for view in webViews.allObjects {
                guard revision == current else { return }
                let ok = await sendPushState(in: view, enabled: false, token: apnsToken)
                cleaned = cleaned && ok
            }
            guard revision == current else { return }
            if cleaned { apnsToken = nil }
            notificationAlert("Notifications off", cleaned
                ? "Enter ‘notifs’ to turn them on again."
                : "Notifications are off on this device. Server cleanup will retry when you reconnect.")
        }
    }

    private func synchronizePush(in webView: WKWebView) {
        let current = revision
        let enabled = optedIn
        let token = apnsToken
        guard !enabled || token != nil else { return }
        Task {
            guard revision == current else { return }
            let ok = await sendPushState(in: webView, enabled: enabled, token: token)
            guard revision == current else { return }
            if enabled { finishSubscribe(ok: ok) }
            else if ok { apnsToken = nil }
        }
    }

    private func sendPushState(in webView: WKWebView, enabled: Bool, token: String?) async -> Bool {
        guard webView.url?.scheme == "https", webView.url?.host == "aesthetic.computer" else { return false }
        return await withCheckedContinuation { continuation in
            webView.callAsyncJavaScript("""
                if (window.iOSPushBridgeVersion !== 2) return {ok: false};
                return enabled ? await window.iOSReceivePushToken(token)
                    : await window.iOSUnregisterPushToken(token);
                """, arguments: ["enabled": enabled, "token": token ?? ""], in: nil, in: .page) { result in
                if case .success(let value) = result {
                    let response = value as? [String: Any]
                    continuation.resume(returning: response?["ok"] as? Bool == true && response?["enabled"] as? Bool == enabled)
                } else { continuation.resume(returning: false) }
            }
        }
    }

    private func finishSubscribe(ok: Bool) {
        guard pendingSubscribe == revision else { return }
        pendingSubscribe = nil
        notificationAlert(ok ? "Notifications on" : "Couldn’t finish subscribing", ok
            ? "You’ll receive screams, moods, and mail when signed in. Enter ‘nonotifs’ to turn them off on this device."
            : "Check your connection and enter ‘notifs’ again.")
    }

    private func notificationAlert(_ title: String, _ message: String, settings: Bool = false) {
        #if os(macOS)
        let alert = NSAlert()
        alert.messageText = title
        alert.informativeText = message
        alert.addButton(withTitle: "OK")
        if let window = appWebView?.window { alert.beginSheetModal(for: window) }
        else { alert.runModal() }
        #else
        let alert = UIAlertController(title: title, message: message, preferredStyle: .alert)
        alert.addAction(UIAlertAction(title: "OK", style: .cancel))
        if settings {
            alert.addAction(UIAlertAction(title: "Settings", style: .default) { _ in
                if let url = URL(string: UIApplication.openSettingsURLString) { UIApplication.shared.open(url) }
            })
        }
        var controller = appWebView?.window?.rootViewController
        while let presented = controller?.presentedViewController { controller = presented }
        controller?.present(alert, animated: true)
        #endif
    }
}

extension AppDelegate: UNUserNotificationCenterDelegate {

    // Notification arrives while the app is open.
    func userNotificationCenter(
        _ center: UNUserNotificationCenter,
        willPresent notification: UNNotification
    ) async
    -> UNNotificationPresentationOptions
    {
        return optedIn ? [.banner, .sound] : []
    }

    // Notification tapped while the app wasn't open — jump to its piece.
    func userNotificationCenter(
        _ center: UNUserNotificationCenter,
        didReceive response: UNNotificationResponse
    ) async {
        // AppNavigation outlives the web view. Cold launches and offline starts
        // retain the destination until ContentView can load it.
        if let url = AppRoute.notificationDestination(response.notification.request.content.userInfo) {
            openDestination(url)
        }
    }
}

/// This install's row in the AC network device registry (POST /api/app-device),
/// the same table choir, Whistlegraph and Aesel report to. Anonymous: the
/// account lives in the web view, so rows count devices, not people.
@MainActor enum ACDevices {
    enum Event: String { case open, push }

    static func apns(_ token: String) -> [String: Any] {
        #if DEBUG
        let env = "sandbox"
        #else
        let env = "production"
        #endif
        return ["kind": "apns", "token": token, "env": env]
    }

    static func report(_ event: Event, push: Any? = nil) {
        #if os(iOS)
        guard let deviceId = UIDevice.current.identifierForVendor?.uuidString else { return }
        let info = Bundle.main.infoDictionary ?? [:]
        let pad = UIDevice.current.userInterfaceIdiom == .pad
        var body: [String: Any] = ["app": "aestheticcomputer", "deviceId": deviceId, "event": event.rawValue,
                                   "platform": pad ? "ipados" : "ios", "label": pad ? "iPad" : "iPhone",
                                   "os": UIDevice.current.systemVersion, "model": machine()]
        if let version = info["CFBundleShortVersionString"] as? String { body["version"] = version }
        if let build = info["CFBundleVersion"] as? String, build.allSatisfy(\.isNumber) { body["build"] = build }
        if let push { body["push"] = push }
        var request = URLRequest(url: URL(string: "https://aesthetic.computer/api/app-device")!, timeoutInterval: 10)
        request.httpMethod = "POST"
        request.setValue("application/json", forHTTPHeaderField: "Content-Type")
        request.httpBody = try? JSONSerialization.data(withJSONObject: body)
        Task { _ = try? await URLSession.shared.data(for: request) } // best effort
        #endif
    }

    private static func machine() -> String {
        var info = utsname()
        uname(&info)
        return withUnsafeBytes(of: &info.machine) { String(decoding: $0.prefix { $0 != 0 }, as: UTF8.self) }
    }
}

#if os(macOS)
// pointer lock shim: WKWebView exposes requestPointerLock but never grants it
// (the request rejects with pointerlockerror), so the page's API is replaced
// in every aesthetic.computer frame, the rax iframe included. The frame that
// asks gets the cursor hidden and pinned, and raw mouse deltas arrive as
// mousemove events with movementX/Y until Escape, exitPointerLock, a resign
// of the app or key window, or a navigation.
@MainActor enum PointerLock {
    private(set) static var active = false
    private static weak var webView: WKWebView?
    private static var frame: WKFrameInfo?
    private static var monitors: [Any] = []
    private static var observers: [NSObjectProtocol] = []
    private static var dx = 0.0, dy = 0.0, flushing = false

    // A local playtest opts in to one loopback server at launch.
    private static let previewPort: Int = {
        let args = ProcessInfo.processInfo.arguments
        guard let i = args.firstIndex(of: "--rax-preview-port"), i + 1 < args.count,
              let port = Int(args[i + 1]), (1...65535).contains(port) else { return 0 }
        return port
    }()
    static let script = """
        (() => {
          const bridge = window.webkit?.messageHandlers?.acPointerLock;
          const trusted = ['https://aesthetic.computer', 'https://rax.ac'].includes(location.origin);
          const preview = \(previewPort) > 0 && location.origin === 'http://127.0.0.1:\(previewPort)';
          if (!bridge || !(trusted || preview)) return;
          let locked = null;
          Object.defineProperty(Document.prototype, 'pointerLockElement', { configurable: true, get: () => locked });
          const change = () => document.dispatchEvent(new Event('pointerlockchange'));
          Element.prototype.requestPointerLock = function () {
            locked = this;
            bridge.postMessage({ type: 'pointerlock', on: true });
            change();
            return Promise.resolve();
          };
          Document.prototype.exitPointerLock = function () {
            if (!locked) return;
            locked = null;
            bridge.postMessage({ type: 'pointerlock', on: false });
            change();
          };
          window.__acPointerMove = (dx, dy) => {
            if (!locked) return;
            const e = new MouseEvent('mousemove', { bubbles: true, movementX: dx, movementY: dy });
            Object.defineProperty(e, 'movementX', { value: dx });
            Object.defineProperty(e, 'movementY', { value: dy });
            locked.dispatchEvent(e);
          };
        })();
        """

    static func allowsCursorControl(_ origin: WKSecurityOrigin) -> Bool {
        let trusted = origin.protocol == "https" && ["aesthetic.computer", "rax.ac"].contains(origin.host) && [0, 443].contains(origin.port)
        let preview = previewPort > 0 && origin.protocol == "http" && origin.host == "127.0.0.1" && origin.port == previewPort
        return trusted || preview
    }

    static func handle(_ message: WKScriptMessage) {
        guard allowsCursorControl(message.frameInfo.securityOrigin),
              let body = message.body as? [String: Any], let on = body["on"] as? Bool else { return }
        if on, let view = message.webView { lock(view, frame: message.frameInfo) }
        else if !on { release(notifyPage: false) }
    }

    private static func lock(_ view: WKWebView, frame info: WKFrameInfo) {
        release(notifyPage: true) // another frame took over; tell the old one
        webView = view
        frame = info
        active = true
        NSCursor.hide()
        // (The hidden cursor is put in the middle of the page before it is frozen, and a press that lands outside the page is let fall: frozen over the title bar, a click while playing closed the window, 2026-11-29.)
        if let window = view.window, let screen = window.screen ?? NSScreen.main {
            let inWindow = view.convert(NSPoint(x: view.bounds.midX, y: view.bounds.midY), to: nil)
            let onScreen = window.convertPoint(toScreen: inWindow)
            let top = NSScreen.screens.first?.frame.maxY ?? screen.frame.maxY
            CGWarpMouseCursorPosition(CGPoint(x: onScreen.x, y: top - onScreen.y))
        }
        _ = CGAssociateMouseAndMouseCursorPosition(0)
        let press = NSEvent.addLocalMonitorForEvents(matching: [.leftMouseDown, .rightMouseDown, .otherMouseDown]) { event in
            MainActor.assumeIsolated {
                guard let view = webView, event.window === view.window else { return event }
                let at = view.convert(event.locationInWindow, from: nil)
                return view.bounds.contains(at) ? event : nil
            }
        }
        let mouse = NSEvent.addLocalMonitorForEvents(matching: [.mouseMoved, .leftMouseDragged, .rightMouseDragged,
                                                                .otherMouseDragged]) { event in
            MainActor.assumeIsolated { move(event.deltaX, event.deltaY) }
            return event // clicks and drags still reach the page
        }
        let keys = NSEvent.addLocalMonitorForEvents(matching: .keyDown) { event in
            if event.keyCode == 53 { MainActor.assumeIsolated { release(notifyPage: true) } } // Escape
            return event
        }
        monitors = [press, mouse, keys].compactMap { $0 }
        let center = NotificationCenter.default
        observers = [
            center.addObserver(forName: NSApplication.didResignActiveNotification, object: nil, queue: .main) { _ in
                MainActor.assumeIsolated { release(notifyPage: true) }
            },
            center.addObserver(forName: NSWindow.didResignKeyNotification, object: view.window, queue: .main) { _ in
                MainActor.assumeIsolated { release(notifyPage: true) }
            },
        ]
    }

    /// `notifyPage` runs `document.exitPointerLock()` in the locked frame so
    /// its `pointerlockchange` fires; the page's own exit call arrives here
    /// as `on: false` and finds nothing left to do.
    static func release(notifyPage: Bool) {
        guard active else { return }
        active = false
        monitors.forEach(NSEvent.removeMonitor)
        monitors = []
        observers.forEach(NotificationCenter.default.removeObserver)
        observers = []
        dx = 0
        dy = 0
        _ = CGAssociateMouseAndMouseCursorPosition(1)
        NSCursor.unhide()
        if notifyPage, let webView, let frame {
            webView.evaluateJavaScript("document.exitPointerLock()", in: frame, in: .page) { _ in }
        }
        webView = nil
        frame = nil
    }

    // Deltas from one run-loop pass are summed into a single IPC to the page.
    private static func move(_ x: CGFloat, _ y: CGFloat) {
        dx += x
        dy += y
        guard !flushing else { return }
        flushing = true
        DispatchQueue.main.async { flush() }
    }

    private static func flush() {
        flushing = false
        guard active, let webView, let frame, dx != 0 || dy != 0 else { return }
        let js = "window.__acPointerMove(\(dx),\(dy))"
        dx = 0
        dy = 0
        webView.evaluateJavaScript(js, in: frame, in: .page) { result in
            // The frame navigated away or reloaded while locked: the cursor must not stay pinned.
            if case .failure = result { Task { @MainActor in release(notifyPage: false) } }
        }
    }
}

// 🖲️ Trackpad fingers. A frame (rax) asks with
// `webkit.messageHandlers.acTrackpad.postMessage({on: true})` and is then
// sent every finger on the trackpad, resting ones included, as
// `window.__acTrackpadFingers([{id, x, y, resting}])`: x and y run 0–1 across
// and down the pad, so the pad's edges are the window's. A page cannot see
// these itself. Fingers reach the app only while it is in front and the
// pointer is over its window.
@MainActor enum TrackpadFingers {
    private static weak var webView: WKWebView?
    private static var frame: WKFrameInfo?
    private static var ids: [NSObject] = [] // a finger's id is its index here, kept while it touches
    private static var fingers: [[String: Any]] = []
    private static var flushing = false

    static func handle(_ message: WKScriptMessage) {
        guard message.frameInfo.securityOrigin.protocol == "https",
              message.frameInfo.securityOrigin.host == "aesthetic.computer",
              let body = message.body as? [String: Any], let on = body["on"] as? Bool else { return }
        if on, let view = message.webView {
            webView = view
            frame = message.frameInfo
            view.allowedTouchTypes = [.indirect]
            view.wantsRestingTouches = true
        } else if !on {
            stop()
        }
    }

    private static func stop() {
        webView?.allowedTouchTypes = []
        webView = nil
        frame = nil
        ids = []
        fingers = []
    }

    static func touches(_ event: NSEvent, in view: NSView) {
        guard view === webView else { return }
        let touching = event.touches(matching: .touching, in: view)
        let present = touching.compactMap { $0.identity as? NSObject }
        ids = ids.map { id in present.contains(where: { $0.isEqual(id) }) ? id : NSNull() }
        fingers = touching.compactMap { touch in
            guard let identity = touch.identity as? NSObject else { return nil }
            var index = ids.firstIndex(where: { $0.isEqual(identity) })
            if index == nil {
                index = ids.firstIndex(where: { $0 is NSNull }) ?? ids.count
                if index == ids.count { ids.append(identity) } else { ids[index!] = identity }
            }
            let p = touch.normalizedPosition
            return ["id": index!, "x": Double(p.x), "y": Double(1 - p.y), "resting": touch.isResting]
        }
        guard !flushing else { return }
        flushing = true
        DispatchQueue.main.async { flush() } // one message per run-loop pass
    }

    private static func flush() {
        flushing = false
        guard let webView, let frame,
              let data = try? JSONSerialization.data(withJSONObject: fingers),
              let json = String(data: data, encoding: .utf8) else { return }
        webView.evaluateJavaScript("window.__acTrackpadFingers?.(\(json))", in: frame, in: .page) { result in
            // The frame went away: stop sending.
            if case .failure = result { Task { @MainActor in stop() } }
        }
    }
}
#endif
