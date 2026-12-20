import SwiftUI
import WebKit
import Network
import Combine
#if os(iOS)
import ClockKit
#endif
#if os(macOS)
import AppKit
#endif

// Only the Rax game frame uses its room socket to authorize microphone use.
@MainActor enum RaxMicAccess {
    static func endpoint(_ frame: WKFrameInfo) -> URL? {
        let origin = frame.securityOrigin
        guard origin.protocol == "https", let path = frame.request.url?.path else { return nil }
        if origin.host == "rax.ac" { return URL(string: "https://rax.ac/microphone-access") }
        if origin.host == "aesthetic.computer",
           path == "/rax" || path.hasPrefix("/rax/") {
            return URL(string: "https://" + origin.host + "/rax/microphone-access")
        }
        return nil
    }

    static func allows(_ view: WKWebView, _ frame: WKFrameInfo, _ endpoint: URL) async -> Bool {
        let script = "return window.raxMicrophoneGrant?.() ?? null"
        guard let grant = try? await view.callAsyncJavaScript(script, arguments: [:], in: frame, contentWorld: .page) as? String,
              UUID(uuidString: grant) != nil else { return false }
        var request = URLRequest(url: endpoint, cachePolicy: .reloadIgnoringLocalCacheData, timeoutInterval: 3)
        request.setValue("Bearer " + grant, forHTTPHeaderField: "Authorization")
        guard let (_, response) = try? await URLSession.shared.data(for: request),
              (response as? HTTPURLResponse)?.statusCode == 204 else { return false }
        let current = try? await view.callAsyncJavaScript(script, arguments: [:], in: frame, contentWorld: .page) as? String
        return current == grant
    }
}

let grey: CGFloat = 32/255

// MARK: - Long-lived network monitor
//
// The previous implementation cancelled NWPathMonitor on the first .satisfied
// path, which meant a mid-session connectivity drop was invisible to the app.
// This monitor stays alive for the whole process so the UI can react to
// every transition (online → offline → online).

final class AppNetworkMonitor: ObservableObject {
    @Published var isOnline: Bool? = nil
    private let monitor = NWPathMonitor()
    private let queue = DispatchQueue(label: "AppNetworkMonitor")

    init() {
        monitor.pathUpdateHandler = { [weak self] path in
            let online = path.status == .satisfied
            DispatchQueue.main.async {
                self?.isOnline = online
            }
        }
        monitor.start(queue: queue)
    }

    deinit { monitor.cancel() }
}

// MARK: - Boot status / watchdog
//
// Tracks whether the WebView's JS runtime is making forward progress. The
// runtime sends a heartbeat (window.iOSReportBootHeartbeat) at boot and
// periodically afterwards via webkit.messageHandlers.iOSApp. If we don't
// hear from it for STALL_TIMEOUT seconds while a navigation is in flight,
// the page is brought back in a fresh instance. Why it is being brought back
// is kept in `trouble`: the log says it in words, and until the page is back
// the Mac says it in AC's letters (the trouble line) and the iOS picture wears
// (the recovery wear), both below ContentView.
//
// Bumping `reloadTrigger` causes WebView.updateUIView to issue a fresh load
// (with a per-launch _iosbust query param). `forceLiveTrigger` asks the
// view to attempt the live URL even if the network monitor is offline —
// useful for the "Tap to retry" button on offline.html when the monitor
// hasn't flipped yet.

final class BootStatus: ObservableObject {
    @Published var stalled: Bool = false
    @Published var lastError: String? = nil
    @Published var reloadTrigger: Int = 0
    @Published var forceLiveTrigger: Int = 0

    private var lastHeartbeatAt = Date()
    private var watchdog: Timer? = nil
    private var watchdogActive = false
    private(set) var isReady = false

    private let stallTimeout: TimeInterval = 25
    private let pollInterval: TimeInterval = 5

    // 🫀 The live watch: after boot, a page that keeps pulsing (AC's runtime
    // and rax say `boot:heartbeat` every 8 s, from a timer: the pulse means
    // the page's thread answers, and nothing more) is brought back when the
    // pulse stops for `liveTimeout`. It starts at the first pulse after
    // `boot:ready`, so a page that never pulses is not watched, and it only
    // judges while the app is in front and the window can be seen, since a
    // page behind other windows may be throttled to silence. A picture gone
    // quiet on a live thread is the page's own to show (lib/decay.mjs): until
    // 2026-11-29 the pulse was held for it, and a rax that was drawing was
    // loaded again.
    private let liveTimeout: TimeInterval = 30
    private var liveWatch: Timer? = nil
    /// The app is in front (ContentView's scene phase). Back in front, the
    /// silence while away is forgiven.
    var appActive = true {
        didSet { if appActive && !oldValue { lastHeartbeatAt = Date() } }
    }

    private func startLiveWatch() {
        stopLiveWatch()
        lastHeartbeatAt = Date()
        let timer = Timer.scheduledTimer(withTimeInterval: pollInterval, repeats: true) { [weak self] _ in
            guard let self, self.isReady, self.appActive, self.windowSeen() else {
                self?.lastHeartbeatAt = Date() // Silence while unseen does not count.
                return
            }
            if Date().timeIntervalSince(self.lastHeartbeatAt) > self.liveTimeout {
                self.stopLiveWatch()
                DispatchQueue.main.async { if !self.stalled { self.stalled = true } }
            }
        }
        RunLoop.main.add(timer, forMode: .common)
        liveWatch = timer
    }

    private func stopLiveWatch() {
        liveWatch?.invalidate()
        liveWatch = nil
    }

    #if os(macOS)
    /// The window this page is in (set from its pulses). Each window has its
    /// own BootStatus, so each is judged by its own window, not the front one.
    weak var window: NSWindow?
    #endif

    /// This page's window is on screen and not wholly covered. It used to ask
    /// about the app's key window, so with several windows open one behind
    /// the others, its page throttled quiet by WebKit, was judged while the
    /// front one could be seen and loaded again as "the page stopped
    /// answering" (2026-12-09).
    private func windowSeen() -> Bool {
        #if os(macOS)
        guard NSApp.isActive, let window, window.isVisible, !window.isMiniaturized else { return false }
        return window.occlusionState.contains(.visible)
        #else
        return true
        #endif
    }

    /// Why the page is being brought back, for the log and the screen. Nil on a
    /// normal launch and on a reload somebody asked for.
    struct Trouble: Equatable {
        var reason: String
        /// A load that could not be made, not a page that went quiet.
        var failed = false
        /// When the trouble began: the line waits a moment before it shows.
        var since = Date()
        /// The next try, when the last one was too recent to try again now.
        var retryAt: Date? = nil

        /// Nothing for a recovery that is over in a moment.
        func shows(at now: Date) -> Bool {
            retryAt != nil || now.timeIntervalSince(since) > 1.5
        }

        func line(at now: Date) -> String {
            if reason == BootStatus.offline { return "offline: waiting for the network" }
            let wait = retryAt.map { max(1, Int($0.timeIntervalSince(now).rounded(.up))) }
            if failed {
                return "could not load: \(reason) · trying again" + (wait.map { " in \($0) s" } ?? "")
            }
            if let wait { return "\(reason) · reloading in \(wait) s" }
            return "reloading: \(reason)"
        }
    }
    @Published var trouble: Trouble? = nil
    static let offline = "offline"
    /// Points to one of the page's pixels, as last measured: the trouble line
    /// is drawn on the grid the page was drawn on. Measured on every pulse
    /// (a hung page can't be asked), kept across launches; Mac's default
    /// density until then.
    var pagePixel: CGFloat = {
        let kept = UserDefaults.standard.double(forKey: "acPagePixel")
        return kept > 0 ? CGFloat(kept) : 1.5
    }() {
        didSet { if pagePixel != oldValue { UserDefaults.standard.set(Double(pagePixel), forKey: "acPagePixel") } }
    }
    /// The page's buffer against its box on screen. The main canvas is the
    /// one bios marks `data-ac-visit-canvas`.
    static let pagePixelProbe = "(() => { const c = document.querySelector('canvas[data-ac-visit-canvas]'); const w = c?.getBoundingClientRect().width; return c?.width && w ? w / c.width : 0 })()"
    /// The last recovery, wherever it was started from: at most one every 20 s.
    private(set) var lastRecoveryAt = Date.distantPast
    private var retry: DispatchWorkItem?

    /// A recovery starts now: say why. The trouble's first moment is kept
    /// through every further try.
    func recovering(_ reason: String, failed: Bool = false) {
        retry?.cancel()
        retry = nil
        lastRecoveryAt = Date()
        trouble = Trouble(reason: reason, failed: failed, since: trouble?.since ?? Date())
        NSLog("AC recovery: %@", trouble!.line(at: Date()))
    }

    /// Too soon to try again: say why and when, then try.
    func wait(_ reason: String, failed: Bool, seconds: TimeInterval, then go: @escaping () -> Void) {
        retry?.cancel()
        stopWatchdog() // The retry is the way back now, not a second stall.
        trouble = Trouble(reason: reason, failed: failed, since: trouble?.since ?? Date(),
                          retryAt: Date().addingTimeInterval(seconds))
        NSLog("AC recovery: %@", trouble!.line(at: Date()))
        let item = DispatchWorkItem { [weak self] in
            guard let self, self.trouble != nil else { return }
            self.retry = nil
            go()
        }
        retry = item
        DispatchQueue.main.asyncAfter(deadline: .now() + seconds, execute: item)
    }

    /// The page is up, or an ordinary load took over: no line, no retry.
    func settle() {
        retry?.cancel()
        retry = nil
        if trouble != nil { trouble = nil }
    }

    /// A load that failed, in a few plain words.
    func fail(_ error: Error) {
        let e = error as NSError
        // A load a newer one took the place of, or one we turned away
        // ourselves, is no failure.
        if e.domain == NSURLErrorDomain, e.code == NSURLErrorCancelled { return }
        if e.domain == "WebKitErrorDomain", e.code == 102 { return }
        fail(Self.words(for: e))
    }

    func fail(_ reason: String) {
        stopWatchdog()
        setError(reason)
    }

    static func words(for e: NSError) -> String {
        if e.domain == NSURLErrorDomain {
            switch e.code {
            case NSURLErrorNotConnectedToInternet, NSURLErrorDataNotAllowed,
                 NSURLErrorInternationalRoamingOff:
                return offline
            case NSURLErrorTimedOut: return "the server took too long"
            case NSURLErrorCannotFindHost, NSURLErrorDNSLookupFailed: return "the server was not found"
            case NSURLErrorCannotConnectToHost: return "the server did not answer"
            case NSURLErrorNetworkConnectionLost: return "the connection was lost"
            case NSURLErrorSecureConnectionFailed, NSURLErrorServerCertificateUntrusted,
                 NSURLErrorServerCertificateHasBadDate, NSURLErrorServerCertificateNotYetValid,
                 NSURLErrorServerCertificateHasUnknownRoot:
                return "no secure connection"
            default: break
            }
        }
        var words = e.localizedDescription.trimmingCharacters(in: .whitespacesAndNewlines)
        while words.hasSuffix(".") { words.removeLast() }
        if words.count > 56 { words = String(words.prefix(55)) + "…" }
        return words.prefix(1).lowercased() + words.dropFirst()
    }

    func startWatchdog() {
        stopWatchdog()
        stopLiveWatch() // A new load: it is watched from its boot again.
        lastHeartbeatAt = Date()
        isReady = false
        watchdogActive = true
        DispatchQueue.main.async {
            self.stalled = false
            self.lastError = nil
        }
        let timer = Timer.scheduledTimer(withTimeInterval: pollInterval, repeats: true) { [weak self] _ in
            guard let self = self, self.watchdogActive else { return }
            #if os(macOS)
            // A load in a window known to be out of sight is throttled like
            // any hidden page: its silence counts from when it can be seen.
            if self.window != nil, !self.windowSeen() { self.lastHeartbeatAt = Date(); return }
            #endif
            let elapsed = Date().timeIntervalSince(self.lastHeartbeatAt)
            if elapsed > self.stallTimeout {
                DispatchQueue.main.async {
                    if !self.stalled { self.stalled = true }
                }
            }
        }
        RunLoop.main.add(timer, forMode: .common)
        watchdog = timer
    }

    func stopWatchdog() {
        watchdogActive = false
        watchdog?.invalidate()
        watchdog = nil
    }

    func heartbeat(ready: Bool = false) {
        lastHeartbeatAt = Date()
        if ready {
            isReady = true
            stopWatchdog()
        } else if isReady && liveWatch == nil {
            startLiveWatch() // A pulse after boot: this page keeps pulsing.
        }
        DispatchQueue.main.async {
            if self.stalled { self.stalled = false }
            if ready { self.settle() }
        }
    }

    func setError(_ msg: String) {
        DispatchQueue.main.async {
            self.lastError = msg
        }
    }

    func requestReload() {
        stopWatchdog()
        stopLiveWatch()
        DispatchQueue.main.async {
            self.stalled = false
            self.lastError = nil
            self.settle()
            self.reloadTrigger += 1
        }
    }

    func clear() {
        DispatchQueue.main.async {
            self.stalled = false
            self.lastError = nil
        }
    }

    func requestForceLive() {
        stopWatchdog()
        DispatchQueue.main.async {
            self.stalled = false
            self.lastError = nil
            self.forceLiveTrigger += 1
        }
    }
}

#if os(macOS)
/// WebKit requires a new file. Stage it privately so Save As can also replace a
/// user-selected file, and a failed or cancelled transfer leaves that file intact.
@MainActor private final class MacFileExport: NSObject, WKDownloadDelegate {
    static let shared = MacFileExport()
    private struct Pending {
        let staging: URL
        let destination: URL
    }
    private var pending: [ObjectIdentifier: Pending] = [:]

    func download(_ download: WKDownload, decideDestinationUsing response: URLResponse,
                  suggestedFilename: String, completionHandler: @escaping (URL?) -> Void) {
        guard let window = download.webView?.window else { completionHandler(nil); return }
        let panel = NSSavePanel()
        let name = (suggestedFilename as NSString).lastPathComponent
        panel.nameFieldStringValue = name.isEmpty ? "Export" : name
        panel.beginSheetModal(for: window) { result in
            guard result == .OK, let destination = panel.url else { completionHandler(nil); return }
            let staging = FileManager.default.temporaryDirectory.appendingPathComponent(UUID().uuidString)
            self.pending[ObjectIdentifier(download)] = Pending(staging: staging, destination: destination)
            completionHandler(staging)
        }
    }

    func downloadDidFinish(_ download: WKDownload) {
        guard let job = pending.removeValue(forKey: ObjectIdentifier(download)) else { return }
        defer { try? FileManager.default.removeItem(at: job.staging) }
        do {
            // Foundation writes through a sibling temporary file before replacing the destination.
            try Data(contentsOf: job.staging, options: .mappedIfSafe).write(to: job.destination, options: .atomic)
        } catch { report(error, in: download.webView?.window) }
    }

    func download(_ download: WKDownload, didFailWithError error: Error, resumeData: Data?) {
        if let job = pending.removeValue(forKey: ObjectIdentifier(download)) {
            try? FileManager.default.removeItem(at: job.staging)
        }
        let cause = error as NSError
        if cause.domain == NSURLErrorDomain && cause.code == NSURLErrorCancelled { return }
        report(error, in: download.webView?.window)
    }

    private func report(_ error: Error, in window: NSWindow?) {
        let alert = NSAlert()
        alert.messageText = "Couldn’t save the file"
        alert.informativeText = error.localizedDescription
        if let window { alert.beginSheetModal(for: window) } else { alert.runModal() }
    }
}
#endif

// MARK: - Coordinator
//
// Owns: WKScriptMessageHandler (JS bridge), WKNavigationDelegate (load
// success/failure), WKUIDelegate (media permissions). Holds a weak ref to
// BootStatus so heartbeats / errors flow upward.

@MainActor class Coordinator: NSObject, WKScriptMessageHandler, WKUIDelegate, WKNavigationDelegate {
    weak var bootStatus: BootStatus?
    let navigation: AppNavigation
    #if os(iOS)
    private let tapHaptic = UIImpactFeedbackGenerator(style: .light)
    #endif
    private(set) var lastLoadedKey: String? = nil
    private var lastTermination: Date?
    #if os(macOS)
    private var urlObservation: NSKeyValueObservation?
    lazy var stats = ProcessStatsSampler(navigation: navigation)

    func observePiece(in webView: WKWebView) {
        urlObservation = webView.observe(\.url, options: [.initial, .new]) { [weak webView, weak self] _, _ in
            Task { @MainActor in
                guard let webView else { return }
                // A page whose process has ended no longer says where it was.
                if let url = webView.url, url.scheme == "https" { self?.navigation.lastPage = url.absoluteString }
                let title = AppRoute.windowTitle(for: webView.url)
                self?.navigation.windowTitle = title
                webView.window?.title = title
            }
        }
    }
    #endif

    init(bootStatus: BootStatus, navigation: AppNavigation) {
        self.bootStatus = bootStatus
        self.navigation = navigation
        super.init()
    }

    func setLoadedKey(_ key: String) { lastLoadedKey = key }

    // MARK: media permissions
    func webView(_ webView: WKWebView,
                 decideMediaCapturePermissionsFor origin: WKSecurityOrigin,
                 initiatedBy frame: WKFrameInfo,
                 type: WKMediaCaptureType) async -> WKPermissionDecision {
        if type != .camera, let endpoint = RaxMicAccess.endpoint(frame) {
            return await RaxMicAccess.allows(webView, frame, endpoint) ? .grant : .deny
        }
        // 🎙️ AC's own pages are granted the mic and camera outright: macOS asks once, for the app, and
        // WebKit never asks again on each load (2026-11-30, @jeffrey: "only ask for allow mic once").
        return origin.protocol == "https" && ["aesthetic.computer", "rax.ac"].contains(origin.host) ? .grant : .deny
    }

    // MARK: navigation
    func webView(_ webView: WKWebView, decidePolicyFor action: WKNavigationAction,
                 decisionHandler: @escaping (WKNavigationActionPolicy) -> Void) {
        #if os(macOS)
        if action.shouldPerformDownload {
            decisionHandler(.download)
            return
        }
        #endif
        guard let url = action.request.url, url.scheme?.lowercased() == "mime" else {
            decisionHandler(.allow)
            return
        }
        // Hand off links from our main document, never an embedded piece iframe.
        let source = action.sourceFrame.securityOrigin
        if action.sourceFrame.isMainFrame, source.protocol == "https",
           ["aesthetic.computer", "mime.ac"].contains(source.host),
           AppRoute.mimeFallback(for: url) != nil {
            ApplePlatform.openExternal(url)
        }
        decisionHandler(.cancel)
    }

    #if os(macOS)
    func webView(_ webView: WKWebView, decidePolicyFor response: WKNavigationResponse,
                 decisionHandler: @escaping (WKNavigationResponsePolicy) -> Void) {
        // A top-level image blob would replace the piece with a still frame.
        // Embedded images and ordinary document navigations stay in the page.
        let imageExport = response.isForMainFrame && response.response.url?.scheme == "blob"
            && response.response.mimeType?.hasPrefix("image/") == true
        decisionHandler(imageExport ? .download : .allow)
    }

    func webView(_ webView: WKWebView, navigationAction: WKNavigationAction, didBecome download: WKDownload) {
        download.delegate = MacFileExport.shared
    }

    func webView(_ webView: WKWebView, navigationResponse: WKNavigationResponse, didBecome download: WKDownload) {
        download.delegate = MacFileExport.shared
    }
    #endif

    func webView(_ webView: WKWebView, didStartProvisionalNavigation navigation: WKNavigation!) {
        #if os(macOS)
        PointerLock.release(notifyPage: false) // the locked frame is going away
        #endif
        LaunchPing.loaded(false)
        // Only watchdog real network loads; offline.html doesn't have JS that
        // can heartbeat back, so we'd false-alarm on the static offline page.
        // (Only AC's own pages heartbeat: the sign-in page at hi.aesthetic.computer, or any page not AC's, would always read as stopped answering. 2026-12-03, @jeffrey: "the reloading the page has stopped answering thing is weird")
        if let url = webView.url, url.scheme == "https" || url.scheme == "http",
           let host = url.host?.lowercased(), ["aesthetic.computer", "rax.ac", "localhost", "127.0.0.1"].contains(host) || host.hasSuffix(".local") {
            bootStatus?.startWatchdog()
        } else {
            bootStatus?.stopWatchdog()
            DispatchQueue.main.async { self.bootStatus?.stalled = false }
        }
    }

    func webView(_ webView: WKWebView, didFail navigation: WKNavigation!, withError error: Error) {
        bootStatus?.fail(error)
    }

    func webView(_ webView: WKWebView,
                 didFailProvisionalNavigation navigation: WKNavigation!,
                 withError error: Error) {
        bootStatus?.fail(error)
    }

    func webView(_ webView: WKWebView, didCommit navigation: WKNavigation!) {
        #if os(macOS)
        (webView as? ACNativeWebView)?.pageHidesCursor = false
        LaunchTrace.mark("commit")
        // Give the live document keyboard focus without waiting for every
        // subresource to finish (audio/streams can keep a piece loading).
        webView.window?.makeFirstResponder(webView)
        #endif
        self.navigation.committed()
    }

    func webViewWebContentProcessDidTerminate(_ webView: WKWebView) {
        #if os(macOS)
        PointerLock.release(notifyPage: false)
        #endif
        // Come back on our own, in a fresh instance — unless it keeps dying.
        // Twice in 10 s waits out the 20 s between recoveries (see `recover`).
        if let last = lastTermination, Date().timeIntervalSince(last) < 10 {
            bootStatus?.fail("the page's process keeps ending")
        } else {
            bootStatus?.recovering("the page's process ended")
            navigation.hardReload()
        }
        lastTermination = Date()
    }

    #if os(macOS)
    /// Start the page's audio graph, then look once more. Every fresh page
    /// gets this at its `boot:ready`: a first launch, a reload, a new
    /// instance after a stall or an ended process. The first call makes the
    /// AudioContext and asks it to run; the second, 1.5 s on, asks again if
    /// it is still not running (it was asked once and never checked before).
    /// A page with no `window.AC` (rax opened on its own) answers "none" and
    /// is left alone.
    private func startAudio(in webView: WKWebView?, again: Bool = true) {
        let js = "(() => { const a = window.AC?.startAudio?.(); return a ? String(a.state) : 'none'; })()"
        webView?.evaluateJavaScript(js) { [weak self, weak webView] state, error in
            if let error { NSLog("AC audio startup: %@", error.localizedDescription) }
            guard again, (state as? String) != "running", (state as? String) != "none" else { return }
            DispatchQueue.main.asyncAfter(deadline: .now() + 1.5) {
                self?.startAudio(in: webView, again: false)
            }
        }
    }
    #endif

    /// How big the page's pixels are, while it can still say: the trouble
    /// line is set on the same grid if the page stops answering (Mac only).
    private func measurePagePixel(_ message: WKScriptMessage) {
        #if os(macOS)
        guard message.frameInfo.isMainFrame, message.frameInfo.securityOrigin.protocol == "https",
              message.frameInfo.securityOrigin.host == "aesthetic.computer" else { return }
        message.webView?.evaluateJavaScript(BootStatus.pagePixelProbe) { [weak self] value, _ in
            guard let pixel = value as? Double, pixel >= 0.5, pixel <= 16 else { return }
            self?.bootStatus?.pagePixel = CGFloat(pixel)
        }
        #endif
    }

    #if os(iOS)
    // MARK: pull-to-refresh
    @objc func handleRefresh(_ sender: UIRefreshControl) {
        bootStatus?.requestReload()
        DispatchQueue.main.asyncAfter(deadline: .now() + 0.3) {
            sender.endRefreshing()
        }
    }

    #endif

    // MARK: JS → native messages
    func userContentController(_ userContentController: WKUserContentController, didReceive message: WKScriptMessage) {
        if message.name == "iOSAppLog" {
            NSLog("AC WebKit: %@", String(describing: message.body))
            return
        }
        #if os(macOS)
        if message.name == "acQuit" {
            let origin = message.frameInfo.securityOrigin
            guard message.frameInfo.isMainFrame, origin.protocol == "https",
                  origin.host == "aesthetic.computer" else { return }
            NSApp.terminate(nil)
            return
        }
        if message.name == "acPointerLock" {
            PointerLock.handle(message)
            return
        }
        if message.name == "acTrackpad" {
            TrackpadFingers.handle(message)
            return
        }
        if message.name == "acRumble" {
            Rumble.shared.handle(message)
            return
        }
        if message.name == "acCaptions" {
            Captions.shared.handle(message)
            return
        }
        if message.name == "fullscreen" {
            // rax's full-screen word (F, or a pad's View button, which WebKit
            // takes for no gesture): the window itself fills the screen.
            // Element fullscreen is off here, so the page cannot know it is
            // full and says `on: true` again to leave: that also toggles.
            // (A rax served from this machine, as `npm run rax` serves it while it is worked on, may fill the window too: only its own window, and nothing else is asked of the app.)
            let origin = message.frameInfo.securityOrigin
            let local = ["localhost", "127.0.0.1", "::1"].contains(origin.host) && ["http", "https"].contains(origin.protocol)
            guard (origin.protocol == "https" && origin.host == "aesthetic.computer") || local,
                  let window = message.webView?.window else { return }
            let on = ((message.body as? [String: Any])?["on"] as? Bool) ?? true
            // ⚡ At once, not by macOS's animated Space (FastFullscreen). A window that is in the system's
            // own full screen (the green button) is taken out of it the system's way.
            if window.styleMask.contains(.fullScreen) { window.toggleFullScreen(nil) }
            else if on || FastFullscreen.isOn(window) { FastFullscreen.toggle(window, focus: message.webView) }
            return
        }
        #endif

        guard message.name == "iOSApp", let jsonString = message.body as? String else { return }
        guard let data = jsonString.data(using: .utf8) else { return }
        guard let dictionary = try? JSONSerialization.jsonObject(with: data, options: []) as? [String: Any] else {
            print("📱 iOSApp message: failed to parse \(jsonString)")
            return
        }

        guard let type = dictionary["type"] as? String else { return }

        switch type {
        #if os(macOS)
        case "cursor:hidden":
            // The page hides the pointer (rax's world): the native cursor
            // stops reasserting itself until the page says otherwise.
            guard message.frameInfo.isMainFrame, PointerLock.allowsCursorControl(message.frameInfo.securityOrigin),
                  let webView = message.webView as? ACNativeWebView else { return }
            webView.pageHidesCursor = (dictionary["body"] as? Bool) ?? false
        #endif
        case "window:color":
            guard message.frameInfo.isMainFrame, message.frameInfo.securityOrigin.protocol == "https",
                  message.frameInfo.securityOrigin.host == "aesthetic.computer",
                  let webView = message.webView, let rgb = dictionary["body"] as? [Double] else { return }
            ApplePlatform.colorWindow(rgb, webView: webView)
        #if os(macOS)
        case "fps:hud":
            // The fps readout is up: sample memory and CPU for it.
            guard message.frameInfo.isMainFrame, let webView = message.webView else { return }
            if (dictionary["body"] as? Bool) == true { stats.start(webView) } else { stats.stop() }
        #endif
        case "boot:heartbeat":
            #if os(macOS)
            LaunchTrace.mark("firstHeartbeat")
            if let window = message.webView?.window { bootStatus?.window = window }
            #endif
            bootStatus?.heartbeat()
            measurePagePixel(message)
        case "boot:ready":
            bootStatus?.heartbeat(ready: true)
            measurePagePixel(message)
            if message.frameInfo.isMainFrame, message.frameInfo.securityOrigin.protocol == "https",
               message.frameInfo.securityOrigin.host == "aesthetic.computer" {
                navigation.booted()
                LaunchPing.loaded(true)
                #if os(macOS)
                // Autoplay is allowed in our native host. Warm the worklet
                // before the first curtain click or key so its feedback isn't
                // lost while the audio graph is still being constructed.
                startAudio(in: message.webView)
                MacPromptLatencyProbe.run(in: message.webView)
                LaunchTrace.ready(message.webView)
                message.webView?.evaluateJavaScript("window.acFrameMeter?.(false)") { _, _ in }
                #endif
            }
        case "usage:canvas":
            if message.frameInfo.isMainFrame, message.frameInfo.securityOrigin.protocol == "https",
               message.frameInfo.securityOrigin.host == "aesthetic.computer" {
                LaunchPing.interacted()
            }
        case "reload":
            bootStatus?.requestReload()
        case "reload-online":
            // Force-load the live URL even if the network monitor still says
            // offline (used by the offline.html "Tap to retry" button — the
            // monitor can lag behind a real reconnect by a few seconds).
            bootStatus?.requestForceLive()
        case "notifications:ready", "notifications", "notifications:offer":
            guard message.frameInfo.isMainFrame, message.frameInfo.securityOrigin.protocol == "https",
                  message.frameInfo.securityOrigin.host == "aesthetic.computer",
                  let webView = message.webView else { return }
            if type == "notifications:ready" {
                AppDelegate.shared?.pushBridgeReady(in: webView)
            } else if type == "notifications:offer" {
                AppDelegate.shared?.offerNotifications(in: webView)
            } else if let enabled = dictionary["body"] as? Bool {
                if enabled { AppDelegate.shared?.triggerSubscribe(in: webView) }
                else { AppDelegate.shared?.triggerUnsubscribe(in: webView) }
            }
        case "pop:open":
            guard message.frameInfo.isMainFrame, message.frameInfo.securityOrigin.protocol == "https",
                  message.frameInfo.securityOrigin.host == "aesthetic.computer" else { return }
            let slug = (dictionary["body"] as? String).flatMap { $0.isEmpty ? nil : $0 }
            Task { @MainActor in PopPlayer.shared.open(slug: slug) }
        case "url":
            guard message.frameInfo.isMainFrame, message.frameInfo.securityOrigin.protocol == "https",
                  message.frameInfo.securityOrigin.host == "aesthetic.computer" else { return }
            if let urlString = dictionary["body"] as? String, let url = URL(string: urlString) {
                ApplePlatform.openExternal(url)
            }
        case "share":
            guard message.frameInfo.securityOrigin.protocol == "https",
                  ["aesthetic.computer", "rax.ac"].contains(message.frameInfo.securityOrigin.host),
                  let webView = message.webView,
                  let body = dictionary["body"] as? [String: Any],
                  let urlString = body["url"] as? String, let url = URL(string: urlString) else { return }
            let point: CGPoint? = {
                guard let x = body["x"] as? Double, let y = body["y"] as? Double, x.isFinite, y.isFinite else { return nil }
                return CGPoint(x: x, y: y)
            }()
            ApplePlatform.share(url, title: body["title"] as? String, at: point, webView: webView)
        #if os(iOS)
        case "haptic":
            // 👆 A tap under the finger: the prompt's curtain lifting (bios `haptic()`).
            guard message.frameInfo.isMainFrame, message.frameInfo.securityOrigin.protocol == "https",
                  message.frameInfo.securityOrigin.host == "aesthetic.computer" else { return }
            tapHaptic.impactOccurred()
            tapHaptic.prepare() // Ready for the next one, so it lands with the finger.
        #endif
        default:
            print("Unhandled type: \(type)")
        }
    }

}

// MARK: - WebView

struct WebView: ACWebViewRepresentable {
    var url: String
    var reloadTrigger: Int
    let bootStatus: BootStatus
    let navigation: AppNavigation

    func makeCoordinator() -> Coordinator {
        Coordinator(bootStatus: bootStatus, navigation: navigation)
    }

    func makeWebView(context: Context) -> WKWebView {
        let config = WKWebViewConfiguration()
        #if os(macOS)
        LaunchTrace.mark("makeWebView")
        MacPromptLatencyProbe.configure(config)
        #endif
        let userScript = WKUserScript(
            source: """
                for (const level of ['log', 'warn', 'error', 'info']) {
                    const original = console[level].bind(console);
                    console[level] = (...args) => {
                        original(...args);
                        window.webkit.messageHandlers.iOSAppLog.postMessage(level + ': ' + args.map(String).join(' '));
                    };
                }
                window.addEventListener('error', event => console.error(event.message));
                window.addEventListener('unhandledrejection', event => console.error(event.reason));
                """,
            injectionTime: .atDocumentStart,
            forMainFrameOnly: false
        )
        #if os(iOS)
        config.allowsInlineMediaPlayback = true
        config.userContentController.addUserScript(WKUserScript(source: """
            if (location.hostname === 'aesthetic.computer') {
                const viewport = document.querySelector('meta[name="viewport"]');
                if (viewport && !viewport.content.includes('viewport-fit='))
                    viewport.content += ', viewport-fit=cover';
                const style = document.documentElement.style;
                style.setProperty('--ac-safe-top', 'env(safe-area-inset-top, 0px)');
                style.setProperty('--ac-safe-bottom', 'env(safe-area-inset-bottom, 0px)');
                style.setProperty('--ac-safe-right', 'env(safe-area-inset-right, 0px)');
            }
            """, injectionTime: .atDocumentEnd, forMainFrameOnly: true))
        #endif
        config.mediaTypesRequiringUserActionForPlayback = []
        config.userContentController.addUserScript(userScript)
        config.userContentController.add(context.coordinator, name: "iOSAppLog")
        config.userContentController.add(context.coordinator, name: "iOSApp")
        // One boolean for a trusted touch on the piece. No keys, coordinates or URLs.
        // Layers stack over the canvas (piece DOM content, the modal), so any
        // target inside the runtime's wrapper counts, not only a <canvas>.
        config.userContentController.addUserScript(WKUserScript(source: """
            (() => {
              let sent = false;
              document.addEventListener('visibilitychange', () => { if (!document.hidden) sent = false; });
              document.addEventListener('pointerdown', e => {
                if (sent || !e.isTrusted || !(e.target instanceof Element) || !e.target.closest('#aesthetic-computer')) return;
                sent = true;
                window.webkit.messageHandlers.iOSApp.postMessage(JSON.stringify({type:'usage:canvas'}));
              }, {capture:true, passive:true});
            })();
            """, injectionTime: .atDocumentStart, forMainFrameOnly: true))

        // 🧹 Wipe the legacy cache surfaces at launch. Cookies + localStorage
        // are preserved so the user stays logged in. The HTTP disk cache, the
        // service worker and its module cache now survive: sw.js revalidates
        // bios, boot and every lib/ module against lith on each boot (a 304
        // when unchanged) and never caches pieces, so they no longer pin stale
        // modules — and wiping them made every launch and refresh a cold boot
        // (~2.3 s vs ~0.6 s warm), and raced the first page load (a deleted
        // service worker failing a module import mid-boot).
        let cacheTypes: Set<String> = [
            WKWebsiteDataTypeMemoryCache,
            WKWebsiteDataTypeOfflineWebApplicationCache,
            WKWebsiteDataTypeIndexedDBDatabases,
            WKWebsiteDataTypeWebSQLDatabases,
        ]
        config.websiteDataStore.removeData(
            ofTypes: cacheTypes,
            modifiedSince: .distantPast
        ) {}
        URLCache.shared.removeAllCachedResponses()

        #if os(macOS)
        // 🪪 The suite's shared login (~/.ac-token), handed to the page before it boots.
        if let script = SharedSession.userScript() { config.userContentController.addUserScript(script) }
        config.applicationNameForUserAgent = "AestheticMac"
        config.userContentController.addUserScript(WKUserScript(
            source: "window.acNativeWindowColor = true;",
            injectionTime: .atDocumentStart, forMainFrameOnly: true))
        config.userContentController.add(context.coordinator, name: "acQuit")
        // Every frame, so the rax iframe can capture the mouse for mouse-look
        // (WKWebView never grants the Pointer Lock API itself).
        config.userContentController.add(context.coordinator, name: "acPointerLock")
        // Every frame as well: rax asks for the window to fill the screen.
        config.userContentController.add(context.coordinator, name: "fullscreen")
        // 🫨 …and rumble, which rax asks of the app's controllers (Rumble).
        config.userContentController.add(context.coordinator, name: "acRumble")
        // 🖲️ …and the trackpad's fingers, which rax shows where they rest (TrackpadFingers).
        config.userContentController.add(context.coordinator, name: "acTrackpad")
        // 🗣️ …and the words the mic hears, for the meter (Captions).
        config.userContentController.add(context.coordinator, name: "acCaptions")
        config.userContentController.addUserScript(WKUserScript(
            source: PointerLock.script, injectionTime: .atDocumentStart, forMainFrameOnly: false))
        // 🎮 Every frame too: with two windows open each is given its own controllers.
        config.userContentController.addUserScript(WKUserScript(
            source: PadRouter.script, injectionTime: .atDocumentStart, forMainFrameOnly: false))
        // 🏠 …and which controller button brings this app forward, where the system is set so.
        config.userContentController.addUserScript(WKUserScript(
            source: PadRouter.focusScript, injectionTime: .atDocumentStart, forMainFrameOnly: false))
        // The native canvas always uses AC's SVG pointer, including after
        // focus/click handlers request `auto`, `pointer`, or `none` inline.
        config.userContentController.addUserScript(WKUserScript(source: """
            const acCursorStyle = document.createElement('style');
            acCursorStyle.textContent = `
              html, body, body * {
                cursor: url('https://aesthetic.computer/aesthetic.computer/cursors/precise.svg') 12 12, crosshair !important;
              }
            `;
            document.documentElement.appendChild(acCursorStyle);
            """, injectionTime: .atDocumentEnd, forMainFrameOnly: true))
        #endif
        #if os(macOS)
        let webView = ACNativeWebView(frame: .zero, configuration: config)
        webView.navigation = navigation
        #else
        let webView = WKWebView(frame: .zero, configuration: config)
        #endif
        #if os(iOS)
        webView.backgroundColor = UIColor(red: grey, green: grey, blue: grey, alpha: 1)
        webView.isOpaque = false
        #endif
        navigation.webView = webView
        webView.uiDelegate = context.coordinator
        webView.navigationDelegate = context.coordinator
        #if os(macOS)
        // Keep WebKit's desktop identity; exact "Aesthetic" means iPhone in AC.
        webView.customUserAgent = nil
        webView.focusRingType = .none
        // No white sheet of WebKit's own: the page is transparent until its
        // piece paints (body.nogap), so the backdrop behind shows instead.
        webView.setValue(false, forKey: "drawsBackground")
        // Safari's Web Inspector can attach to the native app (Develop menu →
        // this Mac → Aesthetic Computer): Timelines, Graphics and Layers for
        // the real WKWebView, which has no CDP (2026-11-08).
        if #available(macOS 13.3, *) { webView.isInspectable = true }
        ClaudeIn.shared.start()
        context.coordinator.observePiece(in: webView)
        if let rgb = navigation.pageColor {
            webView.underPageBackgroundColor = NSColor(srgbRed: rgb[0] / 255,
                green: rgb[1] / 255, blue: rgb[2] / 255, alpha: 1)
        } else {
            webView.underPageBackgroundColor = NSColor(white: grey, alpha: 1)
        }
        #else
        webView.customUserAgent = "Aesthetic"
        webView.scrollView.contentInsetAdjustmentBehavior = .never
        #if DEBUG
        if #available(iOS 16.4, *) { webView.isInspectable = true }
        #endif

        // 👆 Forward touches immediately (default UIScrollView behaviour
        // delays the first touch by ~150ms which swallows the tap that
        // opens the AC prompt on first launch).
        webView.scrollView.delaysContentTouches = false
        webView.scrollView.canCancelContentTouches = false

        // Pull-to-refresh: tug the page down to force-reload. Lifesaver when
        // a flaky cell connection has stranded the runtime mid-fetch.
        let refresh = UIRefreshControl()
        refresh.tintColor = .lightGray
        refresh.addTarget(context.coordinator, action: #selector(Coordinator.handleRefresh(_:)), for: .valueChanged)
        webView.scrollView.refreshControl = refresh
        webView.scrollView.bounces = true
        webView.scrollView.alwaysBounceVertical = true

        #endif
        AppDelegate.shared?.appWebView = webView
        return webView
    }

    func updateWebView(_ webView: WKWebView, context: Context) {
        // Gate reloads to actual changes so flipping unrelated SwiftUI state
        // (overlay visibility, etc.) doesn't kick a fresh load every time.
        let key = "\(url)|\(reloadTrigger)"
        if context.coordinator.lastLoadedKey == key { return }
        context.coordinator.setLoadedKey(key)

        // 🚫 Belt + braces against stale modules: per-launch ?_iosbust=<ts>
        // defeats CDN/SW cache keys that ignore cache-control. AC's runtime
        // ignores unknown query params on the root.
        guard var components = URLComponents(string: url) else { return }
        if components.scheme == "http" || components.scheme == "https" {
            var items = components.queryItems ?? []
            items.removeAll { $0.name == "nogap" || $0.name == "_iosbust" }
            items.append(URLQueryItem(name: "nogap", value: "true"))
            items.append(URLQueryItem(
                name: "_iosbust",
                value: String(Int(Date().timeIntervalSince1970))
            ))
            components.queryItems = items
        }
        guard let bustedURL = components.url else { return }
        // The shell is per-request HTML and _iosbust already makes its URL new;
        // a reload-ignoring-cache policy would also force every module and
        // asset of the page past the cache.
        // A hard reload skips the cache for the document only.
        let request = URLRequest(
            url: bustedURL,
            cachePolicy: navigation.bypassCache ? .reloadIgnoringLocalCacheData : .useProtocolCachePolicy,
            timeoutInterval: 30
        )
        navigation.bypassCache = false
        #if os(macOS)
        LaunchTrace.mark("load")
        #endif
        webView.load(request)
    }
}

// MARK: - ContentView

struct ContentView: View {
    #if os(macOS)
    @StateObject private var navigation = AppNavigation()
    @Environment(\.displayScale) private var displayScale
    @Environment(\.openWindow) private var openWindow
    #else
    @ObservedObject private var navigation = AppNavigation.shared
    #endif
    @StateObject private var monitor = AppNetworkMonitor()
    @StateObject private var bootStatus = BootStatus()
    @ObservedObject private var pop = PopPlayer.shared
    @Environment(\.scenePhase) private var scenePhase
    @State private var lastBackgroundedAt: Date? = nil
    @State private var lastForceLiveTrigger: Int = 0
    #if os(iOS)
    @State private var watchFaceError: String?
    #endif
    @State private var wasOffline = false
    @State private var usageScene = UUID()

    private var liveURL: String { navigation.url }
    private var backdrop: Color {
        #if os(macOS)
        // The page's own last colour, else the runtime's grey.
        if let rgb = navigation.pageColor {
            return Color(.sRGB, red: rgb[0] / 255, green: rgb[1] / 255, blue: rgb[2] / 255)
        }
        return Color(red: grey, green: grey, blue: grey)
        #else
        Color(red: grey, green: grey, blue: grey)
        #endif
    }
    private var offlineURL: String {
        Bundle.main.url(forResource: "offline", withExtension: "html", subdirectory: "html")?.absoluteString ?? ""
    }

    /// The URL we want the WebView to display right now.
    private var resolvedURL: String {
        // forceLive overrides the monitor briefly — used by the offline page
        // "Tap to retry" button when the user knows they're back online but
        // the system path monitor hasn't caught up.
        if bootStatus.forceLiveTrigger > 0 { return liveURL }
        guard let isOnline = monitor.isOnline else { return liveURL } // optimistic before first monitor update
        return isOnline ? liveURL : offlineURL
    }

    var body: some View {
        GeometryReader { _ in
            ZStack {
                backdrop.ignoresSafeArea()

                if monitor.isOnline != nil || bootStatus.forceLiveTrigger > 0 {
                    WebView(
                        url: resolvedURL,
                        reloadTrigger: bootStatus.reloadTrigger + navigation.revision,
                        bootStatus: bootStatus, navigation: navigation
                    )
                    .id(navigation.instance) // A new instance is a new web process.
                }

                if let frame = navigation.handoff {
                    Image(acImage: frame)
                        .resizable()
                        .interpolation(.none)
                        .allowsHitTesting(false)
                }

                // The offline page says its own piece; this is for the rest.
                // On Mac the picture stays as it was and the line says why
                // (2026-12-09, @jeffrey: the bands read as "weird glitches").
                if let trouble = bootStatus.trouble, monitor.isOnline != false {
                    #if os(macOS)
                    TroubleLine(trouble: trouble, pixel: bootStatus.pagePixel)
                    #else
                    RecoveryWear(trouble: trouble)
                    #endif
                }
            }
            .background(backdrop)
            #if os(macOS)
            .overlay(alignment: .top) {
                Rectangle()
                    .fill(Color(nsColor: .separatorColor))
                    .background(Color(nsColor: .windowBackgroundColor))
                    .frame(height: 1 / displayScale)
                    .allowsHitTesting(false)
                    .accessibilityHidden(true)
            }
            .navigationTitle(navigation.windowTitle)
            .focusedSceneObject(navigation)
            .onAppear { AppDelegate.shared?.openPromptWindow = { openWindow(id: "prompt") } }
            #endif
            .ignoresSafeArea(.keyboard, edges: .bottom)
            .sheet(isPresented: $pop.isPresented) {
                PopPlayerView()
                    #if os(macOS)
                    .frame(minWidth: 440, minHeight: 500)
                    #endif
            }
            #if os(iOS)
            .onOpenURL { url in
                if url.scheme == "aesthetic", url.host == "watchface", ["/prompt", "/dual"].contains(url.path) {
                    guard let face = Bundle.main.url(forResource: "AC Prompt", withExtension: "watchface") else {
                        watchFaceError = "The face is missing from this build."
                        return
                    }
                    CLKWatchFaceLibrary().addWatchFace(at: face) { error in
                        watchFaceError = error?.localizedDescription
                    }
                } else if url.isFileURL { pop.openFile(url) }
                else { navigation.open(url) }
            }
            .alert("AC Prompt", isPresented: Binding(get: { watchFaceError != nil }, set: { if !$0 { watchFaceError = nil } })) {
                Button("OK") { watchFaceError = nil }
            } message: { Text(watchFaceError ?? "") }
            #endif
            .onAppear { handleScenePhase(scenePhase) }
            .onDisappear { LaunchPing.remove(scene: usageScene) }
            .onChange(of: scenePhase) { newPhase in
                handleScenePhase(newPhase)
            }
            .onChange(of: monitor.isOnline) { newValue in
                // Re-load when connectivity returns mid-session so the user
                // doesn't have to tap reload manually after a flaky cell tower
                // hands them back a connection.
                // Only offline → online: the monitor's first report (unknown →
                // online) at launch used to reload the page mid-load.
                if newValue == false { wasOffline = true; bootStatus.settle() }
                if newValue == true, wasOffline {
                    wasOffline = false
                    bootStatus.requestReload()
                }
            }
            // A stalled boot or a failed load recovers on its own, quietly, in
            // a fresh instance — no overlay (retired 2026-11-11): on Mac the
            // trouble line says why in AC's letters, top left, and on iOS the
            // picture wears until it is back; at most every 20 s so a server
            // that's down isn't hammered.
            .onChange(of: bootStatus.stalled) { stalled in
                if stalled { recover("the page stopped answering") }
            }
            .onChange(of: bootStatus.lastError) { error in
                if let error { recover(error, failed: true) }
            }
            .onChange(of: bootStatus.forceLiveTrigger) { newValue in
                // forceLive bumped → cause WebView.updateUIView to refire by
                // also bumping reloadTrigger (URL alone wouldn't change if we
                // were already on liveURL).
                if newValue != lastForceLiveTrigger {
                    lastForceLiveTrigger = newValue
                    bootStatus.requestReload()
                }
            }
        }
        #if os(iOS)
        .ignoresSafeArea(.container, edges: .vertical)
        #endif
    }

    private func recover(_ reason: String, failed: Bool = false) {
        bootStatus.clear()
        let go = { [bootStatus, navigation] in
            bootStatus.recovering(reason, failed: failed)
            navigation.hardReload()
        }
        // Too soon after the last one: the try is kept for when the 20 s are
        // up (it used to be dropped, and the next stall picked it up).
        let wait = 20 - Date().timeIntervalSince(bootStatus.lastRecoveryAt)
        if wait > 0 { bootStatus.wait(reason, failed: failed, seconds: wait, then: go) } else { go() }
    }

    private func handleScenePhase(_ phase: ScenePhase) {
        switch phase {
        case .background:
            bootStatus.appActive = false
            LaunchPing.inactive(scene: usageScene, background: true)
            lastBackgroundedAt = Date()
        case .active:
            bootStatus.appActive = true
            LaunchPing.active(scene: usageScene)
            // After a long sleep the WebView often holds a stale runtime
            // (sockets timed out, modules half-loaded). A fresh load is
            // cheaper than debugging which subsystem gave up.
            if let bg = lastBackgroundedAt {
                let elapsed = Date().timeIntervalSince(bg)
                if elapsed > 300 {  // 5 minutes
                    bootStatus.requestReload()
                }
            }
            lastBackgroundedAt = nil
        case .inactive:
            bootStatus.appActive = false
            LaunchPing.inactive(scene: usageScene, background: false)
        @unknown default:
            break
        }
    }
}

// MARK: - Recovery wear (iOS)
//
// While the page is being brought back, or could not be, what is left of its
// picture wears: bands of it turn to their negatives, more of them the longer
// it takes, and they are gone the moment the page says `boot:ready`. The Mac
// says the reason in AC's letters instead (the trouble line, below). Recovery
// takes no clicks or keys. The page does the same to itself when its picture
// goes quiet (lib/decay.mjs). A recovery over in 1.5 s shows nothing.
struct RecoveryWear: View {
    let trouble: BootStatus.Trouble
    private static let inks: [Color] = [.white, .white, .red, .green, .blue, .cyan, .yellow]

    var body: some View {
        TimelineView(.periodic(from: .now, by: 0.09)) { timeline in
            Canvas { context, size in
                let now = timeline.date
                guard trouble.shows(at: now), size.width > 1, size.height > 1 else { return }
                // Worn through in a quarter of a minute.
                let worn = min(1, max(0.2, now.timeIntervalSince(trouble.since) / 15))
                for _ in 0..<Int.random(in: 1...max(1, Int(10 * worn))) {
                    let h = size.height * CGFloat(0.004 + Double.random(in: 0...0.05) * worn)
                    let w = size.width * CGFloat.random(in: 0.15...1)
                    let band = CGRect(x: CGFloat.random(in: 0...(size.width - w)),
                                      y: CGFloat.random(in: 0...(size.height - h)), width: w, height: h)
                    context.fill(Path(band), with: .color(Self.inks.randomElement()!))
                }
            }
        }
        // Difference: a band is the negative of what it lies on, in its ink's channels.
        .blendMode(.difference)
        .allowsHitTesting(false)
    }
}

#if os(macOS)
// MARK: - Trouble line
//
// While the page is being brought back, or could not be, the reason is said
// in the page's own terms: AC's font_1, in the top left under the corner
// label (SCREEN.md), on the grid of pixels the page was drawn at, with the
// one-pixel shadow rax's line has when it is down or just updated. It used to
// be a rounded chip of system type in the bottom left (2026-12-09, @jeffrey:
// "i dont like this display ... id prefer it shows up in pixel font in top
// left like how when rax reloads it shows like in-game").
struct TroubleLine: View {
    let trouble: BootStatus.Trouble
    /// Points to one of the page's pixels (BootStatus.pagePixel).
    let pixel: CGFloat
    @Environment(\.displayScale) private var displayScale
    private static let ink = Color(.sRGB, red: 0xff / 255, green: 0xdf / 255, blue: 0x78 / 255)
    private static let failedInk = Color(.sRGB, red: 0xff / 255, green: 0x6b / 255, blue: 0x5e / 255)
    private static let shadow = Color(.sRGB, red: 0x18 / 255, green: 0x18 / 255, blue: 0x18 / 255)

    var body: some View {
        TimelineView(.periodic(from: .now, by: 1)) { tick in
            Canvas { context, size in
                guard trouble.shows(at: tick.date) else { return }
                // Whole device pixels to a page pixel, so every letter is crisp.
                let unit = max(1, (pixel * displayScale).rounded()) / displayScale
                let columns = max(8, Int(size.width / unit) - 12) / 6
                var ink = Path(), shade = Path()
                for (row, line) in ACPixelFont.wrap(trouble.line(at: tick.date), columns: columns).enumerated() {
                    for (column, letter) in line.enumerated() {
                        let left = 6 + column * 6, top = 18 + row * 11
                        for (y, bits) in ACPixelFont.rows(letter).enumerated() where bits != 0 {
                            for x in 0..<6 where bits & (1 << x) != 0 {
                                let dot = CGRect(x: CGFloat(left + x) * unit, y: CGFloat(top + y) * unit,
                                                 width: unit, height: unit)
                                ink.addRect(dot)
                                shade.addRect(dot.offsetBy(dx: unit, dy: unit))
                            }
                        }
                    }
                }
                context.fill(shade, with: .color(Self.shadow))
                context.fill(ink, with: .color(trouble.failed ? Self.failedInk : Self.ink))
            }
        }
        .allowsHitTesting(false)
        .accessibilityElement()
        .accessibilityLabel(trouble.line(at: Date()))
    }
}

// AC's font_1 as bitmaps: lib/pixel-font-data.mjs (made from the font_1
// drawings by kidlisp/tools/build-pixel-font.mjs), ASCII 32 to 126, ten rows a
// letter, two hex digits a row, bit 0 the left of its six columns.
enum ACPixelFont {
    private static let hex = """
        00000000000000000000000404040404000400000a0a0a0000000000000000000a1f0a0a1f0a000000041e050e140f040000000022150a142a110000000609090629112e000004040400000000000000
        0804020202020204080002040808080808040200000004150e1504000000000004041f040400000000000000000000040200000000001f00000000000000000000000004000010100808040402020100
        000e11111511110e0000000406040404040e0000000e11100c02011f0000000e11100c10110e000000080c0a091f08080000001f01010f10110e0000000c02010f11110e0000001f1008080404020000
        000e11110e11110e0000000e11111e100806000000000004000004000000000000040000040200000000100c030c100000000000001f001f0000000000000106180601000000000e1110080400040000
        001e212d2d3d013e00000004040a0e0a11110000000f11110f11110f0000000e11010101110e000000070911111109070000001f01010f01011f0000001f01010f0101010000000e11011911111e0000
        001111111f1111110000000e04040404040e0000001c10101010100f000000110905030509110000000101010101011f00000011111b1b151511000000111313151919110000000e11111111110e0000
        000f11110f0101010000000e11111111191e0000000f11110f1111110000000e11010e10110e0000001f0404040404040000001111111111110e00000011110a0a0a04040000001115150e0a0a0a0000
        0011110a040a11110000001111110e0404040000001f10080402011f00000e020202020202020e00010102020404080810000e080808080808080e0000040a1100000000000000000000000000003f00
        000000000000000000000000000e101e111e00000101010f1111110f00000000001e0101011e00001010101e1111111e00000000000e111f011e00001c02020f0202020200000000000e1111111e100e
        0101010f111111110000000400060404040400000008000c080808080807020202120a060a120000060404040404040400000000000b1515151500000000000f1111111100000000000e1111110e0000
        0000000f1111110f01010000001e1111111e10100000000d1301010100000000001e010e100f00000002020e0202021c0000000000111111111e000000000011110a0a0400000000001115150a0a0000
        000000110a040a110000000000111111111e100e0000001f0804021f000008040404020404040800040404040404040404000204040408040404020000000000261900000000
        """
    private static let table: [[UInt8]] = {
        let digits = Array(hex.filter(\.isHexDigit))
        return stride(from: 0, to: digits.count, by: 20).map { start in
            (0..<10).map { UInt8(String(digits[start + $0 * 2...start + $0 * 2 + 1]), radix: 16) ?? 0 }
        }
    }()
    /// The middle dot the reasons use between their parts (not ASCII).
    private static let middleDot: [UInt8] = [0, 0, 0, 0, 0, 4, 0, 0, 0, 0]

    static func rows(_ letter: Character) -> [UInt8] {
        if letter == "·" { return middleDot }
        guard let code = letter.asciiValue, code >= 32, code < 127 else { return table[Int(UInt8(ascii: "?")) - 32] }
        return table[Int(code) - 32]
    }

    /// Words onto lines of at most `columns` letters.
    static func wrap(_ text: String, columns: Int) -> [String] {
        var lines: [String] = [], line = ""
        for word in text.split(separator: " ", omittingEmptySubsequences: false) {
            if !line.isEmpty, line.count + 1 + word.count > columns { lines.append(line); line = "" }
            line += line.isEmpty ? String(word) : " " + word
        }
        if !line.isEmpty { lines.append(line) }
        return lines
    }
}
#endif

struct ContentView_Previews: PreviewProvider {
    static var previews: some View {
        ContentView()
    }
}

#if os(macOS)
import CryptoKit
import IOKit.ps

// One native title-bar accessory and one chime per burst of remote activity.
@MainActor private final class AgentActivity: NSTitlebarAccessoryViewController {
    private var pending = 0
    private var hide: DispatchWorkItem?
    private static let tone: NSSound? = {
        let hz = 24000, count = 3600
        var wav = Data()
        func tag(_ s: String) { wav.append(contentsOf: s.utf8) }
        func word<T: FixedWidthInteger>(_ value: T) {
            var little = value.littleEndian
            withUnsafeBytes(of: &little) { wav.append(contentsOf: $0) }
        }
        tag("RIFF"); word(UInt32(36 + count * 2)); tag("WAVEfmt "); word(UInt32(16))
        word(UInt16(1)); word(UInt16(1)); word(UInt32(hz)); word(UInt32(hz * 2))
        word(UInt16(2)); word(UInt16(16)); tag("data"); word(UInt32(count * 2))
        for i in 0..<count {
            let t = Double(i) / Double(hz)
            let fade = min(1, t / 0.007) * exp(-t * 33) * min(1, Double(count - i) / 120)
            let phase = 2 * Double.pi * (580 * t + 920 * t * t)
            word(Int16(2800 * fade * sin(phase)))
        }
        return NSSound(data: wav)
    }()

    override func loadView() {
        let icon = NSImageView(frame: NSRect(x: 0, y: 0, width: 30, height: 20))
        icon.image = NSImage(named: "AgentMark")
        icon.imageScaling = .scaleNone
        icon.toolTip = "Remote activity"
        icon.setAccessibilityElement(true)
        icon.setAccessibilityLabel("Remote activity in Aesthetic Computer")
        view = icon
    }

    static func begin(in web: WKWebView) -> () -> Void {
        guard let window = web.window, window.styleMask.contains(.titled) else { return {} }
        let cue: AgentActivity
        if let existing = window.titlebarAccessoryViewControllers.compactMap({ $0 as? AgentActivity }).first {
            cue = existing
        } else {
            cue = AgentActivity()
            cue.layoutAttribute = .right
            window.addTitlebarAccessoryViewController(cue)
            _ = tone?.play()
        }
        cue.hide?.cancel()
        cue.pending += 1
        return {
            cue.pending -= 1
            guard cue.pending == 0 else { return }
            let hide = DispatchWorkItem { [weak window, weak cue] in
                guard let window, let cue, window.styleMask.contains(.titled),
                      let index = window.titlebarAccessoryViewControllers.firstIndex(where: { $0 === cue }) else { return }
                window.removeTitlebarAccessoryViewController(at: index)
            }
            cue.hide = hide
            DispatchQueue.main.asyncAfter(deadline: .now() + 2, execute: hide)
        }
    }
}

// MARK: - 🪪 The shared AC login
//
// The AC suite (ac-login, the desktop app, the MCP servers, slab) shares one
// login in ~/.ac-token. This app takes it as they do: the page is handed the
// session in `session-aesthetic`, the form boot.mjs reads, before it boots.
// An expired token is renewed with its refresh token and written back, as
// toolchain/mcp/ac-token.mjs does, so every tool goes on reading one file.
// A sign-in made in the page itself is left alone: the shared session is
// written only where there is none, or where the one there was ours.
enum SharedSession {
    static let home = String(cString: getpwuid(getuid()).pointee.pw_dir)
    static var file: String { "\(home)/.ac-token" }
    private static let domain = "hi.aesthetic.computer"
    private static let client = "LVdZaMbyXctkGfZDnpzDATB5nR0ZhmMt"

    static func read() -> [String: Any]? {
        guard let data = FileManager.default.contents(atPath: file) else { return nil }
        return (try? JSONSerialization.jsonObject(with: data)) as? [String: Any]
    }
    static func expiry(_ raw: [String: Any]) -> Double { (raw["expires_at"] as? NSNumber)?.doubleValue ?? 0 }
    /// `ahead`: how long it must still have to run. The keeper asks for more
    /// than its own five minutes, so a token is renewed before it runs out
    /// and not at the first tick after (2026-11-29: rax refused an expired
    /// one for minutes, three askings a socket).
    static func live(_ raw: [String: Any], ahead: Double = 60) -> Bool { expiry(raw) > (Date().timeIntervalSince1970 + ahead) * 1000 }

    /// `session-aesthetic` as boot.mjs takes it: URI-encoded base64 JSON.
    static func param(_ raw: [String: Any]) -> String? {
        guard let token = raw["access_token"] as? String,
              let user = raw["user"] as? [String: Any], let sub = user["sub"] as? String,
              let json = try? JSONSerialization.data(withJSONObject: [
                "accessToken": token, "account": ["label": user["email"] as? String ?? "", "id": sub],
              ]) else { return nil }
        return json.base64EncodedString().addingPercentEncoding(withAllowedCharacters: .alphanumerics)
    }

    /// The page's side: written where no session is, or where ours was, and
    /// never over a newer one or in the middle of a sign-in's return.
    static func js(_ raw: [String: Any]) -> String? {
        guard let param = param(raw) else { return nil }
        let expires = Int(expiry(raw))
        return """
        (() => {
          try {
            if (!/(^|\\.)(aesthetic\\.computer|prompt\\.ac)$/.test(location.hostname)) return false;
            if (/[?&](code|state)=/.test(location.search)) return false;
            const had = localStorage.getItem('session-aesthetic'), ours = Number(localStorage.getItem('ac-shared-session') || 0);
            if ((had && !ours) || \(expires) <= Date.now() || \(expires) <= ours) return false;
            localStorage.setItem('session-aesthetic', '\(param)');
            localStorage.setItem('ac-shared-session', '\(expires)');
            // A page already running holds the old token in hand: boot.mjs set it once, and rax under the paper asks the host for it.
            if (window.acTOKEN) window.acTOKEN = '\(raw["access_token"] as? String ?? "")';
            return true;
          } catch { return false; }
        })();
        """
    }

    static func userScript() -> WKUserScript? {
        guard let raw = read(), live(raw), let source = js(raw) else { return nil }
        return WKUserScript(source: source, injectionTime: .atDocumentStart, forMainFrameOnly: true)
    }

    /// Renew an expired token and write the file back. → the new record.
    static func renew(ahead: Double = 60) async -> [String: Any]? {
        guard var raw = read(), !live(raw, ahead: ahead), let refresh = raw["refresh_token"] as? String,
              let url = URL(string: "https://\(domain)/oauth/token") else { return nil }
        var request = URLRequest(url: url)
        request.httpMethod = "POST"
        request.setValue("application/json", forHTTPHeaderField: "content-type")
        request.httpBody = try? JSONSerialization.data(withJSONObject: [
            "grant_type": "refresh_token", "client_id": client, "refresh_token": refresh,
        ])
        guard let (data, response) = try? await URLSession.shared.data(for: request),
              (response as? HTTPURLResponse)?.statusCode == 200,
              let next = (try? JSONSerialization.jsonObject(with: data)) as? [String: Any],
              let access = next["access_token"] as? String else { return nil }
        raw["access_token"] = access
        if let rotated = next["refresh_token"] as? String { raw["refresh_token"] = rotated }
        if let id = next["id_token"] as? String { raw["id_token"] = id }
        let seconds = (next["expires_in"] as? NSNumber)?.doubleValue ?? 3600
        raw["expires_at"] = Int(Date().timeIntervalSince1970 * 1000 + seconds * 1000)
        guard let out = try? JSONSerialization.data(withJSONObject: raw, options: [.prettyPrinted]),
              (try? out.write(to: URL(fileURLWithPath: file), options: [.atomic])) != nil else { return nil }
        try? FileManager.default.setAttributes([.posixPermissions: 0o600], ofItemAtPath: file)
        return raw
    }
}

// MARK: - 🦀 Claude in
//
// A door on this Mac's loopback for an agent working with whoever is at the
// keys: it can ask where the app is, run a line of JavaScript in the page and
// take a picture of it. The Electron app has Chromium's debugging port for
// this; a WKWebView has none, so this is the native app's.
//
// The door is 127.0.0.1 only, on a port the system picks, and every request
// must carry a secret made at launch. Port and secret are written to
// ~/.ac-claude-in.json (mode 600), so only this user's own tools can knock;
// a request with an Origin (a web page's) is refused. It also keeps the
// shared login fresh while the app runs.
//
// Two ways in (2026-12-06), each a switch in the Agents menu, where only
// someone at this Mac can reach it and no page can:
//
// The door, above. It needs no server of AC's. On in the Developer ID build;
// in the Mac App Store build it is off until turned on, and its card is in
// the app's own container (the sandbox has no other place to write):
// ~/Library/Containers/aesthetic.computer/Data/.ac-claude-in.json.
//
// The relay, for an agent with no way to this Mac. The app holds a socket
// out to AC's session server (session-server/agent-door.mjs), signed in with
// the user's own token, and takes the same three verbs from it. Off until
// turned on. The server joins an ask only to an app of the asker's own
// verified user, and that is not all the app asks: a token can be had by a
// piece its user runs, so an ask must also be signed with this app's relay
// key (Agents › Copy Relay Key), which the server never sees. An ask with
// no good signature, an old one, or one seen before is refused.
//
// The page is told which ways are open, never the secret or the key:
// window.acAgent and an `ac:agent` event.
final class ClaudeIn {
    static let shared = ClaudeIn()
    @MainActor private var webView: WKWebView? { AppNavigation.active?.webView }
    private var listener: NWListener?
    private var timer: Timer?
    private var observesFrame = false
    private var batteryTimer: Timer?
    private let secret = SymmetricKey(size: .bits256).withUnsafeBytes { Data($0).map { String(format: "%02x", $0) }.joined() }
    #if AC_STORE
    static let doorDefault = false
    private var card: String { "\(NSHomeDirectory())/.ac-claude-in.json" }
    #else
    static let doorDefault = true
    private var card: String { "\(SharedSession.home)/.ac-claude-in.json" }
    #endif
    static let doorSetting = "acAgentDoor", relaySetting = "acAgentRelay"
    static let relayServer = "wss://session-server.aesthetic.computer/agent-door"
    static let docs = "https://aesthetic.computer/llms.txt"
    static var doorOn: Bool { UserDefaults.standard.object(forKey: doorSetting) as? Bool ?? doorDefault }
    static var relayOn: Bool { UserDefaults.standard.bool(forKey: relaySetting) }
    /// Made the first time it is wanted, and kept: an agent given it once goes on working.
    /// It is in the Keychain (2026-12-06: it sat in the app's preferences, a file any process of
    /// this user reads); one made there before is moved across and removed.
    static var relayKey: String {
        if let kept = relayKeyKept { return kept }
        // (The store build and the direct one are signed differently, and the Keychain asks for the login
        // password when one reads the other's item, holding the app still meanwhile: each keeps its own.)
        #if AC_STORE
        let account = "relay-key-store"
        #else
        let account = "relay-key"
        #endif
        let service = "aesthetic.computer.agent-relay"
        let query: [String: Any] = [kSecClass as String: kSecClassGenericPassword,
                                    kSecAttrService as String: service, kSecAttrAccount as String: account]
        var found: AnyObject?
        if SecItemCopyMatching(query.merging([kSecReturnData as String: true, kSecMatchLimit as String: kSecMatchLimitOne,
                                                   kSecUseAuthenticationUI as String: kSecUseAuthenticationUIFail]) { $1 } as CFDictionary, &found) == errSecSuccess,
           let data = found as? Data, let kept = String(data: data, encoding: .utf8), kept.count == 64 {
            relayKeyKept = kept
            return kept
        }
        let old = UserDefaults.standard.string(forKey: "acAgentRelayKey")
        let key = old?.count == 64 ? old! : SymmetricKey(size: .bits256).withUnsafeBytes { Data($0).map { String(format: "%02x", $0) }.joined() }
        SecItemDelete(query as CFDictionary)
        let stored = SecItemAdd(query.merging([kSecValueData as String: Data(key.utf8),
            kSecAttrLabel as String: "Aesthetic Computer agent relay key"]) { $1 } as CFDictionary, nil) == errSecSuccess
        // (Only once it is safely in the Keychain is the old copy removed; if the Keychain refuses, the key stays where it was and still works.)
        if stored { UserDefaults.standard.removeObject(forKey: "acAgentRelayKey") }
        else if old == nil { UserDefaults.standard.set(key, forKey: "acAgentRelayKey") }
        relayKeyKept = key
        return key
    }
    private static var relayKeyKept: String?
    private var relay: URLSessionWebSocketTask?
    private var relayID: String?
    private var relayHello: String?
    private var relayRetry: Timer?
    private var relaySeen: [String: Double] = [:]

    @MainActor func start() {
        if !observesFrame {
            observesFrame = true
            CFNotificationCenterAddObserver(CFNotificationCenterGetDarwinNotifyCenter(),
                Unmanaged.passUnretained(self).toOpaque(), { _, _, _, _, _ in
                    Task { @MainActor in
                        guard NSApp.isActive, let web = ClaudeIn.shared.webView, web.window?.isKeyWindow == true else { return }
                        AgentActivity.begin(in: web)()
                    }
                }, "computer.aesthetic.frame-agent" as CFString, nil, .deliverImmediately)
        }
        applyDoors()
        if timer == nil {
            timer = Timer.scheduledTimer(withTimeInterval: 300, repeats: true) { [weak self] _ in self?.keepSession() }
            keepSession()
        }
        if batteryTimer == nil {
            batteryTimer = Timer.scheduledTimer(withTimeInterval: 10, repeats: true) { [weak self] _ in
                Task { @MainActor in self?.tellBattery(); self?.tellAgent() }
            }
            tellBattery()
        }
    }

    /// Open or shut each way in as its switch in the Agents menu says.
    @MainActor func applyDoors() {
        if Self.doorOn {
            if listener == nil { listen() }
        } else if let open = listener {
            open.cancel()
            listener = nil
            try? FileManager.default.removeItem(atPath: card)
        }
        if Self.relayOn {
            if relay == nil { Task { @MainActor in await self.openRelay() } }
        } else {
            relayRetry?.invalidate()
            relayRetry = nil
            relay?.cancel(with: .goingAway, reason: nil)
            relay = nil
            relayID = nil
        }
        tellAgent()
    }

    /// Which ways in are open, as `info` and the page are told. No secret, no key, no port.
    @MainActor private var paths: [String: Any] {
        ["door": ["on": listener != nil, "host": "127.0.0.1",
                  "card": card.replacingOccurrences(of: SharedSession.home, with: "~"), "needs": "this Mac"],
         "relay": ["on": Self.relayOn, "connected": relayID != nil, "server": Self.relayServer,
                   "needs": "the same user's token and this app's relay key"],
         "verbs": ["info", "eval", "shot"], "docs": Self.docs]
    }

    /// The page is told every ten seconds with the battery, and when a switch is thrown.
    @MainActor private func tellAgent() {
        guard let webView, webView.url?.scheme == "https",
              ["aesthetic.computer", "rax.ac"].contains(webView.url?.host ?? ""),
              let data = try? JSONSerialization.data(withJSONObject: paths) else { return }
        webView.evaluateJavaScript("window.acAgent=\(String(decoding: data, as: UTF8.self));window.dispatchEvent(new Event('ac:agent'));true") { _, _ in }
    }

    /// 🔋 The machine's battery, told to the page: a web view has no
    /// navigator.getBattery, so rax's corner line had none in the app. Every
    /// ten seconds (a page loaded since is told within that), as
    /// window.acBattery = { level, charging } and an `ac:battery` event.
    /// A Mac with no battery tells nothing.
    @MainActor private func tellBattery() {
        guard let webView, let blob = IOPSCopyPowerSourcesInfo()?.takeRetainedValue(),
              let list = IOPSCopyPowerSourcesList(blob)?.takeRetainedValue() as? [CFTypeRef] else { return }
        for source in list {
            guard let about = IOPSGetPowerSourceDescription(blob, source)?.takeUnretainedValue() as? [String: Any],
                  (about[kIOPSTypeKey] as? String) == kIOPSInternalBatteryType,
                  let now = about[kIOPSCurrentCapacityKey] as? Int, let full = about[kIOPSMaxCapacityKey] as? Int, full > 0 else { continue }
            let charging = (about[kIOPSIsChargingKey] as? Bool) ?? false
            webView.evaluateJavaScript("window.acBattery={level:\(Double(now) / Double(full)),charging:\(charging)};window.dispatchEvent(new Event('ac:battery'));true") { _, _ in }
            return
        }
    }

    /// A shared login about to run out is renewed, ten minutes ahead (two of
    /// this keeper's ticks); the page is told, and loaded again once if it
    /// had booted without one. One renewed by another tool (ac-login, the
    /// desktop app) is read from the file and told to the page the same way:
    /// the page takes it only if it is newer than the one it has.
    private func keepSession() {
        Task { @MainActor in
            let renewed = await SharedSession.renew(ahead: 600)
            guard let raw = renewed ?? SharedSession.read(), SharedSession.live(raw),
                  let source = SharedSession.js(raw), let webView = self.webView else { return }
            guard let wrote = try? await webView.evaluateJavaScript(source) as? Bool, wrote else { return }
            if let signedIn = try? await webView.evaluateJavaScript("!!window.acUSER") as? Bool, !signedIn { webView.reload() }
        }
    }

    private func listen() {
        let parameters = NWParameters.tcp
        parameters.requiredLocalEndpoint = .hostPort(host: "127.0.0.1", port: .any)
        guard let listener = try? NWListener(using: parameters) else { return }
        self.listener = listener
        listener.stateUpdateHandler = { [weak self] state in
            guard let self, case .ready = state, let port = listener.port?.rawValue else { return }
            let record: [String: Any] = ["port": Int(port), "secret": self.secret, "pid": Int(ProcessInfo.processInfo.processIdentifier),
                                         "app": Bundle.main.bundleIdentifier ?? "", "at": Int(Date().timeIntervalSince1970 * 1000)]
            guard let data = try? JSONSerialization.data(withJSONObject: record) else { return }
            FileManager.default.createFile(atPath: self.card, contents: data, attributes: [.posixPermissions: 0o600])
        }
        listener.newConnectionHandler = { [weak self] connection in
            connection.start(queue: .main)
            self?.read(connection, Data())
        }
        listener.start(queue: .main)
    }

    private func read(_ connection: NWConnection, _ soFar: Data) {
        connection.receive(minimumIncompleteLength: 1, maximumLength: 1 << 16) { [weak self] chunk, _, done, error in
            guard let self else { return connection.cancel() }
            var data = soFar
            if let chunk { data.append(chunk) }
            if data.count > 1 << 20 { return connection.cancel() }
            guard let split = data.range(of: Data("\r\n\r\n".utf8)) else {
                return done || error != nil ? connection.cancel() : self.read(connection, data)
            }
            let head = String(decoding: data[..<split.lowerBound], as: UTF8.self).components(separatedBy: "\r\n")
            var headers: [String: String] = [:]
            for line in head.dropFirst() {
                guard let colon = line.firstIndex(of: ":") else { continue }
                headers[line[..<colon].lowercased()] = line[line.index(after: colon)...].trimmingCharacters(in: .whitespaces)
            }
            let body = data[split.upperBound...]
            if body.count < Int(headers["content-length"] ?? "0") ?? 0 {
                return done || error != nil ? connection.cancel() : self.read(connection, data)
            }
            let request = (head.first ?? "").split(separator: " ").map(String.init)
            DispatchQueue.main.async {
                self.answer(connection, method: request.first ?? "", path: request.count > 1 ? request[1] : "", headers: headers, body: Data(body))
            }
        }
    }

    private func send(_ connection: NWConnection, _ status: String, _ type: String, _ body: Data) {
        let head = "HTTP/1.1 \(status)\r\nContent-Type: \(type)\r\nContent-Length: \(body.count)\r\nCache-Control: no-store\r\nConnection: close\r\n\r\n"
        connection.send(content: Data(head.utf8) + body, completion: .contentProcessed { _ in connection.cancel() })
    }
    private func json(_ connection: NWConnection, _ status: String, _ value: [String: Any]) {
        let data = (try? JSONSerialization.data(withJSONObject: value, options: [.fragmentsAllowed])) ?? Data("{}".utf8)
        send(connection, status, "application/json", data)
    }

    @MainActor private func answer(_ connection: NWConnection, method: String, path: String, headers: [String: String], body: Data) {
        let given = Data((headers["authorization"] ?? "").utf8), wanted = Data("Bearer \(secret)".utf8)
        guard headers["origin"] == nil, given.count == wanted.count,
              zip(given, wanted).reduce(UInt8(0), { $0 | ($1.0 ^ $1.1) }) == 0 else {
            return json(connection, "403 Forbidden", ["ok": false, "error": "refused"])
        }
        guard let webView else {
            return json(connection, "503 Service Unavailable", ["ok": false, "error": "no page"])
        }
        switch (method, path) {
        case ("GET", "/hello"): // A knock that marks nothing: the tool finds which card's door answers.
            json(connection, "200 OK", ["ok": true])
        case ("GET", "/info"), ("POST", "/eval"), ("GET", "/shot"):
            perform(String(path.dropFirst()), js: String(decoding: body, as: UTF8.self), in: webView) { [weak self] value, png in
                if let png { self?.send(connection, "200 OK", "image/png", png) }
                else { self?.json(connection, value["error"] as? String == "no picture" ? "500 Internal Server Error" : "200 OK", value) }
            }
        default:
            json(connection, "404 Not Found", ["ok": false, "error": "no such door"])
        }
    }

    /// One verb, for the door and the relay alike. → an answer, or for a shot its PNG.
    @MainActor private func perform(_ verb: String, js: String, in webView: WKWebView, done: @escaping ([String: Any], Data?) -> Void) {
        let finish = AgentActivity.begin(in: webView)
        switch verb {
        case "info":
            finish()
            done([
                "ok": true, "app": Bundle.main.bundleIdentifier ?? "",
                "version": Bundle.main.infoDictionary?["CFBundleShortVersionString"] as? String ?? "",
                "url": webView.url?.absoluteString ?? "", "title": webView.title ?? "",
                "width": Int(webView.bounds.width), "height": Int(webView.bounds.height),
                "paths": paths,
            ], nil)
        case "eval":
            // The body is the inside of an async function: `return` what is wanted.
            webView.callAsyncJavaScript(js, arguments: [:], in: nil, in: .page) { result in
                defer { finish() }
                switch result {
                case .success(let value):
                    let plain = JSONSerialization.isValidJSONObject([value]) ? value : String(describing: value)
                    done(["ok": true, "value": plain], nil)
                case .failure(let error):
                    let detail = (error as NSError).userInfo["WKJavaScriptExceptionMessage"] as? String ?? error.localizedDescription
                    done(["ok": false, "error": detail], nil)
                }
            }
        case "shot":
            webView.takeSnapshot(with: nil) { image, _ in
                defer { finish() }
                guard let tiff = image?.tiffRepresentation, let bitmap = NSBitmapImageRep(data: tiff),
                      let png = bitmap.representation(using: .png, properties: [:]) else {
                    return done(["ok": false, "error": "no picture"], nil)
                }
                done(["ok": true], png)
            }
        default:
            finish()
            done(["ok": false, "error": "no such door"], nil)
        }
    }

    // MARK: The relay

    /// The token the relay is joined with: the shared login where this build
    /// may read it, else the one the page signed in with (the store build's
    /// only one). A page that is not AC's is never asked.
    @MainActor private func relayToken() async -> String? {
        #if !AC_STORE
        if let raw = SharedSession.read(), SharedSession.live(raw), let token = raw["access_token"] as? String { return token }
        #endif
        guard let webView, webView.url?.scheme == "https",
              webView.url?.host == "aesthetic.computer" else { return nil }
        return try? await webView.evaluateJavaScript("typeof window.acTOKEN === 'string' ? window.acTOKEN : null") as? String
    }

    @MainActor private func openRelay() async {
        guard Self.relayOn, relay == nil, let url = URL(string: Self.relayServer) else { return }
        // Signed out, or the page not up yet: asked again in half a minute.
        guard let token = await relayToken(), relay == nil, Self.relayOn else { return retryRelay() }
        let hello: [String: Any] = ["type": "door:hello", "content": [
            "role": "app", "token": token, "name": Host.current().localizedName ?? "Mac",
            "version": Bundle.main.infoDictionary?["CFBundleShortVersionString"] as? String ?? "",
        ]]
        guard let data = try? JSONSerialization.data(withJSONObject: hello) else { return }
        let task = URLSession.shared.webSocketTask(with: url)
        task.maximumMessageSize = 1 << 18 // An ask is small: 64 KB of JavaScript at most.
        relay = task
        relayHello = String(decoding: data, as: UTF8.self) // (sent when the server says door:welcome, in hear)
        task.resume()
        hear(task)
    }

    private func retryRelay() {
        relayRetry?.invalidate()
        relayRetry = Timer.scheduledTimer(withTimeInterval: 30, repeats: false) { [weak self] _ in
            Task { @MainActor in await self?.openRelay() }
        }
    }

    private func hear(_ task: URLSessionWebSocketTask) {
        task.receive { [weak self] result in
            DispatchQueue.main.async {
                guard let self, self.relay === task else { return }
                guard case .success(let message) = result else {
                    // Dropped, refused, or the hour the server gives a hello is up: back with a fresh token.
                    self.relay = nil
                    self.relayID = nil
                    self.tellAgent()
                    if Self.relayOn { self.retryRelay() }
                    return
                }
                if case .string(let text) = message,
                   let said = (try? JSONSerialization.jsonObject(with: Data(text.utf8))) as? [String: Any],
                   let content = said["content"] as? [String: Any] {
                    switch said["type"] as? String {
                    case "door:welcome":
                        // The token goes only to a server that has said it is the relay: one without the route would treat this socket as a game's and pass the frame on.
                        if let hello = self.relayHello { self.relayHello = nil; task.send(.string(hello)) { _ in } }
                    case "door:ready":
                        self.relayID = content["id"] as? String
                        self.tellAgent()
                    case "door:ask":
                        self.take(content, from: task)
                    default: break
                    }
                }
                self.hear(task)
            }
        }
    }

    /// Is this ask its owner's? An HMAC-SHA256, keyed with the relay key, over
    /// verb, time and JavaScript; made within two minutes; not seen before.
    /// (toolchain/mcp/acin-app.mjs `sign` is the other half.)
    private func signed(verb: String, js: String, at: Double, mac: String) -> Bool {
        let now = Date().timeIntervalSince1970 * 1000
        relaySeen = relaySeen.filter { now - $0.value < 240_000 }
        guard abs(now - at) < 120_000, relaySeen[mac] == nil, mac.count == 64 else { return false }
        var given = Data()
        var rest = Substring(mac)
        while let byte = UInt8(rest.prefix(2), radix: 16), rest.count >= 2 { given.append(byte); rest = rest.dropFirst(2) }
        let text = "\(verb)\n\(String(format: "%.0f", at))\n\(js)"
        guard given.count == 32, HMAC<SHA256>.isValidAuthenticationCode(given, authenticating: Data(text.utf8),
                using: SymmetricKey(data: Data(Self.relayKey.utf8))) else { return false }
        relaySeen[mac] = at
        return true
    }

    @MainActor private func take(_ content: [String: Any], from task: URLSessionWebSocketTask) {
        guard let ask = content["ask"] as? String, let verb = content["verb"] as? String else { return }
        let js = content["js"] as? String ?? ""
        let reply: ([String: Any], Data?) -> Void = { value, png in
            // (The relay passes on ok, value, error and png alone, so what `info` says rides in value; acin-app.mjs lays it flat again.)
            var answer: [String: Any] = verb == "info" && value["ok"] as? Bool == true ? ["ok": true, "value": value] : value
            answer["ask"] = ask
            if let png { answer["png"] = png.base64EncodedString() }
            guard let data = try? JSONSerialization.data(withJSONObject: ["type": "door:answer", "content": answer], options: [.fragmentsAllowed]) else { return }
            task.send(.string(String(decoding: data, as: UTF8.self))) { _ in }
        }
        guard Self.relayOn, let at = (content["at"] as? NSNumber)?.doubleValue, let mac = content["mac"] as? String,
              signed(verb: verb, js: js, at: at, mac: mac) else {
            return reply(["ok": false, "error": "refused: not signed with this app's relay key"], nil)
        }
        guard let webView else { return reply(["ok": false, "error": "no page"], nil) }
        perform(verb, js: js, in: webView, done: reply)
    }
}
#endif
