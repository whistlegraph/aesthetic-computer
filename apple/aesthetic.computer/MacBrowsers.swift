#if os(macOS)
import AppKit
import SwiftUI
import WebKit

// WebKit is the existing AC window. Each alternative has a separate profile
// and receives a fresh public page, never cookies or AC's native bridge.
enum MacBrowser: String, CaseIterable, Identifiable, Codable {
    case webkit, chromium, firefox, webkitBuild, nightly, chrome, canary
    static let engines: [MacBrowser] = [.webkit, .chromium, .firefox]
    static let experiments: [MacBrowser] = [.webkitBuild, .nightly]
    static let google: [MacBrowser] = [.chrome, .canary]
    var id: String { rawValue }
    var engine: RuntimeRequest.Engine? { .init(rawValue: rawValue) }

    var name: String { engine?.label ?? "WebKit" }

    var download: URL? {
        switch self {
        case .webkit, .chromium: return nil
        case .chrome: return URL(string: "https://www.google.com/chrome/")
        case .firefox: return URL(string: "https://www.firefox.com/")
        case .webkitBuild: return URL(string: "https://webkit.org/build-archives/")
        case .canary: return URL(string: "https://www.google.com/chrome/canary/")
        case .nightly: return URL(string: "https://www.firefox.com/channel/desktop/#nightly")
        }
    }

    static var launcher: URL? {
        let path = Bundle.main.bundleURL.appendingPathComponent("Contents/Helpers/ACRuntime.app")
        return FileManager.default.fileExists(atPath: path.path) ? path : nil
    }

    @MainActor var application: URL? {
        guard let launcher = Self.launcher, let engine else { return nil }
        if let name = engine.bundledApp {
            let app = launcher.appendingPathComponent("Contents/Helpers/" + name)
            return FileManager.default.fileExists(atPath: app.path) ? app : nil
        }
        return NSWorkspace.shared.urlForApplication(withBundleIdentifier: engine.identifier)
    }

    @MainActor var installed: Bool { self == .webkit || application != nil }

    @MainActor var version: String {
        let bundle = self == .webkit ? Bundle(for: WKWebView.self) : application.flatMap(Bundle.init(url:))
        let info = bundle?.infoDictionary
        let version = info?["CFBundleShortVersionString"] as? String
        let build = info?["CFBundleVersion"] as? String
        return version ?? build ?? "—"
    }

    static func publicPiece(_ url: URL?) -> URL? {
        guard let url, url.scheme == "https", url.host == "aesthetic.computer",
              url.user == nil, url.password == nil, url.port == nil || url.port == 443,
              var components = URLComponents(url: url, resolvingAgainstBaseURL: false) else { return nil }
        components.fragment = nil
        components.query = nil
        if components.path.isEmpty { components.path = "/" }
        return components.url
    }

    @MainActor func open(_ url: URL, test60Hz: Bool = false, windowed: Bool = false,
                         failure: @escaping (String) -> Void) {
        guard let launcher = Self.launcher, installed, let engine,
              let request = RuntimeRequest(engine: engine, target: url, test60Hz: test60Hz, windowed: windowed) else {
            failure("Cannot open this address in " + name + ".")
            return
        }
        let config = NSWorkspace.OpenConfiguration()
        config.activates = false
        NSWorkspace.shared.open([request.url], withApplicationAt: launcher, configuration: config) { _, error in
            if let error { DispatchQueue.main.async { failure(error.localizedDescription) } }
        }
    }
}

@MainActor struct BrowserMenu: View {
    let navigation: AppNavigation?
    @Environment(\.openWindow) private var openWindow

    var body: some View {
        Button("Compare Rax Runtimes…") { openWindow(id: "bowl-benchmark") }
        Divider()
        Section("Reload Current Piece") {
            group(MacBrowser.engines)
            group(MacBrowser.experiments)
        }
        Section("Chrome App Mode") { group(MacBrowser.google) }
    }

    private func group(_ browsers: [MacBrowser]) -> some View {
        ForEach(browsers) { browser in
            Button(browser.name) {
                let nav = navigation ?? AppNavigation.active
                guard let destination = MacBrowser.publicPiece(nav?.webView?.url ?? URL(string: nav?.url ?? AppRoute.prompt)) else {
                    showError("Open a public aesthetic.computer piece first.")
                    return
                }
                if browser == .webkit {
                    if let nav { nav.webView?.window?.makeKeyAndOrderFront(nil) }
                    else { openWindow(id: "prompt") }
                } else {
                    browser.open(destination, failure: showError)
                }
            }.disabled(!browser.installed)
        }
    }

    private func showError(_ message: String) {
        let alert = NSAlert()
        alert.messageText = message
        alert.runModal()
    }
}

@MainActor final class BowlComparison: NSObject, ObservableObject, NSWindowDelegate {
    struct Row: Identifiable, Codable {
        let browser: MacBrowser
        let version: String
        let test60Hz: Bool
        let windowed: Bool
        let result: BowlResult?
        let error: String?
        var id: MacBrowser { browser }
    }
    // A standalone run follows the same path as the panel. No page can
    // supply launch arguments, an executable path or the URL to benchmark.
    static var probe: [MacBrowser]? {
        let args = ProcessInfo.processInfo.arguments
        guard let i = args.firstIndex(of: "--ac-bowl-benchmark") else { return nil }
        guard args.indices.contains(i + 1) else { return MacBrowser.engines }
        return args[i + 1].split(separator: ",").compactMap { MacBrowser(rawValue: String($0)) }
    }
    @Published private(set) var rows: [Row] = []
    @Published private(set) var running: MacBrowser?
    @Published var test60Hz = ProcessInfo.processInfo.arguments.contains("--ac-test-60hz")
    @Published var windowed = ProcessInfo.processInfo.arguments.contains("--ac-bowl-small")
    private var pending: [MacBrowser] = []
    private var server: BowlServer?
    private var timeout: Task<Void, Never>?
    private var window: NSWindow?
    private var version = ""
    private var probeStarted = false

    func startProbe() {
        guard !probeStarted, let probe = Self.probe else { return }
        probeStarted = true
        start(probe)
    }

    func start(_ browsers: [MacBrowser]) {
        guard running == nil else { return }
        pending = browsers
        rows.removeAll { browsers.contains($0.browser) }
        next()
    }

    private func next() {
        guard !pending.isEmpty else {
            running = nil
            if Self.probe != nil {
                NSApp.terminate(nil)
            } else {
                NSApp.activate(ignoringOtherApps: true)
            }
            return
        }
        let browser = pending.removeFirst()
        running = browser
        version = browser.version
        guard browser.installed else { finish(nil, "Not installed"); return }
        guard let directory = Bundle.main.url(forResource: "Bowl", withExtension: nil),
              FileManager.default.fileExists(atPath: directory.appendingPathComponent("bench.mjs").path) else {
            finish(nil, "This build is missing the Rax scene.")
            return
        }
        do {
            let run = try BowlServer(directory: directory, windowed: windowed)
            server = run
            timeout = Task { [weak self, weak run] in
                try? await Task.sleep(for: .seconds(140))
                guard !Task.isCancelled, let self, let run, self.server === run else { return }
                self.finish(nil, "No result. Keep the runtime in front during the run.")
            }
            run.start { [weak self, weak run] url in
                guard let self, let run, self.server === run else { return }
                if browser == .webkit { self.showWebKit(url) }
                else {
                    browser.open(url, test60Hz: self.test60Hz && browser.engine?.blink == true,
                                 windowed: self.windowed) { [weak self, weak run] message in
                        if let self, let run, self.server === run { self.finish(nil, message) }
                    }
                }
            } version: { [weak self, weak run] version in
                if let self, let run, self.server === run { self.version = version }
            } report: { [weak self, weak run] result, error in
                if let self, let run, self.server === run { self.finish(result, error) }
            }
        } catch { finish(nil, error.localizedDescription) }
    }

    private func showWebKit(_ url: URL) {
        let config = WKWebViewConfiguration()
        config.websiteDataStore = .nonPersistent()
        config.applicationNameForUserAgent = "AestheticMac"
        let size = NSScreen.main?.visibleFrame.size ?? NSSize(width: 1408, height: 881)
        let frame = NSRect(x: 0, y: 0, width: min(size.width, windowed ? 480 : 1408),
                           height: min(size.height - 36, windowed ? 300 : 881))
        let web = WKWebView(frame: frame, configuration: config)
        let window = NSWindow(contentRect: frame, styleMask: [.titled, .closable, .resizable], backing: .buffered, defer: false)
        window.isReleasedWhenClosed = false
        window.delegate = self
        window.title = "Rax · WebKit · 1×"
        window.contentView = web
        if windowed, let screen = NSScreen.main?.visibleFrame {
            window.setFrameTopLeftPoint(NSPoint(x: screen.maxX - frame.width, y: screen.maxY))
        } else { window.center() }
        self.window = window
        if windowed { window.orderFront(nil) }
        else {
            NSApp.activate(ignoringOtherApps: true)
            window.makeKeyAndOrderFront(nil)
        }
        window.makeFirstResponder(web)
        web.load(URLRequest(url: url))
    }

    func windowWillClose(_ notification: Notification) {
        window = nil
        cancel()
    }

    func cancel() {
        pending.removeAll()
        if running != nil { finish(nil, "Cancelled") }
    }

    private func finish(_ result: BowlResult?, _ error: String?) {
        guard let browser = running else { return }
        timeout?.cancel()
        timeout = nil
        server?.stop()
        server = nil
        window?.delegate = nil
        window?.close()
        window = nil
        let row = Row(browser: browser, version: version == "—" ? result?.engineVersion ?? version : version,
                      test60Hz: test60Hz && browser.engine?.blink == true, windowed: windowed, result: result, error: error)
        rows.append(row)
        if Self.probe != nil, let data = try? JSONEncoder().encode(row) {
            FileHandle.standardOutput.write(data + Data([10]))
        }
        next()
    }
}

@MainActor struct BowlComparisonView: View {
    @StateObject private var comparison = BowlComparison()
    @State private var selected = Set(MacBrowser.engines)
    @Environment(\.scenePhase) private var scenePhase
    @State private var installed = Set(MacBrowser.allCases.filter(\.installed))
    private let metricNames = ["FPS", "Late", "Stalls", "Skipped", "p95", "Worst"]

    private func number(_ x: Double) -> String { String(format: "%.2f", x) }

    var body: some View {
        VStack(alignment: .leading, spacing: 16) {
            HStack {
                Text("Origin · 1408 × 881 · 1×").font(.title2.bold())
                Spacer()
                if let active = comparison.running {
                    ProgressView().controlSize(.small)
                    Text(active.name)
                    Button("Stop") { comparison.cancel() }.keyboardShortcut(.cancelAction)
                } else {
                    Button("Copy Results") {
                        let encoder = JSONEncoder()
                        encoder.outputFormatting = [.prettyPrinted, .sortedKeys]
                        if let data = try? encoder.encode(comparison.rows) {
                            NSPasteboard.general.clearContents()
                            NSPasteboard.general.setString(String(decoding: data, as: UTF8.self), forType: .string)
                        }
                    }.disabled(comparison.rows.isEmpty)
                    Button("Run Selected") {
                        comparison.start(MacBrowser.allCases.filter { selected.contains($0) && installed.contains($0) })
                    }.disabled(selected.isDisjoint(with: installed)).keyboardShortcut(.defaultAction)
                }
            }
            HStack(spacing: 20) {
                Toggle("Small windows", isOn: $comparison.windowed)
                Toggle("Disable Chromium Energy Saver in test profiles", isOn: $comparison.test60Hz)
            }.disabled(comparison.running != nil)
            Text(comparison.windowed
                 ? "Keep each window visible for 46 seconds. Background samples are marked."
                 : "Keep each window in front for 46 seconds. Switching away restarts that sample.")
            Grid(alignment: .leading, horizontalSpacing: 15, verticalSpacing: 12) {
                GridRow {
                    Text("Runtime")
                    Text("Renderer")
                    ForEach(metricNames, id: \.self) { Text($0) }
                }.font(.headline)
                Divider()
                ForEach(MacBrowser.allCases) { browser in
                    if browser == .webkitBuild || browser == .chrome { Divider() }
                    let row = comparison.rows.first { $0.browser == browser }
                    GridRow {
                        Toggle(isOn: Binding(get: { selected.contains(browser) }, set: { on in
                            if on { selected.insert(browser) } else { selected.remove(browser) }
                        })) {
                            VStack(alignment: .leading) {
                                Text(browser.name).fixedSize()
                                if installed.contains(browser) {
                                    Text(row?.version ?? browser.version).font(.caption).foregroundStyle(.secondary)
                                }
                            }
                        }.frame(minWidth: 183, alignment: .leading)
                        .disabled(!installed.contains(browser) || comparison.running != nil)
                        if let result = row?.result {
                            VStack(alignment: .leading) {
                                Text(result.renderer)
                                if row?.test60Hz == true { Text("Saver off").font(.caption) }
                                if !result.foreground { Text("Background").font(.caption) }
                            }
                            Text(number(result.total.fps)).bold()
                            Text("\(result.total.late)")
                            Text("\(result.total.stalls)")
                            Text("\(result.total.skipped)")
                            Text(number(result.total.p95))
                            Text(number(result.total.worst))
                        } else if !installed.contains(browser), browser.engine?.bundledApp != nil {
                            Text("Not bundled").foregroundStyle(.secondary).gridCellColumns(7)
                        } else if !installed.contains(browser), let url = browser.download {
                            Link("Get \(browser.name)…", destination: url).gridCellColumns(7)
                        } else {
                            Text(comparison.running == browser ? "Measuring…" : row?.error ?? "—")
                                .foregroundStyle(.secondary).gridCellColumns(7)
                        }
                    }
                }
            }.monospacedDigit()
            Divider()
            Text("Late frames exceed 25 ms. Stalls are the subset at 50 ms or longer. Skipped counts callbacks without a draw. Frame gaps are in milliseconds.")
                .font(.callout).foregroundStyle(.secondary).fixedSize(horizontal: false, vertical: true)
            Spacer(minLength: 0)
        }
        .padding(22).frame(minWidth: 900, minHeight: 585)
        .onAppear { comparison.startProbe() }
        .onChange(of: scenePhase) { _, phase in
            if phase == .active { installed = Set(MacBrowser.allCases.filter(\.installed)) }
        }
        .onDisappear { comparison.cancel() }
    }
}
#endif
