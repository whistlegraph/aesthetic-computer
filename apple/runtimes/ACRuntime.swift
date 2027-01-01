import AppKit
import Security

// Developer build only. The launcher never gets account tokens, native
// scripting privileges, arbitrary executable paths or browser flags.
@main @MainActor final class ACRuntime: NSObject, NSApplicationDelegate {
    private var child: Process?
    private var current: RuntimeRequest?
    private var pending: RuntimeRequest?
    private var status: NSStatusItem?
    private var received = false
    private var lifetime: URLSessionDataTask?
    private var host: URL {
        Bundle.main.bundleURL.deletingLastPathComponent().deletingLastPathComponent().deletingLastPathComponent()
    }

    static func main() {
        let delegate = ACRuntime()
        let application = NSApplication.shared
        application.delegate = delegate
        application.setActivationPolicy(.accessory)
        withExtendedLifetime(delegate) { application.run() }
    }

    func applicationDidFinishLaunching(_ notification: Notification) {
        DispatchQueue.main.asyncAfter(deadline: .now() + 4) { [weak self] in
            if self?.received == false { NSApp.terminate(nil) }
        }
    }

    func application(_ application: NSApplication, open urls: [URL]) {
        guard urls.count == 1, let request = RuntimeRequest(url: urls[0]) else { return }
        received = true
        select(request)
    }

    // Only manage processes we started. Never close an ordinary browser
    // window or reuse a personal browser profile.
    private func select(_ request: RuntimeRequest) {
        if let child {
            if current?.engine == request.engine && current?.target == request.target, child.isRunning {
                NSRunningApplication(processIdentifier: child.processIdentifier)?.activate()
                return
            }
            pending = request
            closeRuntime()
            return
        }
        do { try run(request) }
        catch {
            let alert = NSAlert(error: error)
            alert.messageText = "AC could not start the runtime"
            alert.runModal()
            NSApp.terminate(nil)
        }
    }

    private func closeRuntime() {
        guard let child, child.isRunning else { return }
        if current?.benchmark == true {
            DispatchQueue.main.asyncAfter(deadline: .now() + 3) { [weak self, weak child] in
                if let child, self?.child === child, child.isRunning { child.terminate() }
            }
        }
        if let app = NSRunningApplication(processIdentifier: child.processIdentifier), app.terminate() { return }
        child.terminate()
    }

    private func applicationURL(_ engine: RuntimeRequest.Engine) -> URL? {
        if let name = engine.bundledApp {
            let app = Bundle.main.bundleURL.appendingPathComponent("Contents/Helpers/" + name)
            return FileManager.default.fileExists(atPath: app.path) ? app : nil
        }
        return NSWorkspace.shared.urlForApplication(withBundleIdentifier: engine.identifier)
    }

    private func executable(_ engine: RuntimeRequest.Engine) throws -> URL {
        let team: String
        if engine.bundledApp != nil {
            // Nested helpers are sealed as part of this signed app.
            team = Bundle.main.infoDictionary?["ACSigningTeam"] as? String ?? ""
        } else {
            team = engine.gecko ? "43AQ936H96" : "EQHXZ8M8AV"
        }
        let rule = "anchor apple generic and identifier \"\(engine.identifier)\" and certificate leaf[subject.OU] = \"\(team)\""
        var code: SecStaticCode?
        var requirement: SecRequirement?
        guard !team.isEmpty, let app = applicationURL(engine),
              let executable = Bundle(url: app)?.executableURL,
              SecStaticCodeCreateWithPath(app as CFURL, [], &code) == errSecSuccess, let code,
              SecRequirementCreateWithString(rule as CFString, [], &requirement) == errSecSuccess, let requirement,
              SecStaticCodeCheckValidity(code, [], requirement) == errSecSuccess else {
            throw NSError(domain: "AC Runtime", code: 1, userInfo: [NSLocalizedDescriptionKey:
                "A signed \(engine.label) installation is required."])
        }
        return executable
    }

    private func run(_ request: RuntimeRequest) throws {
        let process = Process()
        process.executableURL = try executable(request.engine)
        let files = FileManager.default
        let support = try files.url(for: .applicationSupportDirectory, in: .userDomainMask, appropriateFor: nil, create: true)
        let root = support.appendingPathComponent("Aesthetic Computer/Runtimes", isDirectory: true)
        let profile = root.appendingPathComponent(request.profile, isDirectory: true)
        try files.createDirectory(at: profile, withIntermediateDirectories: true, attributes: [.posixPermissions: 0o700])
        if request.test60Hz {
            // An opt-in test profile only. Never edit an existing profile or
            // the operating system's power settings. Chromium state 0 is off.
            let file = profile.appendingPathComponent("Local State")
            if !files.fileExists(atPath: file.path) {
                let prefs = ["performance_tuning": ["battery_saver_mode": ["state": 0]]]
                try JSONSerialization.data(withJSONObject: prefs).write(to: file, options: .withoutOverwriting)
            }
        }
        if request.engine.bundledApp != nil {
            process.arguments = [request.target.absoluteString] + (request.test60Hz ? ["--ac-test-60hz"] : [])
            if request.windowed {
                var env = ProcessInfo.processInfo.environment
                env["AC_BOWL_SMALL"] = "1"
                process.environment = env
            }
        } else if request.engine.gecko {
            guard let config = Bundle.main.url(forResource: "application", withExtension: "ini", subdirectory: "Gecko")
            else { throw CocoaError(.fileNoSuchFile) }
            // XRE requires -app to be the very first argument.
            process.arguments = ["-app", config.path, "-no-remote", "-profile", profile.path]
            var env = ProcessInfo.processInfo.environment
            env["AC_GECKO_PAGE"] = request.target.absoluteString
            env["AC_GECKO_NIGHTLY"] = request.engine == .nightly ? "1" : "0"
            env["AC_BOWL_SMALL"] = request.windowed ? "1" : "0"
            process.environment = env
        } else {
            // A test of an exact Google build needs its own installed binary.
            process.arguments = ["--user-data-dir=" + profile.path, "--no-first-run", "--no-default-browser-check",
                                 "--app=" + request.target.absoluteString,
                                 request.windowed ? "--window-size=480,330" : "--window-size=1408,881"]
        }
        process.standardInput = FileHandle.nullDevice
        process.standardOutput = FileHandle.nullDevice
        process.standardError = FileHandle.nullDevice
        process.terminationHandler = { [weak self] child in
            DispatchQueue.main.async {
                guard let self, self.child === child else { return }
                self.child = nil
                self.lifetime?.cancel()
                self.lifetime = nil
                self.current = nil
                if let next = self.pending {
                    self.pending = nil
                    self.select(next)
                } else { NSApp.terminate(nil) }
            }
        }
        try process.run()
        child = process
        current = request
        if request.engine.gecko && !request.windowed {
            // The custom Gecko shell doesn't use Firefox's browser startup
            // code, so it can leave AC in front on a cold profile.
            Task { [weak self, weak process] in
                for _ in 0..<100 {
                    guard let self, let process, self.child === process, process.isRunning else { return }
                    if let app = NSRunningApplication(processIdentifier: process.processIdentifier),
                       app.isFinishedLaunching {
                        if !app.isActive { app.activate(options: [.activateAllWindows]) }
                        return
                    }
                    try? await Task.sleep(for: .milliseconds(200))
                }
            }
        }
        if request.benchmark {
            var link = URLRequest(url: request.target.appendingPathComponent("lifetime"),
                                  cachePolicy: .reloadIgnoringLocalCacheData, timeoutInterval: 155)
            if let app = applicationURL(request.engine), let bundle = Bundle(url: app),
               let version = bundle.infoDictionary?["CFBundleShortVersionString"] as? String {
                link.setValue(version, forHTTPHeaderField: "X-AC-Version")
            }
            let task = URLSession.shared.dataTask(with: link) { [weak self, weak process] _, _, _ in
                DispatchQueue.main.asyncAfter(deadline: .now() + 0.5) {
                    guard let self, let process, self.child === process else { return }
                    self.closeRuntime()
                }
            }
            lifetime = task
            task.resume()
        }
        menu(request)
    }

    // This remains available while the separate engine has keyboard focus.
    private func menu(_ request: RuntimeRequest) {
        let item = status ?? NSStatusBar.system.statusItem(withLength: NSStatusItem.variableLength)
        status = item
        item.button?.title = "AC · " + request.engine.label
        let menu = NSMenu()
        if !request.benchmark {
            for engine in RuntimeRequest.Engine.allCases where applicationURL(engine) != nil {
                let action = menu.addItem(withTitle: engine.label, action: #selector(change(_:)), keyEquivalent: "")
                action.target = self
                action.representedObject = engine.rawValue
                action.state = engine == request.engine ? .on : .off
            }
            menu.addItem(.separator())
        }
        let back = menu.addItem(withTitle: "Return to AC WebKit", action: #selector(returnToHost), keyEquivalent: "")
        back.target = self
        item.menu = menu
    }

    @objc private func change(_ source: NSMenuItem) {
        guard let current, let name = source.representedObject as? String,
              let engine = RuntimeRequest.Engine(rawValue: name),
              let request = RuntimeRequest(engine: engine, target: current.target) else { return }
        select(request)
    }

    @objc private func returnToHost() {
        pending = nil
        NSWorkspace.shared.openApplication(at: host, configuration: .init())
        closeRuntime()
    }
}
