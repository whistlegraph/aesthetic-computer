import AppKit
import JavaScriptCore
import WebKit

// An optional WebKit build runs in its own AC process. AppKit and the main
// app may already have linked system WebKit, which cannot be swapped in place.
@main @MainActor final class ACWebKit: NSObject, NSApplicationDelegate, NSWindowDelegate {
    private var window: NSWindow?
    private var titleObservation: NSKeyValueObservation?
    private let request: RuntimeRequest

    init(_ request: RuntimeRequest) { self.request = request }

    static func main() {
        let args = CommandLine.arguments
        guard args.count == 2, let url = URL(string: args[1]),
              let request = RuntimeRequest(engine: .webkitBuild, target: url) else { exit(2) }
        // Fail closed if a system framework won dyld resolution. Otherwise
        // the comparison could label a second system WebKit run as nightly.
        guard let frameworks = Bundle.main.privateFrameworksURL?.resolvingSymlinksInPath(),
              [Bundle(for: WKWebView.self), Bundle(for: JSContext.self)].allSatisfy({
                  $0.bundleURL.resolvingSymlinksInPath().path.hasPrefix(frameworks.path + "/")
              }) else { exit(3) }
        let delegate = ACWebKit(request)
        let app = NSApplication.shared
        app.setActivationPolicy(.regular)
        app.delegate = delegate
        withExtendedLifetime(delegate) { app.run() }
    }

    func applicationDidFinishLaunching(_ notification: Notification) {
        let small = request.benchmark && ProcessInfo.processInfo.environment["AC_BOWL_SMALL"] == "1"
        let screen = NSScreen.main?.visibleFrame ?? NSRect(x: 0, y: 0, width: 1408, height: 881)
        let frame = NSRect(x: 0, y: 0, width: min(small ? 480 : 1408, screen.width),
                           height: min(small ? 300 : 881, screen.height - 36))
        let configuration = WKWebViewConfiguration()
        if request.benchmark { configuration.websiteDataStore = .nonPersistent() }
        let web = WKWebView(frame: frame, configuration: configuration)
        let window = NSWindow(contentRect: frame, styleMask: [.titled, .closable, .resizable, .miniaturizable],
                              backing: .buffered, defer: false)
        window.isReleasedWhenClosed = false
        window.delegate = self
        window.contentView = web
        window.title = "Aesthetic.Computer · WebKit Nightly"
        self.window = window
        let bar = NSMenu()
        let menu = NSMenu()
        bar.addItem(NSMenuItem())
        bar.setSubmenu(menu, for: bar.items[0])
        menu.addItem(withTitle: "Reload", action: #selector(WKWebView.reload(_:)), keyEquivalent: "r").target = web
        menu.addItem(withTitle: "Close", action: #selector(NSWindow.performClose(_:)), keyEquivalent: "w")
        menu.addItem(withTitle: "Quit AC WebKit", action: #selector(NSApplication.terminate(_:)), keyEquivalent: "q")
        NSApp.mainMenu = bar
        if request.benchmark {
            titleObservation = web.observe(\.title) { web, _ in
                if web.title == "AC · Bowl complete" {
                    DispatchQueue.main.async { NSApp.terminate(nil) }
                }
            }
        }
        if small {
            window.setFrameTopLeftPoint(NSPoint(x: screen.maxX - frame.width, y: screen.maxY))
            window.orderFront(nil)
        } else {
            window.center()
            NSApp.activate(ignoringOtherApps: true)
            window.makeKeyAndOrderFront(nil)
        }
        window.makeFirstResponder(web)
        web.load(URLRequest(url: request.target))
    }

    func windowWillClose(_ notification: Notification) { NSApp.terminate(nil) }
}
