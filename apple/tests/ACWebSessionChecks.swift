import AppKit
import Security
import WebKit

// No network requests or real accounts. Test a page with an AC origin in a
// disposable WebKit stores, including delivery of the storage-change signal.
@available(macOS 26, *)
@MainActor private final class Page: NSObject, WKNavigationDelegate, WKScriptMessageHandler {
    let view: WKWebView
    var messages: [String] = []
    private var loaded: CheckedContinuation<Void, Error>?

    init(_ store: WKWebsiteDataStore) {
        let config = WKWebViewConfiguration()
        config.websiteDataStore = store
        config.userContentController.addUserScript(WKUserScript(source: ACWebSession.changeScript,
            injectionTime: .atDocumentStart, forMainFrameOnly: true))
        view = WKWebView(frame: .zero, configuration: config)
        super.init()
        config.userContentController.add(self, name: "iOSApp")
        view.navigationDelegate = self
    }
    func start(origin: String = "https://aesthetic.computer/") async throws {
        try await withCheckedThrowingContinuation { continuation in
            loaded = continuation
            view.loadHTMLString("<meta http-equiv='Content-Security-Policy' content=\"default-src 'none'\">",
                                baseURL: URL(string: origin))
        }
    }
    func webView(_ webView: WKWebView, didFinish navigation: WKNavigation!) {
        loaded?.resume()
        loaded = nil
    }
    func webView(_ webView: WKWebView, didFailProvisionalNavigation navigation: WKNavigation!, withError error: Error) {
        loaded?.resume(throwing: error)
        loaded = nil
    }
    func userContentController(_ controller: WKUserContentController, didReceive message: WKScriptMessage) {
        messages.append(message.body as? String ?? "unexpected")
    }
    func value(_ key: String) async throws -> String? {
        try await view.callAsyncJavaScript("return localStorage.getItem(key)", arguments: ["key": key],
                                          in: nil, contentWorld: .page) as? String
    }
    func close() {
        view.configuration.userContentController.removeScriptMessageHandler(forName: "iOSApp")
    }
}

@main @MainActor struct ACWebSessionChecks {
    static func main() async throws {
        guard #available(macOS 26, *) else { throw CocoaError(.featureUnsupported) }
        _ = NSApplication.shared
        let id = UUID()
        do {
            try await exercise(legacy: WKWebsiteDataStore(forIdentifier: id))
        } catch {
            try? await WKWebsiteDataStore.remove(forIdentifier: id)
            throw error
        }
        // WebKit releases a closed page's data store on a later run-loop turn.
        for attempt in 0...20 {
            do { try await WKWebsiteDataStore.remove(forIdentifier: id); break }
            catch where attempt < 20 { try await Task.sleep(nanoseconds: 100_000_000) }
        }
        print("WebKit migration, storage signal, relaunch, sign-out, replay and key loss checks passed")
    }

    @available(macOS 26, *)
    static func exercise(legacy: WKWebsiteDataStore) async throws {
        let root = FileManager.default.temporaryDirectory.appendingPathComponent(UUID().uuidString)
        let service = "aesthetic.computer.web.test." + UUID().uuidString
        let query: [String: Any] = [kSecClass as String: kSecClassGenericPassword, kSecAttrService as String: service]
        defer {
            SecItemDelete(query as CFDictionary)
            try? FileManager.default.removeItem(at: root)
        }
        func session() -> ACWebSession { ACWebSession(legacy: legacy, directory: root, service: service) }
        func snapshot() throws -> URL {
            let files = try FileManager.default.contentsOfDirectory(at: root, includingPropertiesForKeys: nil)
            precondition(files.count == 1)
            return files[0]
        }

        let original = Page(legacy)
        defer { original.close() }
        try await original.start()
        _ = try await original.view.evaluateJavaScript("""
            localStorage.setItem('session-aesthetic', 'fake-login');
            localStorage.setItem('draft','synthetic-artwork');
            """)
        let first = session()
        await first.prepare()
        precondition(first.ready && !first.store.isPersistent && first.issue == nil)
        let migrated = Page(first.store)
        defer { migrated.close() }
        try await migrated.start()
        let restored = try await migrated.value("draft")
        let login = try await migrated.value("session-aesthetic")
        let old = try await original.value("session-aesthetic")
        precondition(restored == "synthetic-artwork" && login == "fake-login" && old == nil)
        let previous = try Data(contentsOf: snapshot())
        for text in ["fake-login", "synthetic-artwork"] {
            precondition(previous.range(of: Data(text.utf8)) == nil)
        }
        _ = try await migrated.view.evaluateJavaScript("""
            localStorage.removeItem('session-aesthetic');
            localStorage.setItem('draft','changed-draft');
            sessionStorage.setItem('session-only','never-checkpoint');
            """)
        try await Task.sleep(nanoseconds: 900_000_000)
        precondition(migrated.messages == [#"{"type":"storage:changed"}"#])
        await first.save()
        precondition(first.issue == nil)
        let signedOut = try Data(contentsOf: snapshot())
        precondition(signedOut != previous)
        let second = session()
        await second.prepare()
        precondition(second.ready && second.issue == nil)
        let reopened = Page(second.store)
        defer { reopened.close() }
        try await reopened.start()
        let latest = try await reopened.value("draft")
        let loggedOut = try await reopened.value("session-aesthetic")
        precondition(latest == "changed-draft" && loggedOut == nil)
        let other = Page(second.store)
        defer { other.close() }
        try await other.start(origin: "https://example.invalid/")
        _ = try await other.view.evaluateJavaScript("localStorage.setItem('other', 'value')")
        try await Task.sleep(nanoseconds: 500_000_000)
        precondition(other.messages.isEmpty)

        try previous.write(to: snapshot())
        let rolledBack = session()
        await rolledBack.prepare()
        precondition(!rolledBack.ready && rolledBack.issue != nil)
        await rolledBack.save()
        precondition(try! Data(contentsOf: snapshot()) == previous)
        try signedOut.write(to: snapshot())
        await rolledBack.prepare()
        precondition(rolledBack.ready && rolledBack.issue == nil)
        precondition(SecItemDelete(query as CFDictionary) == errSecSuccess)
        let keyLost = session()
        await keyLost.prepare()
        precondition(!keyLost.ready && keyLost.issue != nil)
        precondition(try! Data(contentsOf: snapshot()) == signedOut)
    }
}
