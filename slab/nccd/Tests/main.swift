// Built instead of Launch/main.swift by Tests/run.sh.
import AppKit
import CryptoKit
import WebKit

func check(_ ok: Bool, _ message: String, line: Int = #line) {
    guard !ok else { return }
    FileHandle.standardError.write(Data("FAIL line \(line): \(message)\n".utf8))
    exit(1)
}

final class FakeService: URLProtocol {
    static var posts = [String]()
    static var free = 4500, paid = 360, status = 200
    static var hold = false

    override class func canInit(with request: URLRequest) -> Bool { true }
    override class func canonicalRequest(for request: URLRequest) -> URLRequest { request }
    override func startLoading() {
        let url = request.url!
        check(url.host == "aesthetic.computer" && url.scheme == "https", "unexpected host")
        check(request.value(forHTTPHeaderField: "Authorization") == "Bearer example", "wrong session")
        check(request.value(forHTTPHeaderField: "Cookie") == nil, "unexpected cookie")
        var code = Self.status
        var data: String
        if url.path == "/api/aesel-credits" {
            check(request.httpMethod == "GET" && url.query == nil, "allowance lookup leaked data")
            data = """
            {"handle":"@sample","remaining":\(Self.free),"limit":5000,"purchased":\(Self.paid),
             "resetsAt":"2027-01-01T00:00:00.000Z","curation":{"default":"provider/example"}}
            """
        } else {
            check(url.path == "/api/aesel-inference" && request.httpMethod == "POST", "unexpected request")
            var body = request.httpBody ?? Data()
            if let s = request.httpBodyStream {
                s.open()
                var buf = [UInt8](repeating: 0, count: 4096)
                while true {
                    let n = s.read(&buf, maxLength: buf.count)
                    if n <= 0 { break }
                    body.append(contentsOf: buf.prefix(n))
                }
                s.close()
            }
            Self.posts.append(String(decoding: body, as: UTF8.self))
            if Self.hold { return }
            if Self.free <= 0 { code = 402 }
            else { Self.free -= 8 }
            data = """
            event: content_block_delta
            data: {"type":"content_block_delta","delta":{"type":"text_delta","text":"The print workshop moved to Saturday [1]. "}}

            data: {"type":"content_block_delta","delta":{"type":"text_delta","text":"The radio team is testing the new antenna [2]."}}

            data: {"type":"message_stop"}

            data: {"type":"braincells","charged":8}

            """
        }
        let response = HTTPURLResponse(url: url, statusCode: code, httpVersion: "HTTP/1.1",
            headerFields: ["Content-Type": request.httpMethod == "GET" ? "application/json" : "text/event-stream"])!
        client?.urlProtocol(self, didReceive: response, cacheStoragePolicy: .notAllowed)
        client?.urlProtocol(self, didLoad: Data(data.utf8))
        client?.urlProtocolDidFinishLoading(self)
    }
    override func stopLoading() {}
}

@MainActor
func eventually(_ message: String, _ success: () -> Bool) async {
    for _ in 0..<180 {
        if success() { return }
        try? await Task.sleep(nanoseconds: 30_000_000)
    }
    check(false, message)
}

func fixture(_ group: String, _ messages: [Msg]) throws -> CircleLog {
    let hash = SHA256.hash(data: Data(group.utf8)).prefix(8).map { String(format: "%02x", $0) }.joined()
    let json = try messages.map { String(decoding: try JSONEncoder().encode($0), as: UTF8.self) }.joined(separator: "\n")
    try json.write(to: Paths.log.appendingPathComponent(hash + ".jsonl"), atomically: true, encoding: .utf8)
    return CircleLog(groupId: group, readOnly: true)
}

@MainActor
func runTests(_ app: App) async throws {
    check(Paths.id.hasPrefix("computer.aesthetic.nccd.test-") && App.snapshotRun, "must use isolated bundle")
    await eventually("fake Signal did not answer") { app.signalReady && app.circles.count == 2 }
    guard let menu = app.circleMenu(0)?.items.first(where: { $0.title.contains("Import History") }) else {
        return check(false, "no history menu")
    }
    app.askImportHistory(menu)
    await eventually("no import confirmation") { app.window.attachedSheet != nil }
    app.window.endSheet(app.window.attachedSheet!, returnCode: .alertSecondButtonReturn)
    await eventually("import cancellation") { app.window.attachedSheet == nil }
    check(!FileManager.default.fileExists(atPath: Paths.root.appendingPathComponent("unexpected-import").path), "automatic import")
    let main = app.main, bar = main.query
    func ledger(_ view: NSView) -> NSTextView? {
        guard !view.isHidden else { return nil }
        if let v = view as? NSTextView, v.delegate === main { return v }
        return view.subviews.lazy.compactMap(ledger).first
    }
    func click(_ action: String) {
        guard let view = ledger(main), let store = view.textStorage else { return check(false, "missing text view") }
        var match: (URL, Int)?
        store.enumerateAttribute(.link, in: NSRange(location: 0, length: store.length)) { item, range, stop in
            if let url = item as? URL, url.absoluteString == "ncc://ask/" + action {
                match = (url, range.location)
                stop.pointee = true
            }
        }
        guard let (url, i) = match else { return check(false, "missing action " + action) }
        check(main.textView(view, clickedOnLink: url, at: i), "action was not handled")
    }
    let now = Int64(Date().timeIntervalSince1970 * 1000)
    var msg = Msg(ts: now - 3000000, author: "sample-author", name: "Example", body: "Print workshop moved to Saturday.")
    msg.quote = "private quote"
    msg.files = ["/private/file"]
    msg.previews = [Preview(url: "https://example.test/private")]
    let omitted = Msg(ts: now - 1100000, author: "sample-author", body: "Remove this post.")
    let gone = Msg(ts: now - 3000, author: "another-author", body: "Timer on", expires: now + 900000)
    let old = Msg(ts: now - 86500000, author: "sample-author", body: "Outside the window")
    let radio = Msg(ts: now - 90000, author: "another-author", name: "DJ", body: "Testing the new antenna today.")
    app.circles[0].log = try fixture("sample-art", [msg, omitted, gone, old])
    app.circles[1].log = try fixture("sample-radio", [radio])
    let network = URLSessionConfiguration.ephemeral
    network.protocolClasses = [FakeService.self]
    app.ask.client.transport = URLSession(configuration: network)
    func tap(_ path: String) { app.askAction(URL(string: "ncc://ask/" + path)!) }
    func screenshot(_ name: String) async throws {
        guard let dir = ProcessInfo.processInfo.environment["NCC_TEST_PNGS"] else { return }
        try await Task.sleep(nanoseconds: 120_000_000)
        let v = app.window.contentView!
        v.layoutSubtreeIfNeeded()
        v.displayIfNeeded()
        let rep = v.bitmapImageRepForCachingDisplay(in: v.bounds)!
        v.cacheDisplay(in: v.bounds, to: rep)
        try rep.representation(using: .png, properties: [:])!.write(to: URL(fileURLWithPath: dir).appendingPathComponent(name + ".png"))
    }
    Theme.apply("light")
    check(!bar.asking && !bar.isHidden, "Search is the default")
    bar.focus()
    guard let editor = bar.input.currentEditor() as? NSTextView else { return check(false, "input focus") }
    editor.insertText("print", replacementRange: NSRange(location: 0, length: 0))
    check(app.currentTab == -3 && !bar.asking, "live search")
    try await screenshot("search")
    bar.subviews.compactMap { $0 as? NSButton }.first { $0.title == "Ask" }?.performClick(nil)
    check(bar.draft.isEmpty && bar.asking, "no search text in Ask")
    try await screenshot("connect")
    click("signal")
    await eventually("MCP status") { app.ask.work == nil }
    check(app.ask.mcpNote.contains("confirmed"), "bundled MCP status did not match the signed reader")
    check(app.ask.local && app.ask.review == nil && FakeService.posts.isEmpty, "local Signal check")
    check(app.signalHealth().contains("2 linked chats"), "local coverage")
    check(app.signalHealth(now: Date().addingTimeInterval(172800)).contains("over a day old"), "stale local coverage")
    try await screenshot("signal")
    tap("clear")
    app.ask.login = ACSession(refresh: "", access: "example", role: .ask)
    app.refreshAllowance()
    await eventually("balance") { app.ask.balanceTask == nil }
    check(app.ask.allowance?.remaining == 4500 && app.ask.allowance?.purchased == 360, "free and paid balance")
    try await screenshot("ask")
    click("recent")
    await eventually("MCP new") { app.ask.work == nil }
    check(app.ask.mcpNote.contains("via nccd-mcp"), "recent did not use bundled MCP")
    check(app.ask.review?.sources.count == 3, "time window and timers")
    bar.selectAsk(false)
    check(bar.draft == "print", "Search draft not restored")
    app.markRead()
    check(UserDefaults.standard.object(forKey: app.readKey(app.circles[0])) == nil, "search marked old tab read")
    bar.selectAsk(true)
    check(bar.draft == "What did I miss?", "Ask draft not restored")
    click("remove/1")
    bar.enter()
    check(app.ask.review?.sources.count == 2 && FakeService.posts.isEmpty, "Return resubmitted or re-added a removed excerpt")
    try await screenshot("review")
    click("send")
    tap("send")
    await eventually("no answer") { app.ask.work == nil && app.ask.balanceTask == nil }
    check(app.ask.charged == 8 && app.ask.allowance?.remaining == 4492, "charge and refresh")
    check(app.ask.answer.contains("[2]") && FakeService.posts.count == 1, "exactly one inference")
    let post = FakeService.posts[0]
    for forbidden in ["Timer on", "Remove this post", "Outside the window", "sample-art", "sample-author", "private", "print\""] {
        check(!post.contains(forbidden), "sent unapproved content: \(forbidden)")
    }
    check(post.contains("new antenna") && post.contains("Print workshop"), "missing approved text")
    try await screenshot("answer")
    click("source/0")
    check(app.currentTab == 0, "source did not open the chat")
    app.go(-3)
    check(app.ask.answer.contains("Saturday"), "answer lost on navigation")
    try await screenshot("return")
    tap("clear")
    app.go(0)
    bar.selectAsk(true)
    check(bar.scope == .chat("sample-art"), "select active circle")
    bar.draft = "Which workshop?"
    bar.enter()
    check(app.ask.review?.sources.count == 3, "one chat for seven days")
    app.circles[0].log = try fixture("sample-art", [gone])
    app.redraw("sample-art")
    check(app.ask.review == nil && app.ask.note.contains("removed"), "deleted source retained")
    tap("projects")
    await eventually("Code fallback") { app.ask.work == nil }
    check(app.ask.review?.notes.contains { $0.contains("Code") } == true, "disclose missing Code")
    app.main.tabsOnTop = false
    try await screenshot("side")
    Theme.apply("dark")
    app.window.setContentSize(NSSize(width: 355, height: 448))
    app.window.setFrameOrigin(NSPoint(x: -30000, y: -30000))
    try await screenshot("narrow")
    app.main.tabsOnTop = true
    try await screenshot("narrow-top")
    check(bar.input.frame.width > 280 && bar.input.frame.maxY < bar.source.frame.minY, "narrow input overlaps sources")
    app.window.setContentSize(NSSize(width: 300, height: 220))
    app.window.setFrameOrigin(NSPoint(x: -30000, y: -30000))
    try await screenshot("minimum")
    check(bar.input.frame.minX >= 0 && bar.submit.frame.maxX <= bar.bounds.width, "minimum width")
    app.circles[0].log = try fixture("sample-art", [old])
    app.circles[1].log = try fixture("sample-radio", [])
    tap("recent")
    await eventually("old chats") { app.ask.work == nil }
    check(app.ask.review?.ready == false, "old messages silently included")
    click("latest")
    check(app.ask.review?.sources.first?.text == "Outside the window", "explicit older history")
    tap("clear")
    bar.source.selectItem(at: 1)
    bar.changeScope()
    check(bar.scope == .recent && app.ask.review == nil, "source selector")
    bar.source.selectItem(at: 0)
    bar.changeScope()
    bar.draft = "A general question"
    bar.enter()
    check(try app.ask.review?.prompt() == "A general question", "plain question gained context")
    FakeService.free = 0
    tap("send")
    await eventually("preflight") { app.ask.work == nil }
    check(FakeService.posts.count == 1 && app.ask.note.contains("changed"), "silently switched to purchases")
    tap("send")
    await eventually("402") { app.ask.work == nil && app.ask.balanceTask == nil }
    check(FakeService.posts.count == 2 && app.ask.note.contains("Not enough"), "paid rejection")
    FakeService.paid = 0
    app.refreshAllowance()
    await eventually("empty balance") { app.ask.balanceTask == nil }
    tap("send")
    check(FakeService.posts.count == 2 && app.ask.work == nil, "zero balance still allowed")
    FakeService.free = 30
    app.refreshAllowance()
    await eventually("refresh") { app.ask.balanceTask == nil }
    FakeService.hold = true
    tap("send")
    await eventually("send not started") { FakeService.posts.count == 3 }
    bar.selectAsk(false)
    check(bar.draft == "print" && bar.input.isEditable, "search disabled during inference")
    bar.selectAsk(true)
    bar.enter()
    await eventually("stop") { app.ask.work == nil && app.ask.balanceTask == nil }
    check(app.ask.note.contains("Stopped") && !bar.busy, "cancellation")
    FakeService.status = 401
    app.refreshAllowance()
    await eventually("expired") { app.ask.login == nil && app.ask.balanceTask == nil }
    check(app.ask.allowance == nil && app.ask.accountNote.contains("expired"), "expired sign-in")
    check(ACLogin.resume(.gate) != nil && ACLogin.resume(.ask) == nil, "Ask borrowed the gate identity")
    let d: App.Doc = ("doc-id", "Screen printing", "Paper\n\nPrepare a screen.", nil)
    let review = AskReview.local(question: "screen", scope: .wiki(d.id), circles: app.circles, page: d)
    check(review.sources.count == 2 && review.sources.first?.text == "Prepare a screen.", "wiki ranking")
    let config = WKWebViewConfiguration()
    config.websiteDataStore = .nonPersistent()
    let fakeForge = """
    globalThis.fetch = async (path, options) => {
      if (path !== '/api/v1/repos/search?sort=updated&order=desc&limit=5' ||
          options.credentials !== 'same-origin' || options.redirect !== 'error') throw Error('request');
      return {ok: true, json: async () => ({data: [
        {full_name:'sample/antenna',description:'Antenna notes',updated_at:'2026-12-01T20:30:00Z'},
        {full_name:'../unexpected',description:'Skip me'}
      ]})};
    };
    """
    config.userContentController.addUserScript(WKUserScript(source: fakeForge, injectionTime: .atDocumentStart,
        forMainFrameOnly: true, in: .defaultClient))
    let web = WKWebView(frame: .zero, configuration: config)
    let base = "https://forge.example.test"
    web.loadHTMLString("<p>Offline test</p>", baseURL: URL(string: base))
    await eventually("offline Code page") { !web.isLoading && web.url?.host == "forge.example.test" }
    var repositories = AskReview(question: "What changed?", scope: .code)
    await repositories.addRepositories(from: web, base: base)
    check(repositories.sources.count == 1 && repositories.sources[0].text.contains("Antenna notes"), "Code lookup")
    var other = AskReview(question: "Wrong origin", scope: .code)
    await other.addRepositories(from: web, base: "https://other.example.test")
    check(other.sources.isEmpty && !other.notes.isEmpty, "cross-origin Code lookup")
    check((try? AeselClient.body(AskReview(question: "x", scope: .recent), model: nil)) == nil, "no source fallback")
    var stream = AeselStream()
    try stream.consume(#"data: {"type":"content_block_delta","delta":{"type":"thinking_delta","text":"private"}}"#)
    try stream.consume(#"data: {"type":"content_block_delta","delta":{"type":"text_delta","text":"Sample"}}"#)
    check(stream.answer == "Sample" && (try? stream.finish()) == nil, "partial answer reported as complete")
    try stream.consume(#"data: {"type":"message_delta","delta":{"stop_reason":"max_tokens"}}"#)
    try stream.consume(#"data: {"type":"message_stop"}"#)
    check(try stream.finish().contains("cut short"), "missing truncation notice")
    do {
        try stream.consume(#"data: {"type":"error","error":{"message":"private question"}}"#)
        check(false, "ignored stream error")
    } catch let e as AeselError { check(!e.message.contains("private question"), "provider echoed question") }
    print("PASS · Search / Ask · Signal · sources · consent · streaming · allowance · cancellation · sign-in errors")
    try Data().write(to: Paths.root.appendingPathComponent("passed"))
}

if NCCdMCP.handleCommand(Array(CommandLine.arguments.dropFirst())) { exit(0) }

DispatchQueue.main.asyncAfter(deadline: .now() + 0.4) {
    Task { @MainActor in
        do { try await runTests(live!) }
        catch { check(false, String(describing: error)) }
        NSApp.terminate(nil)
    }
}
nccdRun()
