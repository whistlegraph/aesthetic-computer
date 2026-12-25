import XCTest

final class TouchProbeUITests: XCTestCase {
    let env = ProcessInfo.processInfo.environment
    override func setUp() { continueAfterFailure = true }

    func shot(_ name: String) {
        let a = XCTAttachment(screenshot: XCUIScreen.main.screenshot())
        a.name = name; a.lifetime = .keepAlways; add(a)
    }

    // Someone may be using the phone: never tap in another app.
    func front(_ app: XCUIApplication) -> Bool {
        if app.state == .runningForeground { return true }
        XCTFail("the app under test is not in front; stopped tapping")
        return false
    }

    // Tap open, tap closed, `rounds` times: the keyboard must follow each one.
    func cycle(_ app: XCUIApplication, _ label: String, rounds: Int = 5) {
        let spot = app.coordinate(withNormalizedOffset: CGVector(dx: 0.3, dy: 0.3))
        let keys = app.keyboards.firstMatch
        shot(label + "-start")
        for i in 0..<(rounds * 2) {
            guard front(app) else { return }
            let open = i % 2 == 0, began = Date()
            spot.tap()
            let tapped = Date().timeIntervalSince(began)
            let ok = open ? keys.waitForExistence(timeout: 2) : keys.waitForNonExistence(timeout: 2)
            print("PROBE \(label) \(open ? "open " : "close") \(ok ? "ok" : "FAILED") tap \(Int(tapped * 1000)) ms, keyboard \(Int(Date().timeIntervalSince(began) * 1000)) ms")
            let log = app.staticTexts["log"]
            if log.exists { print("PROBE page \(log.label)") }
            XCTAssertTrue(ok, "\(label) \(open ? "open" : "close") \(i)")
            if i < 2 { shot("\(label)-\(i)") }
        }
    }

    func testInstalledApp() {
        let app = XCUIApplication(bundleIdentifier: "aesthetic.computer")
        app.launch(); sleep(7)
        cycle(app, "app")
    }

    func testSafari() {
        let safari = XCUIApplication(bundleIdentifier: "com.apple.mobilesafari")
        safari.open(URL(string: "https://aesthetic.computer/prompt")!) // Not the system's open: another app may take the link.
        sleep(8)
        cycle(safari, "safari")
    }

    func testHost() {
        let app = XCUIApplication()
        app.launch(); sleep(7)
        cycle(app, "host")
    }

    // The same page with the prompt's accessibility box no longer clipping the editor.
    func testHostUnclipped() {
        let app = XCUIApplication()
        app.launchEnvironment = ["PROBE_CSS": "#ac-prompt-controls { clip-path: none !important; overflow: visible !important; }"]
        app.launch(); sleep(7)
        cycle(app, "unclipped")
    }

    func testMatrix() {
        let names = ["direct", "visible-up", "visible-up-pd", "visible-touchend-pd", "hidden-textarea", "hidden-input", "boxed-input", "boxed-textarea", "boxed-touchend", "visible-click", "hidden-click"]
        for (i, name) in names.enumerated() {
            // A fresh app each time: one raised keyboard lets later focuses raise it too.
            let app = XCUIApplication()
            app.launchEnvironment = ["PROBE_MATRIX": "1"]
            app.launch(); sleep(1)
            let origin = app.coordinate(withNormalizedOffset: .zero), keys = app.keyboards.firstMatch
            guard front(app) else { return }
            origin.withOffset(CGVector(dx: 60, dy: 142 + i * 46)).tap()
            print("PROBE matrix \(name) keyboard \(keys.waitForExistence(timeout: 1.5) ? "YES" : "no")")
            print("PROBE page \(app.staticTexts["log"].label)")
        }
    }

    // The page's own frame count, with WebKit's 60 limit on and then off.
    func testFrameRate() {
        for unlocked in ["0", "1"] {
            let app = XCUIApplication()
            app.launchEnvironment = ["PROBE_120": unlocked, "PROBE_URL": env["PROBE_URL"] ?? "https://rax.ac/"]
            app.launch(); _ = app.wait(for: .runningForeground, timeout: 5); sleep(9)
            let at = { (x: Double, y: Double) in app.coordinate(withNormalizedOffset: CGVector(dx: x, dy: y)) }
            for i in 0..<9 {
                guard front(app) else { return }
                if i == 0 { at(0.5, 0.5).tap() } // Go in.
                else if i % 2 == 1 { at(0.7, 0.4).press(forDuration: 0.05, thenDragTo: at(0.95, 0.45)) } // Look.
                else { at(0.25, 0.75).press(forDuration: 0.05, thenDragTo: at(0.25, 0.6), withVelocity: .slow, thenHoldForDuration: 1.5) } // Walk.
                print("PROBE rate unlocked=\(unlocked) \(app.staticTexts["log"].label)")
            }
            shot("rate-\(unlocked)")
        }
    }
}
