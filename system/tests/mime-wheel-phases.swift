// Run from the repo root on macOS with: swift system/tests/mime-wheel-phases.swift
import AppKit
import WebKit

let app = NSApplication.shared
app.setActivationPolicy(.accessory)
let window = NSWindow(contentRect: NSRect(x: 20, y: 20, width: 320, height: 280),
                      styleMask: [.borderless], backing: .buffered, defer: false)
let web = WKWebView(frame: NSRect(origin: .zero, size: window.frame.size))
window.contentView = web
window.orderBack(nil)

let module = try String(contentsOfFile: "system/public/aesthetic.computer/lib/mime-wheel.mjs", encoding: .utf8)
let script = module.replacingOccurrences(of: "export function", with: "function")
let html = """
<!doctype html><style>body{overflow:hidden;height:100%}</style><body><canvas></canvas><script>
\(script)
let travel = 0, releases = 0;
mimeWheel(y => travel += y, () => releases++)(true);
requestAnimationFrame(() => requestAnimationFrame(() => webkit.messageHandlers.ready.postMessage(true)));
</script>
"""

// Send AppKit phases directly to the test view. The desktop cursor stays put.
func wheel(_ delta: Int32, phase: Int64) {
    let cg = CGEvent(scrollWheelEvent2Source: nil, units: .pixel, wheelCount: 1,
                     wheel1: delta, wheel2: 0, wheel3: 0)!
    cg.setIntegerValueField(.scrollWheelEventIsContinuous, value: 1)
    cg.setIntegerValueField(.scrollWheelEventPointDeltaAxis1, value: Int64(delta))
    cg.setIntegerValueField(.scrollWheelEventScrollPhase, value: phase)
    cg.location = CGPoint(x: 100, y: 100)
    web.scrollWheel(with: NSEvent(cgEvent: cg)!)
}

class Check: NSObject, WKScriptMessageHandler {
    func userContentController(_ controller: WKUserContentController, didReceive message: WKScriptMessage) {
        wheel(-32, phase: 1)
        wheel(-42, phase: 2)
        DispatchQueue.main.asyncAfter(deadline: .now() + 1.8) {
            web.evaluateJavaScript("[travel, releases]") { result, _ in
                guard result as? [Int] == [74, 0] else {
                    print("Premature release or lost wheel travel: \(String(describing: result))")
                    exit(1)
                }
                wheel(0, phase: 4)
                DispatchQueue.main.asyncAfter(deadline: .now() + 0.5) {
                    web.evaluateJavaScript("[travel, releases]") { result, _ in
                        guard result as? [Int] == [74, 1] else {
                            print("Expected one release on lift: \(String(describing: result))")
                            exit(1)
                        }
                        print("AppKit: 74 px held for 1.8 s; one release on the zero-delta lift.")
                        exit(0)
                    }
                }
            }
        }
    }
}

let check = Check()
web.configuration.userContentController.add(check, name: "ready")
web.loadHTMLString(html, baseURL: nil)
DispatchQueue.main.asyncAfter(deadline: .now() + 15) { print("WebView check timed out"); exit(1) }
app.run()
