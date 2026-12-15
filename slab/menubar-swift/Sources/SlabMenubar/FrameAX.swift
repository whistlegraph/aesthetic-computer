import AppKit
import ApplicationServices
import Foundation

/// Element-addressed native input through the Accessibility API.
///
/// A request names an app (or the frontmost one) and a strict locator: role
/// plus exact name. Actions run as AX calls inside that app: the pointer never
/// moves, nothing is clicked by position, and the app does not have to be in
/// front. Each action re-resolves its locator, so a stale reference cannot
/// act on a different control. Secure text fields are never read or written.
struct FrameAXRequest: Decodable {
    var op: String                 // "list" | "act"
    var app: String?               // bundle id or app name; default frontmost
    var scope: String?             // "windows" (default) | "focused" | "menu"
    var role: String?
    var name: String?
    var index: Int?                // 1-based among exact matches
    var query: String?             // list: case-insensitive name substring
    var limit: Int?
    var action: String?
    var value: String?
    var expect: Expect?

    struct Expect: Decodable {
        var attribute: String
        var equals: String
        var timeoutMs: Double?
    }
}

enum FrameAX {
    static let capability = "ax-act-v1"
    static let actions: Set<String> = ["press", "focus", "set", "insert", "confirm", "increment",
                                       "decrement", "showmenu", "cancel", "raise", "pick"]
    static let listRoles: Set<String> = ["AXButton", "AXMenuItem", "AXMenuBarItem", "AXTextField",
        "AXTextArea", "AXSearchField", "AXCheckBox", "AXRadioButton", "AXLink", "AXPopUpButton",
        "AXMenuButton", "AXSlider", "AXComboBox", "AXToggle", "AXTab", "AXRow", "AXCell",
        "AXDisclosureTriangle", "AXIncrementor", "AXStepper", "AXSwitch", "AXSegment",
        "AXStaticText", "AXHeading", "AXImage"]
    static let attrs = ["AXRole", "AXSubrole", "AXChildren", "AXTitle", "AXDescription",
                        "AXIdentifier", "AXPlaceholderValue", "AXValue", "AXEnabled",
                        "AXFocused", "AXPosition", "AXSize"]
    static let maxNodes = 6000
    static let maxDepth = 48

    struct Node {
        let element: AXUIElement
        let role: String
        let subrole: String
        let name: String
        let names: [String]
        let value: Any?
        let enabled: Bool
        let focused: Bool
        let frame: CGRect?
        var secure: Bool { subrole == "AXSecureTextField" || role == "AXSecureTextField" }
    }

    static func handle(_ request: FrameAXRequest) -> [String: Any] {
        let started = DispatchTime.now().uptimeNanoseconds
        func ms() -> Double { Double(DispatchTime.now().uptimeNanoseconds - started) / 1e6 }
        guard AXIsProcessTrusted() else { return ["error": "Accessibility not granted to SlabMenubar; no action sent"] }
        guard let app = resolveApp(request.app) else {
            return ["error": "App \(request.app ?? "(frontmost)") is not running; no action sent"]
        }
        if app.processIdentifier == ProcessInfo.processInfo.processIdentifier {
            return ["error": "Frame does not act on SlabMenubar itself"]
        }
        let root = AXUIElementCreateApplication(app.processIdentifier)
        AXUIElementSetMessagingTimeout(root, 0.5)
        let scope = request.scope ?? "windows"
        guard ["windows", "focused", "menu"].contains(scope) else { return ["error": "scope must be windows, focused or menu"] }
        var visited = 0
        let nodes = collect(root: root, scope: scope, visited: &visited)
        let appInfo: [String: Any] = ["name": app.localizedName ?? "?", "bundle": app.bundleIdentifier ?? "",
                                      "pid": app.processIdentifier, "frontmost": app.isActive]
        switch request.op {
        case "list":
            let limit = min(max(request.limit ?? 150, 1), 500)
            let q = request.query?.lowercased()
            var listed: [[String: Any]] = []
            var cut = false
            for node in nodes {
                if let role = request.role, node.role != role { continue }
                if request.role == nil, !listRoles.contains(node.role) { continue }
                if let q, !node.names.contains(where: { $0.lowercased().contains(q) }) { continue }
                if node.name.isEmpty && node.role != "AXTextField" && node.role != "AXTextArea" { continue }
                if listed.count >= limit { cut = true; break }
                listed.append(describe(node))
            }
            return ["ax": ["op": "list", "app": appInfo, "scope": scope, "elements": listed,
                           "truncated": cut, "visited": visited, "ms": ms()],
                    "nativeCapabilities": [capability]]
        case "act":
            guard let action = request.action, actions.contains(action) else {
                return ["error": "Unknown AX action; no action sent"]
            }
            guard let role = request.role, let name = request.name else {
                return ["error": "act needs role and exact name; list elements first"]
            }
            let matches = nodes.filter { $0.role == role && $0.names.contains(name) }
            if matches.isEmpty {
                return ["error": "No \(role) named \"\(name)\" in \(app.localizedName ?? "app") (\(scope)); no action sent"]
            }
            let target: Node
            if let index = request.index {
                guard index >= 1, index <= matches.count else {
                    return ["error": "index \(index) out of range: \(matches.count) matches; no action sent"]
                }
                target = matches[index - 1]
            } else if matches.count == 1 {
                target = matches[0]
            } else {
                let list = matches.prefix(8).enumerated().map { i, m -> String in
                    let at = m.frame.map { " at \(Int($0.midX)),\(Int($0.midY))" } ?? ""
                    let parent = m.names.dropFirst().first.map { " (\($0.prefix(40)))" } ?? ""
                    return "\(i + 1): \(m.role) \"\(m.name.prefix(60))\"\(parent)\(at)"
                }.joined(separator: "; ")
                return ["error": "\(matches.count) matches for \(role) \"\(name)\"; pass index (1-based). No action sent. \(list)"]
            }
            if target.secure { return ["error": "Secure text fields stay manual; no action sent"] }
            if !target.enabled { return ["error": "\(role) \"\(name)\" is disabled; no action sent"] }
            let before = stringValue(target.element, request.expect?.attribute ?? "AXValue")
            let lookupMs = ms()
            let (ok, via, detail) = perform(action, on: target, value: request.value)
            let actMs = ms() - lookupMs
            var receipt: [String: Any] = ["op": "act", "app": appInfo, "action": action, "via": via,
                "performed": ok, "element": describe(target), "lookupMs": lookupMs, "actMs": actMs,
                "visited": visited]
            if let detail { receipt["detail"] = detail }
            if let before, request.expect != nil { receipt["before"] = before }
            guard ok else {
                return ["error": "AX \(action) failed (\(detail ?? via)); the app may need a pixel click instead",
                        "ax": receipt]
            }
            if let expect = request.expect {
                let timeout = min(max(expect.timeoutMs ?? 500, 0), 5000)
                let t0 = DispatchTime.now().uptimeNanoseconds
                var observed: String?
                var verified = false
                repeat {
                    observed = stringValue(target.element, expect.attribute)
                    if observed == expect.equals { verified = true; break }
                    if Double(DispatchTime.now().uptimeNanoseconds - t0) / 1e6 >= timeout { break }
                    Thread.sleep(forTimeInterval: 0.005)
                } while true
                receipt["verification"] = ["ok": verified, "attribute": expect.attribute, "expected": expect.equals,
                    "observed": observed ?? "", "ms": Double(DispatchTime.now().uptimeNanoseconds - t0) / 1e6]
            } else if ["set", "insert"].contains(action) {
                receipt["after"] = target.secure ? "" : String((stringValue(target.element, "AXValue") ?? "").prefix(200))
            }
            receipt["ms"] = ms()
            return ["ax": receipt, "nativeCapabilities": [capability]]
        default:
            return ["error": "op must be list or act"]
        }
    }

    static func resolveApp(_ name: String?) -> NSRunningApplication? {
        guard let name, !name.isEmpty else { return NSWorkspace.shared.frontmostApplication }
        let apps = NSWorkspace.shared.runningApplications
        if let a = apps.first(where: { $0.bundleIdentifier == name }) { return a }
        let lower = name.lowercased()
        return apps.first { $0.activationPolicy == .regular && $0.localizedName?.lowercased() == lower }
            ?? apps.first { $0.localizedName?.lowercased() == lower }
    }

    static func element(_ app: AXUIElement, _ attr: String) -> AXUIElement? {
        var raw: CFTypeRef?
        guard AXUIElementCopyAttributeValue(app, attr as CFString, &raw) == .success, let raw,
              CFGetTypeID(raw) == AXUIElementGetTypeID() else { return nil }
        return (raw as! AXUIElement)
    }

    static func collect(root: AXUIElement, scope: String, visited: inout Int) -> [Node] {
        var starts: [AXUIElement] = []
        switch scope {
        case "menu":
            if let bar = element(root, "AXMenuBar") { starts = [bar] }
        case "focused":
            if let w = element(root, "AXFocusedWindow") ?? element(root, "AXMainWindow") { starts = [w] }
        default:
            var raw: CFTypeRef?
            if AXUIElementCopyAttributeValue(root, kAXWindowsAttribute as CFString, &raw) == .success,
               let windows = raw as? [AXUIElement] { starts = windows }
        }
        var out: [Node] = []
        var count = 0
        func walk(_ el: AXUIElement, _ depth: Int) {
            guard count < maxNodes, depth < maxDepth else { return }
            count += 1
            let v = batch(el)
            let role = (v[0] as? String) ?? ""
            let subrole = (v[1] as? String) ?? ""
            let names = [v[3], v[4], v[5], v[6]].compactMap { ($0 as? String)?.trimmingCharacters(in: .whitespacesAndNewlines) }
                .filter { !$0.isEmpty }
            // Static text carries its label in AXValue; it is the name, not input.
            let textName = role == "AXStaticText" || role == "AXHeading" ? (v[7] as? String).map { [$0] } ?? [] : []
            let allNames = names + textName
            var frame: CGRect?
            if let p = v[10], let s = v[11], CFGetTypeID(p) == AXValueGetTypeID(), CFGetTypeID(s) == AXValueGetTypeID() {
                var pt = CGPoint.zero, sz = CGSize.zero
                AXValueGetValue(p as! AXValue, .cgPoint, &pt)
                AXValueGetValue(s as! AXValue, .cgSize, &sz)
                frame = CGRect(origin: pt, size: sz)
            }
            out.append(Node(element: el, role: role, subrole: subrole, name: allNames.first ?? "",
                            names: allNames, value: v[7], enabled: (v[8] as? Bool) ?? true,
                            focused: (v[9] as? Bool) ?? false, frame: frame))
            if let kids = v[2] as? [AXUIElement] { for k in kids { walk(k, depth + 1) } }
        }
        for s in starts { walk(s, 0) }
        visited = count
        return out
    }

    static func batch(_ el: AXUIElement) -> [AnyObject?] {
        AXUIElementSetMessagingTimeout(el, 0.5)
        var raw: CFArray?
        guard AXUIElementCopyMultipleAttributeValues(el, attrs as CFArray, AXCopyMultipleAttributeOptions(rawValue: 0), &raw) == .success,
              let arr = raw as? [AnyObject] else { return Array(repeating: nil, count: attrs.count) }
        return arr.map { v in
            if CFGetTypeID(v) == AXValueGetTypeID(), AXValueGetType(v as! AXValue) == .axError { return nil }
            if v is NSNull { return nil }
            return v
        }
    }

    static func stringValue(_ el: AXUIElement, _ attr: String) -> String? {
        var raw: CFTypeRef?
        guard AXUIElementCopyAttributeValue(el, attr as CFString, &raw) == .success, let raw else { return nil }
        if let s = raw as? String { return s }
        if let n = raw as? NSNumber { return n.stringValue }
        return nil
    }

    static func describe(_ n: Node) -> [String: Any] {
        var d: [String: Any] = ["role": n.role, "name": String(n.name.prefix(120))]
        if !n.subrole.isEmpty { d["subrole"] = n.subrole }
        if n.names.count > 1 { d["aliases"] = Array(n.names.dropFirst().prefix(3)).map { String($0.prefix(80)) } }
        if !n.secure, n.role != "AXStaticText", n.role != "AXHeading" {
            if let s = n.value as? String, !s.isEmpty { d["value"] = String(s.prefix(200)) }
            else if let num = n.value as? NSNumber { d["value"] = num.stringValue }
        }
        if !n.enabled { d["enabled"] = false }
        if n.focused { d["focused"] = true }
        if let f = n.frame { d["r"] = [Int(f.minX), Int(f.minY), Int(f.width), Int(f.height)] }
        var acts: CFArray?
        if AXUIElementCopyActionNames(n.element, &acts) == .success, let names = acts as? [String], !names.isEmpty {
            d["actions"] = names.map { $0.hasPrefix("AX") ? String($0.dropFirst(2)).lowercased() : $0 }
                .filter { !$0.contains(":") && $0.count < 24 }
        }
        return d
    }

    static func settable(_ el: AXUIElement, _ attr: String) -> Bool {
        var ok: DarwinBoolean = false
        return AXUIElementIsAttributeSettable(el, attr as CFString, &ok) == .success && ok.boolValue
    }

    static func perform(_ action: String, on n: Node, value: String?) -> (Bool, String, String?) {
        let el = n.element
        func act(_ name: String) -> (Bool, String, String?) {
            let r = AXUIElementPerformAction(el, name as CFString)
            return (r == .success, "ax-" + action, r == .success ? nil : "AXError \(r.rawValue)")
        }
        switch action {
        case "press": return act(kAXPressAction)
        case "pick": return act(kAXPickAction)
        case "confirm": return act(kAXConfirmAction)
        case "increment": return act(kAXIncrementAction)
        case "decrement": return act(kAXDecrementAction)
        case "showmenu": return act(kAXShowMenuAction)
        case "cancel": return act(kAXCancelAction)
        case "raise": return act(kAXRaiseAction)
        case "focus":
            let r = AXUIElementSetAttributeValue(el, kAXFocusedAttribute as CFString, kCFBooleanTrue)
            return (r == .success, "ax-focus", r == .success ? nil : "AXError \(r.rawValue)")
        case "set", "insert":
            guard let value else { return (false, "none", "value is required") }
            if action == "insert" {
                _ = AXUIElementSetAttributeValue(el, kAXFocusedAttribute as CFString, kCFBooleanTrue)
                if settable(el, kAXSelectedTextAttribute),
                   AXUIElementSetAttributeValue(el, kAXSelectedTextAttribute as CFString, value as CFString) == .success {
                    return (true, "ax-insert", nil)
                }
                let existing = (n.value as? String) ?? ""
                guard settable(el, kAXValueAttribute) else { return (false, "none", "value not settable") }
                let r = AXUIElementSetAttributeValue(el, kAXValueAttribute as CFString, (existing + value) as CFString)
                return (r == .success, "ax-value", r == .success ? nil : "AXError \(r.rawValue)")
            }
            guard settable(el, kAXValueAttribute) else { return (false, "none", "value not settable") }
            let typed: CFTypeRef
            if n.value is NSNumber, let d = Double(value) { typed = NSNumber(value: d) } else { typed = value as CFString }
            let r = AXUIElementSetAttributeValue(el, kAXValueAttribute as CFString, typed)
            return (r == .success, "ax-value", r == .success ? nil : "AXError \(r.rawValue)")
        default:
            return (false, "none", "unknown action")
        }
    }
}
