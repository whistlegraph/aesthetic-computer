// Native, selectable plain text. Only NCCd makes links. A model answer can
// point to an approved source by number, never run an action or open a URL.
import AppKit

private final class AskText {
    let value = NSMutableAttributedString()
    let paragraph = NSMutableParagraphStyle()
    static let mark: NSTextAttachment? = {
        guard let url = Bundle.main.url(forResource: "Aesel", withExtension: "png"),
              let image = NSImage(contentsOf: url) else { return nil }
        let icon = NSTextAttachment()
        icon.image = image
        icon.bounds = CGRect(x: 0, y: -6, width: 27, height: 27)
        return icon
    }()
    init() {
        paragraph.lineSpacing = 3
        paragraph.paragraphSpacing = 5
    }

    func add(_ words: String, color: NSColor = Theme.ink, bold: Bool = false, size: CGFloat = 12,
             action: String? = nil, fill: NSColor? = nil) {
        var attrs: [NSAttributedString.Key: Any] = [
            .foregroundColor: color, .font: Theme.mono(size, bold: bold), .paragraphStyle: paragraph
        ]
        if let action {
            attrs[.link] = URL(string: "ncc://ask/" + action)!
            if fill == nil { attrs[.underlineStyle] = NSUnderlineStyle.single.rawValue }
        }
        if let fill { attrs[.backgroundColor] = fill }
        value.append(NSAttributedString(string: words, attributes: attrs))
    }

    func link(_ title: String, _ action: String, large: Bool = false) {
        add(title, color: QueryBar.ink, bold: large, size: large ? 14 : 12, action: action)
    }
    func button(_ title: String, _ action: String) {
        add(" " + title + " ", color: Theme.on(QueryBar.pink), bold: true, size: 14, action: action, fill: QueryBar.pink)
    }

    func account(_ state: AskState, balanceInBar: Bool) {
        if let mark = Self.mark { value.append(NSAttributedString(attachment: mark)); add(" ") }
        if App.dev {
            add("Development preview. Use a signed build to connect Aesel.")
        } else if let a = state.allowance {
            add(a.handle, bold: true, size: 14)
            add("   ")
            if state.balanceTask != nil { add("Checking…") }
            else if !state.sending { link("Refresh", "refresh") }
            if !state.sending { add("   "); link("Sign out", "logout") }
            if balanceInBar {
                add("\n\(a.limit.formatted()) free braincells daily  ·  Resets \(a.reset)", color: Theme.faint)
            } else {
                add("\n\(a.remaining.formatted()) of \(a.limit.formatted()) free braincells\n\(a.purchased.formatted()) purchased", bold: true)
                add("\nResets \(a.reset)", color: Theme.faint)
            }
        } else if state.balanceTask != nil {
            add("Checking Aesel…", bold: true)
        } else if state.signIn != nil {
            add("Finish signing in with AC in your browser.   ")
            link("Cancel", "cancel-login")
        } else if state.login != nil {
            link("Refresh allowance", "refresh", large: true)
            add("   "); link("Sign out", "logout")
        } else {
            button("Connect Aesel", "connect")
            add("   "); link("Sign in with browser", "browser")
            add("\nUse your AC account and braincells for hosted answers.", color: Theme.faint)
        }
        if !state.accountNote.isEmpty { add("\n" + state.accountNote, color: QueryBar.ink, bold: true) }
        if !App.dev {
            add("\n")
            link(state.mcpNote.isEmpty ? "nccd-mcp" : state.mcpNote, "mcp")
        }
        add("\n\n")
    }

    func starters() {
        link("What did I miss?", "recent", large: true)
        add("\nLast 24 hours of local chats\n\n", color: Theme.faint)
        link("What’s the club working on?", "projects", large: true)
        add("\nLast week of chats, the open wiki page and recent repositories\n\n", color: Theme.faint)
        link("Is Signal working?", "signal", large: true)
        add("\nCheck this Mac without using braincells\n\n", color: Theme.faint)
        add("Type a question below. Return lets you review it before sending.")
    }

    func preview(_ r: AskReview, _ state: AskState) {
        if !r.notes.isEmpty { add(r.notes.joined(separator: "\n") + "\n", color: Theme.faint) }
        for (i, source) in r.sources.enumerated() {
            add("\n")
            link("[\(i + 1)] " + source.title, "source/\(i)")
            add("   ")
            link("Remove", "remove/\(i)")
            add("\n" + source.text + "\n")
        }
        add("\n")
        guard r.ready else {
            if r.needsSignal {
                link("Open Login", "login", large: true)
                add("\n\n")
            } else if r.scope == .recent {
                link("Review latest chats from any date", "latest", large: true)
                add("\n\n")
            } else { add("Change the source or ask with just your question.\n\n") }
            link("Edit", "edit"); add("   "); link("Clear", "clear")
            return
        }
        add(r.sources.isEmpty ? "Only your question goes to Aesel and its model provider." :
            "Your question, the coverage notes and these excerpts go to Aesel and its model provider.", bold: true)
        if let a = state.allowance {
            if let model = a.model { add("\n" + model, color: Theme.faint) }
            if !a.available { add("\nNo braincells left. Wait for the daily reset.") }
            else if state.balanceTask == nil {
                add(a.remaining > 0 ? "\nUses free braincells first, then purchased if needed." : "\nYour daily allowance is spent.")
                add("\n\n")
                button(a.remaining > 0 ? "Send to Aesel" : "Use purchased braincells", "send")
                add("   ")
            }
        } else { add("\nConnect Aesel to send.\n\n") }
        if state.allowance != nil && (state.balanceTask != nil || state.allowance?.available != true) { add("\n\n") }
        link("Edit", "edit"); add("   "); link("Clear", "clear")
    }

    func response(_ answer: String, sources: [AskSource]) {
        let offset = value.length
        add(answer, size: 14)
        let range = NSRange(location: 0, length: (answer as NSString).length)
        let pattern = try! NSRegularExpression(pattern: #"\[([1-9][0-9]?)\]"#)
        for hit in pattern.matches(in: answer, range: range) {
            guard let n = Int((answer as NSString).substring(with: hit.range(at: 1))), sources.indices.contains(n - 1) else { continue }
            let target = NSRange(location: hit.range.location + offset, length: hit.range.length)
            value.addAttributes([.link: URL(string: "ncc://ask/source/\(n - 1)")!, .foregroundColor: QueryBar.ink,
                                 .underlineStyle: NSUnderlineStyle.single.rawValue], range: target)
        }
        add("\n")
    }

    func show(_ state: AskState, health: String, balanceInBar: Bool) {
        if state.local {
            add("Signal on this Mac  ·  0 braincells\n", bold: true, size: 14)
            add(health + "\n\n")
            link(state.mcpNote, "mcp")
            add("\n\n")
            link("Clear", "clear")
            return
        }
        account(state, balanceInBar: balanceInBar)
        if !state.note.isEmpty { add(state.note + "\n\n", color: QueryBar.ink, bold: true) }
        if state.checking {
            add("Checking sources…   "); link("Stop", "stop")
            return
        }
        guard let r = state.review else { return starters() }
        add(r.question + "\n", bold: true, size: 14)
        guard state.sending || !state.answer.isEmpty else { return preview(r, state) }
        if state.sending { add("Asking Aesel…   "); link("Stop", "stop"); add("\n") }
        if !state.answer.isEmpty { response(state.answer, sources: r.sources) }
        guard !state.sending else { return }
        if let n = state.charged { add("\n\(n.formatted()) braincell\(n == 1 ? "" : "s") used\n", color: Theme.faint) }
        if !r.sources.isEmpty {
            add("\n")
            for (i, source) in r.sources.enumerated() { link("[\(i + 1)] " + source.title, "source/\(i)"); add("\n") }
        }
        add("\n")
        link("Edit question", "edit"); add("   "); link("Clear", "clear")
    }
}

extension App {
    func signalHealth(now: Date = Date()) -> String {
        guard account != nil else { return "Signal isn’t linked. Open Login to link your phone." }
        var lines = [signalReady ? "Signal answered on this Mac." :
            "This Mac is linked. NCCd hasn’t confirmed a live connection."]
        let last = circles.compactMap { $0.log.msgs.last?.ts }.max()
        lines.append("\(circles.count) linked chat\(circles.count == 1 ? "" : "s").")
        if let last {
            lines.append("Latest local message \(AskReview.stamp(last)).")
            if now.timeIntervalSince1970 - Double(last) / 1000 > 86400 {
                lines.append("Local history is over a day old. This check can’t confirm delivery.")
            }
        } else { lines.append("No messages in the local history yet.") }
        if circles.contains(where: { $0.log.hasUnreadableRecords }) {
            lines.append("Some history couldn’t be read. Check the NCCd login keychain item.")
        }
        lines.append("\nTo import older messages, right-click a chat and choose Import History from Signal Desktop. If macOS asks for Signal Safe Storage, Deny skips the import. New messages still work.")
        return lines.joined(separator: "\n")
    }

    func drawAsk() {
        main.query.setBusy(ask.work != nil)
        main.query.setBalance(ask.allowance)
        guard currentTab == -3, main.query.asking else { return }
        let text = AskText()
        text.show(ask, health: ask.local ? signalHealth() : "", balanceInBar: main.query.showsBalance(at: main.bounds.width))
        main.renderAsk(text.value, fromTop: ask.fromTop)
        ask.fromTop = false
    }
}
