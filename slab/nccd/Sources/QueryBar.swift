// One field across the bottom of the main window. Search is live. Ask waits
// for Return, which opens a review and never sends a message to Signal.
import AppKit

final class QueryBar: NSView, NSTextFieldDelegate {
    private static let compact: CGFloat = 520
    func height(for width: CGFloat) -> CGFloat { asking && width < Self.compact ? 78 : 44 }
    func showsBalance(at width: CGFloat) -> Bool { asking && width >= 750 }
    static let pink = Theme.pair("EA73B0", "C95791")
    static let ink = Theme.pair("912353", "FFABDB")

    private let search = ModeButton("Search", symbol: "magnifyingglass", hue: Theme.search)
    private let ask = ModeButton("Ask", symbol: "sparkles", hue: pink)
    let input = NSTextField()
    private let balance = NSTextField(labelWithString: "")
    let source = NSPopUpButton(frame: .zero, pullsDown: false)
    let submit = NSButton()
    private(set) var asking = false
    private(set) var busy = false
    private(set) var scope: AskScope = .question
    private var choices = [(AskScope, String)]()
    private var drafts = ["", ""]
    var hasQuestion: Bool { !drafts[1].isEmpty }
    private(set) var lastTyped = Date.distantPast
    var onMode: ((Bool) -> Void)?
    var onChange: ((String) -> Void)?
    var onScope: (() -> Void)?
    var onSubmit: (() -> Void)?
    var onCancel: (() -> Void)?

    override init(frame: NSRect) {
        super.init(frame: frame)
        translatesAutoresizingMaskIntoConstraints = false
        for item in [search, ask, input, source, submit, balance] as [NSView] { addSubview(item) }
        for button in [search, ask] {
            button.target = self
            button.action = #selector(changeMode(_:))
        }
        input.isBordered = false
        input.drawsBackground = false
        input.font = Theme.mono(14)
        input.textColor = Theme.ink
        input.focusRingType = .none
        input.lineBreakMode = .byTruncatingHead
        input.usesSingleLineMode = true
        input.delegate = self
        input.target = self
        input.action = #selector(enter)
        (input.cell as? NSTextFieldCell)?.sendsActionOnEndEditing = false
        balance.font = Theme.mono(12)
        balance.textColor = Self.ink
        balance.alignment = .right
        balance.maximumNumberOfLines = 2
        source.font = Theme.mono(12)
        source.controlSize = .small
        source.target = self
        source.action = #selector(changeScope)
        source.setAccessibilityLabel("Sources for Aesel")
        submit.isBordered = false
        submit.target = self
        submit.action = #selector(enter)
        submit.imagePosition = .imageOnly
        submit.setButtonType(.momentaryChange)
        sync()
    }
    required init?(coder: NSCoder) { fatalError() }

    var draft: String {
        get { input.stringValue }
        set { drafts[asking ? 1 : 0] = newValue; input.stringValue = newValue }
    }
    func clearQuestion() {
        drafts[1] = ""
        if asking { input.stringValue = "" }
    }
    func focus() {
        if input.currentEditor() == nil { window?.makeFirstResponder(input) }
    }
    @objc private func changeMode(_ sender: NSButton) { selectAsk(sender === ask) }
    func selectAsk(_ useAsk: Bool) {
        if useAsk != asking {
            drafts[asking ? 1 : 0] = input.stringValue
            if input.currentEditor() != nil { window?.makeFirstResponder(nil) }
            asking = useAsk
            input.stringValue = drafts[asking ? 1 : 0]
        }
        sync()
        onMode?(asking)
        focus()
    }
    func setBusy(_ active: Bool) {
        guard active != busy else { return }
        busy = active
        sync()
    }
    func setBalance(_ allowance: Allowance?) {
        let words = allowance.map { "\($0.remaining.formatted()) free\n\($0.purchased.formatted()) purchased" } ?? ""
        guard words != balance.stringValue else { return }
        balance.stringValue = words
        balance.toolTip = allowance.map { "\($0.limit.formatted()) free braincells daily. Resets \($0.reset)." }
        needsLayout = true
    }
    private func sync() {
        search.state = asking ? .off : .on
        ask.state = asking ? .on : .off
        search.needsDisplay = true
        ask.needsDisplay = true
        input.placeholderString = asking ? "Ask Aesel" : "Search NCCd"
        input.setAccessibilityLabel(asking ? "Question for Aesel" : "Search NCCd")
        input.isEditable = !asking || !busy
        source.isHidden = !asking
        source.isEnabled = !busy
        submit.isHidden = !asking
        let name = busy ? "Stop" : "Review question"
        submit.image = NSImage(systemSymbolName: busy ? "stop.circle.fill" : "arrow.right.circle.fill",
                               accessibilityDescription: name)?.withSymbolConfiguration(.init(pointSize: 22, weight: .bold))
        submit.contentTintColor = Self.ink
        submit.setAccessibilityLabel(name)
        submit.toolTip = name
        needsDisplay = true
        needsLayout = true
    }
    func setSources(_ options: [(AskScope, String)], selected: AskScope? = nil) {
        let next = selected ?? scope
        if choices.map(\.0) != options.map(\.0) || choices.map(\.1) != options.map(\.1) {
            choices = options
            source.removeAllItems()
            for (_, name) in options {
                let item = NSMenuItem(title: name, action: nil, keyEquivalent: "")
                source.menu?.addItem(item)
            }
        }
        let i = choices.firstIndex { $0.0 == next } ?? 0
        guard choices.indices.contains(i) else { return }
        source.selectItem(at: i)
        scope = choices[i].0
        source.toolTip = choices[i].1
    }
    @objc func changeScope() {
        guard choices.indices.contains(source.indexOfSelectedItem) else { return }
        let pair = choices[source.indexOfSelectedItem]
        scope = pair.0
        source.toolTip = pair.1
        onScope?()
    }
    @objc func enter() { if asking && busy { onCancel?() } else { onSubmit?() } }
    func controlTextDidChange(_ n: Notification) {
        lastTyped = Date()
        drafts[asking ? 1 : 0] = input.stringValue
        onChange?(input.stringValue)
    }
    func control(_ control: NSControl, textView: NSTextView, doCommandBy selector: Selector) -> Bool {
        if selector == #selector(NSResponder.cancelOperation(_:)) {
            if asking && busy { onCancel?() }
            else { draft = ""; onChange?("") }
            return true
        }
        return false
    }

    override func layout() {
        super.layout()
        let w = bounds.width, small = w < Self.compact, split = asking && small
        let left: CGFloat = small ? 64 : 88
        let y: CGFloat = split ? 41 : 7
        search.frame = NSRect(x: 7, y: y, width: left, height: 30)
        ask.frame = NSRect(x: search.frame.maxX + 2, y: y, width: small ? 39 : 64, height: 30)
        submit.frame = NSRect(x: w - 39, y: 6, width: 32, height: 32)
        let width = split ? min(225, w - 132) : min(186, max(154, (w * 0.25).rounded()))
        source.frame = NSRect(x: w - (split ? 9 : 43) - width, y: y + 3, width: width, height: 24)
        balance.isHidden = !showsBalance(at: w) || balance.stringValue.isEmpty
        let balanceWidth = min(180, balance.intrinsicContentSize.width.rounded(.up) + 5)
        balance.frame = NSRect(x: source.frame.minX - balanceWidth - 9, y: 7, width: balanceWidth, height: 30)
        let x = split ? 13 : ask.frame.maxX + (small ? 7 : 15)
        let h = input.intrinsicContentSize.height
        let end = !asking ? w - 10 : split ? submit.frame.minX - 5 : (balance.isHidden ? source.frame.minX : balance.frame.minX) - 8
        input.frame = NSRect(x: x, y: floor((44 - h) / 2), width: max(20, end - x), height: h)
    }
    override func draw(_ dirtyRect: NSRect) {
        (asking ? Theme.pair("FFEAF5", "32182A") : Theme.pair("FFF3D0", "2B2410")).setFill()
        bounds.fill()
    }
}

private final class ModeButton: NSButton {
    let hue: NSColor
    init(_ title: String, symbol: String, hue: NSColor) {
        self.hue = hue
        super.init(frame: .zero)
        self.title = title
        image = NSImage(systemSymbolName: symbol, accessibilityDescription: nil)?
            .withSymbolConfiguration(.init(pointSize: 12, weight: .semibold))
        setButtonType(.pushOnPushOff)
        isBordered = false
        setAccessibilityLabel(title)
    }
    required init?(coder: NSCoder) { fatalError() }
    override func draw(_ dirtyRect: NSRect) {
        let selected = state == .on
        if selected || isHighlighted {
            (selected ? hue : Theme.chip).setFill()
            NSBezierPath(roundedRect: bounds, xRadius: 6, yRadius: 6).fill()
        }
        let ink = selected ? Theme.on(hue) : Theme.ink
        let word = NSAttributedString(string: title, attributes: [.font: Theme.mono(12, bold: true), .foregroundColor: ink])
        let size = word.size()
        let showIcon = bounds.width > size.width + 26
        let x = ((bounds.width - size.width - (showIcon ? 19 : 0)) * 0.5).rounded()
        if showIcon, let img = image {
            let icon = NSTextAttachment()
            icon.image = img
            let sym = NSAttributedString(attachment: icon)
            let text = NSMutableAttributedString(attributedString: sym)
            text.addAttribute(.foregroundColor, value: ink, range: NSRange(location: 0, length: text.length))
            text.draw(at: NSPoint(x: x, y: (bounds.height - text.size().height) * 0.5))
        }
        word.draw(at: NSPoint(x: x + (showIcon ? 19 : 0), y: ((bounds.height - size.height) / 2).rounded()))
    }
}
