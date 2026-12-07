import AppKit

/// The hover card for Slab's own status item — the spinning shape that
/// `IconRenderer` draws. The shape packs a lot into 22 points (one edge per
/// prompt, colour per status, a bead per subagent), so resting the pointer on
/// it spells that out: which prompt each edge is, what it is doing, and a
/// one-line legend. Same look and same mechanism as the SlabStats card in
/// `ResourceGraph`: a borderless, click-through panel just under the item.
final class ShapeHover {
    static let shared = ShapeHover()

    /// One line of the card: one edge of the shape.
    fileprivate struct Row {
        var color: NSColor
        var name: String      // emoji + pet name, the same handle the rock wears
        var status: String    // "working +2", "awaiting", …
        var detail: String    // what the prompt is about, or what it is asking
    }

    private weak var button: NSStatusBarButton?
    private var snapshot: () -> StateSnapshot = { StateSnapshot() }
    private var panel: NSPanel?
    private let card = ShapeCardView(frame: .zero)
    private var globalMonitor: Any?
    private var localMonitor: Any?
    /// Pending "the pointer has rested here long enough" show.
    private var dwell: DispatchWorkItem?
    /// How long the pointer must rest before the card appears, so sweeping
    /// across the menu bar on the way elsewhere never flashes it.
    private let dwellSeconds: TimeInterval = 0.35

    /// True while the item's dropdown is on screen. The card and the menu
    /// would land on the same spot, and the menu says more, so the card
    /// stands down until the menu closes.
    var menuOpen = false {
        didSet { if menuOpen { hide() } }
    }

    /// Start watching the pointer over `button`. `snapshot` hands back the
    /// app's latest state, so the card never gathers anything itself.
    func attach(to button: NSStatusBarButton?, snapshot: @escaping () -> StateSnapshot) {
        guard let button, globalMonitor == nil else { return }
        self.button = button
        self.snapshot = snapshot
        // A status-item button that owns a menu does not deliver tracking-area
        // events reliably, so follow mouse moves against the button's screen
        // rect instead (as SlabStats does). Monitors only observe: the button
        // still receives every click.
        globalMonitor = NSEvent.addGlobalMonitorForEvents(matching: .mouseMoved) { [weak self] _ in
            DispatchQueue.main.async { self?.syncToPointer() }
        }
        localMonitor = NSEvent.addLocalMonitorForEvents(matching: .mouseMoved) { [weak self] event in
            self?.syncToPointer()
            return event
        }
    }

    /// Re-read the state into a card that is already showing. Called when a
    /// fresh snapshot lands; does nothing while the card is hidden.
    func refresh() {
        guard let panel, panel.isVisible else { return }
        fill()
        place(panel)
    }

    private func pointerIsOverShape() -> Bool {
        guard let rect = statusRect() else { return false }
        return rect.insetBy(dx: -1, dy: -2).contains(NSEvent.mouseLocation)
    }

    private func statusRect() -> NSRect? {
        guard let button, let window = button.window else { return nil }
        return window.convertToScreen(button.convert(button.bounds, to: nil))
    }

    private func syncToPointer() {
        if !menuOpen && pointerIsOverShape() {
            guard panel == nil, dwell == nil else { return }
            let work = DispatchWorkItem { [weak self] in
                guard let self else { return }
                self.dwell = nil
                if !self.menuOpen && self.pointerIsOverShape() { self.show() }
            }
            dwell = work
            DispatchQueue.main.asyncAfter(deadline: .now() + dwellSeconds, execute: work)
        } else if panel != nil || dwell != nil {
            hide()
        }
    }

    private func show() {
        guard panel == nil else { return }
        let panel = NSPanel(contentRect: .zero,
                            styleMask: [.borderless, .nonactivatingPanel],
                            backing: .buffered, defer: false)
        panel.isOpaque = false
        panel.backgroundColor = .clear
        panel.hasShadow = true
        panel.level = .statusBar
        panel.isFloatingPanel = true
        panel.hidesOnDeactivate = false
        panel.becomesKeyOnlyIfNeeded = true
        // Click-through: the card can never take focus or eat a click.
        panel.ignoresMouseEvents = true
        panel.collectionBehavior = [.canJoinAllSpaces, .fullScreenAuxiliary, .stationary]
        card.autoresizingMask = [.width, .height]
        panel.contentView = card
        fill()
        place(panel)
        self.panel = panel
        panel.orderFrontRegardless()
    }

    private func hide() {
        dwell?.cancel()
        dwell = nil
        panel?.orderOut(nil)
        panel = nil
    }

    /// Size the panel to its rows and hang it under the item, kept on screen.
    private func place(_ panel: NSPanel) {
        guard let rect = statusRect() else { return }
        let size = card.fittingCardSize
        var origin = NSPoint(x: rect.midX - size.width / 2,
                             y: rect.minY - size.height - 4)
        if let visible = (button?.window?.screen ?? NSScreen.main)?.visibleFrame {
            origin.x = min(max(origin.x, visible.minX + 2), visible.maxX - size.width - 2)
        }
        panel.setFrame(NSRect(origin: origin, size: size), display: true)
    }

    /// Turn the snapshot into the card's words.
    private func fill() {
        let state = snapshot()
        let sessions = state.claudeSessions
        // The same light/dark choice the icon makes, so a row's swatch is
        // exactly the colour of its edge.
        let dark = state.forceBright ? false : AppDelegate.isDarkAppearance()
        card.rows = sessions.map { s in
            let cur = AppDelegate.statusDecor(for: s.state, dark: dark).palette.cursor
                ?? (32768, 32768, 32768)
            var status = Self.word(for: s.state)
            if s.subagentCount > 0 { status += " +\(s.subagentCount)" }
            var detail = s.summary.isEmpty ? s.shortSubject : s.summary
            if s.state == .awaiting, let ask = s.awaitingMessage, !ask.isEmpty { detail = ask }
            if s.isRemote { detail = "\(s.remoteHost) · \(detail)" }
            let name = SigilRenderer.name(for: s)
            return Row(color: NSColor(deviceRed: CGFloat(cur.0) / 65535,
                                      green: CGFloat(cur.1) / 65535,
                                      blue: CGFloat(cur.2) / 65535, alpha: 1),
                       name: s.emoji.isEmpty ? name : "\(s.emoji) \(name)",
                       status: status, detail: detail)
        }
        card.status = state.statusLine
        if sessions.isEmpty {
            // No tracked prompt: the item shows a glyph, not a polygon.
            if state.ambientActive {
                card.title = "ambient"
                card.note = "The ambient loop is running."
            } else if state.hasWork && state.lidClosed && !state.sleepDisabled {
                card.title = "warning"
                card.note = "Lid closed with work running and sleep not disabled."
            } else if state.hasWork && state.lidClosed {
                card.title = "lid closed"
                card.note = "Work is running; the Mac is being kept awake."
            } else if state.hasWork {
                card.title = "stack"
                card.note = "\(state.totalActive) active, none in a tracked prompt window."
            } else {
                card.title = "resting"
                card.note = "No prompts open. The line turns into a shape as prompts start."
            }
            card.legend = ""
        } else {
            let names = ["line", "bars", "triangle", "square", "pentagon",
                         "hexagon", "heptagon", "octagon"]
            let shape = names[min(sessions.count, names.count) - 1]
            card.title = "\(shape) · \(sessions.count) prompt\(sessions.count == 1 ? "" : "s")"
            card.note = ""
            card.legend = "edge = prompt · colour = status · bead = subagent · spins faster when prompts wait"
        }
    }

    private static func word(for state: ClaudeSession.State) -> String {
        switch state {
        case .blank: return "blank"
        case .working: return "working"
        case .rendering: return "rendering"
        case .complete: return "complete"
        case .awaiting: return "awaiting"
        case .interrupted: return "interrupted"
        case .stale: return "stale"
        }
    }

    /// Draws the card. Kept as plain drawing (no subviews) like the SlabStats
    /// card, in the same dark/light panel and monospaced type.
    private final class ShapeCardView: NSView {
        var rows: [Row] = [] { didSet { needsDisplay = true } }
        var title = "" { didSet { needsDisplay = true } }
        var status = "" { didSet { needsDisplay = true } }
        var note = "" { didSet { needsDisplay = true } }
        var legend = "" { didSet { needsDisplay = true } }

        private let pad: CGFloat = 8
        private let headerHeight: CGFloat = 16
        private let rowHeight: CGFloat = 16
        private let footerHeight: CGFloat = 14
        /// More prompts than this are summed into one "+N more" line.
        private let maxRows = 12

        private var shownRows: Int { min(rows.count, maxRows) }
        private var bodyLines: Int {
            if rows.isEmpty { return note.isEmpty ? 0 : 1 }
            return shownRows + (rows.count > maxRows ? 1 : 0)
        }

        var fittingCardSize: NSSize {
            var height = pad * 2 + headerHeight + CGFloat(bodyLines) * rowHeight
            if bodyLines > 0 { height += 4 }
            if !legend.isEmpty { height += 4 + footerHeight }
            return NSSize(width: 380, height: height)
        }

        override func draw(_ dirtyRect: NSRect) {
            super.draw(dirtyRect)
            let dark = effectiveAppearance.bestMatch(from: [.aqua, .darkAqua]) == .darkAqua
            let panel = NSBezierPath(roundedRect: bounds.insetBy(dx: 0.5, dy: 0.5),
                                     xRadius: 8, yRadius: 8)
            (dark
                ? NSColor(srgbRed: 0.025, green: 0.035, blue: 0.050, alpha: 1)
                : NSColor(srgbRed: 0.965, green: 0.975, blue: 0.98, alpha: 1)).setFill()
            panel.fill()
            (dark ? NSColor.white : NSColor.black).withAlphaComponent(0.22).setStroke()
            panel.lineWidth = 1
            panel.stroke()

            let ink = dark ? NSColor.white : NSColor.black
            let content = bounds.insetBy(dx: pad, dy: pad)
            var y = content.maxY - headerHeight

            // Header: what the shape is, then the app's own status line.
            text(title, in: NSRect(x: content.minX, y: y, width: content.width * 0.6, height: headerHeight),
                 font: .monospacedSystemFont(ofSize: 11, weight: .heavy), color: ink.withAlphaComponent(0.95))
            text(status, in: NSRect(x: content.minX + content.width * 0.4, y: y,
                                    width: content.width * 0.6, height: headerHeight),
                 font: .monospacedDigitSystemFont(ofSize: 10, weight: .semibold),
                 color: ink.withAlphaComponent(0.6), align: .right)
            y -= 4

            if rows.isEmpty, !note.isEmpty {
                y -= rowHeight
                text(note, in: NSRect(x: content.minX, y: y, width: content.width, height: rowHeight),
                     font: .systemFont(ofSize: 10, weight: .medium), color: ink.withAlphaComponent(0.84))
            }

            // One row per edge, in the order the edges are drawn.
            for row in rows.prefix(maxRows) {
                y -= rowHeight
                let edge = NSBezierPath()
                edge.move(to: NSPoint(x: content.minX + 2, y: y + rowHeight / 2))
                edge.line(to: NSPoint(x: content.minX + 16, y: y + rowHeight / 2))
                edge.lineWidth = 2
                edge.lineCapStyle = .round
                row.color.setStroke()
                edge.stroke()
                // Row colours come from terminal palettes; pull them toward
                // the ink so the words stay readable on the card.
                let tinted = row.color.blended(withFraction: 0.35, of: ink) ?? row.color
                text(row.name, in: NSRect(x: content.minX + 24, y: y, width: 82, height: rowHeight),
                     font: .monospacedSystemFont(ofSize: 10, weight: .heavy), color: tinted)
                text(row.status, in: NSRect(x: content.minX + 110, y: y, width: 86, height: rowHeight),
                     font: .monospacedDigitSystemFont(ofSize: 10, weight: .semibold), color: tinted)
                text(row.detail, in: NSRect(x: content.minX + 200, y: y,
                                            width: content.width - 200, height: rowHeight),
                     font: .systemFont(ofSize: 10, weight: .regular), color: ink.withAlphaComponent(0.84))
            }
            if rows.count > maxRows {
                y -= rowHeight
                text("+\(rows.count - maxRows) more in the menu",
                     in: NSRect(x: content.minX + 24, y: y, width: content.width - 24, height: rowHeight),
                     font: .systemFont(ofSize: 10, weight: .medium), color: ink.withAlphaComponent(0.6))
            }

            if !legend.isEmpty {
                text(legend, in: NSRect(x: content.minX, y: content.minY,
                                        width: content.width, height: footerHeight),
                     font: .systemFont(ofSize: 9, weight: .regular), color: ink.withAlphaComponent(0.5))
            }
        }

        /// One line of text, vertically centred in `rect`, cut with an
        /// ellipsis when it does not fit.
        private func text(_ string: String, in rect: NSRect, font: NSFont, color: NSColor,
                          align: NSTextAlignment = .left) {
            guard !string.isEmpty else { return }
            let style = NSMutableParagraphStyle()
            style.lineBreakMode = .byTruncatingTail
            style.alignment = align
            let line = NSAttributedString(string: string, attributes: [
                .font: font, .foregroundColor: color, .paragraphStyle: style,
            ])
            let height = line.size().height
            line.draw(in: NSRect(x: rect.minX, y: rect.midY - height / 2,
                                 width: rect.width, height: height))
        }
    }
}
