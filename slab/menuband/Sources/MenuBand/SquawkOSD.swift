import AppKit
import QuartzCore

/// Squawk's words on screen while they are being said: the live transcript in
/// the caption lettering, large and centered, over a scrolling trace of the
/// mic level. When the take ends the words shrink and fly to the window that
/// is about to receive them, and only then are they typed.
final class SquawkOSD {
    static let shared = SquawkOSD()

    private var panel: NSPanel?
    private let words = CATextLayer()
    private let trace = CAShapeLayer()
    private var levels: [CGFloat] = []
    private var generation = 0

    private static let bars = 56
    private static let placeholder = "…"

    private func makePanel(frame: NSRect) -> NSPanel {
        let p = NSPanel(contentRect: frame, styleMask: [.borderless, .nonactivatingPanel],
                        backing: .buffered, defer: true)
        p.level = NSWindow.Level(rawValue: NSWindow.Level.screenSaver.rawValue + 1)
        p.collectionBehavior = [.canJoinAllSpaces, .stationary, .ignoresCycle, .fullScreenAuxiliary]
        p.isOpaque = false
        p.backgroundColor = .clear
        p.hasShadow = false
        p.ignoresMouseEvents = true
        p.hidesOnDeactivate = false
        p.isReleasedWhenClosed = false
        let v = NSView(frame: NSRect(origin: .zero, size: frame.size))
        v.wantsLayer = true
        p.contentView = v
        words.isWrapped = true
        words.alignmentMode = .center
        words.contentsScale = p.backingScaleFactor
        words.shadowColor = NSColor.black.cgColor
        words.shadowOpacity = 0.9
        words.shadowRadius = 0
        words.shadowOffset = CGSize(width: 0, height: -3)
        trace.fillColor = LyricCaption.citrus.cgColor
        trace.shadowColor = NSColor.black.cgColor
        trace.shadowOpacity = 0.8
        trace.shadowRadius = 0
        trace.shadowOffset = CGSize(width: 0, height: -2)
        v.layer?.addSublayer(trace)
        v.layer?.addSublayer(words)
        return p
    }

    /// The screen the pointer is on: where the eyes are.
    private func stageScreen() -> NSScreen? {
        let mouse = NSEvent.mouseLocation
        return NSScreen.screens.first { $0.frame.contains(mouse) } ?? NSScreen.main ?? NSScreen.screens.first
    }

    /// Listening began: put the stage up, empty.
    func begin() {
        precondition(Thread.isMainThread)
        guard let screen = stageScreen() else { return }
        generation += 1
        let panel = self.panel ?? makePanel(frame: screen.frame)
        self.panel = panel
        panel.setFrame(screen.frame, display: false)
        panel.contentView?.frame = NSRect(origin: .zero, size: screen.frame.size)
        levels = Array(repeating: 0, count: Self.bars)
        CATransaction.begin()
        CATransaction.setDisableActions(true)
        words.removeAllAnimations()
        trace.removeAllAnimations()
        words.opacity = 1
        trace.opacity = 1
        words.transform = CATransform3DIdentity
        CATransaction.commit()
        update(text: "")
        panel.orderFrontRegardless()
    }

    /// The transcript so far.
    func update(text: String) {
        precondition(Thread.isMainThread)
        guard let panel, let root = panel.contentView?.layer else { return }
        let stage = root.bounds
        var shown = text.isEmpty ? Self.placeholder : text
        // A long take shows its end: the part still being said.
        if shown.count > 160 { shown = "…" + shown.suffix(160) }
        let width = stage.width * 0.8
        var pt = max(34, round(stage.width / 22))
        var attributed = lettering(shown, pt: pt)
        var size = measure(attributed, width: width)
        while size.height > stage.height * 0.42 && pt > 20 {
            pt = floor(pt * 0.9)
            attributed = lettering(shown, pt: pt)
            size = measure(attributed, width: width)
        }
        CATransaction.begin()
        CATransaction.setDisableActions(true)
        words.string = attributed
        words.bounds = CGRect(x: 0, y: 0, width: width, height: ceil(size.height) + 8)
        words.position = CGPoint(x: stage.midX, y: stage.midY + 30)
        let traceWidth = min(stage.width * 0.4, 640)
        trace.frame = CGRect(x: stage.midX - traceWidth / 2,
                             y: words.frame.minY - 86, width: traceWidth, height: 64)
        CATransaction.commit()
        drawTrace()
    }

    /// One mic level, 0…1. Scrolls the trace a bar to the left.
    func push(level: CGFloat) {
        precondition(Thread.isMainThread)
        guard panel?.isVisible == true, !levels.isEmpty else { return }
        levels.removeFirst()
        levels.append(max(0, min(1, level)))
        drawTrace()
    }

    /// The take is over and `text` is what was said: send the words to the
    /// front window, then call `deliver` (which types them).
    func fire(text: String, deliver: @escaping () -> Void) {
        precondition(Thread.isMainThread)
        guard let panel, panel.isVisible, let root = panel.contentView?.layer else {
            deliver()
            return
        }
        update(text: text)
        let token = generation
        let target = Self.frontWindowTarget().map {
            CGPoint(x: $0.x - panel.frame.minX, y: $0.y - panel.frame.minY)
        } ?? CGPoint(x: root.bounds.midX, y: root.bounds.minY + 80)

        let duration = 0.26
        CATransaction.begin()
        CATransaction.setAnimationDuration(duration)
        CATransaction.setAnimationTimingFunction(CAMediaTimingFunction(name: .easeIn))
        CATransaction.setCompletionBlock { [weak self] in
            deliver()
            guard let self, self.generation == token else { return }
            self.panel?.orderOut(nil)
        }
        words.position = target
        words.transform = CATransform3DMakeScale(0.06, 0.06, 1)
        words.opacity = 0.2
        trace.opacity = 0
        CATransaction.commit()
    }

    /// Nothing was said: take the stage down.
    func hide() {
        precondition(Thread.isMainThread)
        generation += 1
        panel?.orderOut(nil)
    }

    // MARK: - Drawing

    private func lettering(_ text: String, pt: CGFloat) -> NSAttributedString {
        let paragraph = NSMutableParagraphStyle()
        paragraph.alignment = .center
        paragraph.lineBreakMode = .byWordWrapping
        return NSAttributedString(string: text, attributes: [
            .font: LyricCaption.font(pt),
            .foregroundColor: NSColor.white,
            .strokeColor: NSColor(deviceWhite: 0.05, alpha: 1),
            .strokeWidth: -3.5,   // negative: stroke and fill
            .paragraphStyle: paragraph,
        ])
    }

    private func measure(_ text: NSAttributedString, width: CGFloat) -> CGSize {
        text.boundingRect(with: CGSize(width: width, height: .greatestFiniteMagnitude),
                          options: [.usesLineFragmentOrigin, .usesFontLeading]).size
    }

    private func drawTrace() {
        let box = trace.bounds
        guard box.width > 0 else { return }
        let step = box.width / CGFloat(Self.bars)
        let path = CGMutablePath()
        for (i, level) in levels.enumerated() {
            let h = max(4, level * box.height)
            path.addRoundedRect(in: CGRect(x: CGFloat(i) * step + step * 0.2,
                                           y: (box.height - h) / 2,
                                           width: step * 0.6, height: h),
                                cornerWidth: step * 0.3, cornerHeight: min(step * 0.3, h / 2))
        }
        CATransaction.begin()
        CATransaction.setDisableActions(true)
        trace.path = path
        CATransaction.commit()
    }

    /// Where a prompt usually is in the frontmost app's window: low and
    /// centered. In AppKit screen coordinates.
    private static func frontWindowTarget() -> CGPoint? {
        guard let pid = NSWorkspace.shared.frontmostApplication?.processIdentifier,
              let list = CGWindowListCopyWindowInfo([.optionOnScreenOnly, .excludeDesktopElements],
                                                    kCGNullWindowID) as? [[String: Any]],
              let primary = NSScreen.screens.first
        else { return nil }
        for info in list {
            guard (info[kCGWindowOwnerPID as String] as? pid_t) == pid,
                  (info[kCGWindowLayer as String] as? Int) == 0,
                  let dict = info[kCGWindowBounds as String] as? NSDictionary,
                  let bounds = CGRect(dictionaryRepresentation: dict),
                  bounds.width > 80, bounds.height > 80
            else { continue }
            // CG window bounds have their origin at the top left of the
            // primary screen; AppKit's is at its bottom left.
            return CGPoint(x: bounds.midX, y: primary.frame.height - bounds.maxY + 60)
        }
        return nil
    }
}
