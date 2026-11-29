import AppKit
import CoreGraphics

// What Pad Hand shows while a controller is awake: the deck, a small
// drawing of the pad that moves as the pad does and says what a part is for
// while it is used, and the trail the pointer leaves. Both take no clicks and are gone when the pad
// rests. Main-thread only.

// MARK: - The deck

/// The pad, drawn live and small: a glossy toy of the pad in the hand, not
/// much bigger than MacPal's own glyph, whose sticks lean, triggers fill and
/// buttons sink as the pad's do. A part's word shows on a tag under the pad
/// only while that part is used. The first time a pad is picked up, and for
/// as long as SELECT is held, a list of what every part does opens beside it
/// and folds away again.
///
/// It sits by MacPal when there is one on screen, as the pal's own pad, and
/// in the lower right corner of the screen when there is not. There is no
/// card behind it: a pale rim round a dark outline keeps it legible on any
/// wallpaper. Every size here is in points, and none is taken from a display.
final class PadDeck {
    static let shared = PadDeck()
    private init() {}

    struct Reading: Equatable {
        var left = CGPoint.zero, right = CGPoint.zero
        var lt: CGFloat = 0, rt: CGFloat = 0
        var a = false, b = false, x = false, y = false
        var lb = false, rb = false, start = false, select = false
        var up = false, down = false, leftPad = false, rightPad = false
    }

    /// The panel with the list folded: the pad and the tag under it.
    static let size = CGSize(width: 132, height: 88)
    static let lesson: TimeInterval = 7 // how long the list stays open on pick-up

    private var panel: NSPanel?
    private var face: PadDeckView?
    private var shown = false
    private var taught = Set<String>() // the pads whose list has been shown this run
    private var teaching = false
    private var lessonEnd: DispatchWorkItem?

    /// `said`: what the pad says of itself (its name, and the kind
    /// GameController takes it for), which chooses its drawing.
    func show(said: String = "") {
        face?.said = said
        guard !shown else { return }
        shown = true
        let panel = self.panel ?? {
            let made = PadScreen.panel(CGRect(origin: .zero, size: Self.size))
            let view = PadDeckView(frame: CGRect(origin: .zero, size: Self.size))
            view.autoresizingMask = [.width, .height]
            view.said = said
            made.contentView = view
            face = view
            self.panel = made
            return made
        }()
        if taught.insert(said).inserted {
            teaching = true
            let end = DispatchWorkItem { [weak self] in
                guard let self else { return }
                self.teaching = false
                if self.shown { self.fit() }
            }
            lessonEnd = end
            DispatchQueue.main.asyncAfter(deadline: .now() + Self.lesson, execute: end)
        }
        fit()
        panel.alphaValue = 0
        panel.orderFrontRegardless()
        NSAnimationContext.runAnimationGroup { context in
            context.duration = 0.16
            panel.animator().alphaValue = 1
        }
    }

    func hide() {
        guard shown else { return }
        shown = false
        lessonEnd?.cancel()
        lessonEnd = nil
        teaching = false
        NSAnimationContext.runAnimationGroup({ context in
            context.duration = 0.5
            panel?.animator().alphaValue = 0
        }, completionHandler: { [weak self] in
            guard let self, !self.shown else { return }
            self.panel?.orderOut(nil)
            self.face?.reading = Reading()
        })
    }

    func draw(_ reading: Reading) {
        guard shown, let face, face.reading != reading else { return }
        let unfolds = face.reading.select != reading.select
        face.reading = reading
        if unfolds { fit() }
    }

    /// Size the panel for the list open or folded, and put it in its place.
    private func fit() {
        guard let panel, let face else { return }
        let open = teaching || face.reading.select
        let tall = PadDeckView.height(open: true, said: face.said)
        let size = CGSize(width: Self.size.width, height: open ? tall : Self.size.height)
        let (origin, above) = place(size, tallest: tall)
        face.above = above
        face.open = open
        let frame = CGRect(origin: origin, size: size)
        if panel.frame != frame { panel.setFrame(frame, display: true) }
    }

    /// Under the pal, or over it when the pal sits at the foot of the screen;
    /// with no pal, the lower right corner of the screen the pointer is on.
    /// `above`: the pad keeps the panel's foot, so the list opens upward and
    /// the pad itself does not move. The side is chosen by the open height,
    /// so opening the list never changes it.
    private func place(_ size: CGSize, tallest: CGFloat) -> (origin: CGPoint, above: Bool) {
        let gap: CGFloat = 4, edge: CGFloat = 12
        if let pal = palFrame(),
           let screen = NSScreen.screens.first(where: { $0.frame.intersects(pal) }) {
            let area = screen.visibleFrame
            let above = pal.minY - gap - tallest < area.minY
            var origin = CGPoint(x: (pal.midX - size.width / 2).rounded(),
                                 y: above ? pal.maxY + gap : pal.minY - gap - size.height)
            origin.x = min(max(origin.x, area.minX + edge), area.maxX - size.width - edge)
            origin.y = min(max(origin.y, area.minY + edge), area.maxY - size.height - edge)
            return (origin, above)
        }
        let pointer = PadScreen.cocoa(CGEvent(source: nil)?.location ?? .zero)
        let area = (NSScreen.screens.first { $0.frame.contains(pointer) } ?? NSScreen.main)?.visibleFrame ?? .zero
        return (CGPoint(x: area.maxX - size.width - edge, y: area.minY + edge), true)
    }

    /// MacPal's largest window on screen, in AppKit's coordinates. Owner and
    /// bounds are readable without the Screen Recording grant.
    private func palFrame() -> CGRect? {
        guard let list = CGWindowListCopyWindowInfo([.optionOnScreenOnly, .excludeDesktopElements],
                                                    kCGNullWindowID) as? [[String: Any]] else { return nil }
        var best: CGRect?
        for window in list where (window[kCGWindowOwnerName as String] as? String) == "MacPal" {
            guard let box = window[kCGWindowBounds as String] as? NSDictionary,
                  let rect = CGRect(dictionaryRepresentation: box), rect.width > 40, rect.height > 40,
                  (window[kCGWindowAlpha as String] as? Double ?? 1) > 0.05 else { continue }
            if best == nil || rect.width * rect.height > best!.width * best!.height { best = rect }
        }
        guard let cg = best else { return nil }
        let top = NSScreen.screens.first?.frame.maxY ?? 0
        return CGRect(x: cg.minX, y: top - cg.maxY, width: cg.width, height: cg.height)
    }

    /// For looking at the deck without a pad in the hand: every kind of pad
    /// in several holds, drawn as it is on a 2x screen, over a pale ground
    /// and a dark one, into PNGs in `folder`. Nothing is put on screen.
    static func shots(to folder: String) {
        try? FileManager.default.createDirectory(atPath: folder, withIntermediateDirectories: true)
        let pads: [(String, String)] = [
            ("ultimate2", "8BitDo Ultimate 2 Wireless\nGamepad"), ("xbox", "Xbox Wireless Controller\nXbox One"),
            ("dualsense", "DualSense Wireless Controller\nDualSense"), ("m30", "8BitDo M30\nGamepad"),
            ("unknown", "Fancy Pad 3000\nGamepad"),
        ]
        var holds: [(String, Reading, Bool)] = [("idle", Reading(), false)]
        holds.append(("stick-lens", Reading(left: CGPoint(x: 0.8, y: 0.7), lt: 0.5), false))
        holds.append(("a-rt", Reading(rt: 1, a: true), false))
        holds.append(("dpad-lb", Reading(lb: true, up: true), false))
        holds.append(("b", Reading(b: true), false))
        holds.append(("select-start", Reading(start: true, select: true), true))
        holds.append(("pickup", Reading(right: CGPoint(x: -0.9, y: -0.2), y: true), true))

        func paint(_ said: String, _ hold: (String, Reading, Bool), above: Bool, scale: CGFloat, all: Bool) -> NSBitmapImageRep? {
            let chosen = all ? holds : [hold]
            let cell = CGSize(width: size.width + 12, height: PadDeckView.height(open: true, said: said) + 12)
            let wide = Int(cell.width * CGFloat(chosen.count)), high = Int(cell.height * 2)
            guard let rep = NSBitmapImageRep(bitmapDataPlanes: nil, pixelsWide: wide * Int(scale), pixelsHigh: high * Int(scale),
                                             bitsPerSample: 8, samplesPerPixel: 4, hasAlpha: true, isPlanar: false,
                                             colorSpaceName: .deviceRGB, bytesPerRow: 0, bitsPerPixel: 0),
                  let context = NSGraphicsContext(bitmapImageRep: rep) else { return nil }
            let cg = context.cgContext
            cg.scaleBy(x: scale, y: scale)
            cg.translateBy(x: 0, y: CGFloat(high))
            cg.scaleBy(x: 1, y: -1) // from the top, as the view is
            NSGraphicsContext.saveGraphicsState()
            NSGraphicsContext.current = NSGraphicsContext(cgContext: cg, flipped: true)
            for (row, ground) in [NSColor(srgbRed: 0.84, green: 0.88, blue: 0.9, alpha: 1), NSColor(srgbRed: 0.09, green: 0.1, blue: 0.14, alpha: 1)].enumerated() {
                ground.setFill()
                CGRect(x: 0, y: CGFloat(row) * cell.height, width: CGFloat(wide), height: cell.height).fill()
                for (column, each) in chosen.enumerated() {
                    let view = PadDeckView(frame: CGRect(x: 0, y: 0, width: size.width, height: PadDeckView.height(open: each.2, said: said)))
                    view.said = said
                    view.reading = each.1
                    view.open = each.2
                    view.above = above
                    cg.saveGState()
                    cg.translateBy(x: CGFloat(column) * cell.width + 6,
                                   y: CGFloat(row) * cell.height + 6 + (above ? cell.height - 12 - view.bounds.height : 0))
                    view.draw(view.bounds)
                    cg.restoreGState()
                }
            }
            NSGraphicsContext.restoreGraphicsState()
            return rep
        }
        for (file, said) in pads {
            // The whole row of holds, twice the size it is on a 2x screen, to be looked at closely.
            if let sheet = paint(said, holds[0], above: false, scale: 4, all: true)?.representation(using: .png, properties: [:]) {
                try? sheet.write(to: URL(fileURLWithPath: "\(folder)/sheet-\(file).png"))
            }
            for hold in holds {
                guard let one = paint(said, hold, above: hold.0 == "pickup", scale: 2, all: false)?.representation(using: .png, properties: [:]) else { continue }
                try? one.write(to: URL(fileURLWithPath: "\(folder)/\(file)-\(hold.0).png"))
            }
        }
    }
}

/// Colours as numbers (0xRRGGBB), so that a part's light and dark sides can
/// be mixed from its one colour.
private enum PadInk {
    static let line = 0x14141a // the outline round every part

    static func mix(_ a: Int, _ b: Int, _ t: Double) -> Int {
        func channel(_ shift: Int) -> Int {
            let from = Double((a >> shift) & 255), to = Double((b >> shift) & 255)
            return Int((from + (to - from) * t).rounded()) << shift
        }
        return channel(16) | channel(8) | channel(0)
    }
    static func luma(_ c: Int) -> Double {
        (0.299 * Double((c >> 16) & 255) + 0.587 * Double((c >> 8) & 255) + 0.114 * Double(c & 255)) / 255
    }
    static func shade(_ c: Int, _ t: Double) -> Int { mix(c, 0x000000, t) }
    static func tint(_ c: Int, _ t: Double) -> Int { mix(c, 0xffffff, t) }
    static func colour(_ c: Int, _ alpha: CGFloat = 1) -> NSColor {
        NSColor(srgbRed: CGFloat((c >> 16) & 255) / 255, green: CGFloat((c >> 8) & 255) / 255, blue: CGFloat(c & 255) / 255, alpha: alpha)
    }
    static func hex(_ colour: NSColor) -> Int {
        guard let c = colour.usingColorSpace(.sRGB) else { return 0x0a84ff }
        return Int((c.redComponent * 255).rounded()) << 16 | Int((c.greenComponent * 255).rounded()) << 8 | Int((c.blueComponent * 255).rounded())
    }
}

/// The deck's drawing: a small glossy toy of the pad, in curves. Every part
/// is lit from above (pale at its top, dark at its foot, a bright rim under
/// its upper edge) inside a thin dark line, in the manner of Menu Band's
/// keys and its tape deck. What is in use glows in the accent colour.
private final class PadDeckView: NSView {
    var reading = PadDeck.Reading() {
        didSet {
            // The pad is read far more finely than it is drawn: only a hold
            // that changes the drawing or a word is worth painting again.
            let now = Pose(reading)
            if now != pose { pose = now; needsDisplay = true }
        }
    }
    var said = "" { didSet { if said != oldValue { needsDisplay = true } } }
    /// The list of what every part does is open.
    var open = false { didSet { if open != oldValue { needsDisplay = true } } }
    /// The list opens over the pad and not under it.
    var above = false { didSet { if above != oldValue { needsDisplay = true } } }
    override var isFlipped: Bool { true } // laid out from the top, as it reads

    /// What of a reading can be seen: a stick to the quarter, a trigger to the eighth.
    private struct Pose: Equatable {
        var left = CGPoint.zero, right = CGPoint.zero, moving = false, scrolling = false
        var lt: CGFloat = 0, rt: CGFloat = 0
        var held = PadDeck.Reading()
        init() {}
        init(_ r: PadDeck.Reading) {
            func step(_ v: CGFloat, _ steps: CGFloat) -> CGFloat { (min(max(v, -1), 1) * steps).rounded() / steps }
            moving = abs(r.left.x) > 0.15 || abs(r.left.y) > 0.15
            scrolling = abs(r.right.x) > 0.15 || abs(r.right.y) > 0.15
            // (The stick's y is up; the view's is down.)
            if moving { left = CGPoint(x: step(r.left.x, 4), y: -step(r.left.y, 4)) }
            if scrolling { right = CGPoint(x: step(r.right.x, 4), y: -step(r.right.y, 4)) }
            lt = r.lt > 0.05 ? max(0.125, step(r.lt, 8)) : 0
            rt = r.rt > 0.05 ? max(0.125, step(r.rt, 8)) : 0
            held = r
            held.left = .zero; held.right = .zero; held.lt = 0; held.rt = 0
            if r.rt > 0.5 { held.rt = 1 } // past here the trigger is a click
        }
    }
    private var pose = Pose()

    /// The box the pad is drawn in. Every place below is a point in it.
    private static let pad = CGSize(width: 90, height: 66)
    private static let rowHigh: CGFloat = 11

    private static func font(_ size: CGFloat, _ weight: NSFont.Weight) -> NSFont {
        let plain = NSFont.systemFont(ofSize: size, weight: weight)
        guard let round = plain.fontDescriptor.withDesign(.rounded) else { return plain }
        return NSFont(descriptor: round, size: size) ?? plain
    }
    private static let tagFont = font(9, .bold), keyFont = font(8, .heavy), wordFont = font(8, .medium), nameFont = font(8.5, .heavy)

    /// The name of each part on this kind of pad, and what it does.
    private static func list(_ kind: PadArt.Kind) -> [(String, String)] {
        switch kind {
        case .offset: return [("LS", "move"), ("RS", "scroll"), ("LT", "lens"), ("RT", "click"), ("LB \u{271A}", "arrows"), ("RB", "right click"),
                              ("\u{271A}", "prompts"), ("A", "click"), ("X", "enter"), ("B", "speak"), ("start", "esc"), ("Y", "menu"), ("home / select + start", "swap")]
        case .level: return [("LS", "move"), ("RS", "scroll"), ("L2", "lens"), ("R2", "click"), ("L1 \u{271A}", "arrows"), ("R1", "right click"),
                             ("\u{271A}", "prompts"), ("\u{2715}", "click"), ("\u{25A1}", "enter"), ("\u{25CB}", "speak"), ("options", "esc"), ("\u{25B3}", "menu"), ("PS / create + options", "swap")]
        case .six: return [("L", "lens"), ("R", "click"), ("Z \u{271A}", "arrows"), ("C", "right click"), ("\u{271A}", "prompts"), ("A", "click"),
                           ("X", "enter"), ("B", "speak"), ("start", "esc"), ("Y", "menu"), ("home / select + start", "swap")]
        }
    }
    private static func listHeight(_ kind: PadArt.Kind) -> CGFloat {
        let rows = list(kind).count
        return 19 + CGFloat(rows / 2 + rows % 2) * rowHigh + 5
    }
    /// The panel's height for this pad with its list open or folded.
    static func height(open: Bool, said: String) -> CGFloat {
        PadDeck.size.height + (open ? 4 + listHeight(PadArt.look(said).kind) : 0)
    }

    // MARK: shapes

    private static func round(_ rect: CGRect, _ radius: CGFloat) -> NSBezierPath {
        NSBezierPath(roundedRect: rect, xRadius: radius, yRadius: radius)
    }
    private static func circle(_ centre: CGPoint, _ radius: CGFloat) -> NSBezierPath {
        NSBezierPath(ovalIn: CGRect(x: centre.x - radius, y: centre.y - radius, width: radius * 2, height: radius * 2))
    }
    private static func moved(_ path: NSBezierPath, _ dx: CGFloat, _ dy: CGFloat) -> NSBezierPath {
        let copy = path.copy() as! NSBezierPath
        copy.transform(using: AffineTransform(translationByX: dx, byY: dy))
        return copy
    }
    /// The same shape on the pad's other side.
    private static func mirror(_ path: NSBezierPath) -> NSBezierPath {
        let copy = path.copy() as! NSBezierPath
        copy.transform(using: AffineTransform(m11: -1, m12: 0, m21: 0, m22: 1, tX: pad.width, tY: 0))
        return copy
    }
    /// A body from its left half: from the middle of its top edge, down its
    /// left side, to the middle of its foot. The right half is the same, mirrored.
    private static func whole(top: CGFloat, _ half: [(to: CGPoint, c1: CGPoint, c2: CGPoint)]) -> NSBezierPath {
        let path = NSBezierPath(), start = CGPoint(x: pad.width / 2, y: top)
        func other(_ p: CGPoint) -> CGPoint { CGPoint(x: pad.width - p.x, y: p.y) }
        path.move(to: start)
        for part in half { path.curve(to: part.to, controlPoint1: part.c1, controlPoint2: part.c2) }
        for i in half.indices.reversed() {
            let from = i == 0 ? start : half[i - 1].to
            path.curve(to: other(from), controlPoint1: other(half[i].c2), controlPoint2: other(half[i].c1))
        }
        path.close()
        return path
    }
    private static func p(_ x: CGFloat, _ y: CGFloat) -> CGPoint { CGPoint(x: x, y: y) }
    /// A pad with grips: a broad brow, round cheeks, and two fat grips with an arch between.
    private static let gripped = whole(top: 14, [
        (p(24, 14), p(38, 14), p(31, 14)), (p(6.5, 24), p(14, 14), p(8.5, 17)), (p(3, 45), p(4.5, 30), p(2.5, 38)),
        (p(12.5, 64), p(3.5, 55), p(5.5, 64)), (p(27, 56.5), p(19, 64), p(20.5, 58.5)), (p(45, 55), p(32, 55.2), p(39, 55)),
    ])
    /// A six-button slab: no grips, only a swell under each hand.
    private static let slab = whole(top: 16, [
        (p(21, 16), p(37, 16), p(29, 16)), (p(2.5, 35), p(8.5, 16), p(2.5, 23)), (p(17, 60), p(2.5, 49), p(7.5, 60)),
        (p(32, 54), p(24, 60), p(26, 54.3)), (p(45, 54), p(36, 54), p(41, 54)),
    ])

    // MARK: gloss

    private var accent = 0x0a84ff

    private func glow(_ colour: Int, _ blur: CGFloat, _ alpha: CGFloat = 0.9) {
        let light = NSShadow()
        light.shadowColor = PadInk.colour(colour, alpha)
        light.shadowBlurRadius = blur
        light.shadowOffset = .zero
        light.set()
    }

    /// A part lit from above: a dark line round it, its colour paling upward
    /// and darkening downward, a bright rim under its upper edge and, with a
    /// `lip`, a dark foot that many points deep. `glowing`: light leaks round it.
    private func gloss(_ path: NSBezierPath, _ c: Int, lip: CGFloat = 0, glowing: Int? = nil, flat: Bool = false) {
        NSGraphicsContext.saveGraphicsState()
        if let glowing { glow(glowing, 3.5) }
        PadInk.colour(PadInk.line).setStroke()
        path.lineWidth = 2 // half of it is under the part
        path.stroke()
        NSGraphicsContext.restoreGraphicsState()

        NSGraphicsContext.saveGraphicsState()
        path.addClip()
        PadInk.colour(PadInk.shade(c, 0.38)).setFill()
        path.bounds.fill()
        if lip > 0 { Self.moved(path, 0, -lip).addClip() }
        PadInk.colour(PadInk.tint(c, flat ? 0.3 : 0.62)).setFill()
        path.bounds.fill()
        let top = PadInk.tint(c, flat ? 0.06 : 0.2), foot = PadInk.shade(c, flat ? 0.06 : 0.17)
        NSGradient(starting: PadInk.colour(top), ending: PadInk.colour(foot))?.draw(in: Self.moved(path, 0, 0.9), angle: 90)
        NSGraphicsContext.restoreGraphicsState()
    }

    /// A round button as a glossy dome on a short wall. Pressed, it sinks to
    /// the foot of the wall, darkens toward the accent and glows.
    private func dome(_ centre: CGPoint, _ radius: CGFloat, _ c: Int, pressed: Bool, rise: CGFloat = 1.3) {
        let foot = Self.circle(CGPoint(x: centre.x, y: centre.y + rise), radius)
        let face = pressed ? foot : Self.circle(centre, radius)
        let colour = pressed ? PadInk.mix(c, PadInk.tint(accent, 0.12), 0.82) : c
        if pressed {
            // The light leaks out round a held button.
            NSGraphicsContext.saveGraphicsState()
            glow(PadInk.tint(accent, 0.45), 5, 1)
            PadInk.colour(PadInk.tint(accent, 0.5)).setStroke()
            foot.lineWidth = 3
            foot.stroke()
            NSGraphicsContext.restoreGraphicsState()
        }
        PadInk.colour(PadInk.line).setStroke()
        for edge in [foot, face] { edge.lineWidth = 2; edge.stroke() }
        PadInk.colour(PadInk.shade(c, 0.45)).setFill()
        foot.fill()
        NSGradient(colors: [PadInk.colour(PadInk.tint(colour, pressed ? 0.3 : 0.5)), PadInk.colour(colour), PadInk.colour(PadInk.shade(colour, 0.32))],
                   atLocations: [0, 0.45, 1], colorSpace: .sRGB)?
            .draw(in: face, relativeCenterPosition: NSPoint(x: -0.3, y: -0.45))
        if !pressed {
            // The light on it: a small bright spot up and to the left.
            NSColor(white: 1, alpha: 0.75).setFill()
            NSBezierPath(ovalIn: CGRect(x: centre.x - radius * 0.55, y: centre.y - radius * 0.68, width: radius * 0.62, height: radius * 0.44)).fill()
        }
    }

    /// A small button set into the body: a dark slot with light caught under
    /// its lower edge; pressed, lit in the accent.
    private func slot(_ rect: CGRect, shell: Int, pressed: Bool = false) {
        let path = Self.round(rect, min(rect.width, rect.height) / 2)
        NSColor(white: 1, alpha: 0.38).setFill()
        Self.moved(path, 0, 0.8).fill()
        if pressed {
            NSGraphicsContext.saveGraphicsState()
            glow(accent, 3.5)
            PadInk.colour(PadInk.tint(accent, 0.25)).setFill()
            path.fill()
            NSGraphicsContext.restoreGraphicsState()
        } else {
            PadInk.colour(PadInk.mix(shell, PadInk.luma(shell) > 0.3 ? 0x000000 : 0xffffff, PadInk.luma(shell) > 0.3 ? 0.5 : 0.3)).setFill()
            path.fill()
        }
    }

    /// A stick: a dark well, a ring of light round it if the pad has one, and
    /// a domed cap that slides the way it is pushed, its bright spot with it.
    private func stick(_ centre: CGPoint, lean: CGPoint, cap: Int, ring: Int?, shell: Int, lit: Bool) {
        let well = Self.circle(centre, 9)
        PadInk.colour(PadInk.line).setStroke()
        well.lineWidth = 2
        well.stroke()
        NSGradient(starting: PadInk.colour(PadInk.shade(shell, 0.72)), ending: PadInk.colour(PadInk.shade(shell, 0.5)))?.draw(in: well, angle: 90)
        if let ring {
            // The ring glows by itself, and brighter in the accent while the stick is moved.
            let band = Self.circle(centre, 7.4)
            NSGraphicsContext.saveGraphicsState()
            well.addClip()
            glow(lit ? accent : ring, lit ? 3.5 : 2.5, 1)
            PadInk.colour(lit ? PadInk.tint(accent, 0.35) : PadInk.tint(ring, 0.25)).setStroke()
            band.lineWidth = 2.2
            band.stroke()
            NSGraphicsContext.restoreGraphicsState()
        } else if lit {
            NSGraphicsContext.saveGraphicsState()
            well.addClip()
            glow(accent, 3.5, 1)
            PadInk.colour(PadInk.tint(accent, 0.2)).setStroke()
            let band = Self.circle(centre, 7.6)
            band.lineWidth = 1.6
            band.stroke()
            NSGraphicsContext.restoreGraphicsState()
        }
        let at = CGPoint(x: centre.x + lean.x * 3, y: centre.y + lean.y * 3), radius: CGFloat = 5.4
        let face = Self.circle(at, radius)
        NSGraphicsContext.saveGraphicsState()
        let under = NSShadow()
        under.shadowColor = NSColor(white: 0, alpha: 0.55)
        under.shadowBlurRadius = 2
        under.shadowOffset = NSSize(width: -lean.x * 1.2, height: -1.2 + lean.y * 1.2)
        under.set()
        PadInk.colour(PadInk.line).setStroke()
        face.lineWidth = 2
        face.stroke()
        NSGraphicsContext.restoreGraphicsState()
        let colour = lit ? PadInk.mix(cap, accent, 0.3) : cap
        NSGradient(colors: [PadInk.colour(PadInk.tint(colour, 0.42)), PadInk.colour(colour), PadInk.colour(PadInk.shade(colour, 0.34))],
                   atLocations: [0, 0.5, 1], colorSpace: .sRGB)?
            .draw(in: face, relativeCenterPosition: NSPoint(x: -0.3 + lean.x * 0.3, y: -0.4 + lean.y * 0.3))
        // The hollow the thumb sits in: dark at its top, light at its foot.
        let hollow = Self.circle(at, 2.9)
        NSGradient(starting: PadInk.colour(PadInk.shade(colour, 0.26)), ending: PadInk.colour(PadInk.tint(colour, 0.22)))?.draw(in: hollow, angle: 90)
        NSColor(white: 1, alpha: 0.7).setFill()
        NSBezierPath(ovalIn: CGRect(x: at.x - 3.9 + lean.x * 0.8, y: at.y - 4.3 + lean.y * 0.8, width: 2.6, height: 1.7)).fill()
    }

    /// The d-pad: a bevelled cross in a shallow round dish. A pressed arm
    /// tips down: it darkens, loses its rim and glows.
    private func cross(_ centre: CGPoint, _ c: Int, shell: Int, up: Bool, down: Bool, left: Bool, right: Bool) {
        let reach: CGFloat = 8.4, half: CGFloat = 3.1
        NSColor(white: 0, alpha: 0.13).setFill()
        Self.circle(centre, reach + 2).fill()
        NSColor(white: 1, alpha: 0.22).setStroke()
        let dish = NSBezierPath()
        dish.appendArc(withCenter: centre, radius: reach + 2, startAngle: 20, endAngle: 160)
        dish.lineWidth = 0.8
        dish.stroke()
        let shape = Self.round(CGRect(x: centre.x - half, y: centre.y - reach, width: half * 2, height: reach * 2), 1.6)
        shape.append(Self.round(CGRect(x: centre.x - reach, y: centre.y - half, width: reach * 2, height: half * 2), 1.6))
        gloss(shape, c, lip: 1.1)
        NSGraphicsContext.saveGraphicsState()
        shape.addClip()
        for (dx, dy, pressed) in [(0, -1, up), (0, 1, down), (-1, 0, left), (1, 0, right)] as [(CGFloat, CGFloat, Bool)] where pressed {
            let arm = CGRect(x: centre.x + dx * (half + reach) / 2 - (dx == 0 ? half : (reach - half) / 2),
                             y: centre.y + dy * (half + reach) / 2 - (dy == 0 ? half : (reach - half) / 2),
                             width: dx == 0 ? half * 2 : reach - half, height: dy == 0 ? half * 2 : reach - half)
            NSGradient(starting: PadInk.colour(PadInk.mix(accent, 0x000000, 0.1)), ending: PadInk.colour(PadInk.tint(accent, 0.3)))?
                .draw(in: arm, angle: dx == 0 ? (dy < 0 ? 90 : -90) : (dx < 0 ? 0 : 180))
        }
        NSGraphicsContext.restoreGraphicsState()
        // The dimple in its middle.
        NSColor(white: 1, alpha: 0.4).setFill()
        Self.circle(CGPoint(x: centre.x, y: centre.y + 0.6), 1.5).fill()
        PadInk.colour(PadInk.shade(c, 0.3)).setFill()
        Self.circle(centre, 1.5).fill()
    }

    // MARK: the pad

    private func pad(_ p: Pose, kind: PadArt.Kind, ink: [Character: Int]) {
        let r = p.held, mid = Self.pad.width / 2
        func part(_ letter: Character, _ fallback: Int) -> Int { ink[letter] ?? fallback }
        // (A shell as dark as the line round its parts would swallow them: it is drawn a little paler.)
        let own = part("o", 0x4d4d55)
        let shell = PadInk.luma(own) < 0.2 ? PadInk.mix(own, 0xffffff, 0.12) : own
        let shoulder = part("t", PadInk.mix(shell, PadInk.luma(shell) > 0.5 ? 0x70707a : 0xa0a0aa, 0.3))
        let small = part("m", part("+", 0x80808a))
        let body = kind == .six ? Self.slab : Self.gripped

        // The shoulders, which the body stands in front of. On a six-button
        // pad the two shoulders are the triggers, and Z and C the bumpers.
        var behind: [(path: NSBezierPath, colour: Int, squeeze: CGFloat, held: Bool, right: Bool)] = []
        for right in [false, true] {
            func side(_ path: NSBezierPath) -> NSBezierPath { right ? Self.mirror(path) : path }
            let squeeze = right ? p.rt : p.lt, bumper = right ? r.rb : r.lb
            if kind == .six {
                behind.append((side(Self.round(CGRect(x: 9, y: 9.5, width: 24, height: 12), 4.5)), shoulder, squeeze, false, right))
                continue
            }
            behind.append((side(Self.round(CGRect(x: 14.5, y: 2.5, width: 15, height: 14), 4.5)), PadInk.shade(shoulder, 0.08), squeeze, false, right))
            behind.append((side(Self.round(CGRect(x: 9.5, y: 8, width: 25, height: 12), 4.5)), shoulder, 0, bumper, right))
            if let extra = ink["4"] { behind.append((side(Self.round(CGRect(x: 35.5, y: 10.5, width: 6, height: 8), 2)), extra, 0, false, right)) }
        }

        // First what lies under all of it: a soft shadow, and a pale edge so
        // that a dark pad is not lost on a dark wallpaper.
        let outline = [body] + behind.map(\.path)
        NSGraphicsContext.saveGraphicsState()
        let under = NSShadow()
        under.shadowColor = NSColor(white: 0, alpha: 0.4)
        under.shadowBlurRadius = 3.5
        under.shadowOffset = NSSize(width: 0, height: -2)
        under.set()
        PadInk.colour(PadInk.line).set()
        for path in outline { path.lineWidth = 2; path.stroke(); path.fill() }
        NSGraphicsContext.restoreGraphicsState()
        NSColor(white: 1, alpha: 0.5).setStroke()
        for path in outline { path.lineWidth = 3.4; path.stroke() }

        for piece in behind {
            // A held bumper sinks and lights; a trigger fills from its outer end as it is squeezed.
            let path = piece.held ? Self.moved(piece.path, 0, 1.6) : piece.path
            gloss(path, piece.held ? PadInk.mix(piece.colour, accent, 0.7) : piece.colour, glowing: piece.held || piece.squeeze > 0 ? accent : nil)
            guard piece.squeeze > 0 else { continue }
            NSGraphicsContext.saveGraphicsState()
            path.addClip()
            let box = path.bounds, wide = box.width * piece.squeeze
            NSGradient(starting: PadInk.colour(PadInk.tint(accent, 0.35)), ending: PadInk.colour(PadInk.shade(accent, 0.1)))?
                .draw(in: CGRect(x: piece.right ? box.maxX - wide : box.minX, y: box.minY, width: wide, height: box.height), angle: 90)
            NSGraphicsContext.restoreGraphicsState()
        }

        gloss(body, shell, lip: 2)
        // The sheen across its brow.
        NSGraphicsContext.saveGraphicsState()
        body.addClip()
        NSGradient(starting: NSColor(white: 1, alpha: 0.2), ending: NSColor(white: 1, alpha: 0))?
            .draw(in: CGRect(x: 0, y: body.bounds.minY, width: Self.pad.width, height: 20), angle: 90)
        NSGraphicsContext.restoreGraphicsState()

        let cap = part("s", 0x3a3b44), dpad = part("+", 0x3a3b44)
        if kind == .six {
            // (An M30's d-pad may say it is a stick: it lights the same arms.)
            cross(CGPoint(x: 23, y: 36), dpad, shell: shell, up: r.up || p.left.y < -0.4, down: r.down || p.left.y > 0.4,
                  left: r.leftPad || p.left.x < -0.4, right: r.rightPad || p.left.x > 0.4)
            for (i, letter) in ["X", "Y", "Z"].enumerated() {
                dome(CGPoint(x: 55 + CGFloat(i) * 10, y: 30.5 - CGFloat(i) * 2), 3.7, part(Character(letter), small), pressed: [r.x, r.y, r.lb][i])
            }
            for (i, letter) in ["A", "B", "C"].enumerated() {
                dome(CGPoint(x: 52.5 + CGFloat(i) * 10, y: 43.5 - CGFloat(i) * 2), 4.1, part(Character(letter), small), pressed: [r.a, r.b, r.rb][i])
            }
            slot(CGRect(x: mid - 6.5, y: 23.5, width: 5, height: 2.6), shell: shell, pressed: r.select)
            slot(CGRect(x: mid + 1.5, y: 23.5, width: 5, height: 2.6), shell: shell, pressed: r.start)
            dome(CGPoint(x: mid, y: 32), 2, part("h", small), pressed: false, rise: 0.7)
            return
        }

        // The parts lie where this pad has them: its left stick over its
        // d-pad (Xbox, 8BitDo's Ultimate), or the other way round (Sony's).
        let high = CGPoint(x: 21, y: 27.5), low = CGPoint(x: 33, y: 43.5)
        let stickAt = kind == .level ? low : high, crossAt = kind == .level ? high : low
        stick(stickAt, lean: p.left, cap: cap, ring: ink["r"], shell: shell, lit: p.moving)
        cross(crossAt, dpad, shell: shell, up: r.up, down: r.down, left: r.leftPad, right: r.rightPad)
        stick(CGPoint(x: Self.pad.width - low.x, y: low.y), lean: p.right, cap: cap, ring: ink["r"], shell: shell, lit: p.scrolling)
        let faces = CGPoint(x: Self.pad.width - high.x, y: high.y - 0.5), apart: CGFloat = 6.3
        dome(CGPoint(x: faces.x, y: faces.y - apart), 3.6, part("Y", small), pressed: r.y)
        dome(CGPoint(x: faces.x - apart, y: faces.y), 3.6, part("X", small), pressed: r.x)
        dome(CGPoint(x: faces.x + apart, y: faces.y), 3.6, part("B", small), pressed: r.b)
        dome(CGPoint(x: faces.x, y: faces.y + apart), 3.6, part("A", small), pressed: r.a)

        if kind == .level {
            // Sony's: a touch pad between create and options, and the PS button under it.
            gloss(Self.round(CGRect(x: mid - 10.5, y: 18.5, width: 21, height: 11), 3), part("p", PadInk.shade(shell, 0.1)), flat: true)
            slot(CGRect(x: mid - 15.5, y: 18, width: 2.6, height: 4.4), shell: shell, pressed: r.select)
            slot(CGRect(x: mid + 12.9, y: 18, width: 2.6, height: 4.4), shell: shell, pressed: r.start)
            dome(CGPoint(x: mid, y: 35), 2, part("h", small), pressed: false, rise: 0.7)
        } else {
            // Home at the top of the middle with select and start beside it,
            // and under those the small buttons a pad may have (8BitDo's
            // star, square and profile), which the Mac is not told of.
            dome(CGPoint(x: mid, y: 20.5), 2.8, part("h", small), pressed: false, rise: 0.9)
            slot(CGRect(x: mid - 11.5, y: 19.4, width: 5, height: 2.6), shell: shell, pressed: r.select)
            slot(CGRect(x: mid + 6.5, y: 19.4, width: 5, height: 2.6), shell: shell, pressed: r.start)
            if ink["4"] != nil {
                slot(CGRect(x: mid - 5.6, y: 26.5, width: 2.8, height: 2.8), shell: shell)
                slot(CGRect(x: mid + 2.8, y: 26.5, width: 2.8, height: 2.8), shell: shell)
                slot(CGRect(x: mid - 2.2, y: 32, width: 4.4, height: 2.4), shell: shell)
            }
        }
    }

    // MARK: the words

    /// What the held parts are doing.
    private func words(_ p: Pose) -> [String] {
        let r = p.held
        let dpad = r.up || r.down || r.leftPad || r.rightPad
        var out: [String] = []
        if r.select { out.append(r.start ? "swap" : "+ start: swap") } else if r.start { out.append("esc") }
        if p.moving { out.append(r.y ? "aim" : "move") }
        if p.scrolling { out.append("scroll") }
        if p.lt > 0 { out.append("lens") }
        if r.rt > 0 || r.a { out.append("click") }
        if r.rb { out.append("right click") }
        if dpad { out.append(r.lb ? "arrows" : "prompts") } else if r.lb { out.append("+ \u{271A}: arrows") }
        if r.b { out.append("speak") }
        if r.x { out.append("enter") }
        if r.y { out.append("menu") }
        return out
    }

    /// A dark plate lit from above, as Menu Band's popover chrome is: a soft
    /// shadow, a pale edge, a charcoal face and a bright line along its top.
    private func plate(_ box: CGRect, radius: CGFloat) {
        let path = Self.round(box, radius)
        NSGraphicsContext.saveGraphicsState()
        let under = NSShadow()
        under.shadowColor = NSColor(white: 0, alpha: 0.35)
        under.shadowBlurRadius = 3
        under.shadowOffset = NSSize(width: 0, height: -1.5)
        under.set()
        NSColor(white: 1, alpha: 0.5).setFill()
        Self.round(box.insetBy(dx: -0.7, dy: -0.7), radius + 0.7).fill()
        NSGraphicsContext.restoreGraphicsState()
        NSGradient(starting: NSColor(srgbRed: 0.24, green: 0.25, blue: 0.29, alpha: 0.97), ending: NSColor(srgbRed: 0.1, green: 0.1, blue: 0.13, alpha: 0.97))?
            .draw(in: path, angle: 90)
        NSGraphicsContext.saveGraphicsState()
        path.addClip()
        NSColor(white: 1, alpha: 0.28).setStroke()
        let edge = Self.moved(path, 0, 0.8)
        edge.lineWidth = 0.8
        edge.stroke()
        NSGraphicsContext.restoreGraphicsState()
    }

    /// A tag with its middle at `x` and its top at `y`.
    private func tag(_ text: String, x: CGFloat, y: CGFloat) {
        let line = NSAttributedString(string: text, attributes: [.font: Self.tagFont, .foregroundColor: NSColor.white])
        let size = line.size()
        let wide = (size.width + 12).rounded(.up), box = CGRect(x: (x - wide / 2).rounded(), y: y, width: wide, height: 14)
        plate(box, radius: 7)
        line.draw(at: CGPoint(x: box.midX - size.width / 2, y: box.midY - size.height / 2))
    }

    /// The list: the pad's name, then each part and what it does, two to a row.
    private func list(_ kind: PadArt.Kind, in box: CGRect) {
        plate(box.insetBy(dx: 1, dy: 1), radius: 8)

        let middle = NSMutableParagraphStyle()
        middle.alignment = .center
        middle.lineBreakMode = .byTruncatingMiddle
        // (Nearly every pad is a "Wireless Controller": the words that tell them apart are the others.)
        let whole = PadArt.name(said)
        let short = whole.split(separator: " ").filter { !["wireless", "controller"].contains($0.lowercased()) }.joined(separator: " ")
        NSAttributedString(string: short.isEmpty ? whole : short, attributes: [
            .font: Self.nameFont, .foregroundColor: NSColor.white, .paragraphStyle: middle,
        ]).draw(in: CGRect(x: box.minX + 7, y: box.minY + 5, width: box.width - 14, height: 12))

        let rows = Self.list(kind), half = (box.width - 12) / 2
        for (i, row) in rows.enumerated() {
            let alone = i == rows.count - 1 && i % 2 == 0 // the last, if odd, has the row to itself
            let x = box.minX + 7 + (i % 2 == 0 ? 0 : half), y = box.minY + 19 + CGFloat(i / 2) * Self.rowHigh
            let key = NSAttributedString(string: row.0, attributes: [.font: Self.keyFont, .foregroundColor: NSColor(white: 1, alpha: 0.55)])
            let word = NSAttributedString(string: row.1, attributes: [.font: Self.wordFont, .foregroundColor: NSColor.white])
            if alone {
                let wide = key.size().width + 4 + word.size().width
                key.draw(at: CGPoint(x: (box.midX - wide / 2).rounded(), y: y))
                word.draw(at: CGPoint(x: (box.midX - wide / 2).rounded() + key.size().width + 4, y: y))
            } else {
                key.draw(at: CGPoint(x: x, y: y))
                word.draw(at: CGPoint(x: x + key.size().width + 3, y: y))
            }
        }
    }

    override func draw(_ dirtyRect: NSRect) {
        let kind = PadArt.look(said).kind
        let listHigh = Self.listHeight(kind)
        accent = PadInk.hex(.controlAccentColor)
        // Folded, the pad and its tag are all there is. Open, the list is
        // under them, or over them when the pad keeps the panel's foot.
        let top: CGFloat = open && above ? listHigh + 4 : 0
        let origin = CGPoint(x: ((bounds.width - Self.pad.width) / 2).rounded(), y: top + 2)
        NSGraphicsContext.saveGraphicsState()
        let place = NSAffineTransform()
        place.translateX(by: origin.x, yBy: origin.y)
        place.concat()
        pad(pose, kind: kind, ink: PadArt.hexes(said))
        NSGraphicsContext.restoreGraphicsState()

        var tags = words(pose)
        let space = bounds.width - 14
        func wide(_ these: [String]) -> CGFloat {
            NSAttributedString(string: these.joined(separator: " · "), attributes: [.font: Self.tagFont]).size().width
        }
        while tags.count > 1, wide(tags) > space { tags.removeLast() }
        if !tags.isEmpty { tag(tags.joined(separator: " · "), x: bounds.midX, y: origin.y + Self.pad.height + 4) }

        if open {
            list(kind, in: CGRect(x: 1, y: above ? 0 : PadDeck.size.height + 4, width: bounds.width - 2, height: listHigh))
        }
    }
}

// MARK: - The trail

/// The pointer's last third of a second, as a line that thins and fades
/// behind it. One clear panel over the screen the pointer is on, repainted
/// only where the trail lies.
final class PadTrail {
    static let shared = PadTrail()
    private init() {}

    static let life: TimeInterval = 0.34
    private var panel: NSPanel?
    private var face: PadTrailView?
    private var last = CGPoint.zero

    func sample(_ cg: CGPoint, at now: TimeInterval) {
        let point = PadScreen.cocoa(cg)
        let moved = abs(point.x - last.x) > 0.5 || abs(point.y - last.y) > 0.5
        guard moved || !(face?.points.isEmpty ?? true) else { return }
        guard let screen = NSScreen.screens.first(where: { $0.frame.contains(point) }) ?? NSScreen.main else { return }
        let panel = self.panel ?? {
            let made = PadScreen.panel(screen.frame)
            let view = PadTrailView(frame: CGRect(origin: .zero, size: screen.frame.size))
            view.autoresizingMask = [.width, .height]
            made.contentView = view
            face = view
            self.panel = made
            return made
        }()
        guard let face else { return }
        if panel.frame != screen.frame {
            panel.setFrame(screen.frame, display: false)
            face.points.removeAll() // a trail does not cross between screens
        }
        let before = face.reach
        if moved {
            last = point
            face.points.append((at: CGPoint(x: point.x - screen.frame.minX, y: point.y - screen.frame.minY), time: now))
        }
        face.points.removeAll { now - $0.time > Self.life }
        face.now = now
        if face.points.count < 2 {
            if panel.isVisible, !moved { panel.orderOut(nil) }
        } else if !panel.isVisible {
            panel.orderFrontRegardless()
        }
        face.setNeedsDisplay(before.union(face.reach))
    }

    func clear() {
        face?.points.removeAll()
        panel?.orderOut(nil)
    }
}

private final class PadTrailView: NSView {
    var points: [(at: CGPoint, time: TimeInterval)] = []
    var now: TimeInterval = 0

    /// The box the trail lies in, with room for its width.
    var reach: CGRect {
        guard let first = points.first else { return .zero }
        var box = CGRect(origin: first.at, size: .zero)
        for point in points { box = box.union(CGRect(origin: point.at, size: .zero)) }
        return box.insetBy(dx: -12, dy: -12)
    }

    override func draw(_ dirtyRect: NSRect) {
        guard points.count > 1 else { return }
        let accent = NSColor.controlAccentColor
        for i in 1..<points.count {
            let age = CGFloat((now - points[i].time) / PadTrail.life)
            let fresh = max(0, 1 - age)
            let segment = NSBezierPath()
            segment.move(to: points[i - 1].at)
            segment.line(to: points[i].at)
            segment.lineCapStyle = .round
            segment.lineWidth = 2 + 9 * fresh
            accent.withAlphaComponent(0.5 * fresh * fresh).setStroke()
            segment.stroke()
            segment.lineWidth = 1 + 2.5 * fresh
            NSColor.white.withAlphaComponent(0.7 * fresh).setStroke()
            segment.stroke()
        }
    }
}

// MARK: - Pad art

/// A small drawing of the pad in the hand, the same drawings rax makes
/// (rax/pad-art.mjs: keep the two tables alike). A pad says little of itself:
/// a name and the kind GameController takes it for, nothing of its colour. So
/// one known by name is drawn in the colours it is sold in, and one that is
/// not wears a tint made from its name.
///
/// The letters: o the body, + the d-pad, s a stick, h the middle button, and
/// A B X Y (Z C on a six-button pad) the face buttons where they lie.
enum PadArt {
    private static let grips = [
        "..ooo.....ooo..", ".ooooooooooooo.", "ooo+ooooooYoooo", "oo+++oohoXoBooo",
        "ooo+ooooooAoooo", "oooosooooosoooo", ".ooo.......ooo.", ".oo.........oo.",
    ]
    private static let slab = [
        "...............", ".ooooooooooooo.", "ooo+ooooooYoooo", "oo+++oohoXoBooo",
        "ooo+ooooooAoooo", ".ooooooooooooo.", "...............", "...............",
    ]
    private static let six = [
        "...............", ".ooooooooooooo.", "ooo+ooooXoYoZoo", "oo+++ohoooooooo",
        "ooo+ooooAoBoCoo", ".ooooooooooooo.", "...............", "...............",
    ]

    private static let dark = 0x26272e, light = 0xe9e9ee
    private static func faces(_ c: Int) -> [Character: Int] { ["A": c, "B": c, "X": c, "Y": c, "Z": c, "C": c] }
    /// 8BitDo's Ultimate 2 Wireless in the colours it is sold in. A pad does
    /// not say which it is, so one of them is chosen here: `ultimate2Way`.
    /// Besides the letters of the drawing: r the ring of light round each
    /// stick, t the shoulders, m the small middle buttons, and 4 the small
    /// bumpers inside the shoulders (a pad with a 4 also has the star, square
    /// and profile buttons under its home button).
    static let ultimate2Way = "clear blue"
    private static let ultimate2: [String: [Character: Int]] = [
        // The N64 30th one: a clear blue shell, clear white shoulders and d-pad, grey sticks.
        "clear blue": ["o": 0x2bb4cc, "+": 0xe6eef0, "s": 0xd5d8de, "r": 0x7ae8f0, "h": 0x5fd0e2, "m": 0x5fd0e2,
                       "t": 0xe3e8ea, "4": 0xe3e8ea, "A": 0x1faa55, "B": 0xf33321, "X": 0x366cf8, "Y": 0xfbc522],
        "white": ["o": 0xf2f2f4, "+": 0x26262a, "s": 0x2e2e33, "r": 0xff9a3c, "h": 0xe4e4e8, "m": 0xe4e4e8,
                  "t": 0xe9e9ec, "4": 0xe9e9ec].merging(faces(0x1d1d21)) { a, _ in a },
        "black": ["o": 0x2a2a2e, "+": 0x1a1a1d, "s": 0x222226, "r": 0xff9a3c, "h": 0x3a3a40, "m": 0x3a3a40,
                  "t": 0x333338, "4": 0x333338].merging(faces(0x1a1a1d)) { a, _ in a },
        "purple": ["o": 0x4a3760, "+": 0x1d1d22, "s": 0x2e2e33, "r": 0xff9a3c, "h": 0x5b4576, "m": 0x5b4576,
                   "t": 0x3f2f52, "4": 0x3f2f52].merging(faces(0x2a2233)) { a, _ in a },
        "green": ["o": 0x8fd140, "+": 0x5f5f5f, "s": 0x55544f, "r": 0xff9a3c, "h": 0xa2dd55, "m": 0xa2dd55,
                  "t": 0x7fc032, "4": 0x7fc032].merging(faces(0x4a4a4a)) { a, _ in a },
    ]

    /// [what its name matches, shape, colours]
    private static let models: [(String, [String], [Character: Int])] = [
        ("m30", six, ["o": dark, "+": 0x8d8f99, "h": 0xe0483e].merging(faces(0x9a9ca6)) { a, _ in a }),
        ("ultimate 2", grips, ultimate2[ultimate2Way] ?? [:]),
        ("ultimate", grips, ["o": light, "+": 0x3a3b44, "s": 0x3a3b44, "h": 0xff9a3c].merging(faces(0x4a4b55)) { a, _ in a }),
        ("pro 2|sn30|sf30|snes", grips, ["o": 0xbfc0c8, "+": 0x4a4b55, "s": 0x4a4b55, "h": 0x7a7c88, "A": 0xe0483e, "B": 0xf2c230, "X": 0x3f8fe0, "Y": 0x4fb06a]),
        ("8bitdo", grips, ["o": 0xbfc0c8, "+": 0x4a4b55, "s": 0x4a4b55, "h": 0xe0483e].merging(faces(0x4a4b55)) { a, _ in a }),
        ("dualsense", grips, ["o": light, "+": 0x3a3b44, "s": 0x3a3b44, "h": 0x3f8fe0, "A": 0x7aa7e8, "B": 0xe86a6a, "X": 0xd88ad0, "Y": 0x5fc9a0]),
        ("dualshock|playstation", grips, ["o": 0x2e3140, "+": 0x6c7086, "s": 0x6c7086, "h": 0x3f8fe0, "A": 0x7aa7e8, "B": 0xe86a6a, "X": 0xd88ad0, "Y": 0x5fc9a0]),
        ("pro controller|switch pro", grips, ["o": 0x3a3b42, "+": 0x8d8f99, "s": 0x8d8f99, "h": 0x2ac8ff].merging(faces(0x8d8f99)) { a, _ in a }),
        ("joy-con|nintendo", slab, ["o": 0x2ab8e8, "+": dark, "h": 0xff5a4d].merging(faces(dark)) { a, _ in a }),
        ("xbox", grips, ["o": dark, "+": 0x6c7086, "s": 0x6c7086, "h": light, "A": 0x6bc04b, "B": 0xe0483e, "X": 0x3f8fe0, "Y": 0xf2c230]),
    ]

    /// The name alone: `said` is "name\nkind".
    static func name(_ said: String) -> String {
        let name = said.split(separator: "\n").first.map(String.init) ?? ""
        return name.isEmpty ? "controller" : name
    }

    /// The same pad is always the same colour, and a muted one.
    private static func tint(_ said: String) -> Int {
        var h: UInt32 = 2166136261
        for unit in said.unicodeScalars { h = (h ^ unit.value) &* 16777619 }
        let hue = Double(h % 360) / 60, c = 0.34, m = 0.36
        let x = c * (1 - abs(hue.truncatingRemainder(dividingBy: 2) - 1))
        let (r, g, b) = [(c, x, 0), (x, c, 0), (0, c, x), (0, x, c), (x, 0, c), (c, 0, x)][min(5, Int(hue))]
        return Int((r + m) * 255) << 16 | Int((g + m) * 255) << 8 | Int((b + m) * 255)
    }

    /// How a pad's parts are laid out: the left stick over the d-pad, the two sticks level, or six buttons and no sticks.
    enum Kind { case offset, level, six }

    /// For the deck's full drawing: the layout, and each part's colour.
    static func look(_ said: String) -> (kind: Kind, ink: [Character: NSColor]) {
        let lower = said.lowercased(), art = of(said, lit: [])
        let kind: Kind = lower.contains("m30") ? .six
            : lower.range(of: "dualsense|dualshock|playstation|sony", options: .regularExpression) != nil ? .level : .offset
        return (kind, art.ink)
    }

    private static func known(_ said: String) -> (String, [String], [Character: Int])? {
        let lower = said.lowercased()
        return models.first { lower.range(of: $0.0, options: .regularExpression) != nil }
    }

    /// Each part's colour as a number, for the deck's drawing.
    static func hexes(_ said: String) -> [Character: Int] {
        known(said)?.2 ?? ["o": tint(said), "+": dark, "s": dark, "h": light].merging(faces(dark)) { a, _ in a }
    }

    static func of(_ said: String, lit: [Character]) -> (rows: [[Character]], ink: [Character: NSColor]) {
        let known = known(said)
        var hex = hexes(said)
        for letter in lit where hex[letter] != nil { hex[letter] = 0xffffff }
        let ink = hex.mapValues { NSColor(srgbRed: CGFloat(($0 >> 16) & 255) / 255, green: CGFloat(($0 >> 8) & 255) / 255,
                                          blue: CGFloat($0 & 255) / 255, alpha: 1) }
        return ((known?.1 ?? grips).map(Array.init), ink)
    }
}
