import AppKit
import CoreGraphics

// What Pad Hand shows while a controller is awake: the deck, a drawing of the
// pad that moves as the pad does and names what each part is for, and the
// trail the pointer leaves. Both take no clicks and are gone when the pad
// rests. Main-thread only.

// MARK: - The deck

/// The pad, drawn live: sticks lean, triggers fill, buttons light, and under
/// each is the thing it does. It sits under MacPal when there is one on
/// screen, as the pal's own pad, and low in the middle of the screen when
/// there is not.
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

    static let head: CGFloat = 30 // the strip that names the pad
    static let size = CGSize(width: 372, height: 168 + head)
    private var panel: NSPanel?
    private var face: PadDeckView?
    private var shown = false

    /// `said`: what the pad says of itself (its name, and the kind
    /// GameController takes it for), which chooses its drawing.
    func show(said: String = "") {
        face?.said = said
        guard !shown else { return }
        shown = true
        let panel = self.panel ?? {
            let made = PadScreen.panel(CGRect(origin: .zero, size: Self.size))
            let view = PadDeckView(frame: CGRect(origin: .zero, size: Self.size))
            view.said = said
            made.contentView = view
            face = view
            self.panel = made
            return made
        }()
        panel.setFrameOrigin(place())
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
        face.reading = reading
    }

    /// Under the pal, or over it when the pal sits at the foot of the screen.
    private func place() -> CGPoint {
        let size = Self.size
        if let pal = palFrame(),
           let screen = NSScreen.screens.first(where: { $0.frame.intersects(pal) }) {
            let area = screen.visibleFrame
            var origin = CGPoint(x: pal.minX, y: pal.minY - size.height - 8)
            if origin.y < area.minY { origin.y = pal.maxY + 8 }
            origin.x = min(max(origin.x, area.minX + 8), area.maxX - size.width - 8)
            origin.y = min(max(origin.y, area.minY + 8), area.maxY - size.height - 8)
            return origin
        }
        let pointer = PadScreen.cocoa(CGEvent(source: nil)?.location ?? .zero)
        let area = (NSScreen.screens.first { $0.frame.contains(pointer) } ?? NSScreen.main)?.visibleFrame ?? .zero
        return CGPoint(x: area.midX - size.width / 2, y: area.minY + 40)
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
}

private final class PadDeckView: NSView {
    var reading = PadDeck.Reading() { didSet { needsDisplay = true } }
    var said = "" { didSet { if said != oldValue { needsDisplay = true } } }
    override var isFlipped: Bool { true } // laid out from the top, as it reads

    private let ink = NSColor.white
    private var accent: NSColor { .controlAccentColor }
    private let caption = NSFont.monospacedSystemFont(ofSize: 9.5, weight: .medium)

    private func words(_ text: String, at centre: CGPoint, lit: Bool = false) {
        let line = NSAttributedString(string: text, attributes: [
            .font: caption, .foregroundColor: ink.withAlphaComponent(lit ? 1 : 0.6),
        ])
        let size = line.size()
        // (On a pale pad a white word is lost: each stands on a dark tab of its own.)
        NSColor(white: 0.05, alpha: 0.72).setFill()
        NSBezierPath(roundedRect: CGRect(x: centre.x - size.width / 2 - 4, y: centre.y - size.height / 2 - 1, width: size.width + 8, height: size.height + 2),
                     xRadius: 5, yRadius: 5).fill()
        line.draw(at: CGPoint(x: centre.x - size.width / 2, y: centre.y - size.height / 2))
    }

    /// A part of the pad in its own colour, lit in the accent while it is used.
    private func part(_ letter: Character, lit: Bool) -> NSColor { lit ? accent : (look.ink[letter] ?? ink.withAlphaComponent(0.4)) }
    private var look: (kind: PadArt.Kind, ink: [Character: NSColor]) = (.offset, [:])

    private func pill(_ rect: CGRect, lit: Bool, fill: CGFloat? = nil) {
        let path = NSBezierPath(roundedRect: rect, xRadius: rect.height / 2, yRadius: rect.height / 2)
        ink.withAlphaComponent(0.13).setFill()
        path.fill()
        if let fill, fill > 0.01 {
            // A trigger fills from its outer end as it is squeezed.
            NSGraphicsContext.saveGraphicsState()
            path.addClip()
            accent.setFill()
            CGRect(x: rect.minX, y: rect.minY, width: rect.width * fill, height: rect.height).fill()
            NSGraphicsContext.restoreGraphicsState()
        } else if lit {
            accent.setFill()
            path.fill()
        }
    }

    private func stick(_ centre: CGPoint, radius: CGFloat, lean: CGPoint) {
        let ring = NSBezierPath(ovalIn: CGRect(x: centre.x - radius, y: centre.y - radius,
                                               width: radius * 2, height: radius * 2))
        NSColor(white: 0, alpha: 0.28).setFill() // the well the stick sits in
        ring.fill()
        NSColor(white: 0, alpha: 0.35).setStroke()
        ring.lineWidth = 1
        ring.stroke()
        // The stick's y is up; the view's is down.
        let reach = radius - 9
        let knob = CGPoint(x: centre.x + lean.x * reach, y: centre.y - lean.y * reach)
        let moved = abs(lean.x) > 0.15 || abs(lean.y) > 0.15
        if moved {
            let arm = NSBezierPath()
            arm.move(to: centre)
            arm.line(to: knob)
            arm.lineWidth = 3
            arm.lineCapStyle = .round
            accent.withAlphaComponent(0.6).setStroke()
            arm.stroke()
        }
        part("s", lit: moved).setFill()
        NSBezierPath(ovalIn: CGRect(x: knob.x - 11, y: knob.y - 11, width: 22, height: 22)).fill()
        NSColor(white: 0, alpha: 0.3).setStroke()
        NSBezierPath(ovalIn: CGRect(x: knob.x - 11, y: knob.y - 11, width: 22, height: 22)).stroke()
    }

    private func dot(_ centre: CGPoint, _ letter: Character, lit: Bool, radius: CGFloat = 9) {
        part(letter, lit: lit).setFill()
        let face = NSBezierPath(ovalIn: CGRect(x: centre.x - radius, y: centre.y - radius, width: radius * 2, height: radius * 2))
        face.fill()
        NSColor(white: 0, alpha: 0.3).setStroke()
        face.stroke()
    }

    private func cross(_ centre: CGPoint, _ r: PadDeck.Reading) {
        let arm: CGFloat = 13
        part("+", lit: false).setFill()
        NSBezierPath(roundedRect: CGRect(x: centre.x - 6, y: centre.y - 6, width: 12, height: 12), xRadius: 2, yRadius: 2).fill()
        for (dx, dy, lit) in [(0, -1, r.up), (0, 1, r.down), (-1, 0, r.leftPad), (1, 0, r.rightPad)] as [(CGFloat, CGFloat, Bool)] {
            part("+", lit: lit).setFill()
            NSBezierPath(roundedRect: CGRect(x: centre.x + dx * arm - 6, y: centre.y + dy * arm - 6, width: 12, height: 12), xRadius: 3, yRadius: 3).fill()
        }
    }

    /// The pad's own outline, under its parts: a bar, and two grips where it has them.
    private func body(grips: Bool) {
        let shape = NSBezierPath(roundedRect: CGRect(x: 10, y: 42, width: 352, height: grips ? 88 : 84), xRadius: 40, yRadius: 40)
        if grips {
            shape.appendOval(in: CGRect(x: 8, y: 62, width: 112, height: 100))
            shape.appendOval(in: CGRect(x: 252, y: 62, width: 112, height: 100))
        }
        shape.windingRule = .nonZero
        (look.ink["o"] ?? NSColor(white: 0.3, alpha: 1)).setFill()
        shape.fill()
        NSColor(white: 1, alpha: 0.18).setStroke()
        shape.lineWidth = 1
        shape.stroke()
    }

    override func draw(_ dirtyRect: NSRect) {
        let r = reading
        NSColor(white: 0.06, alpha: 0.84).setFill()
        NSBezierPath(roundedRect: bounds, xRadius: 20, yRadius: 20).fill()

        // The pad in the hand: its drawing, its held buttons lit, and its name.
        let art = PadArt.of(said, lit: [("A", r.a), ("B", r.b), ("X", r.x), ("Y", r.y)].filter(\.1).map(\.0))
        let px: CGFloat = 2
        let name = NSAttributedString(string: PadArt.name(said), attributes: [
            .font: NSFont.monospacedSystemFont(ofSize: 11, weight: .semibold), .foregroundColor: ink.withAlphaComponent(0.9),
        ])
        let artWidth = CGFloat(art.rows[0].count) * px
        var x = (bounds.width - artWidth - 8 - name.size().width) / 2
        for (rowIndex, row) in art.rows.enumerated() {
            for (column, letter) in row.enumerated() {
                guard let colour = art.ink[letter] else { continue }
                colour.setFill()
                CGRect(x: x + CGFloat(column) * px, y: 11 + CGFloat(rowIndex) * px, width: px, height: px).fill()
            }
        }
        x += artWidth + 8
        name.draw(at: CGPoint(x: x, y: 19 - name.size().height / 2))
        // The rest was laid out before the strip: it sits under it.
        let down = NSAffineTransform()
        down.translateX(by: 0, yBy: PadDeck.head)
        down.concat()

        look = PadArt.look(said)
        body(grips: look.kind != .six)

        // Shoulders and triggers.
        pill(CGRect(x: 26, y: 12, width: 76, height: 7), lit: false, fill: r.lt)
        pill(CGRect(x: 26, y: 23, width: 76, height: 13), lit: r.lb)
        words("slow", at: CGPoint(x: 122, y: 15), lit: r.lt > 0.05)
        words("arrows", at: CGPoint(x: 64, y: 29.5), lit: r.lb)
        // The right trigger fills from the right, so it is drawn mirrored.
        NSGraphicsContext.saveGraphicsState()
        let mirror = NSAffineTransform()
        mirror.translateX(by: bounds.width, yBy: 0)
        mirror.scaleX(by: -1, yBy: 1)
        mirror.concat()
        pill(CGRect(x: 26, y: 12, width: 76, height: 7), lit: false, fill: r.rt)
        pill(CGRect(x: 26, y: 23, width: 76, height: 13), lit: r.rb)
        NSGraphicsContext.restoreGraphicsState()
        words("lens", at: CGPoint(x: bounds.width - 122, y: 15), lit: r.rt > 0.05)
        words("right", at: CGPoint(x: bounds.width - 64, y: 29.5), lit: r.rb)

        // The parts lie where this pad has them: its left stick over its d-pad
        // (Xbox, 8BitDo's Ultimate), the other way round (Sony's), or a bar
        // with a d-pad and six buttons and no sticks.
        let moving = abs(r.left.x) > 0.15 || abs(r.left.y) > 0.15, scrolling = abs(r.right.x) > 0.15 || abs(r.right.y) > 0.15
        let dpadLit = r.up || r.down || r.leftPad || r.rightPad
        if look.kind == .six {
            cross(CGPoint(x: 70, y: 86), r)
            words("prompts", at: CGPoint(x: 70, y: 118), lit: dpadLit)
            for (i, letter) in ["X", "Y", "Z"].enumerated() { dot(CGPoint(x: 246 + CGFloat(i) * 34, y: 70), Character(letter), lit: letter == "X" ? r.x : letter == "Y" ? r.y : false) }
            for (i, letter) in ["A", "B", "C"].enumerated() { dot(CGPoint(x: 246 + CGFloat(i) * 34, y: 100), Character(letter), lit: letter == "A" ? r.a : letter == "B" ? r.b : false) }
            words("enter", at: CGPoint(x: 246, y: 50), lit: r.x)
            words("menu", at: CGPoint(x: 280, y: 50), lit: r.y)
            words("click", at: CGPoint(x: 246, y: 120), lit: r.a)
            words("speak", at: CGPoint(x: 284, y: 120), lit: r.b)
        } else {
            let high = CGPoint(x: 64, y: 86), low = CGPoint(x: 142, y: 112)
            let stickAt = look.kind == .level ? low : high, crossAt = look.kind == .level ? high : low
            stick(stickAt, radius: look.kind == .level ? 24 : 30, lean: r.left)
            cross(crossAt, r)
            words("move", at: CGPoint(x: stickAt.x, y: stickAt.y + (look.kind == .level ? 36 : 44)), lit: moving)
            words("prompts", at: CGPoint(x: crossAt.x, y: crossAt.y + 36), lit: dpadLit)

            stick(CGPoint(x: 230, y: 116), radius: 24, lean: r.right)
            words("scroll", at: CGPoint(x: 230, y: 152), lit: scrolling)
            let faceCentre = CGPoint(x: 308, y: 86), gap: CGFloat = 21
            dot(CGPoint(x: faceCentre.x, y: faceCentre.y - gap), "Y", lit: r.y)
            dot(CGPoint(x: faceCentre.x, y: faceCentre.y + gap), "A", lit: r.a)
            dot(CGPoint(x: faceCentre.x - gap, y: faceCentre.y), "X", lit: r.x)
            dot(CGPoint(x: faceCentre.x + gap, y: faceCentre.y), "B", lit: r.b)
            words("menu", at: CGPoint(x: faceCentre.x, y: faceCentre.y - gap - 17), lit: r.y)
            words("click", at: CGPoint(x: faceCentre.x, y: faceCentre.y + gap + 17), lit: r.a)
            words("enter", at: CGPoint(x: faceCentre.x - gap - 26, y: faceCentre.y), lit: r.x)
            words("speak", at: CGPoint(x: faceCentre.x + gap + 26, y: faceCentre.y), lit: r.b)
        }

        // Select, home and start, in the middle.
        pill(CGRect(x: 158, y: 62, width: 18, height: 8), lit: r.select)
        pill(CGRect(x: 196, y: 62, width: 18, height: 8), lit: r.start)
        dot(CGPoint(x: 186, y: 84), "h", lit: false, radius: 6)
        words(r.select ? "+ start: hand over" : "esc · tap home: app", at: CGPoint(x: 186, y: 50), lit: r.start || r.select)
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
    /// [what its name matches, shape, colours]
    private static let models: [(String, [String], [Character: Int])] = [
        ("m30", six, ["o": dark, "+": 0x8d8f99, "h": 0xe0483e].merging(faces(0x9a9ca6)) { a, _ in a }),
        ("ultimate 2", grips, ["o": light, "+": 0x3a3b44, "s": 0x9b6bff, "h": 0x9b6bff].merging(faces(0x4a4b55)) { a, _ in a }),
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

    static func of(_ said: String, lit: [Character]) -> (rows: [[Character]], ink: [Character: NSColor]) {
        let lower = said.lowercased()
        let known = models.first { lower.range(of: $0.0, options: .regularExpression) != nil }
        var hex = known?.2 ?? ["o": tint(said), "+": dark, "s": dark, "h": light].merging(faces(dark)) { a, _ in a }
        for letter in lit where hex[letter] != nil { hex[letter] = 0xffffff }
        let ink = hex.mapValues { NSColor(srgbRed: CGFloat(($0 >> 16) & 255) / 255, green: CGFloat(($0 >> 8) & 255) / 255,
                                          blue: CGFloat($0 & 255) / 255, alpha: 1) }
        return ((known?.1 ?? grips).map(Array.init), ink)
    }
}
