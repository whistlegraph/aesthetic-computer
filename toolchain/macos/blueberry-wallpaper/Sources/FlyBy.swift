import AppKit
import QuartzCore
import simd

/// rax from outside, turned by Core Animation. A map with a `stage` is drawn
/// as that alone: the roof on its tower and the clock tower, a wire model
/// seen from a corner and above (the last part of this file). A map without
/// one is the older atlas: longitude follows the east-west lap and latitude
/// shows its north-south range.
final class WorldFlyLayer: CALayer {
    /// `watching` is someone looking on from the air: x, y, z is their eye,
    /// and `handle` is the name to show ("@jeffrey", or a guest's two words).
    typealias Person = (handle: String, x: CGFloat, y: CGFloat, z: CGFloat, floor: Int, watching: Bool)
    /// People as rax lists them, in the map or alone: `people` stand in the
    /// world, `watchers` look on from above it.
    static func people(_ rows: [[String: Any]], watching: Bool = false) -> [Person] {
        let num = { (v: Any?) -> CGFloat in CGFloat((v as? NSNumber)?.doubleValue ?? 0) }
        return rows.map { ($0[watching ? "name" : "handle"] as? String ?? "", num($0["x"]), num($0["y"]), num($0["z"]),
                           Int(num($0["floor"])), watching) }
    }
    static func everyone(in map: [String: Any]) -> [Person] {
        people(map["people"] as? [[String: Any]] ?? []) + people(map["watchers"] as? [[String: Any]] ?? [], watching: true)
    }
    /// One shape of rax's map (rax/map.mjs), in world metres: x east,
    /// z north, y up.
    struct Shape {
        var kind = "", role = "", label = ""
        var x0: CGFloat = 0, z0: CGFloat = 0, x1: CGFloat = 0, z1: CGFloat = 0, y0: CGFloat = 0, y1: CGFloat = 0
        /// A panel's middle, turn, width and height; a stack's step and count.
        var x: CGFloat = 0, z: CGFloat = 0, yaw: CGFloat = 0, w: CGFloat = 0, h: CGFloat = 0
        var step: CGFloat = 0, count = 0
        /// A ring's radius; a box's, when it is a disc (`round`).
        var r: CGFloat = 0, round: CGFloat = 0
        var color: NSColor?

        init(_ row: [String: Any]) {
            let num = { (k: String) -> CGFloat in CGFloat((row[k] as? NSNumber)?.doubleValue ?? 0) }
            kind = row["k"] as? String ?? ""
            role = row["role"] as? String ?? ""
            label = row["label"] as? String ?? ""
            x0 = num("x0"); z0 = num("z0"); x1 = num("x1"); z1 = num("z1")
            // A flat or a stack lies at `y`; a panel's foot is lifted to it.
            y0 = row["y0"] == nil ? num("y") : num("y0"); y1 = num("y1")
            x = num("x"); z = num("z"); yaw = num("yaw"); w = num("w"); h = num("h")
            step = num("step"); count = Int(num("count"))
            r = num("r"); round = num("round")
            if let c = (row["color"] as? NSNumber)?.intValue {
                color = NSColor(srgbRed: CGFloat((c >> 16) & 0xff) / 255, green: CGFloat((c >> 8) & 0xff) / 255,
                                blue: CGFloat(c & 0xff) / 255, alpha: 1)
            }
        }
    }
    /// 🏙️ The stage this instant (rax/map.mjs stageNow): bodies by their feet,
    /// heads where they fly, the wave. It comes with the map and, several
    /// times a second, alone (people.json's `stage`).
    struct Live {
        struct Body { var id = "", handle = ""; var x: CGFloat = 0, y: CGFloat = 0, z: CGFloat = 0, tall: CGFloat = 0; var color: NSColor? }
        struct Head { var id = "", boss = ""; var x: CGFloat = 0, y: CGFloat = 0, z: CGFloat = 0, r: CGFloat = 0; var hp = 0, max = 0 }
        var wave = 0, left = 0
        var bodies: [Body] = [], heads: [Head] = []

        init(_ row: [String: Any]) {
            let num = { (v: Any?) -> CGFloat in CGFloat((v as? NSNumber)?.doubleValue ?? 0) }
            wave = Int(num(row["wave"])); left = Int(num(row["left"]))
            bodies = (row["bodies"] as? [[String: Any]] ?? []).map { b in
                let handle = b["handle"] as? String ?? "", c = (b["color"] as? NSNumber)?.intValue
                return Body(id: handle.isEmpty ? "seat \(Int(num(b["seat"])))" : handle, handle: handle,
                            x: num(b["x"]), y: num(b["y"]), z: num(b["z"]), tall: num(b["tall"]),
                            color: c.map { NSColor(srgbRed: CGFloat(($0 >> 16) & 0xff) / 255, green: CGFloat(($0 >> 8) & 0xff) / 255,
                                                   blue: CGFloat($0 & 0xff) / 255, alpha: 1) })
            }
            heads = (row["heads"] as? [[String: Any]] ?? []).map { h in
                Head(id: h["id"] as? String ?? "", boss: h["boss"] as? String ?? "", x: num(h["x"]), y: num(h["y"]), z: num(h["z"]),
                     r: num(h["r"]), hp: Int(num(h["hp"])), max: Int(num(h["max"])))
            }
        }
        /// The line under the model.
        var line: String {
            var parts = ["rax"]
            parts.append(bodies.isEmpty ? "nobody on the roof" : "\(bodies.count) on the roof")
            if wave > 0 { parts.append("wave \(wave)") }
            if left > 0 { parts.append("\(left) head\(left == 1 ? "" : "s")") }
            if let boss = heads.first(where: { !$0.boss.isEmpty }) { parts.append("\(boss.boss.replacingOccurrences(of: "-", with: " ")) \(boss.hp)/\(boss.max)") }
            return parts.joined(separator: " · ")
        }
    }
    /// 🏙️ The stage as it stands (rax/map.mjs stageMap): its shapes, and the
    /// space everything but the street stands in.
    struct Stage {
        var shapes: [Shape] = []
        var x0: CGFloat = 0, z0: CGFloat = 0, y0: CGFloat = 0, x1: CGFloat = 0, z1: CGFloat = 0, y1: CGFloat = 0
        var live: Live
        init?(_ row: [String: Any]) {
            let num = { (v: Any?) -> CGFloat in CGFloat((v as? NSNumber)?.doubleValue ?? 0) }
            shapes = (row["shapes"] as? [[String: Any]] ?? []).map(Shape.init)
            let e = row["extent"] as? [String: Any] ?? [:]
            x0 = num(e["x0"]); z0 = num(e["z0"]); y0 = num(e["y0"]); x1 = num(e["x1"]); z1 = num(e["z1"]); y1 = num(e["y1"])
            live = Live(row)
            guard !shapes.isEmpty, x1 > x0, z1 > z0, y1 > y0 else { return nil }
        }
        /// What a new drawing depends on.
        var key: String {
            shapes.map { "\($0.role)\($0.x0),\($0.z0),\($0.x1),\($0.z1),\($0.y0),\($0.y1),\($0.x),\($0.z),\($0.w),\($0.h)" }.joined(separator: ";")
                + "/\(x0),\(z0),\(y0),\(x1),\(z1),\(y1)"
        }
    }
    /// rax as GET /rax/map draws it. Nothing of rax's geometry is kept
    /// here: what stands in the world is whatever shapes the map carries.
    struct World {
        var revision = ""
        /// West, south, width and depth of the open blocks, in metres.
        var extent = CGRect.zero
        var lap: CGFloat = 0, planetRadius: CGFloat = 0
        /// What stands for good, and what people have put in the rooms.
        var structure: [Shape] = []
        var content: [Shape] = []
        /// Everyone in rax now; `floor` is 0 on the ground.
        var people: [Person] = []
        var floors = 0, top = 0, settled = 0, across = 0
        /// Where everyone is now. A map that has it is drawn as it alone.
        var stage: Stage?

        init(_ map: [String: Any]) {
            let num = { (v: Any?) -> CGFloat in CGFloat((v as? NSNumber)?.doubleValue ?? 0) }
            revision = map["revision"] as? String ?? ""
            let e = map["extent"] as? [String: Any] ?? [:]
            extent = CGRect(x: num(e["x0"]), y: num(e["z0"]), width: num(e["x1"]) - num(e["x0"]), height: num(e["z1"]) - num(e["z0"]))
            let planet = map["planet"] as? [String: Any]
            // Older cached maps only contain the extent of the surveyed land.
            lap = max(1, num(planet?["lap"]) > 0 ? num(planet?["lap"]) : max(extent.width, extent.height) * 2)
            planetRadius = num(planet?["radius"])
            structure = (map["structure"] as? [[String: Any]] ?? []).map(Shape.init)
            content = (map["content"] as? [[String: Any]] ?? []).map(Shape.init)
            people = WorldFlyLayer.everyone(in: map)
            let tower = map["tower"] as? [String: Any] ?? [:], census = map["census"] as? [String: Any] ?? [:]
            floors = Int(num(tower["floors"])); top = Int(num(tower["top"]))
            settled = Int(num(census["settled"])); across = Int(num(census["across"]))
            stage = (map["stage"] as? [String: Any]).flatMap(Stage.init)
        }

        var isEmpty: Bool { structure.isEmpty }
        /// The line under the model.
        var census: String {
            if let stage { return stage.live.line }
            var parts = ["rax"]
            if floors > 0 { parts.append("\(floors) floor\(floors == 1 ? "" : "s")") }
            parts.append("\(settled) home\(settled == 1 ? "" : "s")")
            if across > 0 { parts.append("\(across) m across") }
            return parts.joined(separator: " · ")
        }
        /// What the orbit depends on: what stands for good, and whether the
        /// rooms hold anything. A room filling up does not start it over.
        var shape: String { "\(revision)/\(lap)/\(planetRadius)/\(structure.count)/\(extent)/\(content.isEmpty)" }
    }
    struct Style {
        var font: NSFont
        var ink: NSColor
        var halo: CGColor
        var scale: CGFloat
    }
    private let outline = CAShapeLayer()
    private let rig = CATransformLayer()
    private let land = CATransformLayer()
    private let crowd = CATransformLayer()
    private var lap: CGFloat = 1
    private var radius: CGFloat { lap / (2 * .pi) }
    private var flightKey = ""
    /// Thinnest line, in metres, that still shows at the model's size.
    private var hair: CGFloat = 0
    /// What the last `show` worked out, kept so `move` can place people alone.
    private var perMetre: CGFloat = 1
    private var mark: CGFloat = 0.42
    private var heightScale: CGFloat = 1
    // Heights near the ground use the planet's physical radius. Compress tall
    // towers and high-flying spectators to keep them inside the atlas panel.
    private func elevation(_ height: CGFloat) -> CGFloat {
        let h = height * heightScale
        return radius * h / (radius + abs(h))
    }
    private var styled: Style?
    /// One person standing in the model, and the line behind them.
    private struct Walker {
        var frame: CATransformLayer, pole: CALayer, head: CALayer, sign: CALayer, trail: CATransformLayer
        var label: String
    }
    private var walkers: [String: Walker] = [:]
    /// Where each handle has been: ground points, the height they were at, and when.
    private var trails: [String: [(at: CGPoint, y: CGFloat, t: CFTimeInterval)]] = [:]
    private static let trailSeconds: CFTimeInterval = 90
    /// Handles (lower case) whose own body has walked in from the field and
    /// stands on the model: their pole and head step aside for it. The name
    /// and the line behind them stay.
    var embodied = Set<String>() {
        didSet { if embodied != oldValue { stepAside() } }
    }
    private func stepAside() {
        for (id, w) in walkers {
            let gone = embodied.contains(id.lowercased())
            w.pole.isHidden = gone
            w.head.isHidden = gone
        }
    }
    /// Where a handle (lower case) stands right now, in this layer's points:
    /// their feet on the model as it is drawn this frame, mid-slide and
    /// mid-swing. Nil when they are not in rax.
    func spot(_ handle: String) -> CGPoint? {
        guard !isHidden, let w = walkers.first(where: { $0.key.lowercased() == handle })?.value else { return nil }
        let pole = w.pole.presentation() ?? w.pole
        let m = CATransform3DConcat((w.frame.presentation() ?? w.frame).transform, (rig.presentation() ?? rig).transform)
        let h = pole.zPosition
        return CGPoint(x: rig.position.x + h * m.m31 + m.m41,
                       y: rig.position.y + h * m.m32 + m.m42)
    }

    private static let lobbyPink = NSColor(srgbRed: 1.0, green: 0.2, blue: 0.59, alpha: 1)
    private static let homePurple = NSColor(srgbRed: 0.71, green: 0.42, blue: 1.0, alpha: 1)
    private static let buildGold = NSColor(srgbRed: 1.0, green: 0.80, blue: 0.30, alpha: 1)
    private static let screenCyan = NSColor(srgbRed: 0.35, green: 0.90, blue: 0.95, alpha: 1)
    private static let awakeGreen = NSColor(srgbRed: 0.35, green: 0.86, blue: 0.50, alpha: 1)
    /// A walker's layers: still in everything but where they stand, so a
    /// move inside a transaction slides them there.
    private static let walking: [String: CAAction] = still.filter { $0.key != "position" && $0.key != "zPosition" }
    private static let still: [String: CAAction] = [
        "contents": NSNull(), "bounds": NSNull(), "position": NSNull(), "hidden": NSNull(),
        "sublayerTransform": NSNull(), "transform": NSNull(), "sublayers": NSNull(),
        "backgroundColor": NSNull(), "borderColor": NSNull(), "borderWidth": NSNull(), "zPosition": NSNull(),
    ]

    override init() {
        super.init()
        actions = Self.still
        for l in [rig, land, crowd] { l.actions = Self.still }
        rig.addSublayer(land)
        rig.addSublayer(crowd)
        addSublayer(outline)
        addSublayer(rig)
    }
    override init(layer: Any) { super.init(layer: layer) }
    required init?(coder: NSCoder) { nil }

    // ── drawing: one metre is one layer unit ─────────────────────────────

    // Local layer axes are east, north and up. Rotate that frame onto
    // the globe at the supplied world coordinates.
    private func globeFrame(_ x: CGFloat, _ z: CGFloat) -> CATransform3D {
        let longitude = 2 * .pi * x / lap
        let latitude = .pi * min(0.5, max(-0.5, z / lap))
        var m = CATransform3DMakeTranslation(0, 0, radius)
        m = CATransform3DConcat(m, CATransform3DMakeRotation(-latitude, 1, 0, 0))
        return CATransform3DConcat(m, CATransform3DMakeRotation(longitude, 0, 1, 0))
    }

    private func circle(_ r: CGFloat, transform: CATransform3D, color: NSColor, into group: CALayer) {
        let ring = CAShapeLayer()
        ring.path = CGPath(ellipseIn: CGRect(x: -r, y: -r, width: 2*r, height: 2*r), transform: nil)
        ring.strokeColor = color.cgColor
        ring.fillColor = nil
        ring.lineWidth = hair
        ring.transform = transform
        group.addSublayer(ring)
    }

    // A chord in three dimensions, for surveyed borders and walkers' trails.
    private func segment(_ a: CGPoint, _ b: CGPoint, lift: CGFloat, color: NSColor, into group: CALayer) {
        func point(_ p: CGPoint) -> SIMD3<Double> {
            let m = globeFrame(p.x, p.y)
            return SIMD3(Double(m.m41 + lift*m.m31), Double(m.m42 + lift*m.m32), Double(m.m43 + lift*m.m33))
        }
        let start = point(a), end = point(b), d = end - start, length = simd_length(d)
        guard length > 0.0001 else { return }
        let mid = (start + end) / 2
        let l = CALayer()
        l.actions = Self.still
        l.bounds = CGRect(x: 0, y: 0, width: length, height: hair)
        l.position = CGPoint(x: mid.x, y: mid.y)
        l.zPosition = mid.z
        l.backgroundColor = color.cgColor
        l.transform = CATransform3DConcat(CATransform3DMakeRotation(-asin(max(-1, min(1, d.z/length))), 0, 1, 0),
                                          CATransform3DMakeRotation(atan2(d.y, d.x), 0, 0, 1))
        group.addSublayer(l)
    }

    private func border(_ r: CGRect, lift: CGFloat, color: NSColor) {
        let corners = [CGPoint(x: r.minX, y: r.minY), CGPoint(x: r.maxX, y: r.minY),
                       CGPoint(x: r.maxX, y: r.maxY), CGPoint(x: r.minX, y: r.maxY)]
        for i in corners.indices {
            let a = corners[i], b = corners[(i+1) % 4]
            let n = max(1, Int(ceil(hypot(b.x-a.x, b.y-a.y) / (lap/64))))
            var last = a
            for j in 1...n {
                let t = CGFloat(j)/CGFloat(n), next = CGPoint(x: a.x+(b.x-a.x)*t, y: a.y+(b.y-a.y)*t)
                segment(last, next, lift: lift, color: color, into: land)
                last = next
            }
        }
    }

    /// An outline lying flat, on the ground or `lift` metres up, with an optional fill.
    private func flat(_ r: CGRect, _ color: NSColor, width: CGFloat, fill: NSColor? = nil, lift: CGFloat = 0, into group: CALayer) {
        let l = CALayer()
        l.actions = Self.still
        l.frame = r
        l.zPosition = lift
        l.borderColor = color.cgColor
        l.borderWidth = max(width, hair)
        l.backgroundColor = fill?.cgColor
        l.allowsEdgeAntialiasing = true
        group.addSublayer(l)
    }
    /// A circle lying flat about the middle, `lift` metres up.
    private func disc(_ radius: CGFloat, _ color: NSColor, width: CGFloat, fill: NSColor? = nil, lift: CGFloat = 0, into group: CALayer) {
        let l = CAShapeLayer()
        l.actions = Self.still
        l.frame = CGRect(x: -radius, y: -radius, width: 2 * radius, height: 2 * radius)
        l.path = CGPath(ellipseIn: l.bounds, transform: nil)
        l.zPosition = lift
        l.strokeColor = color.cgColor
        l.lineWidth = max(width, hair)
        l.fillColor = fill?.cgColor
        group.addSublayer(l)
    }
    /// A rectangle stood upright on the ground at (x, z), facing south before
    /// `yaw` turns it; `lift` raises its foot.
    @discardableResult
    private func upright(_ size: CGSize, x: CGFloat, z: CGFloat, yaw: CGFloat = 0, lift: CGFloat = 0,
                         border: NSColor? = nil, width: CGFloat = 0, fill: NSColor? = nil, into group: CALayer) -> CALayer {
        let l = CALayer()
        l.actions = Self.still
        l.bounds = CGRect(origin: .zero, size: size)
        l.anchorPoint = CGPoint(x: 0.5, y: 0)
        l.position = CGPoint(x: x, y: z)
        l.zPosition = lift
        l.borderColor = border?.cgColor
        l.borderWidth = width > 0 ? max(width, hair) : 0
        l.backgroundColor = fill?.cgColor
        l.allowsEdgeAntialiasing = true
        l.transform = CATransform3DConcat(CATransform3DMakeRotation(.pi / 2, 1, 0, 0), CATransform3DMakeRotation(yaw, 0, 0, 1))
        group.addSublayer(l)
        return l
    }
    /// Words stood upright, drawn at the size they show at.
    @discardableResult
    private func sign(_ words: String, _ color: NSColor, x: CGFloat, z: CGFloat, lift: CGFloat, style: Style,
                      perMetre: CGFloat, into group: CALayer) -> CALayer {
        let t = HaloTextLayer()
        t.actions = Self.still
        t.pixelated = PixelFont.available
        t.contentsScale = style.scale
        t.halo = style.halo
        t.isWrapped = false
        t.isDoubleSided = false
        t.string = NSAttributedString(string: words, attributes: [.font: style.font, .foregroundColor: color])
        let need = t.preferredFrameSize()
        t.bounds = CGRect(x: 0, y: 0, width: ceil(need.width) + 4, height: ceil(need.height) + 2)
        t.alignmentMode = .center
        t.anchorPoint = CGPoint(x: 0.5, y: 0)
        t.position = CGPoint(x: x, y: z)
        t.zPosition = lift
        t.transform = CATransform3DConcat(CATransform3DMakeScale(1 / perMetre, 1 / perMetre, 1 / perMetre),
                                          CATransform3DMakeRotation(.pi / 2, 1, 0, 0))
        group.addSublayer(t)
        return t
    }

    /// Sets everyone where they now are. With `seconds`, walkers already
    /// standing slide there over that long (the time between two readings),
    /// so motion read a few times a second looks continuous. Someone new
    /// appears in place; someone gone is taken away with their line.
    func move(_ people: [Person], over seconds: CFTimeInterval = 0) {
        guard let style = styled, stageKey.isEmpty else { return }
        let now = CACurrentMediaTime()
        CATransaction.begin()
        CATransaction.setDisableActions(seconds <= 0)
        CATransaction.setAnimationDuration(seconds)
        CATransaction.setAnimationTimingFunction(CAMediaTimingFunction(name: .linear))
        var here = Set<String>()
        for p in people where !p.handle.isEmpty {
            // 👀 An eye in the air is drawn apart from a body: cyan, on a hair
            // from the ground up to where it looks from, its line on the ground.
            let id = (p.watching ? "eye " : "") + p.handle
            let tint = p.watching ? Self.screenCyan : Self.awakeGreen
            here.insert(id)

            let y = elevation(p.y)
            let name = (p.watching ? p.handle : "@"+p.handle) + (p.floor > 0 ? " \(p.floor)" : "")
            let at = CGPoint(x: p.x, y: p.z)
            let foot: CGFloat = p.watching ? min(0, y) : y
            let headY = p.watching ? y : foot + mark
            let tall: CGFloat = p.watching ? max(0.2, abs(y)) : mark
            if walkers[id] == nil {
                let frame = CATransformLayer(), trail = CATransformLayer()
                frame.transform = globeFrame(p.x, p.z)
                crowd.addSublayer(frame)
                crowd.addSublayer(trail)
                let history = trails[id] ?? []
                for (a, b) in zip(history, history.dropFirst()) {
                    segment(a.at, b.at, lift: p.watching ? 0 : b.y, color: tint.withAlphaComponent(0.55), into: trail)
                }
                let pole = upright(CGSize(width: hair, height: tall), x: 0, z: 0, lift: foot, fill: tint, into: frame)
                let head = upright(CGSize(width: mark, height: mark), x: 0, z: 0, lift: headY, border: tint, width: hair, into: frame)
                let words = sign(name, tint, x: 0, z: 0, lift: headY + mark, style: style, perMetre: perMetre, into: frame)
                for layer in [pole, head, words] { layer.actions = Self.walking }
                walkers[id] = Walker(frame: frame, pole: pole, head: head, sign: words, trail: trail, label: name)
            }
            guard var w = walkers[id] else { continue }
            w.frame.transform = globeFrame(p.x, p.z)
            w.pole.zPosition = foot
            w.pole.bounds.size.height = tall
            w.head.zPosition = headY
            if w.label != name {
                w.sign.removeFromSuperlayer()
                w.sign = sign(name, tint, x: 0, z: 0, lift: headY + mark, style: style, perMetre: perMetre, into: w.frame)
                w.sign.actions = Self.walking
                w.label = name
                walkers[id] = w
            }
            w.sign.zPosition = headY + mark
            var line = trails[id] ?? []
            if let last = line.last, abs(last.y-y) > 2 * heightScale || hypot(last.at.x-at.x, last.at.y-at.y) > lap/4 {
                line.removeAll()
                w.trail.sublayers = nil
            }
            while let first = line.first, now-first.t > Self.trailSeconds {
                line.removeFirst()
                w.trail.sublayers?.first?.removeFromSuperlayer()
            }
            if let last = line.last {
                if hypot(last.at.x-at.x, last.at.y-at.y) > 0.15 {
                    segment(last.at, at, lift: foot, color: tint.withAlphaComponent(0.55), into: w.trail)
                    line.append((at, y, now))
                }
            } else { line.append((at, y, now)) }
            trails[id] = line
        }
        for (handle, w) in walkers where !here.contains(handle) {
            w.frame.removeFromSuperlayer()
            w.trail.removeFromSuperlayer()
            walkers[handle] = nil
            trails[handle] = nil
        }
        stepAside()
        CATransaction.commit()
    }

    /// The colour a role is drawn in, its line weight and how full it is.
    /// A role this build has not met is drawn in plain ink.
    private func look(_ s: Shape, ink: NSColor) -> (line: NSColor, width: CGFloat, fill: NSColor?) {
        if let c = s.color { return (c, 0.06, c.withAlphaComponent(0.45)) }
        switch s.role {
        case "plaza": return (Self.lobbyPink.withAlphaComponent(0.85), 0.09, Self.lobbyPink.withAlphaComponent(0.05))
        case "block": return (ink.withAlphaComponent(0.42), 0.07, nil)
        case "grounds": return (Self.awakeGreen.withAlphaComponent(0.42), 0.05, nil)
        case "yard": return (Self.awakeGreen.withAlphaComponent(0.22), 0.05, Self.awakeGreen.withAlphaComponent(0.03))
        case "next": return (ink.withAlphaComponent(0.10), 0.06, nil)
        case "lot": return (ink.withAlphaComponent(0.16), 0.035, nil)
        case "home": return (Self.homePurple.withAlphaComponent(0.95), 0.06, Self.homePurple.withAlphaComponent(0.07))
        case "house": return (Self.homePurple.withAlphaComponent(0.85), 0.06, Self.homePurple.withAlphaComponent(0.05))
        case "roof": return (Self.lobbyPink.withAlphaComponent(0.95), 0.09, Self.lobbyPink.withAlphaComponent(0.10))
        case "clock", "cap", "spire": return (ink.withAlphaComponent(0.78), 0.06, nil)
        case "face": return (Self.buildGold, 0.06, Self.buildGold.withAlphaComponent(0.12))
        case "street": return (ink.withAlphaComponent(0.20), 0.05, nil)
        case "building", "escape", "office", "annex": return (ink.withAlphaComponent(0.30), 0.04, nil)
        case "floor": return (ink.withAlphaComponent(0.62), 0.07, ink.withAlphaComponent(0.05))
        case "leg": return (ink.withAlphaComponent(0.7), 0.06, ink.withAlphaComponent(0.7))
        case "glass": return (Self.screenCyan.withAlphaComponent(0.55), 0.05, Self.screenCyan.withAlphaComponent(0.05))
        case "car": return (Self.lobbyPink.withAlphaComponent(0.9), 0.06, Self.lobbyPink.withAlphaComponent(0.10))
        case "shaft": return (Self.lobbyPink.withAlphaComponent(0.38), 0.04, nil)
        case "tower": return (ink.withAlphaComponent(0.7), 0.05, nil)
        case "fixture": return (ink.withAlphaComponent(0.4), 0.04, nil)
        case "bowl": return (Self.lobbyPink.withAlphaComponent(0.55), 0.05, nil)
        case "walk": return (ink.withAlphaComponent(0.45), 0.05, nil)
        case "rail": return (ink.withAlphaComponent(0.7), 0.05, nil)
        case "build": return (Self.buildGold, 0.05, nil)
        case "screen": return (Self.screenCyan, 0.06, Self.screenCyan.withAlphaComponent(0.08))
        default: return (ink.withAlphaComponent(0.5), 0.05, nil)
        }
    }

    /// A standing box between two heights: four walls, or one sheet when it
    /// is thin, or a post when it is thin both ways.
    private func box(_ r: CGRect, from y0: CGFloat, to y1: CGFloat, _ l: (line: NSColor, width: CGFloat, fill: NSColor?),
                     into group: CALayer) {
        let tall = y1 - y0, thin: CGFloat = 0.9
        guard tall > 0 else { return }
        if r.width < thin && r.height < thin {
            upright(CGSize(width: max(r.width, hair * 2), height: tall), x: r.midX, z: r.midY, lift: y0, fill: l.line, into: group)
        } else if r.height < thin {
            upright(CGSize(width: r.width, height: tall), x: r.midX, z: r.midY, lift: y0, border: l.line, width: l.width, fill: l.fill, into: group)
        } else if r.width < thin {
            upright(CGSize(width: r.height, height: tall), x: r.midX, z: r.midY, yaw: .pi / 2, lift: y0, border: l.line, width: l.width,
                    fill: l.fill, into: group)
        } else {
            for z in [r.minY, r.maxY] {
                upright(CGSize(width: r.width, height: tall), x: r.midX, z: z, lift: y0, border: l.line, width: l.width, fill: l.fill, into: group)
            }
            for x in [r.minX, r.maxX] {
                upright(CGSize(width: r.height, height: tall), x: x, z: r.midY, yaw: .pi / 2, lift: y0, border: l.line, width: l.width,
                        fill: l.fill, into: group)
            }
        }
    }

    /// Draws the world and, when its shape or the space changed, starts the
    /// rotation over. `size` is the space the model sits in, in points.
    ///
    func show(_ world: World, size: CGSize, style: Style) {
        bounds = CGRect(origin: .zero, size: size)
        let ink = style.ink
        guard size.width > 0, size.height > 0 else { return }
        if let stage = world.stage { return show(stage, size: size, style: style) }
        if !stageKey.isEmpty { // (back from the stage to a map without one)
            stageKey = ""; flightKey = ""; line = ""
            outline.isHidden = false
            mask = nil
            fliers.values.forEach { $0.frame.removeFromSuperlayer() }
            fliers.removeAll()
        }
        lap = world.lap
        heightScale = world.planetRadius > 0 ? radius / world.planetRadius : 1
        let perMetre = min(size.width / (3.8*radius), size.height / (2.55*radius))
        hair = 0.8 / perMetre
        let mark = max(0.42, 3 / perMetre)
        self.perMetre = perMetre
        self.mark = mark
        self.styled = style
        let globeRadius = radius * perMetre
        outline.path = CGPath(ellipseIn: CGRect(x: size.width/2 - globeRadius, y: size.height/2 - globeRadius,
                                                width: 2*globeRadius, height: 2*globeRadius), transform: nil)
        outline.strokeColor = ink.withAlphaComponent(0.48).cgColor
        outline.fillColor = Self.screenCyan.withAlphaComponent(0.045).cgColor
        outline.lineWidth = 0.8
        land.sublayers?.forEach { $0.removeFromSuperlayer() }
        // Six meridians and five parallels trace both hemispheres of the atlas.
        let grid = ink.withAlphaComponent(0.36)
        for k in 0..<6 {
            circle(radius, transform: CATransform3DMakeRotation(CGFloat(k) * .pi/6, 0, 1, 0), color: grid, into: land)
        }
        for k in -2...2 {
            let lat = CGFloat(k) * .pi/6
            var m = CATransform3DMakeRotation(.pi/2, 1, 0, 0)
            m.m42 = radius*sin(lat)
            circle(radius*cos(lat), transform: m, color: grid, into: land)
        }
        for s in world.structure + world.content {
            let l = look(s, ink: ink)
            var r = CGRect(x: s.x0, y: s.z0, width: s.x1-s.x0, height: s.z1-s.z0)
            if s.kind == "flat", s.role != "paint" {
                border(r, lift: s.y0, color: l.line)
                continue
            }
            let x = s.kind == "panel" ? s.x : r.midX, z = s.kind == "panel" ? s.z : r.midY
            let width = r.width * cos(.pi * min(0.5, abs(z / lap)))
            let patch = CATransformLayer()
            patch.transform = globeFrame(x, z)
            land.addSublayer(patch)
            // North-south spans pole to pole in one lap, east-west goes all the way around.
            r = CGRect(x: -width/2, y: -r.height/4, width: width, height: r.height/2)
            switch s.kind {
            case "flat":
                flat(r.insetBy(dx: s.role == "lot" || s.role == "home" ? 0.15 : 0, dy: s.role == "lot" || s.role == "home" ? 0.15 : 0),
                     l.line, width: l.width, fill: l.fill, lift: s.y0, into: patch)
            case "box":
                let bottom = elevation(s.y0), top = elevation(s.y1)
                box(r, from: bottom, to: top, l, into: patch)
                if r.width >= 0.9, r.height >= 0.45, s.y1-s.y0 < 2 {
                    flat(r, l.line, width: l.width, lift: top, into: patch)
                }
            case "stack":
                guard s.step > 0, s.count > 0 else { continue }
                var last = -CGFloat.infinity
                for k in 0..<s.count {
                    let y = elevation(s.y0 + CGFloat(k)*s.step)
                    if y-last < 2*hair { break }
                    flat(r, l.line, width: l.width, fill: l.fill, lift: y, into: patch)
                    last = y
                }
                let roof = elevation(s.y0 + CGFloat(s.count-1)*s.step)
                if roof > last {
                    flat(r, l.line, width: l.width, fill: l.fill, lift: roof, into: patch)
                    sign("\(world.top)", Self.lobbyPink, x: 0, z: 0, lift: roof+mark, style: style, perMetre: perMetre, into: patch)
                }
            case "panel":
                upright(CGSize(width: s.w, height: elevation(s.y0+s.h)-elevation(s.y0)), x: 0, z: 0, yaw: s.yaw, lift: elevation(s.y0), border: l.line, width: l.width,
                        fill: l.fill, into: patch)
            default: continue
            }
        }

        // The model may have changed size: everyone is stood again at the new
        // scale, in place, keeping the lines of where they have been.
        crowd.sublayers?.forEach { $0.removeFromSuperlayer() }
        walkers.removeAll()
        trails = trails.filter { id, _ in world.people.contains { ($0.watching ? "eye " : "")+$0.handle == id } }
        move(world.people)

        let key = "\(world.shape)\(Int(size.width))x\(Int(size.height))"
        guard key != flightKey else { return }
        flightKey = key

        sublayerTransform = CATransform3DIdentity
        rig.position = CGPoint(x: size.width / 2, y: size.height / 2)
        // A complete revolution exposes the back of the map. Core Animation
        // interpolates these transforms without a wallpaper render loop.
        let frames = (0...120).map { n -> NSValue in
            var m = CATransform3DMakeRotation(CGFloat(n) * .pi/60 + 0.45, 0, 1, 0)
            m = CATransform3DConcat(m, CATransform3DMakeRotation(-0.45, 1, 0, 0))
            return NSValue(caTransform3D: CATransform3DConcat(m, CATransform3DMakeScale(perMetre, perMetre, perMetre)))
        }
        let spin = CAKeyframeAnimation(keyPath: "transform")
        spin.values = frames
        spin.duration = 48
        spin.repeatCount = .infinity
        rig.transform = frames[0].caTransform3DValue
        rig.add(spin, forKey: "fly")
    }

    // ── 🏙️ the stage: one roof on its tower, the clock tower beside it ────

    /// The line under the model while the stage is drawn, as of the last reading.
    private(set) var line = ""
    private var stageKey = ""
    private var liveRead: CFTimeInterval = 0
    /// When the turn began, so everything that turns against it keeps step.
    private var flightEpoch: CFTimeInterval = 0
    private var counterTurn: [NSValue] = []
    private static let flightSeconds: CFTimeInterval = 144
    private struct Flier { var frame: CATransformLayer, r: CGFloat, label: String }
    private var fliers: [String: Flier] = [:]
    private static let headRed = NSColor(srgbRed: 0.93, green: 0.22, blue: 0.17, alpha: 1)

    /// Turns against the model's turn, so what is in it faces the eye.
    private func facing(into group: CALayer) -> CATransformLayer {
        let l = CATransformLayer()
        l.actions = Self.still
        group.addSublayer(l)
        guard !counterTurn.isEmpty else { return l }
        let a = CAKeyframeAnimation(keyPath: "transform")
        a.values = counterTurn
        a.duration = Self.flightSeconds
        a.repeatCount = .infinity
        a.beginTime = flightEpoch
        l.add(a, forKey: "face")
        return l
    }

    /// The stage, a wire model seen from a corner and above (the isometric
    /// angle), turning about the upright while the eye goes out to take in
    /// the tower down to the street and back in to the roof and the clock.
    private func show(_ stage: Stage, size: CGSize, style: Style) {
        let ink = style.ink
        let key = "\(stage.key)|\(Int(size.width))x\(Int(size.height))|\(ink)|\(style.scale)|\(style.font.pointSize)"
        if key == stageKey {
            // The same drawing. The map's word on who is where stands only
            // when nothing newer has been read alone.
            if CACurrentMediaTime() - liveRead > 6 { place(stage.live, over: 0) }
            return
        }
        stageKey = key
        styled = style
        outline.isHidden = true
        let tilt = atan(1 / 2.0.squareRoot()) // the isometric angle over the ground
        let span = hypot(stage.x1 - stage.x0, stage.z1 - stage.z0)
        // A view of everything between two heights, whichever way it is
        // turned: its scale in a space, its middle, and how tall it shows.
        func view(from low: CGFloat, to high: CGFloat, in room: CGSize) -> (scale: CGFloat, at: SIMD3<Double>, lift: CGFloat) {
            let tall = (high - low) * cos(tilt) + span * sin(tilt)
            let scale = min(room.width / span, room.height / tall)
            return (scale, SIMD3(Double((stage.x0 + stage.x1) / 2), Double((stage.z0 + stage.z1) / 2), Double((low + high) / 2)),
                    max(0, (tall * scale - size.height) / 2))
        }
        // Near: the roof, the clock tower's top and a little of what is under them.
        // Far: all of it, standing up out of the panel from the panel's foot.
        // The model has more room than the atlas had: half as wide again as
        // the panel, and up over it. Near, the towers go down out of sight:
        // they fade at the panel's foot.
        let room = CGSize(width: size.width * 1.5, height: size.height * 2.2)
        let near = view(from: max(stage.y0, -span * 0.2), to: stage.y1, in: CGSize(width: room.width, height: room.height * 0.8))
        let far = view(from: stage.y0, to: stage.y1, in: room)
        let fade = CAGradientLayer()
        fade.actions = Self.still
        fade.frame = CGRect(x: -size.width * 0.25, y: 0, width: room.width + size.width * 0.5, height: room.height * 1.15)
        fade.colors = [NSColor.clear.cgColor, NSColor.black.cgColor]
        fade.locations = [0, 0.09]
        fade.startPoint = CGPoint(x: 0.5, y: 0)
        fade.endPoint = CGPoint(x: 0.5, y: 1)
        mask = fade
        let perMetre = near.scale
        self.perMetre = perMetre
        hair = 1.25 / perMetre
        mark = max(0.5, 3 / perMetre)

        land.sublayers?.forEach { $0.removeFromSuperlayer() }
        for s in stage.shapes {
            let l = look(s, ink: ink)
            let r = CGRect(x: s.x0, y: s.z0, width: s.x1 - s.x0, height: s.z1 - s.z0)
            switch (s.kind, s.role) {
            case ("box", "street"):
                // The street runs far past what stands on it: a grid of it, round the towers' feet.
                let around = CGRect(x: stage.x0, y: stage.z0, width: stage.x1 - stage.x0, height: stage.z1 - stage.z0)
                    .insetBy(dx: -span * 0.45, dy: -span * 0.45).intersection(r)
                let grid = CAShapeLayer(), path = CGMutablePath(), step = span / 4
                var x = around.minX
                while x <= around.maxX + 0.001 { path.move(to: CGPoint(x: x, y: around.minY)); path.addLine(to: CGPoint(x: x, y: around.maxY)); x += step }
                var z = around.minY
                while z <= around.maxY + 0.001 { path.move(to: CGPoint(x: around.minX, y: z)); path.addLine(to: CGPoint(x: around.maxX, y: z)); z += step }
                grid.actions = Self.still
                grid.path = path
                grid.strokeColor = l.line.cgColor
                grid.fillColor = nil
                grid.lineWidth = hair
                grid.zPosition = s.y1
                land.addSublayer(grid)
            case ("box", _) where s.round > 0:
                // A disc: its top filled, its underside a line.
                disc(s.round, l.line, width: l.width, fill: l.fill, lift: s.y1, into: land)
                disc(s.round, l.line, width: l.width, lift: s.y0, into: land)
            case ("ring", _):
                disc(s.r, l.line, width: l.width, lift: s.y0, into: land)
                if s.y1 > s.y0 {
                    // A rail: its top, and a post every eighth of the way round.
                    disc(s.r, l.line, width: l.width, lift: s.y1, into: land)
                    for k in 0..<8 {
                        let a = CGFloat(k) * .pi / 4
                        upright(CGSize(width: max(l.width, hair), height: s.y1 - s.y0), x: s.r * cos(a), z: s.r * sin(a), yaw: a + .pi / 2,
                                lift: s.y0, fill: l.line, into: land)
                    }
                }
            case ("box", _):
                box(r, from: s.y0, to: s.y1, l, into: land)
                if r.width >= 0.9, r.height >= 0.9 {
                    flat(r, l.line, width: l.width, fill: l.fill, lift: s.y1, into: land)
                    flat(r, l.line, width: l.width, lift: s.y0, into: land)
                }
            case ("panel", "face"):
                // The clock's face: a ring on the wall.
                let ring = CAShapeLayer()
                ring.actions = Self.still
                ring.bounds = CGRect(x: 0, y: 0, width: s.w, height: s.h)
                ring.path = CGPath(ellipseIn: ring.bounds.insetBy(dx: hair / 2, dy: hair / 2), transform: nil)
                ring.strokeColor = l.line.cgColor
                ring.fillColor = l.fill?.cgColor
                ring.lineWidth = hair
                ring.anchorPoint = CGPoint(x: 0.5, y: 0)
                ring.position = CGPoint(x: s.x, y: s.z)
                ring.zPosition = s.y0
                ring.transform = CATransform3DConcat(CATransform3DMakeRotation(.pi / 2, 1, 0, 0), CATransform3DMakeRotation(s.yaw, 0, 0, 1))
                land.addSublayer(ring)
            case ("panel", _):
                upright(CGSize(width: s.w, height: s.h), x: s.x, z: s.z, yaw: s.yaw, lift: s.y0, border: l.line, width: l.width, fill: l.fill, into: land)
            case ("flat", _):
                flat(r, l.line, width: l.width, fill: l.fill, lift: s.y0, into: land)
            default: continue
            }
        }

        // Two turns and three goings out and in, then the same again. Core
        // Animation carries it between these: no render loop of the wallpaper's.
        let steps = 360
        var frames: [NSValue] = []
        counterTurn = []
        for n in 0...steps {
            let t = CGFloat(n) / CGFloat(steps), turn = 4 * .pi * t + 0.6
            let wave = 0.5 - 0.5 * cos(6 * .pi * t), out = wave * wave * (3 - 2 * wave)
            let scale = near.scale * pow(far.scale / near.scale, out)
            let at = near.at + (far.at - near.at) * Double(out)
            var m = CATransform3DMakeTranslation(-CGFloat(at.x), -CGFloat(at.y), -CGFloat(at.z))
            m = CATransform3DConcat(m, CATransform3DMakeRotation(turn, 0, 0, 1))
            m = CATransform3DConcat(m, CATransform3DMakeRotation(tilt - .pi / 2, 1, 0, 0))
            m = CATransform3DConcat(m, CATransform3DMakeScale(scale, scale, scale))
            m = CATransform3DConcat(m, CATransform3DMakeTranslation(0, near.lift + (far.lift - near.lift) * out, 0))
            frames.append(NSValue(caTransform3D: m))
            counterTurn.append(NSValue(caTransform3D: CATransform3DMakeRotation(-turn, 0, 0, 1)))
        }
        if flightEpoch == 0 { flightEpoch = CACurrentMediaTime() }
        sublayerTransform = CATransform3DIdentity
        rig.position = CGPoint(x: room.width / 2, y: size.height / 2)
        let fly = CAKeyframeAnimation(keyPath: "transform")
        fly.values = frames
        fly.duration = Self.flightSeconds
        fly.repeatCount = .infinity
        fly.beginTime = flightEpoch
        rig.transform = frames[0].caTransform3DValue
        rig.add(fly, forKey: "fly")
        flightKey = ""

        // Everyone is stood again at the new scale, in place.
        crowd.sublayers?.forEach { $0.removeFromSuperlayer() }
        walkers.removeAll()
        fliers.removeAll()
        trails.removeAll()
        place(stage.live, over: 0)
    }

    /// The stage as just read alone: bodies and heads slide to where they
    /// now are over `seconds` (the time between two readings).
    func move(_ live: Live, over seconds: CFTimeInterval) {
        guard !stageKey.isEmpty else { return }
        liveRead = CACurrentMediaTime()
        place(live, over: seconds)
    }

    private func place(_ live: Live, over seconds: CFTimeInterval) {
        guard let style = styled else { return }
        line = live.line
        CATransaction.begin()
        CATransaction.setDisableActions(seconds <= 0)
        CATransaction.setAnimationDuration(seconds)
        CATransaction.setAnimationTimingFunction(CAMediaTimingFunction(name: .linear))
        var here = Set<String>()
        for b in live.bodies {
            here.insert(b.id)
            let at = CATransform3DMakeTranslation(b.x, b.z, b.y), tint = b.color ?? Self.awakeGreen, name = b.handle.isEmpty ? "" : "@" + b.handle
            if let w = walkers[b.id] { w.frame.transform = at; continue }
            let frame = CATransformLayer()
            CATransaction.begin()
            CATransaction.setDisableActions(true)
            frame.transform = at
            crowd.addSublayer(frame)
            // A body: a post as tall as it stands, a square for its head, its name over it, all facing the eye.
            let turned = facing(into: frame), tall = max(b.tall, mark)
            let pole = upright(CGSize(width: hair * 1.6, height: tall), x: 0, z: 0, fill: tint, into: turned)
            let head = upright(CGSize(width: mark, height: mark), x: 0, z: 0, lift: tall, border: tint, width: hair, fill: tint.withAlphaComponent(0.35), into: turned)
            let words = name.isEmpty ? CALayer()
                : sign(name, tint, x: 0, z: 0, lift: tall + mark * 1.4, style: style, perMetre: perMetre, into: turned)
            CATransaction.commit()
            walkers[b.id] = Walker(frame: frame, pole: pole, head: head, sign: words, trail: CATransformLayer(), label: name)
        }
        for (id, w) in walkers where !here.contains(id) {
            w.frame.removeFromSuperlayer()
            walkers[id] = nil
        }
        var flying = Set<String>()
        for h in live.heads {
            flying.insert(h.id)
            let at = CATransform3DMakeTranslation(h.x, h.z, h.y), label = h.boss.isEmpty ? "" : "\(h.boss.replacingOccurrences(of: "-", with: " ")) \(h.hp)/\(h.max)"
            if let f = fliers[h.id], f.r == h.r, f.label == label { f.frame.transform = at; continue }
            fliers[h.id]?.frame.removeFromSuperlayer()
            let frame = CATransformLayer()
            CATransaction.begin()
            CATransaction.setDisableActions(true)
            frame.transform = at
            crowd.addSublayer(frame)
            // A head: a red wire cube as big as it is; a boss has its name and what it has left over it.
            let r = max(h.r, mark / 2), side = CGRect(x: -r, y: -r, width: 2 * r, height: 2 * r)
            let red = (line: Self.headRed, width: hair, fill: Optional(Self.headRed.withAlphaComponent(h.boss.isEmpty ? 0.3 : 0.12)))
            box(side, from: -r, to: r, red, into: frame)
            flat(side, red.line, width: hair, lift: r, into: frame)
            flat(side, red.line, width: hair, lift: -r, into: frame)
            if !label.isEmpty { sign(label, Self.headRed, x: 0, z: 0, lift: r + mark, style: style, perMetre: perMetre, into: facing(into: frame)) }
            CATransaction.commit()
            fliers[h.id] = Flier(frame: frame, r: h.r, label: label)
        }
        for (id, f) in fliers where !flying.contains(id) {
            f.frame.removeFromSuperlayer()
            fliers[id] = nil
        }
        stepAside()
        CATransaction.commit()
    }
}
