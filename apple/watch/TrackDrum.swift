import SwiftUI
import WatchKit

/// Menu Band's TrackDrum on the wrist: the whole screen is one drum head.
/// Ported from AC OS's port of it (fedac/native/pieces/notepat.mjs, "A port
/// of Menu Band's TrackDrum"), number for number, so the three play the same
/// instrument under the same finger.
///
/// The head is a struck circular membrane: ten Bessel modes excited where the
/// finger lands and damped by wherever the other fingers rest, so a finger
/// resting on the head mutes what a tap beside it excites. Five concentric
/// instruments ride on it, their rings following the screen's rounded edge:
/// kick at the centre, then tom, snare, hat, and a dry click over the last few
/// percent of the rim. A finger that slides re-strikes as it travels, the
/// fastest one rubs the head, and every finger lifts off with a tack of its
/// own. The crown tunes the head.
struct TrackDrumWatch: View {
    @Environment(\.scenePhase) private var phase
    @Environment(\.accessibilityReduceMotion) private var reduceMotion
    @StateObject private var instrument = Notepat()
    @AppStorage("haptics") private var haptics = true
    @State private var tune = 0.0  // semitones, from the crown
    @State private var contacts: [AnyHashable: Contact] = [:]
    @State private var strikes: [Strike] = []
    @State private var rubSpeed = 0.0  // smoothed screen widths per second
    @State private var rubbing = false
    @State private var lastRub = 0.0
    @StateObject private var remote = Remote()

    private struct Contact { var at: CGPoint; var strikeAt: CGPoint; var strikeTime: Double; var time: Double }

    var body: some View {
        GeometryReader { geometry in
            let head = Head(size: geometry.size)
            TimelineView(.animation(minimumInterval: 1 / 60, paused: strikes.isEmpty)) { frame in
                Canvas { context, _ in
                    head.paint(&context, strikes: strikes, now: frame.date.timeIntervalSinceReferenceDate,
                               still: reduceMotion)
                }
            }
            .overlay { head.labels(tune: Int(tune), live: remote.live) }
            .contentShape(Rectangle())
            .modifier(Hands(changed: { events, now in hands(events, now: now, head: head) },
                            lifted: { id, now in lift(id, now: now, head: head) }))
            .focusable()
            .digitalCrownRotation(detent: $tune, from: -12, through: 12, by: 1, sensitivity: .low,
                                  isContinuous: false, isHapticFeedbackEnabled: true)
            .accessibilityElement()
            .accessibilityLabel("Drum head")
            .accessibilityHint("Tap the middle for a kick, further out for tom, snare and hat, the edge for a click.")
            .accessibilityAction { strike(at: CGPoint(x: head.size.width / 2, y: head.size.height / 2), head: head, now: now()) }
        }
        .ignoresSafeArea()
        ._statusBarHidden(true)
        .persistentSystemOverlays(.hidden)
        .onChange(of: phase == .active, initial: true) { _, ready in
            if ready { try? instrument.prepare() } else { instrument.stop() }
        }
    }

    private func now() -> Double { ProcessInfo.processInfo.systemUptime }

    // MARK: Hands on the head

    /// New fingers strike; a finger that has travelled 4.5% of the head from
    /// where it last struck strikes again after 70 ms (Menu Band's drag
    /// contract, rejecting jitter); the fastest-moving finger rubs.
    private func hands(_ events: [(id: AnyHashable, at: CGPoint)], now: Double, head: Head) {
        var rubber: (id: AnyHashable, at: CGPoint, dx: Double, dy: Double, speed: Double)?
        for event in events {
            guard var contact = contacts[event.id] else {
                let anchors = contacts.values.map(\.at)
                contacts[event.id] = Contact(at: event.at, strikeAt: event.at, strikeTime: now, time: now)
                strike(at: event.at, anchors: anchors, head: head, now: now)
                continue
            }
            let dx = Double(event.at.x - contact.at.x) / head.width
            let dy = Double(event.at.y - contact.at.y) / head.width
            let speed = hypot(dx, dy) / max(0.001, now - contact.time)
            if speed > 0.02, speed > rubber?.speed ?? 0 { rubber = (event.id, event.at, dx, dy, speed) }
            contact.at = event.at
            contact.time = now
            let travelled = hypot(event.at.x - contact.strikeAt.x, event.at.y - contact.strikeAt.y) / head.width
            if travelled > 0.045, now - contact.strikeTime >= 0.07 {
                let anchors = contacts.filter { $0.key != event.id }.values.map(\.at)
                strike(at: event.at, anchors: anchors, head: head, now: now)
                contact.strikeAt = event.at
                contact.strikeTime = now
            }
            contacts[event.id] = contact
        }
        if let rubber {
            // One-pole smoothing: touches arrive in bursts, and unsmoothed
            // speed makes the head's pitch flicker instead of sweep.
            rubSpeed += 0.35 * (rubber.speed - rubSpeed)
            let anchors = contacts.filter { $0.key != rubber.id }.values.map(\.at)
            rub(at: rubber.at, anchors: anchors, dx: rubber.dx, dy: rubber.dy, head: head)
            lastRub = now
            // A finger that stops moving has stopped rubbing, even if it stays down.
            Task { @MainActor in
                try? await Task.sleep(for: .milliseconds(60))
                if lastRub == now { stillRub() }
            }
        }
    }

    private func lift(_ id: AnyHashable, now: Double, head: Head) {
        guard let contact = contacts.removeValue(forKey: id) else { return }
        liftOff(at: contact.at, anchors: contacts.values.map(\.at), head: head)
        if contacts.isEmpty { stillRub() }
    }

    private var tuning: Double { pow(2, tune / 12) }

    private func hit(_ wave: ACDrumWave, _ tone: Double, _ duration: Double, _ volume: Double,
                     _ attack: Double, _ decay: Double) {
        instrument.hit(wave, tone: tone, duration: duration, volume: volume, attack: attack, decay: decay)
    }

    // MARK: The strike, the lift and the rub (notepat.mjs playPadStrike, playPadLift, updatePadScratch)

    private func strike(at p: CGPoint, anchors: [CGPoint] = [], head: Head, now: Double) {
        let velocity = head.velocity(at: p, anchors: anchors.count)
        let v = min(2.2, max(0.1, velocity / 100))
        let radius = head.depth(at: p), theta = head.angle(at: p)

        // The centroid carries the head's full energy; perimeter materials are
        // progressively quieter so bright rim spectra cannot win on loudness.
        let strikeLevel = v * (1 - 0.38 * smoothstep(0.46, 1, radius))
        let edge = smoothstep(0.62, 0.70, radius)
        let outerClick = smoothstep(0.88, 0.965, radius)
        let hatEdge = edge * (1 - outerClick * 0.94)
        let tomBand = smoothstep(0.23, 0.31, radius) * (1 - smoothstep(0.40, 0.48, radius))
        let snareBand = smoothstep(0.40, 0.48, radius) * (1 - smoothstep(0.62, 0.70, radius))

        // Each resting finger tightens the head slightly and shortens its tails.
        let tension = (1 + min(0.45, Double(anchors.count) * 0.10)) * tuning
        let fingerDamping = min(0.68, Double(anchors.count) * 0.13)
        // A taut shallow hand drum, not a deep timpani.
        let fundamental = (104 + radius * 28) * tension

        let centerKick = 1 - smoothstep(0.10, 0.38, radius)
        if centerKick > 0.01 {
            let k = centerKick * strikeLevel
            hit(.noise, 2500, 0.0025, 0.48 * k, 0.0002, 0.0022)
            hit(.sine, 200, 0.012, 0.90 * k, 0.0005, 0.011)
            hit(.sine, 150, 0.045, 1.05 * k, 0.001, 0.044)
            hit(.sine, 90, 0.080, 0.70 * k, 0.002, 0.078)
            hit(.sine, 55, 0.17, 0.74 * k, 0.003, 0.164)
        }

        let membraneBlend = 0.12 + 0.88 * smoothstep(0.12, 0.40, radius)
        for (i, mode) in Self.modes.enumerated() {
            let strikeShape = abs(Self.besselJ(mode.m, mode.root * radius) * cos(Double(mode.m) * theta))
            // A mode shaped strongly where a finger rests barely sounds; one
            // with a node there rings on.
            var constraint = 1.0
            for anchor in anchors {
                let shape = abs(Self.besselJ(mode.m, mode.root * head.depth(at: anchor))
                                * cos(Double(mode.m) * head.angle(at: anchor)))
                constraint *= max(0.18, 1 - shape * 0.72)
            }
            let amplitude = mode.gain * strikeShape * constraint * (1 - edge) * strikeLevel * membraneBlend
            guard amplitude > 0.004 else { continue }
            let duration = max(0.060, (0.285 - Double(i) * 0.019) * (1 - fingerDamping))
            hit(.sine, fundamental * mode.root / Self.modes[0].root, duration, amplitude * 0.82, 0.0008, duration * 0.94)
        }

        // Contact texture crosses into a hat band, then collapses to a dry
        // click over the last few percent of the perimeter.
        let contact = 0.012 + hatEdge * 0.014
        hit(.noise, 2400 + hatEdge * 6200, contact, (0.22 + hatEdge * 0.09) * (1 - outerClick * 0.58) * strikeLevel,
            0.0002, contact * 0.92)
        if tomBand > 0.01 {
            hit(.sine, 148 * tension, 0.105, 0.25 * tomBand * strikeLevel, 0.0005, 0.098)
            hit(.triangle, 222 * tension, 0.052, 0.12 * tomBand * strikeLevel, 0.0003, 0.048)
        }
        if snareBand > 0.01 {
            hit(.noise, 4300, 0.064, 0.24 * snareBand * strikeLevel, 0.0003, 0.060)
            hit(.square, 196 * tension, 0.038, 0.045 * snareBand * strikeLevel, 0.0004, 0.035)
        }
        if hatEdge > 0.02 {
            for f in Self.hatFreqs {
                hit(.square, f, 0.008 + hatEdge * 0.014, 0.035 * hatEdge * strikeLevel, 0.0002, 0.007 + hatEdge * 0.012)
            }
        }
        if outerClick > 0.01 {
            // The click carries its own energy rather than the membrane's
            // edge attenuation, so it still punches on a small speaker.
            let click = outerClick * v
            hit(.noise, 7200, 0.0020, 0.50 * click, 0.00005, 0.00165)
            hit(.triangle, 1650 * tension, 0.0040, 0.38 * click, 0.00008, 0.0035)
            hit(.sine, 520 * tension, 0.0055, 0.20 * click, 0.0001, 0.0048)
        }

        remote.send(["k": "s", "r": radius, "t": theta, "v": velocity, "u": tune,
                     "a": anchors.map { [head.depth(at: $0), head.angle(at: $0)] }])
        if haptics { WKInterfaceDevice.current().play(.click) }
        strikes.append(Strike(at: p, zone: Zone(radius), time: Date.now.timeIntervalSinceReferenceDate, level: v))
        if strikes.count > 12 { strikes.removeFirst() }
        let struck = strikes.last?.time
        Task { @MainActor in
            try? await Task.sleep(for: .seconds(Head.fade))
            strikes.removeAll { $0.time <= (struck ?? 0) }
        }
    }

    /// A finger leaving the head: lighter than a strike — a low dry tack off
    /// the skin, a tiny closure on the hat band, a near-instant click at the rim.
    private func liftOff(at p: CGPoint, anchors: [CGPoint], head: Head) {
        let distance = head.depth(at: p)
        let v = 64.0 / 127
        var proximity = 0.0
        for a in anchors { proximity += 1 - min(1, hypot(a.x - p.x, a.y - p.y) / head.width) }
        if !anchors.isEmpty { proximity /= Double(anchors.count) }
        let tension = (1 + min(0.62, Double(anchors.count) * 0.12 + proximity * 0.26)) * tuning
        let damping = max(0.45, 1 - Double(anchors.count) * 0.09 - proximity * 0.22)
        remote.send(["k": "l", "r": distance, "t": head.angle(at: p), "n": anchors.count, "p": proximity, "u": tune])
        let edge = smoothstep(0.62, 0.70, distance)
        let outerClick = smoothstep(0.88, 0.965, distance)
        let centerKick = 1 - smoothstep(0.10, 0.38, distance)
        let tomBand = smoothstep(0.23, 0.31, distance) * (1 - smoothstep(0.40, 0.48, distance))
        let snareBand = smoothstep(0.40, 0.48, distance) * (1 - smoothstep(0.62, 0.70, distance))
        if centerKick > 0.01 {
            hit(.sine, 70 * tension, 0.045 * damping, 0.18 * centerKick * v, 0.0005, 0.043 * damping)
            hit(.noise, 1450, 0.003, 0.07 * centerKick * v, 0.0001, 0.0027)
        }
        if tomBand > 0.01 {
            hit(.sine, 148 * tension, 0.022 * damping, 0.10 * tomBand * v, 0.0002, 0.020 * damping)
        }
        if snareBand > 0.01 {
            hit(.noise, 3500 * tension, 0.006 * damping, 0.12 * snareBand * v, 0.0001, 0.0055 * damping)
            hit(.triangle, 190 * tension, 0.016 * damping, 0.065 * snareBand * v, 0.0002, 0.014 * damping)
        }
        let hatLift = edge * (1 - outerClick * 0.92)
        if hatLift > 0.01 {
            for f in Self.hatFreqs { hit(.square, f, 0.005, 0.014 * hatLift * v, 0.0001, 0.0045) }
        }
        if outerClick > 0.01 {
            hit(.noise, 7800, 0.0016, 0.32 * outerClick * v, 0.00004, 0.0013)
            hit(.triangle, 1900 * tension, 0.0030, 0.24 * outerClick * v, 0.00005, 0.0025)
            hit(.sine, 600 * tension, 0.0040, 0.12 * outerClick * v, 0.00008, 0.0034)
        }
    }

    /// Rubbing the head, as opposed to hitting it: one continuous voice that
    /// follows the finger. The contours are the strike bands' own numbers, so
    /// rubbing and hitting agree about where the skin stops and the rim starts.
    private func rub(at p: CGPoint, anchors: [CGPoint], dx: Double, dy: Double, head: Head) {
        let radius = head.depth(at: p)
        let separations = anchors.map { min(1, hypot($0.x - p.x, $0.y - p.y) / head.width) }
        let proximity = separations.isEmpty ? 0 : separations.reduce(0) { $0 + (1 - $1) } / Double(separations.count)
        let tension = 1 + Double(anchors.count) * 0.14 + proximity * 0.30

        // Seams between materials have more tooth than the fields either side,
        // and crossing one is louder than sliding along it.
        let seam = [0.30, 0.46, 0.64, 0.88].reduce(0.0) { max($0, exp(-pow((radius - $1) / 0.045, 2))) }
        let before = head.depth(at: CGPoint(x: p.x - dx * head.width, y: p.y - dy * head.width))
        let travel = hypot(dx, dy) * 2
        let crossing = travel < 1e-6 ? 0 : min(1, abs(radius - before) / travel)

        var level = min(0.14, max(0, rubSpeed) * 0.052)
        level = min(0.14, level * (1 + crossing * (0.12 + seam * 0.24)))

        func mix(_ a: Double, _ b: Double, _ t: Double) -> Double { a + (b - a) * t }
        let toSnare = smoothstep(0.23, 0.31, radius), toRim = smoothstep(0.40, 0.48, radius)
        let toHat = smoothstep(0.62, 0.70, radius), toClick = smoothstep(0.88, 0.965, radius)

        // Skin is dry and covered, mostly low-mid friction; tooth arrives with
        // the wires, the rim, and finally the bare edge.
        var cutoff = mix(mix(mix(mix(175, 430, toSnare), 680, toRim), 1250, toHat), 2050, toClick)
        cutoff *= (0.88 + tension * 0.12) * (1 + crossing * seam * 0.20)
        var resonance = mix(mix(mix(mix(48, 90, toSnare), 185, toRim), 360, toHat), 560, toClick) * tension
        let w = Double(head.width)
        let pathVariation = 1 + 0.055 * sin((Double(p.x) / w * 2.7 + Double(p.y) / w * 3.9) * .pi)
        let direction = max(1e-6, hypot(dx, dy))
        let directionBend = 1 + max(-0.06, min(0.06, (dx * 0.045 + dy * 0.030) / direction))
        // Speed moves the pitch in octaves: a brisk drag sweeps a bit over two.
        let pitch = pow(2, min(2.25, max(0, rubSpeed) * 0.82))
        resonance *= pathVariation * pitch * directionBend * (1 + crossing * seam * 0.14) * tuning

        var roughness = mix(mix(mix(mix(0.30, 0.78, toSnare), 0.48, toRim), 0.70, toHat), 0.38, toClick)
        roughness = min(1, roughness + proximity * 0.26 + crossing * seam * 0.24)

        let release = max(0.004, 0.010 - Double(anchors.count) * 0.0012 - proximity * 0.003)
        instrument.rub(level: level, cutoff: cutoff, resonance: resonance, roughness: roughness, release: release)
        remote.rub(["k": "r", "l": level, "c": cutoff, "z": resonance, "g": roughness, "e": release])
        rubbing = true
    }

    private func stillRub() {
        guard rubbing else { return }
        rubbing = false
        rubSpeed = 0
        instrument.stillRub()
        remote.send(["k": "x"])
    }

    // MARK: The membrane

    /// Mode number, Bessel root and strike weight for the first ten modes of a circular membrane.
    private static let modes: [(m: Int, root: Double, gain: Double)] = [
        (0, 2.4048, 0.46), (1, 3.8317, 0.70), (2, 5.1356, 0.58), (0, 5.5201, 0.34), (3, 6.3802, 0.40),
        (1, 7.0156, 0.34), (4, 7.5883, 0.29), (2, 8.4172, 0.24), (0, 8.6537, 0.15), (5, 8.7715, 0.18),
    ]
    /// The 808 hat cluster the membrane rings at its edge.
    private static let hatFreqs = [800, 540, 522.7, 369.6]

    /// Bessel J of integer order by ascending series, built by ratio so no
    /// factorial is formed. The head only asks for m ≤ 5 and x ≤ 8.8.
    private static func besselJ(_ m: Int, _ x: Double) -> Double {
        let h = x / 2
        var term = 1.0
        for i in stride(from: 1, through: m, by: 1) { term *= h / Double(i) }
        var sum = term
        for k in 1..<24 {
            term *= -h * h / Double(k * (k + m))
            sum += term
            if abs(term) < 1e-9 { break }
        }
        return sum
    }
}

private struct Strike { let at: CGPoint; let zone: Zone; let time: Double; let level: Double }

private func smoothstep(_ edge0: Double, _ edge1: Double, _ x: Double) -> Double {
    let t = min(1, max(0, (x - edge0) / (edge1 - edge0)))
    return t * t * (3 - 2 * t)
}

/// Which of the five instruments a depth lands on, and its colours: the
/// membrane's materials as Menu Band paints its light skin, and the brighter
/// zone colour a strike flashes.
private enum Zone: CaseIterable {
    case kick, tom, snare, hat, click

    init(_ radius: Double) {
        self = radius < 0.30 ? .kick : radius < 0.46 ? .tom : radius < 0.64 ? .snare : radius < 0.88 ? .hat : .click
    }

    /// Where the zone starts and ends, as depth from the centre.
    var inner: Double { [0, 0.30, 0.46, 0.64, 0.88][Self.allCases.firstIndex(of: self)!] }
    var outer: Double { [0.30, 0.46, 0.64, 0.88, 1][Self.allCases.firstIndex(of: self)!] }
    var name: String { self == .click ? "rim" : "\(self)" }

    var skin: Color {
        switch self {
        case .click: rgb(247, 232, 196)
        case .hat: rgb(184, 196, 158)
        case .snare: rgb(194, 115, 77)
        case .tom: rgb(214, 173, 102)
        case .kick: rgb(122, 74, 48)
        }
    }

    var flash: Color {
        switch self {
        case .kick: rgb(210, 60, 60)
        case .tom: rgb(225, 130, 55)
        case .snare: rgb(235, 220, 170)
        case .hat: rgb(110, 215, 225)
        case .click: rgb(180, 140, 235)
        }
    }

    private func rgb(_ r: Double, _ g: Double, _ b: Double) -> Color { Color(red: r / 255, green: g / 255, blue: b / 255) }
}

/// The screen as a drum head: depth is 0 at the middle and 1 at every side
/// and corner of the rounded screen (a signed-distance field, so each contour
/// runs parallel to the real edge), measured against the narrower half.
private struct Head {
    let size: CGSize
    static let fade = 0.5  // seconds a strike's flash and ripple last

    var width: Double { Double(min(size.width, size.height)) }
    private var corner: Double { width * 0.22 }  // the watch screen's own rounding

    func depth(at p: CGPoint) -> Double {
        let hw = Double(size.width) / 2, hh = Double(size.height) / 2
        let px = abs(Double(p.x) - hw), py = abs(Double(p.y) - hh)
        let qx = px - (hw - corner), qy = py - (hh - corner)
        let outside = hypot(max(qx, 0), max(qy, 0)), inside = min(max(qx, qy), 0)
        let inward = max(0, -(outside + inside - corner))
        return 1 - min(1, inward / min(hw, hh))
    }

    func angle(at p: CGPoint) -> Double {
        atan2(Double(p.y - size.height / 2), Double(p.x - size.width / 2))
    }

    /// With no pressure to read, geometry stands in: strikes nearer the middle
    /// carry more energy, and a crowded head a little less. 42–127.
    func velocity(at p: CGPoint, anchors: Int) -> Double {
        let sx = Double(p.x / size.width - 0.5) * 2, sy = Double(p.y / size.height - 0.5) * 2
        let contour = 0.36 + 0.64 * pow(max(0, 1 - depth(at: p)), 0.62)
        let modal = 0.91 + 0.09 * cos(sx * .pi) * cos(sy * .pi)
        let anchorGain = 1 - min(0.30, Double(anchors) * 0.055)
        return (42 + min(1, max(0.22, contour * modal * anchorGain)) * 85).rounded()
    }

    /// The contour at a depth: the screen inset by what is left to the middle.
    /// Drawn rounder than the true offset (which squares off inward) so the
    /// rings read as a skin; the corners differ from the zones by a few points.
    func ring(_ depth: Double) -> Path {
        let inset = (1 - depth) * width / 2
        let rect = CGRect(origin: .zero, size: size).insetBy(dx: inset, dy: inset)
        let round = max(corner - inset, Double(min(rect.width, rect.height)) * 0.3)
        return Path(roundedRect: rect, cornerRadius: round, style: .continuous)
    }

    func paint(_ context: inout GraphicsContext, strikes: [Strike], now: Double, still: Bool) {
        for zone in Zone.allCases.reversed() {  // rim first, the kick on top
            let ring = ring(zone.outer)
            context.fill(ring, with: .color(zone.skin.opacity(0.88)))
            // A shadow just inside each seam, so the rings read as a stretched skin.
            context.stroke(ring, with: .color(.black.opacity(0.22)), lineWidth: 2)
        }
        // A dot at the centre, as a drum head wears one.
        let dot = width * 0.3
        context.fill(Path(ellipseIn: CGRect(x: size.width / 2 - dot / 2, y: size.height / 2 - dot / 2, width: dot, height: dot)),
                     with: .color(.white.opacity(0.08)))
        for strike in strikes {
            let age = (now - strike.time) / Self.fade
            guard age < 1 else { continue }
            let left = 1 - age
            // The struck ring lights in its zone's colour and fades.
            var band = ring(strike.zone.outer)
            if strike.zone != .kick { band.addPath(ring(strike.zone.inner)) }
            context.fill(band, with: .color(strike.zone.flash.opacity(0.55 * left)), style: FillStyle(eoFill: true))
            // A ripple spreads from the finger.
            let reach = still ? 18 : 10 + age * width * 0.45 * min(1.4, strike.level)
            let ripple = Path(ellipseIn: CGRect(x: strike.at.x - reach, y: strike.at.y - reach, width: reach * 2, height: reach * 2))
            context.stroke(ripple, with: .color(strike.zone.flash.opacity(left)), lineWidth: 1 + 3 * left)
        }
    }

    /// Each ring's name at its top, small, in the skin's darker ink.
    func labels(tune: Int, live: Bool) -> some View {
        ZStack(alignment: .top) {
            ForEach(Zone.allCases, id: \.self) { zone in
                let text = zone == .kick && tune != 0 ? "kick \(tune > 0 ? "+" : "")\(tune)" : zone.name
                HStack(spacing: 3) {
                    Text(text)
                    // On the rim: green while the drum circle is hearing this watch.
                    if zone == .click { Circle().fill(live ? Color.green : Color.black.opacity(0.25)).frame(width: 5, height: 5) }
                }
                    .font(.system(size: zone == .kick ? 12 : 10, weight: .heavy, design: .rounded))
                    .foregroundStyle(zone == .kick ? Color.white.opacity(0.5) : Color.black.opacity(0.38))
                    .position(x: size.width / 2,
                              y: zone == .kick ? size.height / 2 : (1 - (zone.inner + zone.outer) / 2) * width / 2 + 2)
            }
        }
        .allowsHitTesting(false)
        .accessibilityHidden(true)
    }
}

/// Every finger on the head, as it lands, moves and lifts (one finger before watchOS 11).
private struct Hands: ViewModifier {
    let changed: (_ events: [(id: AnyHashable, at: CGPoint)], _ now: Double) -> Void
    let lifted: (_ id: AnyHashable, _ now: Double) -> Void
    @State private var down: Set<AnyHashable> = []

    private func now() -> Double { ProcessInfo.processInfo.systemUptime }

    @available(watchOS 11, *)
    private func update(_ events: SpatialEventCollection) {
        var moving: [(id: AnyHashable, at: CGPoint)] = []
        for event in events {
            if event.phase == .active { moving.append((event.id, event.location)); down.insert(event.id) }
            else if down.remove(event.id) != nil { lifted(event.id, now()) }
        }
        if !moving.isEmpty { changed(moving, now()) }
    }

    private func liftAll() { for id in down { lifted(id, now()) }; down.removeAll() }

    func body(content: Content) -> some View {
        Group {
            if #available(watchOS 11, *) {
                content.gesture(SpatialEventGesture()
                    .onChanged(update)
                    .onEnded { events in update(events); liftAll() })
            } else {
                content.gesture(DragGesture(minimumDistance: 0)
                    .onChanged { down.insert(AnyHashable(0)); changed([(AnyHashable(0), $0.location)], now()) }
                    .onEnded { _ in liftAll() })
            }
        }
        .onDisappear(perform: liftAll)
    }
}

/// Sends every strike, lift and rub to the session server, which plays them
/// out loud on every open aesthetic.computer/trackdrum (one drum circle). A
/// watch app may not hold a socket open (TN3135), so each is an HTTP POST;
/// what one touch update produces goes in one request, and rubs go at most
/// about 30 times a second.
@MainActor
private final class Remote: ObservableObject {
    @Published private(set) var live = false  // the relay answered in the last few seconds
    private static let url = URL(string: "https://session-server.aesthetic.computer/trackdrum")!
    private let session: URLSession = {
        let configuration = URLSessionConfiguration.ephemeral
        configuration.timeoutIntervalForRequest = 3
        configuration.waitsForConnectivity = false
        return URLSession(configuration: configuration)
    }()
    private let sender = String(UInt32.random(in: 0...UInt32.max), radix: 36)
    private var count = 0
    private var pending: [[String: Any]] = []
    private var lastRub = 0.0
    private var answered = 0.0

    func send(_ event: [String: Any]) {
        count += 1
        var event = event
        event["w"] = sender
        event["i"] = count
        pending.append(event)
        if pending.count == 1 { DispatchQueue.main.async { self.flush() } }
    }

    func rub(_ event: [String: Any]) {
        let now = ProcessInfo.processInfo.systemUptime
        guard now - lastRub >= 0.033 else { return }
        lastRub = now
        send(event)
    }

    private func flush() {
        guard !pending.isEmpty, let body = try? JSONSerialization.data(withJSONObject: ["events": pending]) else { return }
        pending.removeAll()
        var request = URLRequest(url: Self.url)
        request.httpMethod = "POST"
        request.setValue("application/json", forHTTPHeaderField: "Content-Type")
        request.httpBody = body
        session.dataTask(with: request) { _, response, _ in
            let ok = (response as? HTTPURLResponse)?.statusCode == 200
            Task { @MainActor in self.heard(ok) }
        }.resume()
    }

    private func heard(_ ok: Bool) {
        let now = ProcessInfo.processInfo.systemUptime
        if ok { answered = now }
        live = ok
        Task { @MainActor in
            try? await Task.sleep(for: .seconds(4))
            if ProcessInfo.processInfo.systemUptime - self.answered >= 4 { self.live = false }
        }
    }
}
