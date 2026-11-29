import AppKit
import ApplicationServices
import CoreGraphics
import CoreVideo
import GameController

/// Pad Hand — pick up a game controller and it is the Mac's pointer.
///
///   left stick     move the pointer
///   right stick    scroll
///   RT, or A       the mouse button: down on press, up on release, so a
///                  drag is the stick moving while A is held
///   B, held        speak: Menu Band's Squawk listens while it is held and types
///                  what it heard on release (a tap toggles it). The red button: record
///   RB             the right mouse button
///   X              Return          START   Escape
///   d-pad          walk the prompt wall (WindowNav, as ⌘⌥ + arrow)
///   LB + d-pad     the arrow keys
///   LT             the lens, by pressure: the screen closes in on the pointer the
///                  harder it is squeezed, as a gun's sights do in rax
///   Y, held        the radial menu: aim with the left stick, let go to fire
///   HOME tapped, or
///   SELECT+START   hand the pad over: to the Mac if the app in front has
///                  it, to the app if the Mac has it
///
/// It wakes on the first press or push and rests after a few seconds of
/// nothing, so a pad lying on the desk costs no timer. An app that reads the
/// pad itself (Aesthetic Computer, Oskiewar, GeForce NOW, Steam, anything in
/// a games category) keeps it while it is in front: one stick moving both a
/// game and the pointer is worse than either. SELECT+START takes it from
/// such an app, which is how the pointer leaves the Aesthetic Computer
/// window; clicking back into the app gives it back.
///
/// The presses are ordinary HID events posted at the session tap, so they
/// need the Accessibility grant the tiler already holds and nothing more.
/// Main-thread only: GameController delivers on main, and so does the timer.
final class PadHand {
    static let shared = PadHand()
    private init() {}

    /// The menu's switch (Paths.padHandDisabledFlag). Off: the pad is ignored.
    var enabled = true {
        didSet { if !enabled, oldValue { rest() } }
    }

    private enum Stance { case auto, taken, dropped }

    /// Apps that read the pad themselves.
    private static let padApps: Set<String> = [
        "aesthetic.computer",
        "computer.aesthetic.oskiewar",
        "com.nvidia.gfnpc.mall",
        "com.valvesoftware.steam",
    ]
    private var gameCategory: [String: Bool] = [:]

    private static let dead: Float = 0.15
    private static let wakeAt: Float = 0.35      // a resting stick drifts under this
    private static let restAfter: TimeInterval = 6
    private static let moveSpeed: CGFloat = 1500   // points a second at full tilt
    private static let scrollSpeed: CGFloat = 2200 // pixels a second at full tilt
    private static let repeatDelay: TimeInterval = 0.32
    private static let repeatEvery: TimeInterval = 0.14

    private var started = false
    private var pad: GCExtendedGamepad?
    private var timer: DispatchSourceTimer?
    private var lastTick: TimeInterval = 0
    private var lastInput: TimeInterval = 0
    private var lastRest: TimeInterval = 0
    private var stance: Stance = .auto
    private var chordWas = false
    private var triggerDown = false
    private var aimSqueeze: CGFloat = 0, glideZoom: CGFloat = 1, lensOn = true
    private var homeWas = false, homeAt: TimeInterval = 0
    private var cameFrom: NSRunningApplication? // the pad app HOME took the pad from, to go back to
    private var talkAt: TimeInterval = 0

    private var was = Buttons()
    // The glide: the pointer and the scroll are moved once per display frame
    // on the display link's own thread, so a busy main thread or a timer
    // beating against the refresh cannot make the motion uneven. Main tells
    // it three things under the lock; the rest is the link thread's alone.
    private let glideLock = NSLock()
    private var link: CVDisplayLink?
    private var glidePad: GCExtendedGamepad?
    private var glideHeld: CGEventType = .mouseMoved
    private var glideFrozen = false
    private var glideLast: TimeInterval = 0
    private var velocity = CGPoint.zero, scrollVelocity = CGPoint.zero
    private var position: CGPoint?   // nil while the stick rests: the mouse may have moved
    private var moveRemainder = CGPoint.zero, scrollRemainder = CGPoint.zero
    private let glideSource = CGEventSource(stateID: .hidSystemState)
    private var leftDown = false, rightDown = false
    private var clickCount: Int64 = 1
    private var lastClickAt: TimeInterval = 0
    private var lastClickPoint = CGPoint.zero
    private var padRepeat: (dir: WindowNav.Direction, at: TimeInterval)?
    private var radial: PadRadial?
    private let source = CGEventSource(stateID: .hidSystemState)

    private struct Buttons {
        var a = false, b = false, x = false, y = false
        var lb = false, rb = false, menu = false, talk = false
        var dpad: WindowNav.Direction?
    }

    // ── lifecycle ────────────────────────────────────────────────────────

    func start() {
        guard !started else { return }
        started = true
        // A menu bar app is never the active one; without this the pad is silent.
        if #available(macOS 11.3, *) { GCController.shouldMonitorBackgroundEvents = true }
        let center = NotificationCenter.default
        center.addObserver(forName: .GCControllerDidConnect, object: nil, queue: .main) { [weak self] note in
            if let controller = note.object as? GCController { self?.bind(controller) }
        }
        center.addObserver(forName: .GCControllerDidDisconnect, object: nil, queue: .main) { [weak self] note in
            guard let self, let controller = note.object as? GCController,
                  controller.extendedGamepad === self.pad else { return }
            self.rest()
            self.pad = nil
        }
        NSWorkspace.shared.notificationCenter.addObserver(
            forName: NSWorkspace.didActivateApplicationNotification, object: nil, queue: .main
        ) { [weak self] _ in
            // A new app in front is asked afresh whose the pad is.
            guard let self else { return }
            // (Slab coming in front is HOME's own doing: the pad stays taken.)
            if NSWorkspace.shared.frontmostApplication?.processIdentifier == ProcessInfo.processInfo.processIdentifier, self.stance == .taken { return }
            self.stance = .auto
            // (Back in a pad app by any road, a long press of HOME among them: there is nothing to go back to.)
            if self.readsPad(NSWorkspace.shared.frontmostApplication) { self.cameFrom = nil }
            if self.timer != nil, !self.mine { self.rest() }
        }
        GCController.controllers().forEach(bind)
    }

    func stop() {
        rest()
        for controller in GCController.controllers() {
            controller.extendedGamepad?.valueChangedHandler = nil
        }
    }

    private func bind(_ controller: GCController) {
        controller.extendedGamepad?.valueChangedHandler = { [weak self] gamepad, _ in
            self?.heard(gamepad)
        }
    }

    // ── whose pad it is ──────────────────────────────────────────────────

    private var frontApp: NSRunningApplication? { NSWorkspace.shared.frontmostApplication }

    private func readsPad(_ app: NSRunningApplication?) -> Bool {
        guard let id = app?.bundleIdentifier else { return false }
        if Self.padApps.contains(id) { return true }
        if let known = gameCategory[id] { return known }
        let category = app?.bundleURL.flatMap { Bundle(url: $0) }?
            .object(forInfoDictionaryKey: "LSApplicationCategoryType") as? String
        let game = category?.contains("games") ?? false
        gameCategory[id] = game
        return game
    }

    private var mine: Bool {
        switch stance {
        case .taken: return true
        case .dropped: return false
        case .auto: return !readsPad(frontApp)
        }
    }

    private func chord(_ g: GCExtendedGamepad) -> Bool {
        if let select = g.buttonOptions { return select.isPressed && g.buttonMenu.isPressed }
        return (g.leftThumbstickButton?.isPressed ?? false) && (g.rightThumbstickButton?.isPressed ?? false)
    }

    /// Every change on any pad lands here. While the pad rests or belongs to
    /// the app in front, this is all that runs.
    private func heard(_ g: GCExtendedGamepad) {
        guard enabled else { return }
        // HOME is a tap: it acts when it is let go, and only if it was not held.
        // A long press is macOS's own (System Settings › Game Controllers brings
        // an app forward on it: here, Aesthetic Computer), and acting on the
        // press as well did both at once.
        let homeNow = g.buttonHome?.isPressed ?? false
        if homeNow != homeWas {
            homeWas = homeNow
            let now = ProcessInfo.processInfo.systemUptime
            if homeNow { homeAt = now }
            else if now - homeAt < 0.45 { pad = g; handOver(); return }
        }
        let chordNow = chord(g)
        if chordNow, !chordWas {
            chordWas = true
            pad = g
            handOver()
            return
        }
        chordWas = chordNow
        guard timer == nil, mine else { return }
        let stick = max(abs(g.leftThumbstick.xAxis.value), abs(g.leftThumbstick.yAxis.value),
                        abs(g.rightThumbstick.xAxis.value), abs(g.rightThumbstick.yAxis.value))
        let pressed = g.buttonA.isPressed || g.buttonB.isPressed || g.buttonX.isPressed || g.buttonY.isPressed
            || g.leftShoulder.isPressed || g.rightShoulder.isPressed || g.buttonMenu.isPressed
            || g.rightTrigger.value > 0.2 || g.leftTrigger.value > 0.2
            || g.dpad.up.isPressed || g.dpad.down.isPressed || g.dpad.left.isPressed || g.dpad.right.isPressed
        guard pressed || stick > Self.wakeAt else { return }
        pad = g
        wake()
    }

    /// HOME, or SELECT+START. From an app that reads the pad: that app is put
    /// behind (Slab comes in front of it, so it lets go of the pointer and
    /// stops hearing the pad) and the pad is the Mac's. Again: back in front
    /// of that app, and the pad is its own.
    private func handOver() {
        if let app = cameFrom, !app.isTerminated, mine {
            cameFrom = nil
            rest()
            stance = .auto
            app.activate(options: [.activateIgnoringOtherApps])
            PadBadge.shared.say("pad → \(app.localizedName ?? "the app")")
        } else if mine {
            stance = .dropped
            rest()
            PadBadge.shared.say("pad → \(frontApp?.localizedName ?? "the app")")
        } else {
            cameFrom = readsPad(frontApp) ? frontApp : nil
            if cameFrom != nil { NSApp.activate(ignoringOtherApps: true) }
            stance = .taken
            wake(quiet: true)
            PadBadge.shared.say("pad → Mac")
        }
    }

    // ── waking and resting ───────────────────────────────────────────────

    private func wake(quiet: Bool = false) {
        guard timer == nil else { return }
        guard AXIsProcessTrusted() else {
            PadBadge.shared.say("pad needs Accessibility for Slab")
            return
        }
        let now = ProcessInfo.processInfo.systemUptime
        lastTick = now
        lastInput = now
        // What is held on waking belongs to whoever had the pad: only a new press counts.
        if let pad { was = read(pad) }
        lensOn = !FileManager.default.fileExists(atPath: Paths.zoomLensDisabledFlag)
        tellGlide(pad: pad, frozen: false)
        if link == nil {
            CVDisplayLinkCreateWithActiveCGDisplays(&link)
            if let link { CVDisplayLinkSetOutputHandler(link) { [weak self] _, _, _, _, _ in
                self?.glide()
                return kCVReturnSuccess
            } }
        }
        if let link { CVDisplayLinkStart(link) }
        let t = DispatchSource.makeTimerSource(queue: .main)
        t.schedule(deadline: .now(), repeating: .milliseconds(8), leeway: .milliseconds(1))
        t.setEventHandler { [weak self] in self?.tick() }
        t.resume()
        timer = t
        // The deck draws the pad and what each part does for as long as it is awake.
        PadDeck.shared.show(said: "\(pad?.controller?.vendorName ?? "")\n\(pad?.controller?.productCategory ?? "")")
    }

    private func rest() {
        timer?.cancel()
        timer = nil
        PadDeck.shared.hide()
        PadTrail.shared.clear()
        if ZoomLens.aiming { ZoomLens.aim(0, at: CGEvent(source: nil)?.location ?? .zero) }
        aimSqueeze = 0
        glideLock.lock(); glideZoom = 1; glideLock.unlock()
        if let link, CVDisplayLinkIsRunning(link) { CVDisplayLinkStop(link) }
        tellGlide(pad: nil, frozen: false)
        lastRest = ProcessInfo.processInfo.systemUptime
        let at = CGEvent(source: nil)?.location ?? .zero
        if leftDown { button(.leftMouseUp, .left, at); leftDown = false }
        if rightDown { button(.rightMouseUp, .right, at); rightDown = false }
        radial?.close()
        radial = nil
        padRepeat = nil
    }

    // ── the glide ────────────────────────────────────────────────────────

    private func tellGlide(pad: GCExtendedGamepad?, frozen: Bool) {
        glideLock.lock()
        glidePad = pad
        glideFrozen = frozen
        glideHeld = leftDown ? .leftMouseDragged : rightDown ? .rightMouseDragged : .mouseMoved
        glideLock.unlock()
    }

    /// One display frame. The stick sets a speed to reach, and the pointer's
    /// own speed eases toward it: quicker to stop than to start, so it lands
    /// where the thumb let go.
    private func glide() {
        glideLock.lock()
        let pad = glidePad, held = glideHeld, frozen = glideFrozen, zoom = glideZoom
        glideLock.unlock()
        let now = ProcessInfo.processInfo.systemUptime
        let dt = CGFloat(min(0.05, max(0.001, now - glideLast)))
        glideLast = now
        guard let g = pad, !frozen else {
            velocity = .zero
            scrollVelocity = .zero
            position = nil
            return
        }

        let left = shaped(g.leftThumbstick.xAxis.value, g.leftThumbstick.yAxis.value)
        let pace = Self.moveSpeed / max(1, zoom)
        let ease = 1 - exp(-dt / (left.raw > 0 ? 0.05 : 0.022))
        velocity.x += (left.dx * pace - velocity.x) * ease
        velocity.y += (-left.dy * pace - velocity.y) * ease
        if left.raw == 0, abs(velocity.x) < 6, abs(velocity.y) < 6 {
            velocity = .zero
            position = nil
            moveRemainder = .zero
        } else {
            let from = position ?? CGEvent(source: nil)?.location ?? .zero
            let p = onScreen(CGPoint(x: from.x + velocity.x * dt, y: from.y + velocity.y * dt), from: from)
            position = p
            // The whole-point deltas apps read add up to the true distance.
            moveRemainder.x += p.x - from.x
            moveRemainder.y += p.y - from.y
            let dx = moveRemainder.x.rounded(.towardZero), dy = moveRemainder.y.rounded(.towardZero)
            moveRemainder.x -= dx
            moveRemainder.y -= dy
            if let event = CGEvent(mouseEventSource: glideSource, mouseType: held, mouseCursorPosition: p,
                                   mouseButton: held == .rightMouseDragged ? .right : .left) {
                event.setIntegerValueField(.mouseEventDeltaX, value: Int64(dx))
                event.setIntegerValueField(.mouseEventDeltaY, value: Int64(dy))
                event.post(tap: .cghidEventTap)
            }
            if zoom > 1.01 { ZoomLens.aimTrack(p, factor: zoom) } // (the lens follows in the same frame)
        }

        let right = shaped(g.rightThumbstick.xAxis.value, g.rightThumbstick.yAxis.value)
        let scrollEase = 1 - exp(-dt / (right.raw > 0 ? 0.07 : 0.04))
        scrollVelocity.x += (-right.dx * Self.scrollSpeed - scrollVelocity.x) * scrollEase
        scrollVelocity.y += (right.dy * Self.scrollSpeed - scrollVelocity.y) * scrollEase
        if right.raw == 0, abs(scrollVelocity.x) < 8, abs(scrollVelocity.y) < 8 {
            scrollVelocity = .zero
            scrollRemainder = .zero
        } else {
            scrollRemainder.x += scrollVelocity.x * dt
            scrollRemainder.y += scrollVelocity.y * dt
            let sx = scrollRemainder.x.rounded(.towardZero), sy = scrollRemainder.y.rounded(.towardZero)
            if sx != 0 || sy != 0 {
                scrollRemainder.x -= sx
                scrollRemainder.y -= sy
                CGEvent(scrollWheelEvent2Source: glideSource, units: .pixel, wheelCount: 2,
                        wheel1: Int32(sy), wheel2: Int32(sx), wheel3: 0)?.post(tap: .cghidEventTap)
            }
        }
    }

    // ── the tick ─────────────────────────────────────────────────────────

    private func read(_ g: GCExtendedGamepad) -> Buttons {
        var b = Buttons()
        // (RT is the mouse button too, as a trigger is: down past half its travel, up again under a third, so a resting finger does not chatter.)
        if g.rightTrigger.value > 0.55 { triggerDown = true } else if g.rightTrigger.value < 0.3 { triggerDown = false }
        b.a = g.buttonA.isPressed || triggerDown
        b.b = g.buttonB.isPressed
        b.x = g.buttonX.isPressed
        b.y = g.buttonY.isPressed
        b.lb = g.leftShoulder.isPressed
        b.rb = g.rightShoulder.isPressed
        b.menu = g.buttonMenu.isPressed
        b.talk = g.buttonB.isPressed // (B is the red one: record)
        if g.dpad.up.isPressed { b.dpad = .up }
        else if g.dpad.down.isPressed { b.dpad = .down }
        else if g.dpad.left.isPressed { b.dpad = .left }
        else if g.dpad.right.isPressed { b.dpad = .right }
        return b
    }

    /// A stick past its dead zone, rescaled so it starts from nothing, on a
    /// curve that leaves the first half of the throw for small moves.
    private func shaped(_ x: Float, _ y: Float) -> (dx: CGFloat, dy: CGFloat, raw: CGFloat) {
        let m = (x * x + y * y).squareRoot()
        guard m > Self.dead else { return (0, 0, 0) }
        let unit = min(1, (m - Self.dead) / (1 - Self.dead))
        let gain = CGFloat(unit * unit) / CGFloat(m)
        return (CGFloat(x) * gain, CGFloat(y) * gain, CGFloat(unit))
    }

    private func tick() {
        guard enabled, let g = pad, mine else { rest(); return }
        let now = ProcessInfo.processInfo.systemUptime
        let b = read(g)
        let left = shaped(g.leftThumbstick.xAxis.value, g.leftThumbstick.yAxis.value)
        let right = shaped(g.rightThumbstick.xAxis.value, g.rightThumbstick.yAxis.value)
        let anything = b.a || b.b || b.x || b.y || b.lb || b.rb || b.menu || b.talk || b.dpad != nil || g.leftTrigger.value > 0.05
            || left.raw > 0 || right.raw > 0
        if anything { lastInput = now }
        else if now - lastInput > Self.restAfter { rest(); return }
        defer { was = b }

        // The overlays, at about the display's pace and not the timer's.
        if now - lastTick >= 0.015 {
            lastTick = now
            PadTrail.shared.sample(CGEvent(source: nil)?.location ?? .zero, at: now)
            PadDeck.shared.draw(PadDeck.Reading(
                left: CGPoint(x: CGFloat(g.leftThumbstick.xAxis.value), y: CGFloat(g.leftThumbstick.yAxis.value)),
                right: CGPoint(x: CGFloat(g.rightThumbstick.xAxis.value), y: CGFloat(g.rightThumbstick.yAxis.value)),
                lt: CGFloat(g.leftTrigger.value), rt: CGFloat(g.rightTrigger.value),
                a: b.a, b: b.b, x: b.x, y: b.y, lb: b.lb, rb: b.rb, start: b.menu,
                select: g.buttonOptions?.isPressed ?? false,
                up: b.dpad == .up, down: b.dpad == .down, leftPad: b.dpad == .left, rightPad: b.dpad == .right))
        }

        // Y held: the stick aims the radial and the pointer stays put.
        if b.y, !was.y, radial == nil {
            let at = CGEvent(source: nil)?.location ?? .zero
            radial = PadRadial(at: at)
            tellGlide(pad: g, frozen: true)
        }
        if let open = radial {
            if b.y {
                open.aim(x: CGFloat(g.leftThumbstick.xAxis.value), y: CGFloat(g.leftThumbstick.yAxis.value))
            } else {
                let choice = open.choice
                open.close()
                radial = nil
                tellGlide(pad: g, frozen: false)
                if let choice { fire(choice) }
            }
            return
        }

        // Buttons.
        let at = CGEvent(source: nil)?.location ?? .zero
        if b.a != was.a {
            if b.a {
                let near = abs(at.x - lastClickPoint.x) < 6 && abs(at.y - lastClickPoint.y) < 6
                clickCount = near && now - lastClickAt < NSEvent.doubleClickInterval ? clickCount + 1 : 1
                lastClickAt = now
                lastClickPoint = at
                button(.leftMouseDown, .left, at)
                leftDown = true
            } else if leftDown {
                button(.leftMouseUp, .left, at)
                leftDown = false
            }
        }
        if b.rb != was.rb {
            if b.rb { button(.rightMouseDown, .right, at); rightDown = true }
            else if rightDown { button(.rightMouseUp, .right, at); rightDown = false }
        }
        if b.a != was.a || b.rb != was.rb { tellGlide(pad: g, frozen: false) }
        if b.x, !was.x { key(36) }      // Return
        if b.talk != was.talk {
            if b.talk { talkAt = now; squawk() }
            else if now - talkAt > 0.25 { squawk() }
        }
        if b.menu, !was.menu, !(g.buttonOptions?.isPressed ?? false) { key(53) } // Escape
        // 🎯 LT is the lens, by how hard it is squeezed: the screen closes in on the pointer as a gun's sights do in rax, eased so a twitch of the finger is not a lurch, and the pointer slows by as much as it is magnified.
        if lensOn {
            aimSqueeze += (CGFloat(g.leftTrigger.value) - aimSqueeze) * 0.22
            if aimSqueeze < 0.02, g.leftTrigger.value == 0 { aimSqueeze = 0 }
            let factor = ZoomLens.aim(aimSqueeze, at: at)
            glideLock.lock(); glideZoom = factor; glideLock.unlock()
        }

        // D-pad: at once, then again while held.
        if let dir = b.dpad {
            if was.dpad != dir {
                step(dir, arrows: b.lb)
                padRepeat = (dir, now + Self.repeatDelay)
            } else if let held = padRepeat, now >= held.at {
                step(dir, arrows: b.lb)
                padRepeat = (dir, now + Self.repeatEvery)
            }
        } else {
            padRepeat = nil
        }
    }

    private func step(_ dir: WindowNav.Direction, arrows: Bool) {
        guard arrows else { WindowNav.jump(dir); return }
        let code: CGKeyCode
        switch dir {
        case .left: code = 123
        case .right: code = 124
        case .down: code = 125
        case .up: code = 126
        }
        key(code, flags: [.maskNumericPad, .maskSecondaryFn])
    }

    // ── speech ───────────────────────────────────────────────────────────

    /// Menu Band's Squawk, by its own shortcut (⌥⌘/): one press starts it
    /// listening and the next inserts what it heard. The trigger is hold to
    /// talk, so it presses on the squeeze and again on the release. A squeeze
    /// shorter than a quarter second is a tap: it presses once, and the next
    /// tap ends it, as on the keyboard.
    private func squawk() { key(44, flags: [.maskCommand, .maskAlternate]) }

    // ── events ───────────────────────────────────────────────────────────

    /// Keep the pointer on a display: a move off every screen slides along
    /// the edge it met instead of stopping dead.
    private func onScreen(_ p: CGPoint, from: CGPoint) -> CGPoint {
        var count: UInt32 = 0
        var ids = [CGDirectDisplayID](repeating: 0, count: 16)
        guard CGGetActiveDisplayList(16, &ids, &count) == .success, count > 0 else { return p }
        let bounds = ids.prefix(Int(count)).map { CGDisplayBounds($0) }
        if bounds.contains(where: { $0.contains(p) }) { return p }
        for slide in [CGPoint(x: p.x, y: from.y), CGPoint(x: from.x, y: p.y)]
        where bounds.contains(where: { $0.contains(slide) }) { return slide }
        guard let home = bounds.first(where: { $0.contains(from) }) ?? bounds.first else { return from }
        return CGPoint(x: min(max(p.x, home.minX), home.maxX - 1), y: min(max(p.y, home.minY), home.maxY - 1))
    }

    private func button(_ type: CGEventType, _ which: CGMouseButton, _ at: CGPoint) {
        guard let event = CGEvent(mouseEventSource: source, mouseType: type,
                                  mouseCursorPosition: at, mouseButton: which) else { return }
        event.setIntegerValueField(.mouseEventClickState, value: which == .left ? clickCount : 1)
        event.post(tap: .cghidEventTap)
    }

    private func key(_ code: CGKeyCode, flags: CGEventFlags = []) {
        for down in [true, false] {
            guard let event = CGEvent(keyboardEventSource: source, virtualKey: code, keyDown: down) else { continue }
            event.flags = flags
            event.post(tap: .cghidEventTap)
        }
    }

    // ── the radial's actions ─────────────────────────────────────────────

    enum Choice: Int, CaseIterable {
        case tile, lens, sigils, tint, appearance, mute, mission, drop

        var label: String {
            switch self {
            case .tile: return "tile"
            case .lens: return "lens"
            case .sigils: return "rocks"
            case .tint: return "tint"
            case .appearance: return "dark"
            case .mute: return "mute"
            case .mission: return "spaces"
            case .drop: return "drop"
            }
        }
    }

    private func fire(_ choice: Choice) {
        let app = NSApp.delegate as? AppDelegate
        switch choice {
        case .tile: app?.tileNow()
        case .lens: app?.toggleZoomLens()
        case .sigils: app?.togglePromptSigils()
        case .tint: app?.toggleBackgroundOverlay()
        case .appearance: app?.toggleAppearance()
        case .mute: app?.toggleMute()
        case .mission:
            NSWorkspace.shared.open(URL(fileURLWithPath: "/System/Applications/Mission Control.app"))
        case .drop:
            stance = .dropped
            rest()
            PadBadge.shared.say("pad down · SELECT+START picks it up")
        }
    }
}

// MARK: - Screen places

enum PadScreen {
    /// CoreGraphics counts down from the top of the main display; AppKit up from its bottom.
    static func cocoa(_ p: CGPoint) -> CGPoint {
        CGPoint(x: p.x, y: (NSScreen.screens.first?.frame.maxY ?? 0) - p.y)
    }

    static func panel(_ frame: CGRect) -> NSPanel {
        let panel = NSPanel(contentRect: frame, styleMask: [.borderless, .nonactivatingPanel],
                            backing: .buffered, defer: false)
        panel.isOpaque = false
        panel.backgroundColor = .clear
        panel.hasShadow = false
        panel.ignoresMouseEvents = true
        panel.level = .screenSaver
        panel.collectionBehavior = [.canJoinAllSpaces, .fullScreenAuxiliary, .stationary, .ignoresCycle]
        panel.isReleasedWhenClosed = false
        return panel
    }
}

// MARK: - The radial menu

/// Eight wedges around the pointer. The stick's direction lights one; letting
/// go of Y with one lit fires it, and with the stick at rest fires nothing.
final class PadRadial {
    private let panel: NSPanel
    private let face: PadRadialView
    private(set) var choice: PadHand.Choice?

    init(at point: CGPoint) {
        let size: CGFloat = 300
        let centre = PadScreen.cocoa(point)
        var frame = CGRect(x: centre.x - size / 2, y: centre.y - size / 2, width: size, height: size)
        // Whole on the screen it opened on, even from a corner.
        if let screen = NSScreen.screens.first(where: { $0.frame.contains(centre) }) ?? NSScreen.main {
            frame.origin.x = min(max(frame.minX, screen.frame.minX), screen.frame.maxX - size)
            frame.origin.y = min(max(frame.minY, screen.frame.minY), screen.frame.maxY - size)
        }
        panel = PadScreen.panel(frame)
        face = PadRadialView(frame: CGRect(x: 0, y: 0, width: size, height: size))
        panel.contentView = face
        panel.orderFrontRegardless()
    }

    /// The stick, y up. A wedge is taken past half throw and kept until the stick is nearly home.
    func aim(x: CGFloat, y: CGFloat) {
        let throwLength = (x * x + y * y).squareRoot()
        var next = choice
        if throwLength > 0.5 {
            let turn = atan2(x, y) // 0 is up, growing clockwise
            let slice = Int(((turn + 2 * .pi).truncatingRemainder(dividingBy: 2 * .pi) + .pi / 8) / (.pi / 4)) % 8
            next = PadHand.Choice(rawValue: slice)
        } else if throwLength < 0.25 {
            next = nil
        }
        guard next != choice else { return }
        choice = next
        face.lit = next
    }

    func close() { panel.orderOut(nil) }
}

private final class PadRadialView: NSView {
    var lit: PadHand.Choice? { didSet { needsDisplay = true } }

    override func draw(_ dirtyRect: NSRect) {
        let centre = CGPoint(x: bounds.midX, y: bounds.midY)
        let outer = bounds.width / 2 - 6, inner: CGFloat = 38
        let dark = effectiveAppearance.bestMatch(from: [.darkAqua, .aqua]) == .darkAqua
        let ground = dark ? NSColor(white: 0.08, alpha: 0.86) : NSColor(white: 0.97, alpha: 0.9)
        let ink = dark ? NSColor.white : NSColor.black
        let font = NSFont.monospacedSystemFont(ofSize: 13, weight: .medium)

        for choice in PadHand.Choice.allCases {
            // Wedge 0 points up; the rest follow clockwise.
            let middle = 90 - CGFloat(choice.rawValue) * 45
            let wedge = NSBezierPath()
            wedge.appendArc(withCenter: centre, radius: outer, startAngle: middle + 21.5, endAngle: middle - 21.5, clockwise: true)
            wedge.appendArc(withCenter: centre, radius: inner, startAngle: middle - 21.5, endAngle: middle + 21.5, clockwise: false)
            wedge.close()
            let on = choice == lit
            (on ? NSColor.controlAccentColor : ground).setFill()
            wedge.fill()

            let text = NSAttributedString(string: choice.label, attributes: [
                .font: font, .foregroundColor: on ? NSColor.white : ink.withAlphaComponent(0.85),
            ])
            let reach = (outer + inner) / 2, radians = middle * .pi / 180
            let size = text.size()
            text.draw(at: CGPoint(x: centre.x + cos(radians) * reach - size.width / 2,
                                  y: centre.y + sin(radians) * reach - size.height / 2))
        }
    }
}

// MARK: - The badge

/// One line low on the screen the pointer is on, gone in a few seconds. It
/// says what the pad does on pick-up and whose it is when that changes.
final class PadBadge {
    static let shared = PadBadge()
    private init() {}

    private var panel: NSPanel?
    private var label: NSTextField?
    private var hide: DispatchWorkItem?

    func say(_ words: String) {
        hide?.cancel()
        let text = "🎮  " + words
        let font = NSFont.monospacedSystemFont(ofSize: 13, weight: .medium)
        let width = ceil((text as NSString).size(withAttributes: [.font: font]).width) + 36
        let pointer = PadScreen.cocoa(CGEvent(source: nil)?.location ?? .zero)
        let screen = NSScreen.screens.first { $0.frame.contains(pointer) } ?? NSScreen.main
        let area = screen?.visibleFrame ?? .zero
        let frame = CGRect(x: area.midX - width / 2, y: area.minY + 48, width: width, height: 34)

        let panel = self.panel ?? {
            let made = PadScreen.panel(frame)
            let back = NSView(frame: .zero)
            back.wantsLayer = true
            back.layer?.backgroundColor = NSColor(white: 0.06, alpha: 0.84).cgColor
            back.layer?.cornerRadius = 17
            let field = NSTextField(labelWithString: "")
            field.font = font
            field.textColor = .white
            field.alignment = .center
            back.addSubview(field)
            made.contentView = back
            self.label = field
            self.panel = made
            return made
        }()
        panel.setFrame(frame, display: false)
        label?.stringValue = text
        label?.frame = CGRect(x: 0, y: 8, width: width, height: 18)
        panel.alphaValue = 1
        panel.orderFrontRegardless()

        let item = DispatchWorkItem { [weak self] in
            NSAnimationContext.runAnimationGroup({ context in
                context.duration = 0.4
                self?.panel?.animator().alphaValue = 0
            }, completionHandler: { [weak self] in
                // A later line may have brought it back while this one faded.
                if self?.panel?.alphaValue == 0 { self?.panel?.orderOut(nil) }
            })
        }
        hide = item
        DispatchQueue.main.asyncAfter(deadline: .now() + 2.8, execute: item)
    }
}
