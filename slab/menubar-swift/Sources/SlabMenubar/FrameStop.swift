import AppKit
import CoreGraphics
import Foundation

/// The user's stop switch for agent input: Esc twice within one second on
/// the real keyboard. Synthetic events (any posted with a source process)
/// never count, so an agent's own Esc cannot trip or clear it. A stop blocks
/// every Frame input path on this Mac for `window` seconds; observation keeps
/// working. The stop is recorded in a file so controllers on this host
/// refuse their own input paths too.
final class FrameStop {
    static let shared = FrameStop()
    static let capability = "user-stop-v1"
    static let window: TimeInterval = 20
    static let path = (NSHomeDirectory() as NSString).appendingPathComponent(".local/share/slab/input-stop.json")

    private let lock = NSLock()
    private var stoppedAt: Date?
    private var lastEsc: TimeInterval = 0
    private var tap: CFMachPort?
    private(set) var active = false

    /// Install the listen-only tap on the main run loop. Safe to call again.
    func start() {
        let install = {
            guard self.tap == nil else { return }
            let mask = CGEventMask(1 << CGEventType.keyDown.rawValue)
            let callback: CGEventTapCallBack = { _, type, event, _ in
                if type == .tapDisabledByTimeout || type == .tapDisabledByUserInput {
                    if let t = FrameStop.shared.tap { CGEvent.tapEnable(tap: t, enable: true) }
                } else if type == .keyDown {
                    FrameStop.shared.observe(event)
                }
                return Unmanaged.passUnretained(event)
            }
            guard let tap = CGEvent.tapCreate(tap: .cgSessionEventTap, place: .tailAppendEventTap,
                                              options: .listenOnly, eventsOfInterest: mask,
                                              callback: callback, userInfo: nil) else {
                NSLog("Frame stop switch unavailable: no keyboard event tap (Accessibility or Input Monitoring)")
                return
            }
            let source = CFMachPortCreateRunLoopSource(kCFAllocatorDefault, tap, 0)
            CFRunLoopAddSource(CFRunLoopGetMain(), source, .commonModes)
            CGEvent.tapEnable(tap: tap, enable: true)
            self.tap = tap
            self.active = true
        }
        if Thread.isMainThread { install() } else { DispatchQueue.main.async(execute: install) }
    }

    private func observe(_ event: CGEvent) {
        guard event.getIntegerValueField(.keyboardEventKeycode) == 53,          // Esc
              event.getIntegerValueField(.keyboardEventAutorepeat) == 0,
              event.getIntegerValueField(.eventSourceUnixProcessID) == 0 else { return } // hardware only
        let now = ProcessInfo.processInfo.systemUptime
        defer { lastEsc = now }
        guard now - lastEsc <= 1.0 else { return }
        lastEsc = 0
        trip()
    }

    private func trip() {
        let now = Date()
        lock.lock(); stoppedAt = now; lock.unlock()
        let record: [String: Any] = ["at": Int(now.timeIntervalSince1970 * 1000), "windowMs": Int(Self.window * 1000),
                                     "reason": "esc-twice"]
        if let data = try? JSONSerialization.data(withJSONObject: record) {
            try? FileManager.default.createDirectory(atPath: (Self.path as NSString).deletingLastPathComponent,
                                                     withIntermediateDirectories: true)
            try? data.write(to: URL(fileURLWithPath: Self.path), options: .atomic)
        }
        NSSound(named: "Funk")?.play()
        NSLog("Frame stop switch: agent input blocked for %.0f s", Self.window)
    }

    /// Why input is refused right now, or nil.
    func blocked() -> String? {
        lock.lock(); let at = stoppedAt; lock.unlock()
        guard let at else { return nil }
        let age = Date().timeIntervalSince(at)
        guard age < Self.window else { return nil }
        return String(format: "Stopped by the user (Esc twice) %.0f s ago; no action sent. Ask the user before acting again", age)
    }
}
