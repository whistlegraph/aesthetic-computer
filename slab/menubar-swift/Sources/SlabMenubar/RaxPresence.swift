import Foundation

// Who has a body in Rax, and what changed since the last look.
//
// The game serves a public page, rax.ac/people, for its own map: every handle
// with a body anywhere in the world, the lookers-on, and every body on the
// stage (a guest has no handle there, only a seat). RaxAwareness reads that
// page every few seconds and hands each reading to RaxTracker, which says who
// came in, who began to walk and who left. Nothing here touches the network,
// the speaker or the menu, so tests/rax-presence.sh can run it alone.

/// One body in the world. `key` names it: "@handle", or "guest 3" by seat.
struct RaxBody: Equatable {
    let key: String
    let handle: String?
    let x: Double
    let z: Double
    /// Which list the place came from. A handle's place is in world metres and
    /// a stage body's in stage metres, so a step is only measured inside one.
    let frame: String
}

struct RaxRoster: Equatable {
    var bodies: [RaxBody] = []
    var watchers: Int = 0

    /// The `/people` page. Nil when it is not that page at all, so an error
    /// page or a half answer is a missed reading and not an empty world.
    static func parse(_ data: Data) -> RaxRoster? {
        guard let root = (try? JSONSerialization.jsonObject(with: data)) as? [String: Any],
              let people = root["people"] as? [[String: Any]] else { return nil }
        var bodies: [RaxBody] = []
        var keys = Set<String>()
        func add(_ handle: String?, seat: Int?, from row: [String: Any], frame: String) {
            guard let x = row["x"] as? Double, let z = row["z"] as? Double else { return }
            let name = handle?.trimmingCharacters(in: CharacterSet(charactersIn: "@")).lowercased()
            let key: String
            if let name, !name.isEmpty { key = "@" + name }
            else if let seat { key = "guest \(seat + 1)" }
            else { return }
            guard keys.insert(key).inserted else { return }
            bodies.append(RaxBody(key: key, handle: key.hasPrefix("@") ? String(key.dropFirst()) : nil,
                                  x: x, z: z, frame: frame))
        }
        for row in people { add(row["handle"] as? String, seat: nil, from: row, frame: "world") }
        let stage = root["stage"] as? [String: Any]
        for row in stage?["bodies"] as? [[String: Any]] ?? [] {
            add(row["handle"] as? String, seat: row["seat"] as? Int, from: row, frame: "stage")
        }
        bodies.sort { a, b in
            if (a.handle == nil) != (b.handle == nil) { return a.handle != nil }
            return a.key.localizedStandardCompare(b.key) == .orderedAscending
        }
        return RaxRoster(bodies: bodies, watchers: (root["watchers"] as? [Any])?.count ?? 0)
    }
}

enum RaxEvent: Equatable {
    case entered(who: String)
    case walking(who: String)
    case left(who: String, seconds: Int, meters: Int)

    var who: String {
        switch self {
        case .entered(let who), .walking(let who), .left(let who, _, _): return who
        }
    }

    /// The row in the menu and the line in the log.
    var line: String {
        switch self {
        case .entered(let who): return "\(who) entered"
        case .walking(let who): return "\(who) is walking"
        case .left(let who, let seconds, let meters):
            return "\(who) left · \(RaxEvent.short(seconds)) · \(meters > 0 ? "\(meters) m" : "stood still")"
        }
    }

    /// The sung line for this event, by file name: "enter-guest.wav",
    /// "exit-cheese.wav". Every guest shares one set; a handle has its own,
    /// its name spelt in what a file name can hold. RaxAwareness plays the
    /// file when it is there and uses the system voice when it is not.
    var clip: String {
        let kind: String
        switch self {
        case .entered: kind = "enter"
        case .walking: kind = "walk"
        case .left: kind = "exit"
        }
        return "\(kind)-\(RaxEvent.voiceName(who)).wav"
    }

    /// "guest 3" → "guest"; "@Two_Words" → "two-words".
    static func voiceName(_ who: String) -> String {
        guard who.hasPrefix("@") else { return "guest" }
        var name = ""
        for ch in who.dropFirst().lowercased() {
            if ch.isASCII && (ch.isLetter || ch.isNumber) { name.append(ch) }
            else if !name.hasSuffix("-") && !name.isEmpty { name.append("-") }
        }
        while name.hasSuffix("-") { name.removeLast() }
        return name.isEmpty ? "guest" : name
    }

    /// What is said aloud. A handle is said without its @; a guest has no name.
    var spoken: String {
        let name = who.hasPrefix("@") ? String(who.dropFirst()) : "a guest"
        switch self {
        case .entered: return "\(name) entered rax"
        case .walking: return "\(name) is walking around"
        case .left(_, let seconds, let meters):
            return "\(name) left rax after \(RaxEvent.long(seconds))" + (meters > 0 ? "" : " without moving")
        }
    }

    /// One reading's worth of speech. Three or more at once are counted, not
    /// read out one by one: a room filling up should not talk for a minute.
    static func speech(for events: [RaxEvent]) -> String? {
        guard !events.isEmpty else { return nil }
        if events.count <= 2 { return events.map(\.spoken).joined(separator: ". ") }
        var entered = 0, walking = 0, left = 0
        for event in events {
            switch event {
            case .entered: entered += 1
            case .walking: walking += 1
            case .left: left += 1
            }
        }
        var parts: [String] = []
        if entered > 0 { parts.append("\(entered) entered rax") }
        if walking > 0 { parts.append("\(walking) walking around") }
        if left > 0 { parts.append("\(left) left") }
        return parts.joined(separator: ", ")
    }

    static func short(_ seconds: Int) -> String {
        seconds < 60 ? "\(seconds) s" : seconds < 3600 ? "\(seconds / 60) min" : "\(seconds / 3600) h \(seconds % 3600 / 60) min"
    }

    static func long(_ seconds: Int) -> String {
        func count(_ n: Int, _ unit: String) -> String { "\(n) \(unit)\(n == 1 ? "" : "s")" }
        if seconds < 60 { return count(max(1, seconds), "second") }
        if seconds < 3600 { return count(Int((Double(seconds) / 60).rounded()), "minute") }
        return count(Int((Double(seconds) / 3600).rounded()), "hour")
    }
}

/// Keeps one stay per body from reading to reading.
struct RaxTracker {
    /// A body missing this long has left. A page that reloads or a socket that
    /// drops is back inside it, and is the same stay.
    static let goneAfter: TimeInterval = 10
    /// Metres along the ground before a body counts as walking. The drop from
    /// the sky and a bounce on the trampoline are both straight up and down.
    static let walkMeters = 4.0
    /// A step longer than this between two readings is a door or a respawn.
    static let leap = 60.0

    struct Present: Equatable {
        let key: String
        let since: Date
        let meters: Int
        let walked: Bool
        let own: Bool
    }

    private struct Stay {
        var since: Date
        var seen: Date
        var x: Double
        var z: Double
        var frame: String
        var meters = 0.0
        var walked = false
    }

    /// This machine's own handle, lowercase without the @. Its body is listed
    /// but never announced: nobody needs to be told they walked in.
    var mine: String?
    private var stays: [String: Stay] = [:]
    private var primed = false

    private func own(_ key: String) -> Bool { mine.map { key == "@" + $0 } ?? false }

    /// The first reading only fills the list. Whoever is already there when
    /// slab starts did not just arrive.
    mutating func observe(_ roster: RaxRoster, now: Date) -> [RaxEvent] {
        var events: [RaxEvent] = []
        var seen = Set<String>()
        for body in roster.bodies {
            seen.insert(body.key)
            guard var stay = stays[body.key] else {
                stays[body.key] = Stay(since: now, seen: now, x: body.x, z: body.z, frame: body.frame)
                if primed && !own(body.key) { events.append(.entered(who: body.key)) }
                continue
            }
            if stay.frame == body.frame {
                let step = hypot(body.x - stay.x, body.z - stay.z)
                if step < Self.leap { stay.meters += step }
            }
            stay.x = body.x
            stay.z = body.z
            stay.frame = body.frame
            stay.seen = now
            if !stay.walked && stay.meters >= Self.walkMeters {
                stay.walked = true
                if !own(body.key) { events.append(.walking(who: body.key)) }
            }
            stays[body.key] = stay
        }
        for key in stays.keys.sorted() where !seen.contains(key) {
            guard let stay = stays[key], now.timeIntervalSince(stay.seen) >= Self.goneAfter else { continue }
            stays[key] = nil
            if !own(key) {
                events.append(.left(who: key, seconds: Int(stay.seen.timeIntervalSince(stay.since).rounded()),
                                    meters: Int(stay.meters.rounded())))
            }
        }
        primed = true
        return events
    }

    /// After a long silence from the page nothing known is still true. Start
    /// over quietly, as at launch.
    mutating func forget() {
        stays.removeAll()
        primed = false
    }

    var present: [Present] {
        stays.map { key, stay in
            Present(key: key, since: stay.since, meters: Int(stay.meters.rounded()), walked: stay.walked, own: own(key))
        }.sorted { a, b in
            if a.key.hasPrefix("@") != b.key.hasPrefix("@") { return a.key.hasPrefix("@") }
            return a.key.localizedStandardCompare(b.key) == .orderedAscending
        }
    }
}
