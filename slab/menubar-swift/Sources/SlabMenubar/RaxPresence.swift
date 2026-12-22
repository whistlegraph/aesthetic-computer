import Foundation

/// Only the public room keys behind the bowl windows and shop can supply
/// a destination to the speaker.
enum RaxRoom: String, CaseIterable {
    case bowl = "origin", jungle, fungus = "c0x0y0z12", shop = "c0x0ym4z0"
    case foundry = "c0x0y0z7", silt = "c0x0y0zm7", blackout
    case foundryZombies = "foundry-zombies", siltZombies = "silt-zombies"

    var name: String {
        switch self {
        case .bowl: return "Raxbowl"
        case .jungle: return "the Jungle"
        case .fungus: return "Fungushead"
        case .shop: return "the Gib Shop"
        case .foundry: return "Foundry"
        case .silt: return "Silt"
        case .blackout: return "Blackout"
        case .foundryZombies: return "Foundry Zombies"
        case .siltZombies: return "Silt Zombies"
        }
    }
}

/// One body across rooms, known by its handle or public guest name.
struct RaxBody: Equatable {
    let key: String
    let handle: String?
    let x: Double
    let z: Double
    /// "world" for the old map, otherwise a room key.
    let frame: String
    var down = false
    /// Briefly visible before Rax reserves the name.
    var provisionalKey: String?
}

/// Only speak known game terms. A player-made object's ID, title or text
/// must never become a line of speech or a request to the clip renderer.
struct RaxAction: Equatable {
    let id: Int
    let who: String
    let phrase: String
    let type: String
    private(set) var other: String?
    var milestone: Bool { ["start", "join", "death", "goal", "summit", "bossdown"].contains(type) }

    static let schemes = [
        "soccer": "Raxball", "obby": "the Whistlegraph obby", "flower": "Freaky Flowers",
        "rocket": "Rocket Fight", "saber": "Raxette", "flying-heads": "Flying Heads",
        "drone-training": "drone training", "tower-trampoline": "Tower Trampoline"
    ]
    private static let items = [
        "wings": "a pair of wings", "butterfly-wings": "butterfly wings", "phones": "headphones",
        "wrist": "a wrist drone", "noodle": "a pool noodle", "spraypaint": "a spray can",
        "chalk": "chalk", "bell": "a bell", "rocket-launcher": "a rocket launcher",
        "pistol": "a pistol", "smg": "a submachine gun", "shotgun": "a shotgun", "railgun": "a railgun",
        "smoke": "a smoke grenade", "bang": "a grenade", "flash": "a flash grenade"
    ]

    /// Same open syllables as rax/guest-name.mjs. Handles stay distinct
    /// even when a guest happens to have the same spelling.
    static func guestName(_ name: String?) -> String? {
        guard let name, name.utf8.count <= 6,
              name.range(of: #"^(?:[bcdfghjklmnprstvwxyz][aeiou]){2,3}\z"#,
                         options: .regularExpression) != nil else { return nil }
        return name
    }

    static func key(_ raw: String, named name: String? = nil) -> String? {
        guard raw.utf8.count <= 65, raw.range(of: #"^(@[A-Za-z0-9._-]+|guest [1-9][0-9]{0,3})\z"#,
                                         options: .regularExpression) != nil else { return nil }
        return raw.hasPrefix("@") ? raw.lowercased() : guestName(name) ?? raw
    }

    init(traveler: String, to room: RaxRoom) {
        id = 0 // Inferred from consecutive readings, outside the server action sequence.
        who = traveler
        type = "travel"
        phrase = (room == .bowl ? "returned to " : "teleported to ") + room.name
    }

    init?(_ row: [String: Any]) {
        guard let id = row["id"] as? Int, id > 0,
              let key = row["who"] as? String, let who = Self.key(key, named: row["name"] as? String),
              let type = row["type"] as? String else { return nil }
        let detail = row["detail"] as? String ?? ""
        let partner = (row["other"] as? String).flatMap { Self.key($0, named: row["otherName"] as? String) }
        self.id = id
        self.who = who
        self.type = type
        switch type {
        case "start", "join":
            guard let scheme = Self.schemes[detail] else { return nil }
            if detail == "saber" {
                phrase = type == "start" ? "drew a saber for Raxette" : "joined the Raxette duel"
            } else {
                phrase = (type == "start" ? "started " : "joined ") + scheme
            }
        case "pickup", "drop", "throw":
            let verb = type == "pickup" ? "picked up" : type == "drop" ? "dropped" : "threw"
            phrase = verb + " " + (Self.items[detail] ?? "an object")
        case "death":
            if let other = partner, other != who {
                self.other = other
                phrase = "was killed by " + other
            } else if detail == "water" { phrase = "drowned" }
            else if detail == "fall" { phrase = "fell to their death" }
            else { phrase = "died" }
        case "ride":
            if detail == "skates" { phrase = "put on roller skates" }
            else if ["skateboard", "skimboard", "monowheel", "bike"].contains(detail) {
                phrase = "got on a " + detail
            } else { return nil }
        case "paint": phrase = detail == "chalk" ? "started drawing with chalk" : "started spray painting"
        case "bop":
            if detail == "drone" { phrase = "bopped a drone" }
            else if let other = partner {
                self.other = other
                phrase = "bopped " + other
            }
            else { return nil }
        case "jungle-door": phrase = detail == "return" ? "came back from the jungle" : "opened the jungle door"
        case "goal": phrase = "scored a goal in Raxball"
        case "summit": phrase = "reached the top of the obby"
        case "bossdown": phrase = detail == "flower" ? "defeated the flower" : "beat the boss"
        default: return nil
        }
    }
}

struct RaxRoster: Equatable {
    var bodies: [RaxBody] = []
    var watchers: Int = 0
    var actions: [RaxAction] = []
    var scheme: String?
    var needsGeography = false

    /// The `/people` page. Nil when it is not that page at all, so an error
    /// page or a half answer is a missed reading and not an empty world.
    static func parse(_ data: Data, requireActions: Bool = false) -> RaxRoster? {
        guard let root = (try? JSONSerialization.jsonObject(with: data)) as? [String: Any],
              let people = root["people"] as? [[String: Any]] else { return nil }
        let feed = root["actions"] as? [String: Any]
        // Rax withholds the feed during protected matches.
        if requireActions && feed == nil { return nil }
        var bodies: [RaxBody] = []
        var keys = Set<String>()
        func add(_ raw: String, name: String? = nil, frame: String, pose: [String: Any]? = nil,
                 down: Bool = false, numbered: Bool = false) {
            guard let key = RaxAction.key(raw, named: name), keys.insert(key).inserted else { return }
            bodies.append(RaxBody(key: key, handle: key.hasPrefix("@") ? String(key.dropFirst()) : nil,
                                  x: pose?["x"] as? Double ?? 0, z: pose?["z"] as? Double ?? 0,
                                  frame: frame, down: down,
                                  provisionalKey: numbered && raw.hasPrefix("guest ") ? raw : nil))
        }
        for row in people {
            guard let handle = row["handle"] as? String, row["x"] is Double, row["z"] is Double else { continue }
            add("@" + handle, frame: "world", pose: row)
        }
        let stage = root["stage"] as? [String: Any]
        let standing = stage?["bodies"] as? [[String: Any]] ?? []
        let players = feed?["players"] as? [[String: Any]]
        if let players {
            for player in players {
                guard let who = player["who"] as? String, let id = player["room"] as? String,
                      let room = RaxRoom(rawValue: id), let seat = player["seat"] as? Int else { continue }
                // Only the bowl has positions. The same seat in another room
                // can belong to a completely different player.
                let pose = room == .bowl ? standing.first { $0["seat"] as? Int == seat } : nil
                add(who, name: player["name"] as? String, frame: id, pose: pose,
                    down: player["down"] as? Bool == true, numbered: true)
            }
        } else {
            for row in standing {
                guard let seat = row["seat"] as? Int, (0..<16).contains(seat),
                      row["x"] is Double, row["z"] is Double else { continue }
                let key = (row["handle"] as? String).map { "@" + $0 } ?? "guest \(seat + 1)"
                add(key, frame: RaxRoom.bowl.rawValue, pose: row)
            }
            for raw in feed?["down"] as? [String] ?? [] {
                add(raw, frame: RaxRoom.bowl.rawValue, down: true)
            }
        }
        let actions = (feed?["recent"] as? [[String: Any]] ?? []).compactMap(RaxAction.init)
        bodies.sort { a, b in
            if (a.handle == nil) != (b.handle == nil) { return a.handle != nil }
            return a.key.localizedStandardCompare(b.key) == .orderedAscending
        }
        let scheme = feed?["scheme"] as? String ?? stage?["stageScheme"] as? String ?? ""
        return RaxRoster(bodies: bodies, watchers: (root["watchers"] as? [Any])?.count ?? 0,
                         actions: actions, scheme: RaxAction.schemes[scheme],
                         needsGeography: feed != nil && players == nil)
    }

    /// Earlier servers list signed-in players outside the bowl in /geography.
    /// Ignore resting avatars. A failed second read cannot confirm any exits.
    func includingGeography(_ data: Data?) -> RaxRoster? {
        guard let data, let root = try? JSONSerialization.jsonObject(with: data) as? [String: Any],
              let awake = root["awake"] as? [[String: Any]] else { return nil }
        var roster = self
        var keys = Set(bodies.map(\.key))
        for row in awake {
            guard let id = row["room"] as? String, let room = RaxRoom(rawValue: id), room != .bowl,
                  let handle = row["handle"] as? String, let key = RaxAction.key("@" + handle),
                  keys.insert(key).inserted else { continue }
            roster.bodies.append(RaxBody(key: key, handle: String(key.dropFirst()), x: 0, z: 0, frame: id))
        }
        roster.needsGeography = false
        return roster
    }
}

enum RaxEvent: Equatable {
    case entered(who: String)
    case walking(who: String)
    case action(RaxAction)
    case left(who: String, seconds: Int, meters: Int, acted: Bool = false)

    var who: String {
        switch self {
        case .entered(let who), .walking(let who), .left(let who, _, _, _): return who
        case .action(let action): return action.who
        }
    }

    /// The row in the menu and the line in the log.
    var line: String {
        switch self {
        case .entered(let who): return "\(who) entered"
        case .walking(let who): return "\(who) is walking"
        case .action(let action): return "\(action.who) \(action.phrase)"
        case .left(let who, let seconds, let meters, let acted):
            let ground = meters > 0 ? " · \(meters) m" : acted ? "" : " · stood still"
            return "\(who) left · \(RaxEvent.short(seconds))" + ground
        }
    }

    /// Older installations have whole lines for presence only.
    var clip: String? {
        guard RaxAction.guestName(who) == nil else { return nil }
        let kind: String
        switch self {
        case .entered: kind = "enter"
        case .walking: kind = "walk"
        case .action: return nil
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

    static func singer(_ who: String) -> [String] {
        if let name = RaxAction.guestName(who) {
            let letters = Array(name)
            return stride(from: 0, to: letters.count, by: 2).map { i in
                let position = i + 2 == letters.count ? "last" : "first"
                return "guest-\(position)-" + String(letters[i...i+1])
            }
        }
        guard let key = RaxAction.key(who), key.hasPrefix("@"),
              key.contains(where: { $0.isLetter || $0.isNumber }) else { return ["player"] }
        return ["name-" + voiceName(key)]
    }

    /// Pick a short call in game order. In a crowd a result outranks a
    /// pickup, and either outranks a footstep.
    static func call(_ events: [RaxEvent]) -> [RaxEvent] {
        guard events.count > 2 else { return events }
        if events.count == 3 && events.allSatisfy({ $0.who == events[0].who }) { return events }
        func priority(_ event: RaxEvent) -> Int {
            if case .action(let action) = event { return action.milestone ? 0 : 1 }
            if case .walking = event { return 3 }
            return 2
        }
        return events.indices.sorted {
            (priority(events[$0]), $0) < (priority(events[$1]), $1)
        }.prefix(2).sorted().map { events[$0] }
    }

    /// Clip keys in pop/bin/rax-song.mjs. Only fixed phrases become verbs.
    /// Keep both singers distinct when one player hits or kills another.
    static func song(for events: [RaxEvent], hasNote: (String) -> Bool = { _ in true }) -> [String] {
        func subject(_ who: String) -> [String] {
            let notes = singer(who)
            // An older voice bank may still lack the guest syllables.
            return notes.count > 1 && !notes.allSatisfy(hasNote) ? ["player"] : notes
        }
        var keys: [String] = []
        var previous: String?
        for event in call(events) {
            if event.who != previous { keys += subject(event.who) }
            previous = event.who
            switch event {
            case .entered: keys.append("enter")
            case .walking: keys.append("walk")
            case .left: keys.append("exit")
            case .action(let action):
                if let other = action.other {
                    keys.append(action.type == "death" ? "was-killed-by" : "bopped")
                    keys += subject(other)
                    previous = nil
                } else {
                    keys.append(action.phrase.lowercased().replacingOccurrences(of: " ", with: "-"))
                }
            }
        }
        return keys
    }

    private static func spokenAction(_ line: String) -> String {
        line.replacingOccurrences(of: #"(?<!\S)guest [0-9]+\b"#, with: "a guest", options: .regularExpression)
            .replacingOccurrences(of: "@", with: "").replacingOccurrences(of: "_", with: " ")
    }

    var spoken: String {
        let name = who.hasPrefix("@") ? String(who.dropFirst()) : RaxAction.guestName(who) ?? "a guest"
        switch self {
        case .entered: return "\(name) entered rax"
        case .walking: return "\(name) is walking around"
        case .action: return Self.spokenAction(line)
        case .left(_, let seconds, let meters, let acted):
            return "\(name) left rax after \(RaxEvent.long(seconds))" + (meters > 0 || acted ? "" : " without moving")
        }
    }

    /// A short sequence by one player can fit in one breath. In a crowd
    /// give starts, deaths and results first choice of two short lines.
    static func speech(for events: [RaxEvent]) -> String? {
        guard !events.isEmpty else { return nil }
        let actions = events.filter { event in
            if case .action = event { return true }
            return false
        }
        let chosen = call(actions).compactMap { event -> RaxAction? in
            if case .action(let action) = event { return action }
            return nil
        }
        if !chosen.isEmpty {
            if chosen.count > 1 && chosen.allSatisfy({ $0.who == chosen[0].who }) {
                let phrases = chosen.map(\.phrase)
                let joined = phrases.dropLast().joined(separator: ", ") + " and " + phrases.last!
                return spokenAction(chosen[0].who + " " + joined)
            }
            return chosen.map { RaxEvent.action($0).spoken }.joined(separator: ". ")
        }
        if events.count <= 2 { return events.map(\.spoken).joined(separator: ". ") }
        var entered = 0, walking = 0, left = 0
        for event in events {
            switch event {
            case .entered: entered += 1
            case .walking: walking += 1
            case .action: break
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
        var down = false
        var room: RaxRoom?
    }

    private struct Stay {
        var since: Date
        var seen: Date
        var x: Double
        var z: Double
        var frame: String
        var meters = 0.0
        var walked = false
        var acted = false
        var down = false
        var awaitingName = false
    }

    /// This machine's own handle, lowercase without the @. Its body is listed
    /// but never announced: nobody needs to be told they walked in.
    var mine: String?
    private var stays: [String: Stay] = [:]
    private var primed = false
    private var lastActionID = 0

    private func own(_ key: String) -> Bool { mine.map { key == "@" + $0 } ?? false }

    /// The first reading only fills the list. Whoever is already there when
    /// slab starts did not just arrive.
    mutating func observe(_ roster: RaxRoster, now: Date) -> [RaxEvent] {
        var events: [RaxEvent] = []
        let fresh = roster.actions.filter { $0.id > lastActionID }
        if let latest = fresh.last { lastActionID = latest.id }
        let actors = Set(fresh.map(\.who))
        let deaths = Set(fresh.filter { $0.type == "death" }.map(\.who))
        var seen = Set<String>()
        for body in roster.bodies {
            seen.insert(body.key)
            // Identity may arrive one poll after the body. Keep the same
            // visit, even if the player crossed a window in the meantime.
            if let provisional = body.provisionalKey, provisional != body.key,
               let earlier = stays.removeValue(forKey: provisional), stays[body.key] == nil {
                stays[body.key] = earlier
            }
            guard var stay = stays[body.key] else {
                // A connection can beat its public name by one reading.
                let wait = primed && body.provisionalKey == body.key && !actors.contains(body.key)
                stays[body.key] = Stay(since: now, seen: now, x: body.x, z: body.z, frame: body.frame,
                                       acted: actors.contains(body.key), down: body.down, awaitingName: wait)
                if primed && !wait && !own(body.key) { events.append(.entered(who: body.key)) }
                continue
            }
            if stay.awaitingName {
                if stay.frame == body.frame { events.append(.entered(who: body.key)) }
                stay.awaitingName = false
            }
            if stay.frame != body.frame, RaxRoom(rawValue: stay.frame) != nil,
               let destination = RaxRoom(rawValue: body.frame) {
                stay.acted = true
                if !own(body.key) { events.append(.action(RaxAction(traveler: body.key, to: destination))) }
            } else if !stay.down && !body.down && !deaths.contains(body.key) && stay.frame == body.frame {
                let step = hypot(body.x - stay.x, body.z - stay.z)
                if step < Self.leap { stay.meters += step }
            }
            stay.down = body.down
            stay.acted = stay.acted || actors.contains(body.key)
            stay.x = body.x
            stay.z = body.z
            stay.frame = body.frame
            stay.seen = now
            if !stay.walked && stay.meters >= Self.walkMeters {
                stay.walked = true
                if !stay.acted && !own(body.key) { events.append(.walking(who: body.key)) }
            }
            stays[body.key] = stay
        }
        if primed {
            for action in fresh where !own(action.who) {
                stays[action.who]?.acted = true
                events.append(.action(action))
            }
        }
        for key in stays.keys.sorted() where !seen.contains(key) {
            guard let stay = stays[key], now.timeIntervalSince(stay.seen) >= Self.goneAfter else { continue }
            stays[key] = nil
            if !stay.awaitingName && !own(key) {
                events.append(.left(who: key, seconds: Int(stay.seen.timeIntervalSince(stay.since).rounded()),
                                    meters: Int(stay.meters.rounded()), acted: stay.acted))
            }
        }
        primed = true
        return events
    }

    /// After a long silence from the page nothing known is still true. Start
    /// over quietly, as at launch.
    mutating func forget() {
        stays.removeAll()
        lastActionID = 0
        primed = false
    }

    var present: [Present] {
        stays.map { key, stay in
            Present(key: key, since: stay.since, meters: Int(stay.meters.rounded()), walked: stay.walked,
                    own: own(key), down: stay.down, room: RaxRoom(rawValue: stay.frame))
        }.sorted { a, b in
            if a.key.hasPrefix("@") != b.key.hasPrefix("@") { return a.key.hasPrefix("@") }
            return a.key.localizedStandardCompare(b.key) == .orderedAscending
        }
    }
}
