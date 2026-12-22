#!/bin/bash
set -euo pipefail
root="$(cd "$(dirname "$0")/.." && pwd)"
probe_dir="$(mktemp -d /tmp/slab-rax-presence.XXXXXX)"
trap 'rm -rf "$probe_dir"' EXIT
cp "$root/Sources/SlabMenubar/RaxPresence.swift" "$probe_dir/check.swift"
cat >> "$probe_dir/check.swift" <<'SWIFT'
func page(people: String = "", bodies: String = "", watchers: String = "", actions: String = "null") -> RaxRoster {
    let json = "{\"at\":1,\"people\":[\(people)],\"watchers\":[\(watchers)],\"stage\":{\"wave\":0,\"bodies\":[\(bodies)],\"heads\":[]},\"actions\":\(actions)}"
    return RaxRoster.parse(json.data(using: .utf8)!)!
}
let start = Date(timeIntervalSince1970: 1_000_000)
func at(_ seconds: Double) -> Date { start.addingTimeInterval(seconds) }

// On an older page a handle can be in both lists and a guest has only a seat.
let both = page(people: "{\"handle\":\"Cheese\",\"x\":1,\"y\":0,\"z\":2}",
                bodies: "{\"seat\":0,\"handle\":\"cheese\",\"x\":9,\"y\":0,\"z\":9},{\"seat\":2,\"x\":3,\"y\":30,\"z\":4}",
                watchers: "{\"name\":\"tiga\",\"x\":0,\"y\":0,\"z\":0}")
assert(both.bodies.map(\.key) == ["@cheese", "guest 3"])
assert(both.bodies[0].frame == "world" && both.bodies[0].x == 1)
assert(both.watchers == 1)
assert(RaxRoster.parse("<html>502</html>".data(using: .utf8)!) == nil)
assert(RaxRoster.parse("{\"error\":true}".data(using: .utf8)!) == nil)

// Whoever is there at launch did not just arrive.
var tracker = RaxTracker()
assert(tracker.observe(both, now: at(0)).isEmpty)
assert(tracker.present.map(\.key) == ["@cheese", "guest 3"])

// A guest comes in, drops from the sky and stands: entered, nothing more.
func guest(_ x: Double, _ z: Double, y: Double = 0) -> String { "{\"seat\":4,\"x\":\(x),\"y\":\(y),\"z\":\(z)}" }
tracker = RaxTracker()
assert(tracker.observe(page(), now: at(0)).isEmpty)
assert(tracker.observe(page(bodies: guest(5, 5, y: 30)), now: at(3)) == [.entered(who: "guest 5")])
assert(tracker.observe(page(bodies: guest(5, 5, y: 12)), now: at(6)).isEmpty)
assert(tracker.observe(page(bodies: guest(5, 5)), now: at(9)).isEmpty)
// Three metres is a shuffle; past four it is walking, and it is said once.
assert(tracker.observe(page(bodies: guest(8, 5)), now: at(12)).isEmpty)
assert(tracker.observe(page(bodies: guest(8, 7)), now: at(15)) == [.walking(who: "guest 5")])
assert(tracker.observe(page(bodies: guest(20, 7)), now: at(18)).isEmpty)
// A reload: gone for six seconds and back is the same stay.
assert(tracker.observe(page(), now: at(21)).isEmpty)
assert(tracker.observe(page(), now: at(24)).isEmpty)
assert(tracker.observe(page(bodies: guest(20, 7)), now: at(27)).isEmpty)
// Gone for ten: left, with the time in the world and the ground covered.
assert(tracker.observe(page(), now: at(30)).isEmpty)
assert(tracker.observe(page(), now: at(37)) == [.left(who: "guest 5", seconds: 24, meters: 17)])
assert(tracker.present.isEmpty)

// A door or a respawn is not a walk, and neither is a change of list.
tracker = RaxTracker()
_ = tracker.observe(page(), now: at(0))
_ = tracker.observe(page(bodies: guest(0, 0)), now: at(3))
assert(tracker.observe(page(bodies: guest(400, 0)), now: at(6)).isEmpty)
tracker = RaxTracker()
_ = tracker.observe(page(), now: at(0))
_ = tracker.observe(page(people: "{\"handle\":\"lenko\",\"x\":0,\"y\":0,\"z\":0}"), now: at(3))
assert(tracker.observe(page(bodies: "{\"seat\":1,\"handle\":\"lenko\",\"x\":30,\"y\":0,\"z\":0}"), now: at(6)).isEmpty)
assert(tracker.present.first?.meters == 0)

// This machine's own handle is listed and never announced.
tracker = RaxTracker()
tracker.mine = "jeffrey"
_ = tracker.observe(page(), now: at(0))
let me = "{\"handle\":\"jeffrey\",\"x\":0,\"y\":0,\"z\":0}", meFar = "{\"handle\":\"jeffrey\",\"x\":9,\"y\":0,\"z\":0}"
assert(tracker.observe(page(people: me), now: at(3)).isEmpty)
assert(tracker.observe(page(people: meFar), now: at(6)).isEmpty)
assert(tracker.present == [RaxTracker.Present(key: "@jeffrey", since: at(3), meters: 9, walked: true, own: true)])
assert(tracker.observe(page(), now: at(30)).isEmpty)

// The same handle can spend longer than the departure grace period in
// every destination, then come back to a different seat in Raxbowl.
func roomPage(_ room: RaxRoom, seat: Int = 0, x: Int = 0, who: String = "@Nova") -> RaxRoster {
    page(bodies: room == .bowl ? "{\"seat\":\(seat),\"x\":\(x),\"z\":0}" : "",
         actions: """
         {"players":[{"who":"\(who)","room":"\(room.rawValue)","seat":\(seat)}]}
         """)
}
for room in RaxRoom.allCases where room != .bowl {
    tracker = RaxTracker()
    assert(tracker.observe(page(), now: at(0)).isEmpty)
    assert(tracker.observe(roomPage(.bowl, x: 15), now: at(3)) == [.entered(who: "@nova")])
    let there = roomPage(room)
    assert(!there.needsGeography)
    let travel = tracker.observe(there, now: at(6))
    assert(travel.map(\.spoken) == ["nova teleported to " + room.name])
    assert(RaxEvent.speech(for: travel) == travel.first?.spoken)
    assert(tracker.observe(there, now: at(60)).isEmpty)
    assert(tracker.present.first?.room == room)
    let back = tracker.observe(roomPage(.bowl, seat: 2, x: -10), now: at(63))
    assert(back.map(\.line) == ["@nova returned to Raxbowl"])
    assert(tracker.present.first?.since == at(3) && tracker.present.first?.meters == 0)
    assert(tracker.observe(page(), now: at(74)) == [.left(who: "@nova", seconds: 60, meters: 0, acted: true)])
}
tracker = RaxTracker()
tracker.mine = "nova"
assert(tracker.observe(roomPage(.foundry), now: at(0)).isEmpty)
assert(tracker.observe(roomPage(.siltZombies), now: at(15)).isEmpty)
assert(tracker.present.first?.room == .siltZombies)

// Two different guests can have seat zero at the same time.
tracker = RaxTracker()
_ = tracker.observe(roomPage(.bowl, who: "guest 1"), now: at(0))
let shop = page(bodies: #"{"seat":0,"x":12,"z":3}"#, actions: """
{"players":[{"who":"guest 1","room":"c0x0ym4z0","seat":0},
            {"who":"guest 2","room":"origin","seat":0},
            {"who":"@unlisted","room":"unknown","seat":2}]}
""")
assert(shop.bodies.map(\.x) == [0, 12])
assert(tracker.observe(shop, now: at(3)).map(\.line) == ["guest 1 teleported to the Gib Shop"])
assert(tracker.observe(shop, now: at(6)).map(\.spoken) == ["a guest entered rax"])
assert(tracker.observe(shop, now: at(21)).isEmpty)
assert(tracker.observe(roomPage(.bowl, seat: 1, who: "guest 1"), now: at(24)).map(\.line) ==
       ["guest 1 returned to Raxbowl"])

// A name may arrive in the next reading, even as the player leaves the
// bowl. A reconnect with another number is still the same named guest.
tracker = RaxTracker()
_ = tracker.observe(page(), now: at(0))
assert(tracker.observe(roomPage(.bowl, who: "guest 1"), now: at(3)).isEmpty)
let namedShop = page(actions: #"{"players":[{"who":"guest 1","name":"milo","room":"c0x0ym4z0","seat":0}]}"#)
let visit = tracker.observe(namedShop, now: at(6))
assert(visit.map(\.spoken) == ["milo teleported to the Gib Shop"])
assert(RaxEvent.song(for: visit) == ["guest-first-mi", "guest-last-lo", "teleported-to-the-gib-shop"])
assert(RaxEvent.song(for: visit, hasNote: { $0 != "guest-last-lo" }) == ["player", "teleported-to-the-gib-shop"])
assert(tracker.present.count == 1 && tracker.present.first?.since == at(3))
assert(tracker.observe(namedShop, now: at(25)).isEmpty)
let namedBowl = page(actions: """
{"players":[{"who":"guest 1","name":"bazu","room":"origin","seat":0},
            {"who":"guest 7","name":"milo","room":"origin","seat":1},
            {"who":"@Milo","name":"bazu","room":"origin","seat":2}]}
""")
let back = tracker.observe(namedBowl, now: at(28))
assert(back.map(\.line) == ["@milo entered", "bazu entered", "milo returned to Raxbowl"])
assert(tracker.present.count == 3)
assert(tracker.observe(page(), now: at(39)).last?.spoken == "milo left rax after 25 seconds")
let waiting = roomPage(.bowl, who: "guest 1")
let milo = page(actions: #"{"players":[{"who":"guest 1","name":"milo","room":"origin","seat":0}]}"#)
assert(tracker.observe(waiting, now: at(42)).isEmpty)
assert(tracker.observe(milo, now: at(45)).map(\.spoken) == ["milo entered rax"])
assert(tracker.observe(waiting, now: at(48)).isEmpty)
assert(tracker.observe(milo, now: at(51)).isEmpty)
assert(tracker.present.count == 1 && tracker.present.first?.since == at(42))
assert(tracker.observe(milo, now: at(65)).isEmpty)
let named = page(actions: """
{"recent":[{"id":1,"who":"guest 1","name":"milo","type":"bop","other":"guest 2","otherName":"bazu"},
           {"id":2,"who":"guest 2","name":"bazu","type":"death","other":"guest 1","otherName":"milo"}]}
""").actions.map(RaxEvent.action)
assert(named.map(\.spoken) == ["milo bopped bazu", "bazu was killed by milo"])
assert(RaxEvent.song(for: named) == [
    "guest-first-mi", "guest-last-lo", "bopped", "guest-first-ba", "guest-last-zu",
    "guest-first-ba", "guest-last-zu", "was-killed-by", "guest-first-mi", "guest-last-lo"])
assert(RaxEvent.entered(who: "milo").clip == nil)
assert(RaxEvent.entered(who: "milo").spoken == "milo entered rax")
assert(RaxEvent.walking(who: "milo").spoken == "milo is walking around")
assert(RaxEvent.singer("milofu") == ["guest-first-mi","guest-first-lo","guest-last-fu"])
for name in ["../milo", "@milo", "milo\n", "mi", "aaaaaaaa", "qiwi", "arbitrary text"] {
    assert(RaxAction.key("guest 1", named: name) == "guest 1")
}
assert(RaxAction.key("invalid", named: "milo") == nil)
assert(RaxAction.key("@Jas", named: "milo") == "@jas")

// On older servers only awake handles in known rooms count.
let oldBowl = page(bodies: #"{"seat":3,"handle":"Nova","x":10,"z":4}"#, actions: "{}")
let oldEmpty = page(actions: "{}")
let geography = Data(#"{"awake":[{"handle":"Nova","room":"c0x0y0z7"},{"handle":"other","room":"private"}],"resting":[{"handle":"rest","room":"blackout"}]}"#.utf8)
assert(oldBowl.needsGeography)
assert(oldBowl.includingGeography(geography)?.bodies.count == 1)
assert(oldEmpty.includingGeography(nil) == nil && oldEmpty.includingGeography(Data("{}".utf8)) == nil)
assert(RaxRoster.parse(Data(#"{"people":[]}"#.utf8), requireActions: true) == nil)
tracker = RaxTracker()
_ = tracker.observe(oldBowl, now: at(0))
let away = oldEmpty.includingGeography(geography)!
assert(tracker.observe(away, now: at(3)).map(\.spoken) == ["nova teleported to Foundry"])
assert(tracker.observe(away, now: at(42)).isEmpty)
assert(tracker.observe(oldBowl, now: at(45)).map(\.spoken) == ["nova returned to Raxbowl"])
assert(tracker.present.first?.meters == 0)

// After a long silence everything is forgotten, and the next reading is quiet.
tracker = RaxTracker()
_ = tracker.observe(page(), now: at(0))
_ = tracker.observe(page(bodies: guest(0, 0)), now: at(3))
tracker.forget()
assert(tracker.observe(page(bodies: guest(0, 0)), now: at(90)).isEmpty)

// Polls overlap. Skip the launch history, self and unknown actions. Keep
// both a pickup and a throw even when the item is gone by the next poll.
let startObby = #"{"id":1,"who":"@Cheese","type":"start","detail":"obby"}"#
let pickup = #"{"id":2,"who":"guest 5","type":"pickup","detail":"butterfly-wings"}"#
let toss = #"{"id":3,"who":"guest 5","type":"throw","detail":"butterfly-wings"}"#
let mine = #"{"id":4,"who":"@jeffrey","type":"pickup","detail":"wrist"}"#
let unknown = #"{"id":5,"who":"guest 5","type":"say","detail":"arbitrary text"}"#
let feed = page(bodies: guest(10, 0), actions: """
{"scheme":"obby","recent":[\(startObby),\(pickup),\(toss),\(mine),\(unknown)]}
""")
assert(feed.scheme == "the Whistlegraph obby")
tracker = RaxTracker()
tracker.mine = "jeffrey"
assert(tracker.observe(page(bodies: guest(0, 0), actions: "{\"recent\":[\(startObby)]}"), now: at(0)).isEmpty)
let itemEvents = tracker.observe(feed, now: at(3))
assert(itemEvents.map(\.line) == ["guest 5 picked up butterfly wings", "guest 5 threw butterfly wings"])
assert(itemEvents.allSatisfy { $0.clip == nil })
assert(tracker.observe(feed, now: at(6)).isEmpty)
assert(tracker.observe(page(bodies: guest(11, 0)), now: at(9)).isEmpty)
assert(tracker.observe(feed, now: at(12)).isEmpty)
tracker.forget()
assert(tracker.observe(feed, now: at(80)).isEmpty)

// Keep a downed seat through a long replay. A short death and respawn
// entirely between polls must not be counted as a walk either.
let down = page(actions: #"{"down":["guest 5"],"recent":[{"id":7,"who":"guest 5","type":"death","detail":"water"}]}"#)
let death = tracker.observe(down, now: at(83))
assert(death.map(\.spoken) == ["a guest drowned"])
assert(tracker.present.first?.down == true)
assert(tracker.observe(page(actions: #"{"down":["guest 5"],"recent":[]}"#), now: at(100)).isEmpty)
assert(tracker.observe(page(bodies: guest(33, 0)), now: at(103)).isEmpty)
let quick = page(bodies: guest(0, 0), actions: #"{"recent":[{"id":8,"who":"guest 5","type":"death","other":"@two_words"}]}"#)
assert(tracker.observe(quick, now: at(106)).map(\.spoken) == ["a guest was killed by two words"])
assert(tracker.present.first?.meters == 0)
assert(tracker.observe(page(), now: at(117)).first?.spoken == "a guest left rax after 26 seconds")

// Every event stays in the menu, while speech gives the scheme and the
// outcome priority over incidental object movement and arrivals.
tracker = RaxTracker()
_ = tracker.observe(page(), now: at(0))
let busy = page(bodies: guest(4, 3), actions: """
{"recent":[\(startObby),\(pickup),\(toss),{"id":6,"who":"@cheese","type":"summit"}]}
""")
let calls = tracker.observe(busy, now: at(3))
assert(calls.map(\.line) == ["guest 5 entered", "@cheese started the Whistlegraph obby",
                            "guest 5 picked up butterfly wings", "guest 5 threw butterfly wings",
                            "@cheese reached the top of the obby"])
assert(RaxEvent.speech(for: calls) == "cheese started the Whistlegraph obby and reached the top of the obby")
let more = page(actions: """
{"recent":[{"id":7,"who":"@a","type":"start","detail":"soccer"},
           {"id":8,"who":"@b","type":"goal"},
           {"id":9,"who":"guest 1","type":"join","detail":"saber"},
           {"id":10,"who":"@b","type":"death","detail":"fall"},
           {"id":11,"who":"@b","type":"pickup","detail":"untrusted object name"},
           {"id":12,"who":"@b","type":"ride","detail":"skateboard"},
           {"id":13,"who":"guest 3","type":"bossdown","detail":"flower"},
           {"id":14,"who":"@bad handle","type":"goal"},
           {"id":15,"who":"@b","type":"start","detail":"untrusted scheme name"}]}
""")
let lines = tracker.observe(more, now: at(6))
assert(lines.map(\.spoken) == ["a started Raxball", "b scored a goal in Raxball", "a guest joined the Raxette duel",
                             "b fell to their death", "b picked up an object", "b got on a skateboard",
                             "a guest defeated the flower"])
assert(RaxEvent.speech(for: lines) == "a started Raxball. b scored a goal in Raxball")
let story = page(actions: """
{"recent":[{"id":16,"who":"@peach","type":"start","detail":"obby"},
           {"id":17,"who":"@peach","type":"pickup","detail":"butterfly-wings"},
           {"id":18,"who":"@peach","type":"death","detail":"water"}]}
""")
assert(RaxEvent.speech(for: tracker.observe(story, now: at(9))) ==
    "peach started the Whistlegraph obby, picked up butterfly wings and drowned")
let drawing = page(actions: """
{"recent":[{"id":19,"who":"@peach","type":"paint","detail":"chalk"},
           {"id":20,"who":"@b","type":"bop","other":"@peach"}]}
""")
assert(RaxEvent.speech(for: tracker.observe(drawing, now: at(12))) ==
    "peach started drawing with chalk. b bopped peach")

// Sing a subject once per run of actions, and give both players a voice.
assert(RaxEvent.song(for: story.actions.map(RaxEvent.action)) ==
       ["name-peach", "started-the-whistlegraph-obby", "picked-up-butterfly-wings", "drowned"])
assert(RaxEvent.song(for: calls) == ["name-cheese", "started-the-whistlegraph-obby", "reached-the-top-of-the-obby"])
assert(RaxEvent.song(for: drawing.actions.map(RaxEvent.action)) ==
       ["name-peach", "started-drawing-with-chalk", "name-b", "bopped", "name-peach"])
assert(RaxEvent.song(for: [lines[4]]) == ["name-b", "picked-up-an-object"])
assert(RaxEvent.singer("@Two_Words") == ["name-two-words"])
assert(RaxEvent.singer("guest 17") == ["player"])
assert(RaxEvent.singer("@../../other") == ["player"])
assert(RaxEvent.singer("@__") == ["player"])
assert(RaxEvent.singer("@guest") == ["name-guest"])

// Compare the actual Swift keys with the complete score, offline.
var keys = Set<String>()
for c in "bcdfghjklmnprstvwxyz" {
    for v in "aeiou" { keys.formUnion(RaxEvent.singer("\(c)\(v)\(c)\(v)")) }
}
assert(keys.count == 200)
for room in RaxRoom.allCases {
    keys.formUnion(RaxEvent.song(for: [.action(RaxAction(traveler: "guest 1", to: room))]))
}
keys.formUnion(RaxEvent.song(for: [.entered(who: "guest 17"), .walking(who: "guest 17"),
                                  .left(who: "guest 17", seconds: 10, meters: 5)]))
func collect(_ verb: String, _ details: [String]) {
    for detail in details {
        let action = RaxAction(["id": 1, "who": "guest 1", "type": verb, "detail": detail])!
        keys.formUnion(RaxEvent.song(for: [.action(action)]))
    }
}
for verb in ["start", "join"] { collect(verb, Array(RaxAction.schemes.keys)) }
for verb in ["pickup", "throw", "drop"] {
    collect(verb, ["wings","butterfly-wings","phones","wrist","noodle","spraypaint","chalk","bell",
                   "rocket-launcher","pistol","smg","shotgun","railgun","smoke","bang","flash","other"])
}
collect("ride", ["skates","skateboard","skimboard","monowheel","bike"])
collect("paint", ["chalk","spray"])
collect("bop", ["drone"])
collect("death", ["water","fall",""])
collect("jungle-door", ["return",""])
collect("bossdown", ["flower",""])
collect("goal", [""])
collect("summit", [""])
for verb in ["death", "bop"] {
    let hit = RaxAction(["id": 2, "who": "guest 1", "type": verb, "other": "guest 2"])!
    let parts = RaxEvent.song(for: [.action(hit)])
    assert(parts == ["player", verb == "death" ? "was-killed-by" : "bopped", "player"])
    assert(!RaxEvent.action(hit).spoken.contains("guest 2"))
    keys.formUnion(parts)
}
try keys.sorted().joined(separator: "\n").write(toFile: CommandLine.arguments[1], atomically: true, encoding: .utf8)

// Words.
assert(RaxEvent.entered(who: "@cheese").spoken == "cheese entered rax")
assert(RaxEvent.walking(who: "guest 5").spoken == "a guest is walking around")
assert(RaxEvent.left(who: "guest 5", seconds: 17, meters: 0).spoken == "a guest left rax after 17 seconds without moving")
assert(RaxEvent.left(who: "@cheese", seconds: 200, meters: 40).spoken == "cheese left rax after 3 minutes")
assert(RaxEvent.left(who: "@cheese", seconds: 60, meters: 40).spoken == "cheese left rax after 1 minute")
assert(RaxEvent.left(who: "guest 5", seconds: 200, meters: 40).line == "guest 5 left · 3 min · 40 m")
assert(RaxEvent.left(who: "guest 5", seconds: 17, meters: 0).line == "guest 5 left · 17 s · stood still")
assert(RaxEvent.entered(who: "guest 5").clip == "enter-guest.wav")
assert(RaxEvent.walking(who: "@Two_Words").clip == "walk-two-words.wav")
assert(RaxEvent.left(who: "@cheese", seconds: 9, meters: 0).clip == "exit-cheese.wav")
assert(RaxEvent.voiceName("@__") == "guest")
assert(RaxEvent.speech(for: []) == nil)
assert(RaxEvent.speech(for: [.entered(who: "@a"), .walking(who: "@a")]) == "a entered rax. a is walking around")
assert(RaxEvent.speech(for: [.entered(who: "@a"), .entered(who: "guest 1"), .left(who: "@b", seconds: 5, meters: 0)]) == "2 entered rax, 1 left")
print("rax presence: passed")
SWIFT
swift "$probe_dir/check.swift" "$probe_dir/keys"
cd "$root/../.."
node --input-type=module - "$probe_dir/keys" <<'JS'
import assert from 'node:assert/strict'
import { readFileSync } from 'node:fs'
import { score, plan, handle, guestNotes } from './pop/bin/rax-song.mjs'
import { isGuestName } from './rax/guest-name.mjs'
assert.equal(new Set(guestNotes.map(note => note.sample)).size, 100)
assert.ok(guestNotes.every(note => isGuestName(note.key.slice(-2).repeat(2))))
assert.deepEqual([...score.flat(), ...guestNotes].map(line => line.key).sort(), readFileSync(process.argv[2], 'utf8').split('\n'))
assert.throws(() => handle('../other'))
assert.equal(handle('two-words').lyric, 'two words')
for (const group of score) {
  const { parts, text } = plan(group)
  assert.equal(parts.join(''), text.replace(/[ .]/g, ''))
}
console.log('rax song vocabulary: passed')
JS
