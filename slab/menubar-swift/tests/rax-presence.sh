#!/bin/bash
set -euo pipefail
root="$(cd "$(dirname "$0")/.." && pwd)"
probe_dir="$(mktemp -d /tmp/slab-rax-presence.XXXXXX)"
trap 'rm -rf "$probe_dir"' EXIT
cp "$root/Sources/SlabMenubar/RaxPresence.swift" "$probe_dir/check.swift"
cat >> "$probe_dir/check.swift" <<'SWIFT'
func page(people: String = "", bodies: String = "", watchers: String = "") -> RaxRoster {
    let json = "{\"at\":1,\"people\":[\(people)],\"watchers\":[\(watchers)],\"stage\":{\"wave\":0,\"bodies\":[\(bodies)],\"heads\":[]}}"
    return RaxRoster.parse(json.data(using: .utf8)!)!
}
let start = Date(timeIntervalSince1970: 1_000_000)
func at(_ seconds: Double) -> Date { start.addingTimeInterval(seconds) }

// The page: a handle is one body though it is in both lists; a guest is its seat.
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

// After a long silence everything is forgotten, and the next reading is quiet.
tracker = RaxTracker()
_ = tracker.observe(page(), now: at(0))
_ = tracker.observe(page(bodies: guest(0, 0)), now: at(3))
tracker.forget()
assert(tracker.observe(page(bodies: guest(0, 0)), now: at(90)).isEmpty)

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
swift "$probe_dir/check.swift"
