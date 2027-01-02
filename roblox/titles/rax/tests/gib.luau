-- 🛍️ The Gib Shop's rules (src/shared/Gib.luau) held to rax's own answers (tests/gib-cases.luau, made by
-- gibshop.mjs from rax/midlife.mjs and gib-place.mjs), with no Roblox objects: `luau tests/gib.luau`.
-- → how many checks passed (tests/logic.luau adds them to its own).
local Gib = require("../src/shared/Gib")
local Cases = require("./gib-cases")
local Shop = Gib.Shop
local checks = 0
local function check(value, message) assert(value, message); checks += 1 end
local function near(a, b) return math.abs(a - b) < 2e-6 end
local function same(a, b) return near(a.x, b.x) and near(a.z, b.z) and near(a.yaw, b.yaw) and near(a.pitch, b.pitch) end

for i, want in Cases.spawns do check(same(Gib.spawn(i - 1), want), `seat {i - 1} comes in where rax has it`) end
for i, case in Cases.entries do check(same(Gib.entry(case[1]), case[2]), `through the ring, the shop has the body where rax has it: {i}`) end
for i, case in Cases.exits do check(Gib.through(case[1], case[2]) == case[3], `the hole is rax's: {i}`) end
for i, run in Cases.runs do
	local s = if run.kind == "water" then Gib.descent(run.lead) else Gib.falling()
	local seen, all = 1, true
	for step, held in run.held do
		Gib.swim(s, if held then { fwd = held[1], right = held[2], buttons = held[3], yaw = held[4], pitch = held[5] } else nil, 1 / 60)
		local want = run.seen[seen]
		if want and want[1] == step then
			seen += 1
			all = all and s.phase == want[2] and near(s.x, want[3]) and near(s.y, want[4]) and near(s.z, want[5]) and near(s.vy or 0, want[6]) and Gib.approaching(s) == want[7]
		end
		if s.phase == "hall" or s.phase == "return" then break end
	end
	check(all and seen == #run.seen + 1, `a {run.kind} approach goes as rax's does, a sixtieth at a time: {i}`)
end

-- Where it is: rax's cube, four under the origin's, and aside of the bowl under a sea that is drawn to 300 m.
check(Shop.address == "0,-4,0" and Gib.AT.y == -64 and Gib.AT.z == 0, "the shop is at rax's depth")
check(Gib.AT.x - Shop.room.half - 1 > 40 and Gib.AT.x + 40 < 300, "aside of the bowl's rules, and under the sea")
local X, Y, Z = Gib.studs(0, 0, 0)
check(near(X, 400) and near(Y, -64 / 0.3) and near(Z, 0), "its floor's middle in studs")
local _, _, ahead = Gib.studs(0, 0, 1)
check(ahead < Z, "ahead in the shop is Roblox's -z")
-- The approach is the same place as the shop: the ring is the door, and the eye is 1.65 m over the floor.
local rx, ry, rz = Gib.room(0.5, 0, Shop.approach.gate.z)
check(near(rx, -0.5) and near(ry, 1.65) and near(rz, Shop.room.front), "the ring is in the shop's front wall, its x turned about")
check(near(Gib.turn(0), 0) and near(Gib.turn(90), -math.pi / 2), "rax's yaw is a turn the other way here")

-- Two at the door.
local first = Gib.entry({ x = 0, z = 11, yaw = 0, pitch = 0 })
check(Gib.open(first, {}) == first and Gib.open(first, { { x = 3, z = -7 } }) == first, "a free place is kept")
local moved = Gib.open(first, { { x = 0.2, z = -7 } })
check(near(moved.x, -0.86) and near(moved.z, Shop.room.front + 0.75), "a taken one is left for the next of the door's")
local third = Gib.open(first, { { x = 0.2, z = -7 }, { x = -0.86, z = -6.9 } })
check(near(third.x, -1.72), "and the first that is 0.85 m clear of both")

-- What a screen says of its crossing.
local c = Gib.crossing(0.5, -1, 370, 10)
check(near(c.x, 0.5) and near(c.y, -1) and near(c.z, 11) and near(c.yaw, 10) and near(c.pitch, 10), "a crossing in the ring is taken")
c = Gib.crossing(9, 0, 0, 0)
check(c.x == 0 and c.y == 0, "one out of the ring is its middle")
c = Gib.crossing(0 / 0, "x", math.huge, nil)
check(c.x == 0 and c.y == 0 and c.yaw == 0 and c.pitch == 0, "and so is one that is no number")
return checks
