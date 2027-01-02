-- The pad's sticks (src/shared/Pad.luau) held to rax's own answers, and what a screen shows ahead of the room
-- (src/shared/Ahead.luau), with no Roblox objects: `luau tests/pad.luau`.
local Pad, Ahead = require("../src/shared/Pad"), require("../src/shared/Ahead")
local checks = 0
local function check(value, message) assert(value, message); checks += 1 end
local function near(a, b) return math.abs(a - b) < 1e-9 end

-- rax/controller.mjs stick() and lookCurve(), as node answers them.
local STICK = {
	{ 0.5, 0, 0.08, 0.97, 0.47191011235955055, 0 },
	{ 0.3, -0.4, 0.1, 0.97, 0.27586206896551724, -0.36781609195402304 },
	{ 0.05, 0.05, 0.08, 0.97, 0, 0 },
	{ 1, 0, 0.1, 0.97, 1, 0 },
	{ 0.69, 0.72, 0.03, 0.97, 0.6919053632356148, 0.7219882051154242 },
}
for _, c in STICK do
	local x, y = Pad.stick(c[1], c[2], c[3], c[4])
	check(near(x, c[5]) and near(y, c[6]), "a stick past its dead zone is rax's")
end
local CURVE = { { 0.5, 0, 0.32987697769322355, 0 }, { 0.3, -0.4, 0.1979261866159341, -0.2639015821545789 }, { 1, 1, 0.7071067811865475, 0.7071067811865475 } }
for _, c in CURVE do
	local x, y = Pad.curve(c[1], c[2])
	check(near(x, c[3]) and near(y, c[4]), "the look's curve is rax's")
end
check(select(1, Pad.stick(0 / 0, 0, 0.1, 0.97)) == 0 and select(1, Pad.stick(0.08, 0, 0.08, 0.97)) == 0, "no number, and the dead zone's own edge, are nothing")
check(Pad.OUTER == 0.97 and Pad.LOOK_CURVE == 1.6 and Pad.FIRST[1] == 0.1 and Pad.FIRST[2] == 0.08, "rax's numbers")

-- A stick's rest is learned (controller.mjs:244 settle).
local r = Pad.rest()
local x, y, dead
for _ = 1, 90 do x, y, dead = Pad.settle(r, 0.04, -0.02, 2, 1) end -- (the first frame it moved there)
check(not r.known and dead == 0.08 and x == 0.04, "until it has lain still 90 frames the right stick's dead zone is 0.08")
x, y, dead = Pad.settle(r, 0.04, -0.02, 2, 1)
check(r.known and near(x, 0) and near(y, 0) and near(dead, 0.03), "then where it lies is its middle, and its dead zone is 0.03")
x, y, dead = Pad.settle(r, 0.045, -0.02, 2, 1)
check(near(r.cx, 0.04 + 0.005 * 0.05) and near(dead, 0.03 + 2 * (0.005 * 0.95)), "a shiver widens it by twice itself")
x, y, dead = Pad.settle(r, 0.9, 0, 2, 1)
check(r.still == 0 and near(x, 0.9 - r.cx) and dead < 0.08, "a push keeps the rest, and is read from it")
local loose = Pad.rest()
for _ = 1, 200 do x, y, dead = Pad.settle(loose, 0.29 * math.cos(_ * 0.5), 0.29 * math.sin(_ * 0.5), 1, 1) end
check(not loose.known and dead == 0.1, "a stick that is moving is not at rest")
local fast = Pad.rest()
for _ = 1, 179 do Pad.settle(fast, 0.001, 0, 1, 0.5) end
check(not fast.known, "at twice the frames a second it is still a second and a half")
Pad.settle(fast, 0.001, 0, 1, 0.5)
check(fast.known, "and known then")

-- Turning far (rax/client.mjs:10491).
check(Pad.held(0.1, 0.93, 1 / 60) > 0.1 and Pad.held(0.2, 0.92, 1 / 60) == 0 and Pad.held(0.24, -1, 1) == 0.25, "past the rim the hold counts up to a quarter second, and inside it is none")
check(Pad.boost(0) == 1 and near(Pad.boost(0.125), 1.5) and Pad.boost(0.25) == 2 and Pad.boost(9) == 2, "the turn grows to twice, as a smooth step")

-- The rounds not yet answered.
local q = Ahead.queue()
q.push("a", 0) q.push(false, 0.1) q.push("c", 0.2)
check(q.count() == 3 and q.pop() == "a" and q.pop() == false and q.count() == 1, "answers are for the oldest, and one with nothing shown still counts")
q.push("d", 1.9)
local old = q.stale(2.5)
check(#old == 1 and old[1] == "c" and q.count() == 1 and q.pop() == "d" and q.pop() == nil, "one left unanswered two seconds is taken back")

-- Where a stroke begins.
local stroke, tip = Ahead.join(nil, 5.004, -6.006, 1)
check(stroke[1] == 5 and stroke[2] == -6.01 and stroke[3] == 5 and tip.at == 1, "the first is a spot, at a centimetre")
stroke, tip = Ahead.join(tip, 5.5, -6.01, 1.03)
check(stroke[1] == 5 and stroke[3] == 5.5 and tip.x == 5.5, "the next is joined to it")
local none, same = Ahead.join(tip, 5.51, -6.01, 1.05)
check(none == nil and same == tip, "held still, nothing more for an eighteenth of a second")
stroke = Ahead.join(tip, 5.51, -6.01, 1.1)
check(stroke ~= nil and stroke[1] == 5.5, "and then it is")
check(Ahead.join(tip, 8, -6.01, 1.1)[1] == 8 and Ahead.join(tip, 5.6, -6.01, 3)[1] == 5.6, "too far or too long after, a new spot")

-- A board underfoot.
local M = 1 / 0.3
check(Ahead.board(0, 0, 0, 0.5 * M, 0.6 * M, 0) and not Ahead.board(0, 0, 0, 0.6 * M, 0, 0) and not Ahead.board(0, 0, 0, 0, 0.8 * M, 0), "within 0.55 m across and 0.7 m up")
check(Ahead.board(0, 0, 0, 2.4 * M, 0, 0, Ahead.BEHIND) and not Ahead.board(0, 0, 0, 2.6 * M, 0, 0, Ahead.BEHIND), "and 2 m more when the room is asked")
return checks
