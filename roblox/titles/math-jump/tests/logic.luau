local Climb, Baked, Answers = require("../src/shared/Climb"), require("../src/shared/Baked"), require("../../kit/Answers")
local checks = 0
local function check(value, message) assert(value, message); checks += 1 end
local random = { NextInteger = function(_, a, b) return math.random(a, b) end }

for _ = 1, 40 do
	local set, seen = Climb.roll(Baked, Answers, random), {}
	for step = 1, Climb.steps do
		local q = set[step]
		check((q == nil) == Climb.checkpoint(step), "a question on every step but the checkpoints")
		if q then
			check(#q.answers == 2 and q.answers[q.right] == q.n and q.answers[3 - q.right] ~= q.n, "one of two is right")
			check(math.min(q.answers[1], q.answers[2]) > 0 and not seen[q.line], "positive, and asked once")
			seen[q.line] = true
		end
	end
	check(set[1].n <= 10, "the first is easy")
end
check(Climb.tier(1, 5) == 1 and Climb.tier(Climb.steps - 1, 5) == 5, "easy to hard")
check(Climb.back(17) == 12 and Climb.back(12) == 12 and Climb.back(3) == 0, "back to a checkpoint")
check(Climb.follows(4, 5) and Climb.follows(4, 6) and not Climb.follows(4, 7) and not Climb.follows(4, 4), "no skipping up")

-- Every jump, either side to either side, can be made by an ordinary body:
-- 7.2 studs up and, five up, about 12 across at 16 studs a second.
for step = 0, Climb.steps - 1 do
	for _, from in { 1, 2 } do for _, to in { 1, 2 } do
		local x, y, z = Climb.place(step, from)
		local X, Y, Z = Climb.place(step + 1, to)
		local gap = math.sqrt((X - x) ^ 2 + (Z - z) ^ 2) - Climb.size
		check(Y - y < 7 and gap < 11, "step " .. step .. " can be jumped: " .. gap)
	end end
end
-- A turn of the stair clears the heads of those below.
check(2 * math.pi / Climb.turn * Climb.rise > 40, "headroom")
print("ok " .. checks .. " checks")
