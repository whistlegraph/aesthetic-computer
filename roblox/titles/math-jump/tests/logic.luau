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

-- Every jump, either side to either side, made the lazy way: from the middle of
-- the front edge, straight at the next one. In the engine a body jumping like
-- that and landing 3 up travels 9 studs; there it must be over the platform.
local REACH = 9
for step = 0, Climb.steps - 1 do
	for _, from in { 1, 2 } do for _, to in { 1, 2 } do
		local x, y, z = Climb.place(step + 0.25, from)
		local X, Y, Z, A = Climb.place(step + 1, to)
		local _, foot = Climb.place(step, from)
		local far = math.sqrt((X - x) ^ 2 + (Z - z) ^ 2)
		local short = math.max(0, 1 - REACH / far)
		local dx, dz = (X - x) * short, (Z - z) * short
		local out, along = dx * math.cos(A) + dz * math.sin(A), dz * math.cos(A) - dx * math.sin(A)
		local miss = math.max(math.abs(out), math.abs(along)) - Climb.size / 2
		check(Y - foot < 4 and miss < 0, "step " .. step .. " " .. from .. ">" .. to .. " falls short by " .. miss)
	end end
end
-- A turn of the stair clears the heads of those below.
check(2 * math.pi / Climb.turn * Climb.rise > 40, "headroom")
print("ok " .. checks .. " checks")
