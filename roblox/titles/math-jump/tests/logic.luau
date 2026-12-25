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

-- The camera looks up the stair from every step, wherever on it the climber stands.
local function apart(a, b) return math.abs((a - b + math.pi) % (2 * math.pi) - math.pi) end
for step = 0, Climb.steps - 1 do for _, side in { 1, 2 } do
	local x, _, z = Climb.place(step, side)
	local X, _, Z = Climb.place(step + 1, side)
	-- A turn of w about Y looks along -sin w, -cos w.
	check(apart(Climb.facing(x, z), math.atan2(x - X, z - Z)) < 1e-6, "faces the next step from " .. step)
end end

-- The shadow is where the body comes down: flown the slow way, step by step.
local function always() return true end
local G, UP = 196.2, 53
local hits, misses = 0, 0
math.randomseed(7) -- the same flights every time
for _ = 1, 800 do
	local at = math.random(0, Climb.steps - 2)
	local sx, sy, sz = Climb.place(at, if Climb.checkpoint(at) then nil else math.random(1, 2))
	local way, speed = math.random() * 2 * math.pi, math.random() * 16
	local vx, vz = math.cos(way) * speed, math.sin(way) * speed
	sx, sy, sz = sx + math.random() * 8 - 4, sy + Climb.thick / 2 + 0.01, sz + math.random() * 8 - 4
	local x, y, z, left, good = Climb.lands(sx, sy, sz, vx, UP, vz, G, at, always)
	local fx, fy, fz, vy, t, on = sx, sy, sz, UP, 0, nil
	while not on and fy > at * Climb.rise - 14 do
		local dt = 1 / 1000
		local before = fy
		fx, fz, fy, vy, t = fx + vx * dt, fz + vz * dt, fy + vy * dt - G * dt * dt / 2, vy - G * dt, t + dt
		for step = math.max(0, at - 4), math.min(Climb.steps, at + 3) do
			local top = step * Climb.rise + Climb.thick / 2
			if before > top and fy <= top then
				for _, side in if Climb.checkpoint(step) then { 0 } else { 1, 2 } do
					if Climb.over(step, if side == 0 then nil else side, fx, fz) then on = step end
				end
			end
		end
	end
	-- Within a hair of an edge the two may differ; there the body may slip as well.
	if good and on then
		check(math.abs(x - fx) + math.abs(z - fz) + math.abs(y - fy) < 0.2 and math.abs(left - t) < 0.01, "the shadow is where it lands")
		hits += 1
	elseif not good and not on then
		check(x and math.abs(y - at * Climb.rise - Climb.thick / 2) < 1e-9, "a miss is shown at the height of the step")
		misses += 1
	end
end
check(hits > 300 and misses > 10 and hits + misses > 780, "both kinds seen, and they agree: " .. hits .. " " .. misses)
local bx, by, bz = Climb.place(7, 1)
check(select(5, Climb.lands(bx, by + 5, bz, 0, 0, 0, G, 7, always)) == true, "over an answer")
check(select(5, Climb.lands(bx, by + 5, bz, 0, 0, 0, G, 7, function() return false end)) == false, "over one that has dropped")
check(Climb.lands(bx, by - 5, bz, 0, -40, 0, G, 7, function() return false end) == nil, "already below: nothing to show")

-- The thumb: the same share of any screen is the same walk.
local Thumb, Moves, Look = require("../../kit/Thumb"), require("../../kit/Moves"), require("../../kit/Look")
local function drag(short, path)
	local ox, oy, reach, x, y = 0, 0, Thumb.reach * short, 0, 0
	for _, to in path do
		x, y = to[1] * short, to[2] * short
		ox, oy = Thumb.trail(ox, oy, x, y, reach)
	end
	return (x - ox) / reach, (y - oy) / reach
end
for _, short in { 320, 390, 820, 2160 } do
	local x, y = drag(short, { { 0.001, 0 } })
	check(x > 0 and y == 0, "no dead zone")
	x, y = drag(short, { { 0.035, 0 } })
	check(math.abs(x - 0.5) < 1e-6, "half the reach is half the speed")
	x, y = drag(short, { { 0, -0.07 } })
	check(math.abs(y + 1) < 1e-6 and x == 0, "a short drag up is full speed ahead")
	x, y = drag(short, { { 0.4, 0.3 } })
	check(math.abs(x * x + y * y - 1) < 1e-6 and math.abs(x - 0.8) < 1e-6, "a long one is no faster")
	x = drag(short, { { 0.5, 0 }, { 0.42, 0 } })
	check(x < 0, "turning back counts at once")
end
check(Thumb.tap(0.1, 0.01) and not Thumb.tap(0.4, 0.01) and not Thumb.tap(0.1, 0.05), "a tap is quick and stays put")

check(Look.curve(0.05) == 0 and Look.curve(1) == 1 and Look.curve(-1) == -1, "a stick at rest turns nothing")
check(Look.fov(16 / 9, 0.42) == 70 and Look.fov(390 / 844, 0.42) > 80, "an upright phone sees both answers")

check(Moves.show(0, 1.3) == 0 and Moves.show(0.6, 1.3) == 1 and Moves.show(1.3, 1.3) == nil, "a greeting comes, stays and goes")
check(Moves.show(0.65, 1.3, 0.6) < 1 and Moves.show(0.72, 1.3, 0.6) == nil, "and is gone as soon as the player sets off")
check(Moves.speed == 42 and Moves.hang(0) == 1 and Moves.hang(42) == 0 and Moves.hang(-42) == 0, "the top of a bounce is as it was")
for _, pool in Moves.pools do for _, name in pool do check(Moves.all[name], "there is a move called " .. name) end end
print("ok " .. checks .. " checks")
