-- The tower as numbers: a stair wound round a middle, two platforms to a step.
-- Every sixth step is a checkpoint, one wide platform with no question.
local Climb = {}
Climb.steps, Climb.every = 60, 6
-- Under half of what a body can jump: the sum is the hard part, not the leap.
Climb.radius, Climb.apart, Climb.size, Climb.thick = 60, 11, 10, 1.4
Climb.turn, Climb.rise = math.rad(12.5), 3

function Climb.checkpoint(step) return step % Climb.every == 0 end
-- The checkpoint a player at this step goes back to.
function Climb.back(step) return step - step % Climb.every end
-- side: 1 inner, 2 outer, nil the middle. → x, y, z, angle
function Climb.place(step, side)
	local r = Climb.radius + (if side == 1 then -Climb.apart / 2 elseif side == 2 then Climb.apart / 2 else 0)
	local a = step * Climb.turn
	return math.cos(a) * r, step * Climb.rise, math.sin(a) * r, a
end
-- Harder by the checkpoint: two flights to a tier.
function Climb.tier(step, tiers)
	return math.min(tiers, 1 + step // (Climb.every * 2))
end
-- A fresh set of questions for the whole tower, no line twice.
function Climb.roll(baked, answers, random)
	local set, used = {}, {}
	for step = 1, Climb.steps do
		if not Climb.checkpoint(step) then
			local tier = baked.tiers[Climb.tier(step, #baked.tiers)]
			local index
			repeat index = tier[random:NextInteger(1, #tier)] until not used[index]
			used[index] = true
			local q = baked.questions[index]
			local list, right = answers(q.n, 2, random)
			set[step] = { line = q.line, n = q.n, why = q.why, answers = list, right = right }
		end
	end
	return set
end
-- A landing counts when it is the next step up, or the one after it: two
-- platforms can be cleared in one jump, a whole flight cannot.
function Climb.follows(at, step) return step > at and step <= at + 2 end

-- Which way is up the stair from here, as a turn about Y: along it, and a little inward,
-- as the next step lies.
function Climb.facing(x, z) return math.pi - math.atan2(z, x) - Climb.turn / 2 end
-- Whether a body here would stand on a platform. A little over the edge still does.
function Climb.over(step, side, x, z)
	local cx, _, cz, a = Climb.place(step, side)
	local dx, dz = x - cx, z - cz
	local out, along = dx * math.cos(a) + dz * math.sin(a), dz * math.cos(a) - dx * math.sin(a)
	local wide, deep = Climb.size, Climb.size
	if not side then wide, deep = Climb.apart + Climb.size, Climb.size + 2 end
	return math.abs(out) < wide / 2 + 0.7 and math.abs(along) < deep / 2 + 0.7
end
-- Where soles at x, y, z going at vx, vy, vz come down, for a climber on step `at`.
-- `there(step, side)` says if an answer's platform is still in place.
-- → x, y, z, seconds to go, and true; over nothing, the same at the height of `at`, and
-- false; nil once it is below that.
function Climb.lands(x, y, z, vx, vy, vz, gravity, at, there)
	local function falls(top)
		local root = vy * vy + 2 * gravity * (y - top)
		local t = if root < 0 then 0 else (vy + math.sqrt(root)) / gravity
		return t > 0 and t
	end
	-- Highest first: the first it is over is the one it meets. Too far below, and the
	-- server has it back at a checkpoint before it lands.
	for step = math.min(Climb.steps, at + 3), math.max(0, at - 4), -1 do
		local top = step * Climb.rise + Climb.thick / 2
		local t = falls(top)
		if t then
			local px, pz = x + vx * t, z + vz * t
			if Climb.checkpoint(step) then
				if Climb.over(step, nil, px, pz) then return px, top, pz, t, true end
			else
				for side = 1, 2 do
					if Climb.over(step, side, px, pz) and there(step, side) then return px, top, pz, t, true end
				end
			end
		end
	end
	local top = at * Climb.rise + Climb.thick / 2
	local t = falls(top)
	if not t then return nil end
	return x + vx * t, top, z + vz * t, t, false
end

return Climb
