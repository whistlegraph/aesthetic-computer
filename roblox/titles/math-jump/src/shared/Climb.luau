-- The tower as numbers: a stair wound round a middle, two platforms to a step.
-- Every sixth step is a checkpoint, one wide platform with no question.
local Climb = {}
Climb.steps, Climb.every = 60, 6
-- Under half of what a body can jump: the sum is the hard part, not the leap.
Climb.radius, Climb.apart, Climb.size = 60, 11, 10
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

return Climb
