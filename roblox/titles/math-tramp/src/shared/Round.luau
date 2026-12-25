-- One rider's run, with no Roblox objects in it. The server owns it; the
-- client is only told the equation and the three answers.
local Round = {}
Round.__index = Round

Round.gravity = 90
Round.first, Round.step, Round.most, Round.weak = 130, 8, 260, 105
Round.idle = 2 -- what each counted bounce adds, for the first twenty
-- The streak at which each tier of questions opens.
Round.tiers = { 0, 2, 6, 12, 20 }

-- `answers` is kit/Answers.luau, handed in so plain luau can run this file.
function Round.new(baked, answers, random)
	return setmetatable({
		baked = baked, answers = answers, random = random,
		streak = 0, count = 0, best = 0, right = 0, launch = 0, launchedAt = nil, last = nil,
	}, Round)
end

function Round.speed(streak)
	return math.min(Round.most, Round.first + Round.step * (streak - 1))
end
function Round.height(speed) return speed * speed / (2 * Round.gravity) end
function Round.flight(speed) return 2 * speed / Round.gravity end

function Round.tier(streak)
	local tier = 1
	for i, from in Round.tiers do if streak >= from then tier = i end end
	return tier
end

function Round:ask()
	local tier = self.baked.tiers[Round.tier(self.streak)]
	local index
	repeat index = tier[self.random:NextInteger(1, #tier)] until index ~= self.last
	self.last = index
	local question = self.baked.questions[index]
	-- Two answers to begin with, then the third pad lights.
	local answers, right = self.answers(question.n, if self.streak < Round.tiers[2] then 2 else 3, self.random)
	self.question, self.right_pad = question, right
	return { line = question.line, answers = answers }
end

-- pad 0 is the net between the pads. `saver` is asked only when a run would end.
-- → nil when this landing came sooner than the last launch allows.
function Round:land(pad, now, saver)
	if self.launchedAt and now - self.launchedAt < Round.flight(self.launch) * 0.6 then return nil end
	local result = { pad = pad, answer = self.right_pad }
	if not self.question then
		result.kind = "start"
	elseif pad == 0 and self.streak == 0 then
		-- Nothing at stake and no answer given: the mat just counts the bounces.
		self.count += 1
		result.kind, result.count = "count", self.count
	elseif pad == self.right_pad then
		result.kind = "right"
		self.streak += 1
		self.right += 1
		self.best = math.max(self.best, self.streak)
	elseif self.streak > 0 and saver and saver() then
		result.kind = "saved"
	else
		result.kind, result.lost = "miss", self.streak
		self.streak = 0
	end
	if (result.kind == "miss" or result.kind == "saved") and self.question then
		result.line, result.n = self.question.line, self.question.n
		result.why = self.baked.lessons[self.question.why]
	end
	if result.kind ~= "count" then self.count = 0 end
	self.launch = if result.kind == "right" then Round.speed(self.streak)
		elseif result.kind == "saved" then Round.speed(self.streak)
		elseif result.kind == "start" then Round.first
		elseif result.kind == "count" then Round.first + Round.idle * math.min(self.count, 20)
		else Round.weak
	self.launchedAt = now
	result.streak, result.launch = self.streak, self.launch
	return result
end

-- held: seat → how many are on it.
function Round.emptiest(held, courts)
	local best = 1
	for seat = 2, courts do if (held[seat] or 0) < (held[best] or 0) then best = seat end end
	return best
end

return Round
