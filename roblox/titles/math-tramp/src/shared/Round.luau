-- One rider's run, with no Roblox objects in it. The server owns it; the
-- client is only told the equation and the three answers.
local Round = {}
Round.__index = Round

Round.gravity = 90
Round.first, Round.step, Round.most, Round.weak = 130, 8, 260, 105
Round.pads = 3
-- The streak at which each tier of questions opens.
Round.tiers = { 0, 4, 10, 18 }

function Round.new(baked, random)
	return setmetatable({
		baked = baked, random = random,
		streak = 0, best = 0, right = 0, launch = 0, launchedAt = nil, last = nil,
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

-- Three different positive answers. The wrong ones are the slips people make:
-- one or two off, ten off, or the digits turned round.
function Round:answers(n)
	local near = { n + 1, n - 1, n + 2, n - 2, n + 10, n - 10 }
	if n > 11 then table.insert(near, (n % 10) * 10 + n // 10) end
	local wrong, seen = {}, { [n] = true }
	while #wrong < Round.pads - 1 do
		local pick = table.remove(near, self.random:NextInteger(1, #near))
		if pick > 0 and not seen[pick] then
			seen[pick] = true
			table.insert(wrong, pick)
		end
	end
	local right = self.random:NextInteger(1, Round.pads)
	table.insert(wrong, right, n)
	return wrong, right
end

function Round:ask()
	local tier = self.baked.tiers[Round.tier(self.streak)]
	local index
	repeat index = tier[self.random:NextInteger(1, #tier)] until index ~= self.last
	self.last = index
	local question = self.baked.questions[index]
	local answers, right = self:answers(question.n)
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
	self.launch = if result.kind == "right" then Round.speed(self.streak)
		elseif result.kind == "saved" then Round.speed(self.streak)
		elseif result.kind == "start" then Round.first
		else Round.weak
	self.launchedAt = now
	result.streak, result.launch = self.streak, self.launch
	return result
end

return Round
