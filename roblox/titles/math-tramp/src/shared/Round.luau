-- One rider's run, with no Roblox objects in it. The server owns it; the
-- client is only told the sum and the three answers.
-- The start counts bounces. A pad there sets off down its road, where each tramp
-- is one sum: right goes on to the next, wrong goes back to the start.
local Round = {}
Round.__index = Round

Round.gravity = 90
Round.first, Round.step, Round.most = 130, 6, 230
Round.idle = 2 -- what each counted bounce adds, for the first twenty

-- `kit` is { sums, answers, lessons, length }, handed in so plain luau can run this.
function Round.new(kit, random)
	return setmetatable({
		kit = kit, random = random, road = 0, n = 0,
		streak = 0, count = 0, best = 0, right = 0, launch = 0, far = 0, launchedAt = nil, last = nil,
	}, Round)
end
function Round.speed(streak) return math.min(Round.most, Round.first + Round.step * streak) end
-- Up at `speed` and down again onto something `rise` higher.
function Round.flight(speed, rise) return (speed + math.sqrt(math.max(0, speed * speed - 2 * Round.gravity * (rise or 0)))) / Round.gravity end
function Round:at() return self.road * 1000 + self.n end

function Round:ask()
	local line, n, why
	repeat line, n, why = self.kit.sums(self.road, self.n, self.random) until line ~= self.last
	self.last = line
	-- Two answers to begin with, then the third pad lights.
	local answers, right = self.kit.answers(n, if self.n <= 2 then 2 else 3, self.random)
	self.line, self.sum, self.why, self.right_pad = line, n, why, right
	return { line = line, answers = answers }
end
function Round:home() self.road, self.n, self.streak, self.right_pad = 0, 0, 0, nil end

-- A landing on tramp `id`, on a pad or (0) the net between them. `saver` is asked
-- only when a run would end.
-- → nil when this landing came sooner than the last launch allows.
function Round:land(id, pad, now, saver)
	if self.launchedAt and now - self.launchedAt < Round.flight(self.launch) * 0.6 then return nil end
	local result, from, road, n = {}, self:at(), id // 1000, id % 1000
	if id == 0 then
		if from ~= 0 then result.lost = self.streak; self:home() end
		if pad == 0 then
			self.count += 1
			result.kind, result.count = "count", self.count
		else
			result.kind, self.road, self.n = "go", pad, 1
			result.ask = self:ask()
		end
	elseif from == 0 and n == 1 then
		-- Wandered over without the pad: welcome all the same.
		result.kind, self.road, self.n = "go", road, 1
		result.ask = self:ask()
	elseif id ~= from then
		result.kind = "stray" -- not the one they were sent to: on to that one
	elseif pad == 0 then
		result.kind = "again" -- no answer given, the same sum
	elseif pad == self.right_pad then
		self.streak += 1
		self.right += 1
		self.best = math.max(self.best, self.streak)
		if n == self.kit.length then
			result.kind, self.road, self.n, self.right_pad = "finish", 0, 0, nil
		else
			result.kind, self.n = "right", n + 1
			result.ask = self:ask()
		end
	else
		result.line, result.n, result.why = self.line, self.sum, self.kit.lessons[self.why]
		if self.streak > 0 and saver and saver() then
			result.kind, result.ask = "saved", self:ask()
		else
			result.kind, result.lost = "miss", self.streak
			self:home()
		end
	end
	if result.kind ~= "count" then self.count = 0 end
	return self:send(result, now, math.abs(self.n - n) + (if self.road ~= road and self.road ~= 0 and road ~= 0 then 30 else 0))
end
-- Over the edge.
function Round:fall(now, saver)
	local result = {}
	if self.streak > 0 and saver and saver() then
		result.kind = "saved"
	else
		result.kind, result.lost = "fell", self.streak
		self:home()
	end
	self.count = 0
	self:send(result, now, 0)
	self.launchedAt = nil
	return result
end
function Round:send(result, now, far)
	-- A long way home is a high way home.
	self.launch = if result.kind == "count" then Round.first + Round.idle * math.min(self.count, 20)
		elseif far > 1 then math.min(Round.most, Round.first + 6 * far) else Round.speed(self.streak)
	self.launchedAt, self.far = now, far
	result.streak, result.launch, result.at = self.streak, self.launch, self:at()
	return result
end
return Round
