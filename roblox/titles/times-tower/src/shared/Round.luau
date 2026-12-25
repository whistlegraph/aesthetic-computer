-- One climber's run, with no Roblox objects in it. The server owns it; the client
-- is only told the sum and the answers. The start counts bounces. After that each
-- tramp is one sum: right goes up one, wrong drops to the bottom of the floor.
local Round = {}
Round.__index = Round

Round.gravity = 90
-- Never so high that a rider meets the floor above.
Round.first, Round.step, Round.most, Round.idle = 130, 1, 145, 1

-- `kit` is { sums, answers, lessons, length, each }, handed in so plain luau can run this.
function Round.new(kit, random)
	return setmetatable({ kit = kit, random = random, n = 0, streak = 0, count = 0, best = 0, right = 0, launch = 0, far = 0 }, Round)
end
function Round.speed(streak) return math.min(Round.most, Round.first + Round.step * streak) end
function Round.flight(speed, rise) return (speed + math.sqrt(math.max(0, speed * speed - 2 * Round.gravity * (rise or 0)))) / Round.gravity end
function Round:at() return self.n end
function Round:home() self.n, self.streak, self.right_pad, self.free = 0, 0, nil, false end

function Round:ask()
	local floor, step = (self.n - 1) // self.kit.each + 1, (self.n - 1) % self.kit.each + 1
	local line, n, why, by
	repeat line, n, why, by = self.kit.sums(floor, step, self.random) until line ~= self.last
	self.last = line
	local answers, right = self.kit.answers(n, if self.n <= 2 then 2 else 3, self.random, by)
	self.line, self.sum, self.why, self.right_pad = line, n, why, right
	return { line = line, answers = answers }
end
-- To the bottom of the floor, with a new sum, unless a saver holds the place.
function Round:drop(result, kind, saver)
	if self.streak > 0 and saver and saver() then
		result.kind = "saved"
	else
		result.kind, result.lost, self.streak = kind, self.streak, 0
		if self.n > 0 then self.n = (self.n - 1) // self.kit.each * self.kit.each + 1 end
		-- They come up fast, with a sum they have not read: the next landing is free.
		result.drop, self.free = true, self.n > 0
	end
	if self.n > 0 then result.ask = self:ask() end
end

-- A landing on tramp `id`, on a pad or (0) the net between them.
-- → nil when this landing came sooner than the last launch allows.
function Round:land(id, pad, now, saver)
	if self.launchedAt and now - self.launchedAt < Round.flight(self.launch) * 0.6 then return nil end
	local result, from, free = {}, self.n, self.free
	self.free = false
	if id == 0 and from == 0 and pad == 0 then
		self.count += 1
		result.kind, result.count = "count", self.count
	elseif from == 0 and id <= 1 then
		result.kind, self.n = "go", 1
		result.ask = self:ask()
	elseif id ~= from then
		result.kind = "stray" -- not the one they were sent to: on to that one
	elseif pad == 0 or free then
		result.kind = "again" -- no answer given, the same sum
	elseif pad == self.right_pad then
		self.streak += 1
		self.right += 1
		self.best = math.max(self.best, self.streak)
		if from == self.kit.length then
			result.kind, result.drop, self.n, self.right_pad = "finish", true, 0, nil
		else
			result.kind, self.n = "right", from + 1
			result.ask = self:ask()
		end
	else
		result.line, result.n, result.why = self.line, self.sum, self.kit.lessons[self.why]
		self:drop(result, "miss", saver)
	end
	return self:send(result, now, id)
end
-- Over the edge.
function Round:fall(now, saver)
	local result = {}
	self:drop(result, "fell", saver)
	self:send(result, now, self.n)
	self.launchedAt = nil
	return result
end
function Round:send(result, now, id)
	if result.kind ~= "count" then self.count = 0 end
	self.launch = if result.kind == "count" then Round.first + Round.idle * math.min(self.count, 10) else Round.speed(self.streak)
	-- Dropped, they come up again by themselves, sooner than any flight.
	self.launchedAt, self.far = if result.drop then nil else now, math.abs(self.n - id)
	result.streak, result.launch, result.at = self.streak, self.launch, self.n
	return result
end
return Round
