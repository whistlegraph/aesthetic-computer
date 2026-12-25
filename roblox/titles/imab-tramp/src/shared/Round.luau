-- One climber's run, with no Roblox objects in it. The server owns it. Landing on
-- tramp n sings syllable n, draws stroke n and sends you on to n + 1.
-- The client plays the note numbered `count` for every kind but `again` and `stray`.
local Round = {}
Round.__index = Round

Round.gravity = 90
Round.first, Round.climb, Round.high = 60, 85, 130 -- launches: at the start, going up, and at the top
Round.back, Round.bows = 3, 2 -- tramps lost in a fall; bounces at the top before going home

-- `kit` is { sums, length }: sums(n) is the syllable of tramp n.
function Round.new(kit)
	return setmetatable({ kit = kit, n = 0, count = 0, drawn = 0, bow = 0, streak = 0, best = 0, right = 0, launch = 0, far = 0 }, Round)
end
function Round.flight(speed, rise) return (speed + math.sqrt(math.max(0, speed * speed - 2 * Round.gravity * (rise or 0)))) / Round.gravity end
-- `n` is the tramp we are bound for; `drawn` is how many strokes are in the sky.
function Round:at() return self.n end
function Round:home() self.n, self.streak, self.drawn, self.bow, self.count = 0, 0, 0, 0, 0 end

-- A landing on tramp `id`; the start has a pad (1) that sets off, and a net (0).
-- → nil when this landing came sooner than the last launch allows.
function Round:land(id, pad, now)
	if self.launchedAt and now - self.launchedAt < Round.flight(self.launch) * 0.6 then return nil end
	local result, from = {}, self.n
	if from == 0 and id == 0 and pad == 0 then
		self.count += 1
		result.kind, result.count = "again", self.count
	elseif from == 0 and id <= 1 then
		-- A new climb, a clear sky.
		result.kind, result.ask, self.n, self.drawn = "stray", { line = "Fly!", answers = {} }, 1, 0
	elseif id ~= from then
		result.kind = "stray" -- short of it: on to the one they were sent to
	elseif self.bow == 0 then
		self.streak += 1
		self.right += 1
		self.best = math.max(self.best, self.streak)
		self.drawn = math.max(self.drawn, id)
		result.kind, result.count, result.sang = "right", id, id
		result.ask = { line = self.kit.sums(id), answers = {} }
		if id == self.kit.length then self.bow = 1 else self.n = id + 1 end
	elseif self.bow < Round.bows then
		self.bow += 1
		result.kind, result.ask = "again", { line = "You're a butterfly!", answers = {} }
	else
		result.kind, result.drop, self.n, self.bow = "finish", true, 0, 0
	end
	return self:send(result, now, id)
end
-- Over the edge: back a little, or with a saver only to the last tramp.
-- The strokes stay. At the top there is nothing left to climb: home.
function Round:fall(now, saver)
	local result = { kind = "fell", drop = true }
	if self.bow > 0 then
		self.n, self.bow = 0, 0
	elseif self.n > 0 then
		local saved = saver and saver()
		self.n = math.max(1, self.n - (if saved then 1 else Round.back))
		if not saved then result.lost, self.streak = self.streak, 0 end
	end
	return self:send(result, now, self.n)
end
function Round:send(result, now, id)
	if self.n > 0 then self.count = 0 end
	self.launch = if self.bow > 0 then Round.high elseif self.n == 0 then Round.first else Round.climb
	-- Dropped, they come up again by themselves, sooner than any flight.
	self.launchedAt, self.far = if result.drop then nil else now, math.abs(self.n - id)
	result.streak, result.launch, result.at, result.drawn = self.streak, self.launch, self.n, self.drawn
	return result
end
return Round
