--!native
-- 🌊 The wave's own rules, for whatever on this screen needs them (rax/bowl-ship.mjs, bowl-wash.mjs).
-- The water's picture is client/Sea.luau's; these are the same heights and clocks, for the burning oil,
-- the mist, the fish, the bubbles, wading and the iris. Lengths are rax's metres, the court's top at 0.
-- Nothing here draws.
local Shared = game:GetService("ReplicatedStorage"):WaitForChild("Rax")
local Tide, Stones = require(Shared:WaitForChild("Tide")), require(Shared:WaitForChild("Stones"))
local smooth = Tide.smooth

local Wash = {
	OUTER = 16.4, INNER = 14, WALK_Y = 4.1, -- bowl-walk.mjs WALK: the walk's outer edge, the roof's, and the lip's height
	CORE = 3.6, DRAIN_RADIUS = 3.67, -- trampoline.mjs BOWL_TRAMPOLINE.half, and half its ring (0.14) more (bowl-ship.mjs:102)
	STEP = -math.pi * (3 - math.sqrt(5)), -- bowl-ship.mjs:36 bearingStep: each wave's bearing from the last
}

-- A wave's bearing on this room's axes. rax's wave comes from (sin a, cos a) on its own x and z (bowl-ship.mjs:27
-- incoming, :228), and its z is this room's -Z: so here the bearing is the half turn less rax's, and a place's way
-- `along` it, X sin + Z cos, is the same metres as in rax. (It was rax's own bearing on this room's axes, and every
-- wave came in from across the bowl's x axis from where rax has it.)
function Wash.angle(cycle) return math.pi - cycle * Wash.STEP end
-- The marble under a place (as client/Sea.luau has it: the bank, the coping and the walk).
function Wash.bed(r) return if r < Wash.INNER then Stones.height(math.min(r, 13.6)) else Wash.WALK_Y end

-- bowl-ship.mjs:225 arrival: when the sheet's edge reaches a place `along` the wave's bearing.
function Wash.arrival(along) return 4.55 + (Wash.OUTER - along) / 6.1 end
-- bowl-ship.mjs:46, 227-231: every fourth wave burns, and its oil rides only the lip.
function Wash.oilWave(cycle) return cycle % 4 == 2 end
function Wash.oilFront(t) return Wash.OUTER - (t - 4.97) * 6.1 end
function Wash.oilContact(cycle, age, x, z)
	if age < 4.7 or age > 10.7 or not Wash.oilWave(cycle) or x * x + z * z > Wash.OUTER * Wash.OUTER then return false end
	local angle = Wash.angle(cycle)
	return math.abs(x * math.sin(angle) + z * math.cos(angle) - Wash.oilFront(age)) < 0.85
end

-- bowl-ship.mjs:103 matOpening: the iris over the mat, 1 open. It shuts as the sheet reaches the middle
-- and opens in 1.25 s from the drain's bell.
function Wash.matOpening(age)
	return if age < Tide.DRAIN then smooth((Wash.arrival(0) - age) / 0.65) else smooth((age - Tide.DRAIN) / 1.25)
end
-- bowl-wash.mjs:31 secondsLeft, bowl-ship.mjs:40 poolBeat, :33 matCountdown.
function Wash.secondsLeft(age) return math.max(0, math.ceil(Tide.DRAIN - math.max(Tide.FULL, age))) end
function Wash.poolBeat(age)
	if age < Tide.FULL or age >= Tide.DRAIN then return nil end
	local left = Tide.DRAIN - age
	return math.ceil(left), math.ceil(left) - left
end
function Wash.matCountdown(age) return Tide.DRAIN - age + (if age < Tide.DRAIN then 0 else Tide.PERIOD) end

-- bowl-ship.mjs:114-127 head, drainShare, drainSurface: the pool's top at a distance from the middle.
local function head(level, flow) return math.min(0.32, level * 0.16) * flow * flow end
function Wash.drainSurface(age, r)
	local level = Tide.level(age)
	if age <= Tide.DRAIN then return level end
	local pool = level - head(level, Tide.drain(age)) / (1 + r * r / (Wash.CORE * Wash.CORE))
	return pool * (1 - Wash.matOpening(age) * (1 - smooth((r - Wash.DRAIN_RADIUS) / 2.15)))
end
-- bowl-ship.mjs:207 bowlSurface: the pool's top over a place, or nil where it holds none.
function Wash.pool(age, x, z)
	local level = Tide.level(age)
	if level <= 0 then return nil end
	local r = math.sqrt(x * x + z * z)
	-- (washRadius, bowl-ship.mjs:99)
	if r >= Wash.INNER or r >= Wash.OUTER * math.clamp((Tide.END - age) / 8, 0, 1) ^ 0.78 then return nil end
	local y = Wash.drainSurface(age, r)
	return if y > Wash.bed(r) then y else nil
end

-- bowl-ship.mjs:232 frontHeight, :247 deckWaterLevel: the water's top at a place, the sheet that runs in
-- before the pool and the pool after it. → top (nil where dry), the bed
-- (client/Sea.luau draws the same water, but for the funnel over the opened mat, which it leaves level.)
function Wash.surface(cycle, age, x, z)
	local r = math.sqrt(x * x + z * z)
	local bed = Wash.bed(r)
	if age < 4 or age >= 13 then return Wash.pool(age, x, z), bed end
	if r >= Wash.OUTER then return nil, bed end
	local angle = Wash.angle(cycle)
	local top = Wash.front(age, x * math.sin(angle) + z * math.cos(angle), bed, Tide.level(age))
	return if top > bed then top else nil, bed
end
-- (frontHeight itself: the sheet's top `along` the bearing at wave age t, over a bed, with a pool at `fill`.)
function Wash.front(t, along, bed, fill)
	local a = t - Wash.arrival(along)
	local wet = smooth(a / 0.48)
	local crest = 0.83 * math.exp(-((a - 0.42) ^ 2) / 0.13)
	local spill = 3.1 * math.exp(-((t - 5.55) ^ 2) / 1.7) * math.max(0, along / Wash.OUTER) ^ 3
	local film = (bed + 0.34 / (1 + bed)) * (1 - smooth((t - 10) / 3))
	return wet * (math.max(fill, film) + crest + spill) + (1 - wet) * (bed - 0.075)
end

-- bowl-ship.mjs:272 drainCurrent: the water's own way as the bowl empties, m/s → x, z (nil where still).
function Wash.current(age, x, z)
	local flow = Tide.drain(age)
	if flow <= 0 or not Wash.pool(age, x, z) then return nil end
	local r = math.sqrt(x * x + z * z)
	local pull = flow * (20 / (Tide.END - Tide.DRAIN)) * (0.28 + 1.25 / (1 + 0.48 * r * r)) / math.max(0.44, r)
	local turn = math.sqrt(2 * 9.81 * head(Tide.level(age), flow)) * Wash.CORE / (Wash.CORE * Wash.CORE + r * r)
	return -pull * x - turn * z, -pull * z + turn * x
end

-- world.mjs:730 wadeWeight: how much of a swimmer's pace water this deep over the feet makes of a walk.
function Wash.wade(depth)
	local t = math.clamp(depth / Tide.SWIM, 0, 1)
	return t * (2 - t)
end

return Wash
