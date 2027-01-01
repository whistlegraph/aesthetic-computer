-- The obby's clock and its pads' places (rax/obby.mjs), as pure numbers for the room and for every screen.
-- A run is known by the server's clock at the press. A tick is a sixtieth of a second since then, and it
-- need not be whole. Lengths are rax's metres and places rax's own (its z is Roblox's -z).
--
--   the press    the stone goes in over 9 ticks (obby.mjs:139, 163)
--   the rise     24 ticks on, the pads come up one by one, each taking 24 ticks, a triplet of rax's 120 to
--                the minute apart and on the wall clock's own triplets (obby.mjs:142, 325): 10 ticks
--   the wait     with nobody on a pad for 30 s the course folds, the first pad last (obby.mjs:146, 150)
--   the fold     6 ticks between pads, 24 ticks each, and the stone comes back out (obby.mjs:149, 178)
--   the summit   the first landing on the last pad wins, and the course folds 2.4 s on (obby.mjs:354, world.mjs:45)
--   the sway     a pad slides in and out along its bearing, farther and quicker the higher it is (obby.mjs:70, 110)
--   the pool     the bottom five pads ride up on a full pool, less the higher they are (obby.mjs:100)
--
-- Not here: a pad's spring and tilt under a landing (rax/obby-spring.mjs).
local Course = require(script.Parent.ObbyCourse)
local Tide = require(script.Parent.Tide)
local Run = {}

Run.HZ, Run.COUNT = 60, #Course.stones
local PRESS, TRAVEL, RETREAT = 9, 24, 6 -- (obby.mjs:139)
local RISE_MS = 60000 / 120 / 3 -- (obby.mjs:142; object-language.mjs:933 BPM)
local STAGGER = math.round(Run.HZ * RISE_MS / 1000) -- (obby.mjs:143)
local STEP, FLOATING = 1.36, 5 -- (obby.mjs:24, 100)
Run.TRAVEL = TRAVEL
Run.IDLE = 30 -- (obby.mjs:146)
Run.CELEBRATION = math.round(2.4 * Run.HZ) -- (world.mjs:45 SCHEME_CELEBRATION)
Run.FOLD = PRESS + TRAVEL + (Run.COUNT - 1) * RETREAT -- (obby.mjs:149)
Run.LIFETIME = Run.IDLE * Run.HZ + Run.FOLD -- (obby.mjs:150)
Run.COURT, Run.BODY, Run.TOOTH = 10.3, 0.4, 0.245 -- (skate-bowl.mjs BOWL_COURT; world.mjs:509 playerRadius; obby.mjs:256)

local function clamp(t) return math.clamp(t, 0, 1) end
local function ease(t) return t * t * (3 - 2 * t) end
Run.ease = function(t) return ease(clamp(t)) end

-- How many ticks the first pad waits for the wall clock's next triplet (obby.mjs:325-329). `start`: the server's clock at the press, in seconds.
function Run.delay(start)
	local earliest = start * 1000 + 1000 * (PRESS + TRAVEL) / Run.HZ
	local riseAt = math.round(math.ceil(earliest / RISE_MS) * RISE_MS)
	return math.round((riseAt - earliest) * Run.HZ / 1000)
end

-- The tick pad `i` (from 1) is up at, and the tick it stops holding a climber (obby.mjs:145, 178).
function Run.riseTick(delay, i) return PRESS + TRAVEL + delay + (i - 1) * STAGGER end
function Run.foldAt(till, i) return till - PRESS - TRAVEL - (i - 1) * RETREAT end

-- How far up pad `i` is, 0 to 1 (obby.mjs:173 stoneRise).
function Run.rise(tick, till, delay, i)
	return ease(clamp((math.min(tick - Run.riseTick(delay, i), Run.foldAt(till, i) - tick) + TRAVEL) / TRAVEL))
end

-- How many pads can be stood on, from the first (obby.mjs:169, 186 settledStones).
function Run.settled(tick, till, delay)
	local phase = math.min((tick - PRESS - TRAVEL - delay) / STAGGER, (till - tick - PRESS - TRAVEL) / RETREAT)
	return math.clamp(1 + math.floor(phase), 0, Run.COUNT)
end

-- How far in the stone is, 0 to 1 (obby.mjs:163 buttonDepth).
function Run.depth(tick, till) return ease(clamp(math.min(tick, till - tick) / PRESS)) end

-- How deep the pool is now (obby.mjs:99 obbyWater; shared/Tide.luau).
function Run.water()
	local _, age = Tide.now()
	return Tide.level(age)
end

-- Where pad `i` is at a tick: → x, y, z and how far along its bearing it has slid (obby.mjs:108 stoneAt).
function Run.pose(i, tick, water)
	local stone = Course.stones[i]
	local shift = stone.sway * math.sin(tick * stone.speed + i * 1.81)
	local lift = if i <= FLOATING then math.max(0, (water or 0) + 0.59 - STEP) else 0
	return stone.x + stone.nx * shift, stone.y + lift * math.max(0, 1 - (i - 1) / FLOATING), stone.z + stone.nz * shift, shift
end

-- How far up the pool's teeth are, 0 to 1: with the first pad, down under a full pool, and away at a summit (obby.mjs:181 spikeRise).
function Run.teeth(tick, till, delay, summitAt, water)
	local dry = 1 - ease(clamp((water or 0) / 0.55))
	return dry * (if summitAt then ease(clamp(1 - (tick - summitAt) / TRAVEL)) else Run.rise(tick, till, delay, 1))
end

-- Whether a point is on a pad, by its own outline: `x`, `z` from the pad's middle (obby-shapes.mjs:105 insideOutline).
function Run.inside(outline, x, z)
	local n = #outline
	local ax, az = outline[n - 1], outline[n]
	for j = 1, n, 2 do
		local bx, bz = outline[j], outline[j + 1]
		if ax * z - az * x >= -1e-8 and x * bz - z * bx >= -1e-8 and (bx - ax) * (z - az) - (bz - az) * (x - ax) >= -1e-8 then return true end
		ax, az = bx, bz
	end
	return false
end

-- How firmly a foot is on a pad: 1 at its middle, 0.28 at its very edge, by the way to the rim through the
-- foot (obby.mjs:232 padStrength). `x`, `z`: the foot from the pad's middle.
function Run.strength(i, x, z)
	local outline = Course.stones[i].outline
	local n = #outline
	local ax, az = outline[n - 1], outline[n]
	for j = 1, n, 2 do
		local bx, bz = outline[j], outline[j + 1]
		local a, b = ax * z - az * x, x * bz - z * bx
		if a >= -1e-8 and b >= -1e-8 then
			local t = clamp((a + b) / (ax * bz - az * bx))
			return math.round(100 - 72 * t * t * (3 - 2 * t)) / 100
		end
		ax, az = bx, bz
	end
	return 0.28
end

-- How hard a landing is, from the speed it fell at, in metres a second (obby.mjs:226 padImpact).
function Run.impact(vy) return math.round(100 * clamp(-vy / 14)) / 100 end

-- The seconds left before an idle course folds, or nil while it is not to be shown: after a summit, with a
-- foot on a pad, or with a climber in the air and more than 29 s to go (obby.mjs:156 obbyResetSeconds).
function Run.reset(tick, till, summitAt, standing, climbing)
	if summitAt or standing or tick >= till then return nil end
	local left = till - Run.FOLD - tick
	if climbing and left > (Run.IDLE - 1) * Run.HZ then return nil end
	return math.min(Run.IDLE, math.max(0, math.ceil(left / Run.HZ)))
end

return Run
