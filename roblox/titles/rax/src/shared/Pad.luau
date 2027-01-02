-- 🎮 A pad's two sticks as rax reads them (rax/controller.mjs:150-262, rax/INPUT.md section 8), with no Roblox
-- objects, so plain `luau` can test it (tests/pad.luau).
--
--   the dead zone   a circle, with what is left of the travel scaled to the whole range (controller.mjs:181 stick)
--   the rim         a stick is full at 0.97, short of its rim (controller.mjs:163 OUTER)
--   its size        0.10 for the left stick and 0.08 for the right until the stick's rest is known (:201 FIRST)
--   the rest        a stick that has lain within 0.3 of the middle, moving less than 0.015 a frame, for 90 frames
--                   is at rest: that place is its middle, and its dead zone shrinks to 0.03 and twice its shiver,
--                   never over what it began with (:244-259 settle)
--   the look        the right stick's reach is raised to 1.6, along the way it points (:189 lookCurve)
--   turning far     hard across, past 0.92, the turn grows over a quarter of a second to twice, and falls back
--                   the moment the stick comes in (:167; rax/client.mjs:10491)
--
-- rax counts frames of a sixtieth. A screen here may draw faster, so a frame is told as how many sixtieths
-- of a second it took: at sixty a second every number is rax's own.
-- Not here: the two pads rax knows by name and gives a fixed dead zone (controller.mjs:203).
local Pad = {}

Pad.OUTER, Pad.LOOK_CURVE = 0.97, 1.6
Pad.TURN_RIM, Pad.TURN_BOOST, Pad.TURN_RAMP = 0.92, 1, 0.25
Pad.FIRST = { 0.1, 0.08 } -- left, right
Pad.REST_FRAMES, Pad.REST_REACH, Pad.REST_STEP, Pad.DEADZONE_MIN = 90, 0.3, 0.015, 0.03

-- → x, y: the stick past its dead zone, its reach 0 to 1
function Pad.stick(x, y, dead, outer)
	if x ~= x or y ~= y or math.abs(x) == math.huge or math.abs(y) == math.huge then return 0, 0 end
	dead, outer = dead or 0.16, outer or 1
	local length = math.sqrt(x * x + y * y)
	if length <= dead then return 0, 0 end
	local strength = math.min(1, (length - dead) / (math.max(dead + 0.01, outer) - dead))
	return x / length * strength, y / length * strength
end

-- → x, y: the same way, the reach raised to `power`
function Pad.curve(x, y, power)
	local length = math.sqrt(x * x + y * y)
	if length < 1e-6 then return 0, 0 end
	local k = math.min(1, length) ^ (power or Pad.LOOK_CURVE) / length
	return x * k, y * k
end

function Pad.rest() return { cx = 0, cy = 0, px = 0, py = 0, still = 0, noise = 0, known = false } end

-- One frame of a stick. `which`: 1 the left, 2 the right. `frames`: sixtieths of a second since the last.
-- → x, y with the stick's rest taken away, and its dead zone now
function Pad.settle(r, x, y, which, frames)
	frames = math.clamp(frames or 1, 0.25, 6)
	local quiet = math.sqrt(x * x + y * y) < Pad.REST_REACH and math.sqrt((x - r.px) ^ 2 + (y - r.py) ^ 2) < Pad.REST_STEP * frames
	r.still = if quiet then r.still + frames else 0
	r.px, r.py = x, y
	if r.still >= Pad.REST_FRAMES then
		if not r.known then r.cx, r.cy, r.known = x, y, true end
		local ease = 1 - 0.95 ^ frames
		r.cx, r.cy = r.cx + (x - r.cx) * ease, r.cy + (y - r.cy) * ease
		r.noise = math.max(r.noise * 0.999 ^ frames, math.sqrt((x - r.cx) ^ 2 + (y - r.cy) ^ 2))
	end
	local first = Pad.FIRST[which]
	return x - r.cx, y - r.cy, if r.known then math.min(first, Pad.DEADZONE_MIN + r.noise * 2) else first
end

-- How long the look stick has been hard across. `rim`: how far across it is, past its dead zone and before the curve.
function Pad.held(held, rim, dt)
	return if math.abs(rim) > Pad.TURN_RIM then math.min(Pad.TURN_RAMP, held + math.min(0.1, dt)) else 0
end

-- What the turn across is multiplied by, for that long held.
function Pad.boost(held)
	local ramp = math.clamp(held / Pad.TURN_RAMP, 0, 1)
	return 1 + Pad.TURN_BOOST * ramp * ramp * (3 - 2 * ramp)
end

return Pad
