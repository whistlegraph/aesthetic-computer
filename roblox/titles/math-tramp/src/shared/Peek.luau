-- How far the camera has swung down from overhead to the rider's face: 0…1 from
-- the upward speed alone, so it can never be late for the landing.
local Peek = {}
Peek.gravity, Peek.least, Peek.longest = 90, 78, 0.6 -- a hop slower than `least` stays overhead
function Peek.window(launch)
	return if launch < Peek.least then 0 else math.min(Peek.longest, launch / Peek.gravity * 0.45)
end
function Peek.weight(rise, launch)
	local window = Peek.window(launch)
	if window == 0 then return 0 end
	-- Full for the middle quarter, so there is a moment to see the face.
	local w = math.clamp((1 - math.abs(rise) / Peek.gravity / window) * 1.35, 0, 1)
	return w * w * (3 - 2 * w)
end
-- Overhead, the camera keeps back while there is a choice to make and closes on
-- the body for the hit. → how far above it, and 0…1 for how tightly it follows.
Peek.wide, Peek.close, Peek.deciding = 42, 17, 48
function Peek.over(height)
	local s = math.clamp(height / Peek.deciding, 0, 1)
	s = s * s * (3 - 2 * s)
	return Peek.close + (Peek.wide - Peek.close) * s, 1 - s
end
return Peek
