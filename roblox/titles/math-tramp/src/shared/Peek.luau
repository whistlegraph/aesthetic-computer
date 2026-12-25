-- The camera stays overhead. It keeps back while there is a choice to make and
-- closes on the body for the hit. → how far above it, and 0…1 for how tightly it follows.
local Peek = { wide = 46, close = 17, deciding = 48 }
function Peek.over(height)
	local s = math.clamp(height / Peek.deciding, 0, 1)
	s = s * s * (3 - 2 * s)
	return Peek.close + (Peek.wide - Peek.close) * s, 1 - s
end
return Peek
