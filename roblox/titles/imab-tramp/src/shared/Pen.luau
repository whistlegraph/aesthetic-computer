-- How rax's pen moves, with no Roblox objects in it: a stroke drawn over its
-- syllable, quick at first and easing to its end, and wings that bend at the body.
local Pen = {}

-- → the stroke's pieces after `t` seconds, { x, y, x, y } each, and whether it is done.
function Pen.trace(stroke, t)
	local phase = math.clamp(t / stroke.seconds, 0, 1)
	local p, long = stroke.points, 0
	for i = 2, #p do long += math.sqrt((p[i][1] - p[i - 1][1]) ^ 2 + (p[i][2] - p[i - 1][2]) ^ 2) end
	local left, out = long * (1 - (1 - phase) ^ 2), {}
	for i = 2, #p do
		local a, b = p[i - 1], p[i]
		local far = math.sqrt((b[1] - a[1]) ^ 2 + (b[2] - a[2]) ^ 2)
		if phase < 1 and left <= 0 then break end
		local f = if phase == 1 then 1 else math.min(1, left / far)
		out[i - 1] = { a[1], a[2], a[1] + (b[1] - a[1]) * f, a[2] + (b[2] - a[2]) * f }
		left -= far
	end
	return out, phase == 1
end
-- A point with the wings up by `flap`, 0…1. → x, y, and how far it comes forward
function Pen.bend(side, x, y, flap)
	if side == 0 then return x, y, 0 end
	local t = math.clamp((0.247 - y) / 0.406, 0, 1)
	local hinge = if side < 0 then (-18 - 31 * t) / 340 else (23 - 10 * t) / 340
	local a, d = flap * 1.12, x - hinge
	return x - d * (1 - math.cos(a)), y, math.abs(d) * math.sin(a)
end
function Pen.flap(t) return (0.47 - 0.43 * math.cos(t * 9.5)) * math.clamp(t / 0.6, 0, 1) end
return Pen
