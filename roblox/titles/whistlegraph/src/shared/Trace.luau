-- A line to walk, with no Roblox objects in it. Points are { x, y }, and `d` is
-- how far along the line each of them is.
local Trace = {}

function Trace.measure(points)
	local d = { 0 }
	for i = 2, #points do
		d[i] = d[i - 1] + math.sqrt((points[i][1] - points[i - 1][1]) ^ 2 + (points[i][2] - points[i - 1][2]) ^ 2)
	end
	return d
end

-- Feet at x, y with the pen at `s`. The pen follows them along the line: never back,
-- no further than `ahead` in one step, and only while they are within `reach` of it.
-- → the new s, and how far the feet are from the line
function Trace.follow(points, d, s, x, y, reach, ahead)
	local best, off = s, math.huge
	local to = math.min(d[#d], s + ahead)
	for i = 2, #points do
		local from, till, span = math.max(s, d[i - 1]), math.min(to, d[i]), d[i] - d[i - 1]
		if from <= till and span > 0 then
			local a, b = points[i - 1], points[i]
			local ux, uy = (b[1] - a[1]) / span, (b[2] - a[2]) / span
			local along = math.clamp((x - a[1]) * ux + (y - a[2]) * uy, from - d[i - 1], till - d[i - 1])
			local far = math.sqrt((x - a[1] - ux * along) ^ 2 + (y - a[2] - uy * along) ^ 2)
			if far < off then best, off = d[i - 1] + along, far end
		end
	end
	if off > reach then return s, off end
	return best, off
end

-- The line as far as `s`. → its pieces, { x, y, x, y } each
function Trace.inked(points, d, s)
	local out = {}
	for i = 2, #points do
		if d[i - 1] >= s then break end
		local a, b, span = points[i - 1], points[i], d[i] - d[i - 1]
		local f = if span > 0 then math.min(1, (s - d[i - 1]) / span) else 1
		table.insert(out, { a[1], a[2], a[1] + (b[1] - a[1]) * f, a[2] + (b[2] - a[2]) * f })
	end
	return out
end

return Trace
