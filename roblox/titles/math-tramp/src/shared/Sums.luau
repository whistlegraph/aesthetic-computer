-- A sum for a road (+ − × ÷), harder the further along it is.
-- → line, what it comes to, and which lesson explains it
local Sums = {}
function Sums.make(road, n, random)
	local function pick(a, b) return random:NextInteger(a, math.max(a, b)) end
	if road == 1 then
		local top = math.min(3 + n * 2, 60)
		local a, b = pick(1 + n // 3, top), pick(1, top)
		return `{a}+{b}`, a + b, "sum"
	elseif road == 2 then
		local top = math.min(4 + n * 2, 60)
		local left, off = pick(1, top), pick(1, math.min(top, 30))
		return `{left + off}−{off}`, left, "minus"
	end
	-- Past the tables a square, or a root, turns up now and then.
	local far, table_ = n > 8 and pick(1, 4) == 1, math.min(3 + n // 3, 12)
	local a, b = pick(2, table_), pick(if n > 12 then 3 else 1, math.min(4 + n // 2, 12))
	if road == 3 then
		if far then return `{b}²`, b * b, "square" end
		return `{a}×{b}`, a * b, "times"
	end
	if far then return `√{b * b}`, b, "root" end
	return `{a * b}÷{a}`, b, "div"
end
return Sums
