-- A sum from a floor's own table, further along it the higher up the floor.
-- → line, what it comes to, which lesson explains it, and the table
local Sums = {}
function Sums.make(floor, step, random)
	local from = 1 + (step - 1) * 7 // 5
	local by = random:NextInteger(from, math.min(12, from + 4))
	local line = if random:NextInteger(1, 3) == 1 then `{by}×{floor}` else `{floor}×{by}`
	return line, floor * by, "times", floor
end
return Sums
