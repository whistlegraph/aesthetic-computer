-- rax's twenty stones as places for trampolines, with no Roblox objects in it.
-- Tramp 0 is the start: one more step of the same spiral, before the first stone.
return function(stones)
	-- Fourteen studs to rax's metre makes its stones the size of the kit's mats.
	local Spiral = { scale = 14, top = 10, net = 27, length = #stones }
	local turn = stones[2].angle - stones[1].angle

	function Spiral.at(id)
		local s = stones[math.max(1, id)]
		local angle, out = if id == 0 then s.angle - turn else s.angle, s.track * Spiral.scale
		return math.sin(angle) * out, Spiral.top + (if id == 0 then 0 else s.y * Spiral.scale), math.cos(angle) * out
	end
	-- The tramp under a point, nearest in height to y, or nil.
	function Spiral.find(x, z, y)
		local best, near = nil, math.huge
		for id = 0, Spiral.length do
			local a, b, c = Spiral.at(id)
			if (x - a) ^ 2 + (z - c) ^ 2 <= Spiral.net ^ 2 and math.abs(y - b) < near then best, near = id, math.abs(y - b) end
		end
		return best
	end
	-- How much of the way a launch throws you. All of it low down; higher up, where
	-- rax's stones shrink and sway, you steer the rest yourself.
	function Spiral.carry(id) return if id == 0 then 1 else 1 - 0.6 * stones[id].heat end
	return Spiral
end
