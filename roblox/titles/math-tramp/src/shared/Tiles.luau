-- The picture on the mat, in big square pixels: rax's tramp ink. A landing stamps
-- a star and sends a coloured ring out across the cloth. No Roblox objects.
local Court = require(script.Parent.Court)
local Tiles = { size = 2.25, rate = 1 / 15, speed = 30, life = 1.3 }

-- Every pixel that shows, from the middle of the court. `pad` is the pad it is on.
function Tiles.plan(id)
	local out, half = {}, math.floor(Court.netRadius / Tiles.size)
	local corner = Tiles.size * math.sqrt(0.5)
	for j = -half, half do for i = -half, half do
		local x, z, pad, clear = i * Tiles.size, j * Tiles.size, nil, true
		for n = 1, Court.pads(id) do
			local p, wide = Court.pad(id, n) - Court.centre(id), Court.padRadius(id)
			local far = math.sqrt((x - p.X) ^ 2 + (z - p.Z) ^ 2)
			-- Whole pixels inside a pad only: its true edge is what a landing is judged by.
			if far + corner <= wide then pad = n elseif far < wide - corner then clear = false end
			if not pad and far < wide then clear = clear and far + corner > wide end
		end
		if (pad or clear) and math.sqrt(x * x + z * z) + corner <= Court.netRadius then
			table.insert(out, { x = x, z = z, i = i, j = j, pad = pad })
		end
	end end
	return out
end

-- → which ink a pixel is: 0 dark, 1 less dark, 2…4 a ring's colours, 5 the star.
function Tiles.ink(tile, now, rings)
	for _, ring in rings do
		local age = now - ring.at
		if age >= 0 and age < Tiles.life then
			local dx, dz = tile.x - ring.x, tile.z - ring.z
			local far = math.sqrt(dx * dx + dz * dz)
			if age < 0.25 and (math.abs(dx) < Tiles.size / 2 or math.abs(dz) < Tiles.size / 2) and far < 9 then return 5 end
			local front = age * Tiles.speed
			if math.abs(far - front) < Tiles.size * 0.75 then return 2 + (tile.i + tile.j) % 3 end
			if math.abs(far - front + 7) < Tiles.size * 0.5 then return 2 + (tile.i - tile.j) % 3 end
		end
	end
	-- At rest: a check, with a slow wave of it breathing out from the middle.
	local wave = math.sqrt(tile.x ^ 2 + tile.z ^ 2) / 6 - now * 0.5
	return if (tile.i + tile.j) % 2 == 0 and math.sin(wave * 2 * math.pi) > -0.2 then 1 else 0
end
return Tiles
