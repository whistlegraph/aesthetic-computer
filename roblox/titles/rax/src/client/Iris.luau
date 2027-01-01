-- 🕰️ The iris over the court's mat, its clock, and the ring that counts to the drain (rax/bowl-wash.mjs,
-- bowl-ship.mjs), on the room's own clock (shared/Tide.luau):
--   the ring    199 segments just outside the drain's slots, one a second, lit for the seconds left to
--               the next drain's bell: aqua, the last of them white, and all amber for the last five
--               (bowl-wash.mjs:261 trampRing, bowl-ship.mjs:33 matCountdown). It is always there.
--   the iris    twelve-a-side shutter blades, 48 spokes of four rings, that close over the mat in 0.65 s
--               as the wave's sheet reaches the middle, 7.24 s in, and draw back into the rim in 1.25 s
--               from the bell, an edge of the wave's ink round the opening (:286 poolCover; :103 matOpening).
--   the clock   on the shut iris: two seven-segment digits and thirty sectors for the seconds of full
--               depth left, amber for the last five, each second flashing in four steps, and a speaker's
--               grille under the digits that lights with them (:120-148 paintPoolClock, :93 clockFlash).
--
-- Each is one mesh, its faces coloured: a second changes a few colours, and only the blades move.
-- They lie a little over the mat and the stones, in rax's order. Nothing here is stood on.
--
-- Not here: the skylight (the cloth drawn back over a pool inside the hull, bowl-ship.mjs:107-112: this
-- tub has no inside), the mat's picture changing at the bell, and the clock's beep.
return function(shared)
	local Run, Assets = game:GetService("RunService"), game:GetService("AssetService")
	local Tide = require(shared:WaitForChild("Tide"))
	local Wash = require(script.Parent:WaitForChild("Wash"))
	local METRE, turn = 1 / 0.3, 2 * math.pi
	local HALF, RING = Wash.CORE, 0.14 -- trampoline.mjs BOWL_TRAMPOLINE half, ring
	local MAT = 0.066 -- this room's mat and its cloth stand this far over the court (server/Bowl.luau)
	local function hex(n) return Color3.fromRGB(bit32.rshift(n, 16), bit32.band(bit32.rshift(n, 8), 255), bit32.band(n, 255)) end
	local function blend(from, to, k) return hex(from):Lerp(hex(to), k) end
	local function point(a, r, h) return Vector3.new(math.sin(a) * r, h, math.cos(a) * r) end

	-- A mesh of flat faces. Heights are about `level`, where the part is then put.
	local function sheet(name, level)
		local Slim = require(script.Parent:WaitForChild("Slim"))
		local mesh = Slim.new()
		local s = { mesh = mesh }
		local function vertex(p) return mesh:AddVertex(Vector3.new(p.X, p.Y - level, p.Z) * METRE) end
		function s.colour(color) return mesh:AddColor(color, 1) end
		function s.face(a, b, c, id) mesh:SetFaceColors(mesh:AddTriangle(a, b, c), { id, id, id }) end
		s.vertex = vertex
		-- → the face's own colour, and its four corners
		function s.quad(a, b, c, d, color, id)
			id = id or mesh:AddColor(color, 1)
			local va, vb, vc, vd = vertex(a), vertex(b), vertex(c), vertex(d)
			s.face(va, vb, vc, id)
			s.face(va, vc, vd, id)
			return id, { va, vb, vc, vd }
		end
		function s.tri(a, b, c, color, id)
			id = id or mesh:AddColor(color, 1)
			s.face(vertex(a), vertex(b), vertex(c), id)
			return id
		end
		function s.move(v, p) mesh:SetPosition(v, Vector3.new(p.X, p.Y - level, p.Z) * METRE) end
		local was = {}
		function s.paint(id, color)
			if was[id] ~= color then
				was[id] = color
				mesh:SetColor(id, color)
			end
		end
		function s.finish()
			mesh = Slim.fix(mesh) -- (client/Slim.luau)
			local part = Assets:CreateMeshPartAsync(Content.fromObject(mesh.mesh))
			part.Name, part.Anchored, part.CanCollide, part.CanQuery, part.CanTouch, part.CastShadow = name, true, false, false, false, false
			part.DoubleSided, part.Color, part.Material = true, Color3.new(1, 1, 1), Enum.Material.SmoothPlastic
			part.CFrame = CFrame.new(0, level * METRE, 0)
			s.part = part
			return s
		end
		return s
	end

	local ring, cover, clock
	local folder = Instance.new("Folder")
	folder.Name, folder.Parent = "Iris", workspace
	local function make()
		-- The ring (trampRing): dark edging, then a segment a second.
		if not ring then
			local r = sheet("Ring", 0.023)
			local inner = HALF + RING + 0.055
			local outer = inner + 0.18
			local edging = r.colour(hex(0x0a1520))
			for i = 0, 63 do
				local a, b = i * turn / 64, (i + 1) * turn / 64
				r.quad(point(a, inner - 0.04, 0.02), point(a, outer + 0.04, 0.02), point(b, outer + 0.04, 0.02), point(b, inner - 0.04, 0.02), nil, edging)
			end
			r.segments = {}
			for i = 0, Tide.PERIOD - 1 do
				local a, b = i * turn / Tide.PERIOD, (i + 0.94) * turn / Tide.PERIOD
				r.segments[i] = r.quad(point(a, inner, 0.026), point(a, outer, 0.026), point(b, outer, 0.026), point(b, inner, 0.026), hex(0x172a38))
			end
			ring = r.finish()
			ring.part.Parent = folder
		end
		-- The blades (poolCover): 48 spokes of four rings, and the ink's edge round the opening.
		if not cover then
			local c = sheet("Cover", MAT + 0.02)
			local shades = { c.colour(hex(0x152e40)), c.colour(hex(0x1d384a)), c.colour(hex(0x223e50)) }
			c.grid, c.edge, c.ink = {}, {}, c.colour(Color3.new(1, 1, 1))
			for i = 0, 48 do
				c.grid[i] = {}
				for j = 0, 4 do c.grid[i][j] = c.vertex(point(i * turn / 48 + 0.72 * (1 - j / 4), HALF * j / 4, MAT + 0.019)) end
			end
			for i = 0, 47 do
				local shade = shades[if i % 4 == 0 then 1 elseif bit32.rshift(i, 2) % 2 == 1 then 2 else 3]
				for j = 0, 3 do
					c.face(c.grid[i][j], c.grid[i][j + 1], c.grid[i + 1][j + 1], shade)
					c.face(c.grid[i][j], c.grid[i + 1][j + 1], c.grid[i + 1][j], shade)
				end
				local a, b = i * turn / 48, (i + 1) * turn / 48
				local _, corners = c.quad(point(a, HALF - 0.038, MAT + 0.021), point(a, HALF, MAT + 0.021), point(b, HALF, MAT + 0.021), point(b, HALF - 0.038, MAT + 0.021), nil, c.ink)
				c.edge[i] = corners
			end
			cover = c.finish()
		end
		-- The clock (paintPoolClock), 2.45 times its drawing, as the cover lays it.
		if not clock then
			local k = sheet("Clock", MAT + 0.03)
			local function wide(p) return Vector3.new(p.X * 2.45, MAT + p.Y, p.Z * 2.45) end
			local function quad(a, b, c, d, color) return k.quad(wide(a), wide(b), wide(c), wide(d), color) end
			local face = k.colour(hex(0x091420))
			k.sectors, k.bars, k.halos, k.holes = {}, {}, {}, {}
			for i = 0, 29 do
				local a, b = i * turn / 30, i * turn / 30 + turn / 36
				k.tri(wide(Vector3.new(0, 0.026, 0)), wide(point(a, 0.38, 0.026)), wide(point(a + turn / 30, 0.38, 0.026)), nil, face)
				k.sectors[i] = quad(point(a, 0.52, 0.029), point(b, 0.52, 0.029), point(b, 0.64, 0.029), point(a, 0.64, 0.029), hex(0x263342))
			end
			local BARS = { { 0, 2, 1, 0 }, { 1, 1, 0, 1 }, { 1, -1, 0, 1 }, { 0, -2, 1, 0 }, { -1, -1, 0, 1 }, { -1, 1, 0, 1 }, { 0, 0, 1, 0 } }
			for i = 0, 1 do
				k.bars[i], k.halos[i] = {}, {}
				for j, bar in BARS do
					local x, z, w, d = bar[1], bar[2], bar[3], bar[4]
					local function pos(u, v, grow, y) return Vector3.new((0.5 - i) * 0.28 - 0.085 * x + u * (0.067 * w + 0.016 + grow), y, 0.086 * z + v * (0.067 * d + 0.016 + grow)) end
					-- (The ink round a lit bar on the beep: a wider face under it, shut to a point between beeps.)
					local id, corners = quad(pos(-1, -1, 0.012, 0.033), pos(1, -1, 0.012, 0.033), pos(1, 1, 0.012, 0.033), pos(-1, 1, 0.012, 0.033), Color3.new(1, 1, 1))
					k.halos[i][j] = { id = id, corners = corners, open = { wide(pos(-1, -1, 0.012, 0.033)), wide(pos(1, -1, 0.012, 0.033)), wide(pos(1, 1, 0.012, 0.033)), wide(pos(-1, 1, 0.012, 0.033)) }, shut = wide(pos(0, 0, 0, 0.033)), shown = true }
					k.bars[i][j] = quad(pos(-1, -1, 0, 0.034), pos(1, -1, 0, 0.034), pos(1, 1, 0, 0.034), pos(-1, 1, 0, 0.034), hex(0x121f2c))
				end
			end
			-- (The speaker: a round grille under the digits, :108 paintClockSpeaker.)
			local cz, r = -0.385, 0.1
			local function at(a, d, h) return Vector3.new(math.sin(a) * d, h, cz + math.cos(a) * d) end
			local well, rim = k.colour(hex(0x05090f)), k.colour(hex(0x3a4c5e))
			for i = 0, 11 do
				local a, b = i * turn / 12, (i + 1) * turn / 12
				k.tri(wide(Vector3.new(0, 0.03, cz)), wide(at(a, r, 0.03)), wide(at(b, r, 0.03)), nil, well)
				k.quad(wide(at(a, r, 0.031)), wide(at(b, r, 0.031)), wide(at(b, r + 0.014, 0.031)), wide(at(a, r + 0.014, 0.031)), nil, rim)
			end
			local lit = k.colour(hex(0x4a5d70))
			local function hole(x, z, size)
				k.quad(wide(Vector3.new(x - size, 0.033, z - size)), wide(Vector3.new(x + size, 0.033, z - size)), wide(Vector3.new(x + size, 0.033, z + size)), wide(Vector3.new(x - size, 0.033, z + size)), nil, lit)
			end
			hole(0, cz, 0.017)
			for i = 0, 5 do hole(math.sin(i * turn / 6) * 0.058, cz + math.cos(i * turn / 6) * 0.058, 0.013) end
			k.lit = lit
			clock = k.finish()
		end
	end
	-- (Tried a few times: a room just begun can refuse a mesh.)
	local made, why
	for _ = 1, 6 do
		made, why = pcall(make)
		if made then break end
		warn("rax iris: " .. tostring(why))
		task.wait(2)
	end
	local tell = shared:FindFirstChild("Tell")
	if tell then tell:FireServer("iris " .. (if made then "ok" else "none: " .. tostring(why):sub(1, 120))) end
	if not made then return end

	local MASKS = { [0] = 63, 6, 91, 79, 102, 109, 125, 7, 127, 111 }
	local OFF, GHOST = 0x263342, 0x121f2c
	local FLASH = { 0.12, 0.36, 0.66 } -- bowl-wash.mjs:92: four steps a second
	local ringLit, coverKey, clockKey = nil, nil, nil
	local function show(s, on)
		if on ~= (s.part.Parent ~= nil) then s.part.Parent = if on then folder else nil end
	end
	Run.Heartbeat:Connect(function()
		local cycle, age = Tide.now()
		local ink = hex(Tide.ink(cycle))

		-- The ring: the seconds to the next drain's bell.
		local lit = math.ceil(Wash.matCountdown(age))
		if lit ~= ringLit then
			ringLit = lit
			local dark, amber, white, aqua = hex(0x172a38), hex(0xffbc35), Color3.new(1, 1, 1), hex(0x65ffda)
			for i = 0, Tide.PERIOD - 1 do
				ring.paint(ring.segments[i], if i >= lit then dark elseif lit <= 5 then amber elseif i == lit - 1 then white else aqua)
			end
		end

		-- The blades.
		local open = Wash.matOpening(age)
		show(cover, open < 1)
		if open < 1 then
			local key = math.ceil(open * 90)
			if key ~= coverKey then
				coverKey = key
				for i = 0, 48 do
					for j = 0, 4 do
						local r = open + (1 - open) * j / 4
						cover.move(cover.grid[i][j], point(i * turn / 48 + 0.72 * (1 - r) + 0.36 * open, HALF * r, MAT + 0.019))
					end
				end
				local r = HALF * open
				local outer = if open > 0 then math.min(HALF, r + 0.038) else r
				for i = 0, 47 do
					local a = i * turn / 48 + 0.72 - 0.36 * open
					local b, corners = a + turn / 48, cover.edge[i]
					cover.move(corners[1], point(a, r, MAT + 0.021))
					cover.move(corners[2], point(a, outer, MAT + 0.021))
					cover.move(corners[3], point(b, outer, MAT + 0.021))
					cover.move(corners[4], point(b, r, MAT + 0.021))
				end
			end
			cover.paint(cover.ink, ink)
		end

		-- The clock, on the shut iris.
		show(clock, open <= 0)
		if open <= 0 then
			local left = Wash.secondsLeft(age)
			local second, beat = Wash.poolBeat(age)
			local counting = second ~= nil
			local flash = 3 -- (before the count and at its end the face is steady)
			if counting then
				flash = 1
				for step, edge in FLASH do
					if beat < edge then
						flash = 5 - step
						break
					end
				end
			end
			local key = cycle * 1000 + left * 10 + flash + (if counting then 5 else 0)
			if key ~= clockKey then
				clockKey = key
				local light = if left <= 5 then 0xffbc35 else 0xfffdef
				local glow = blend(OFF, light, ({ 0.6, 0.74, 0.88, 1 })[flash])
				for i = 0, 29 do
					-- (The sector this second is spending goes out step by step.)
					local spending = counting and i == left - 1
					clock.paint(clock.sectors[i], if spending then blend(OFF, 0xffffff, flash / 4) elseif i < left then (if i % 5 == 0 then hex(light) else ink) else hex(OFF))
				end
				local beep = flash == 4 and counting
				for i, digit in { [0] = math.floor(left / 10), left % 10 } do
					for j = 1, 7 do
						local on = bit32.band(MASKS[digit], bit32.lshift(1, j - 1)) ~= 0
						clock.paint(clock.bars[i][j], if on then (if beep then Color3.new(1, 1, 1) else glow) else hex(GHOST))
						local halo = clock.halos[i][j]
						local shown = on and beep
						if shown ~= halo.shown then
							halo.shown = shown
							for n, v in halo.corners do clock.move(v, if shown then halo.open[n] else halo.shut) end
						end
						if shown then clock.paint(halo.id, ink) end
					end
				end
				clock.paint(clock.lit, if not counting then hex(0x4a5d70) elseif flash == 4 then Color3.new(1, 1, 1) elseif flash == 3 then hex(light) else hex(0x4a5d70))
				-- (sound: rax sfx.mjs poolClock, the beep on each second; not played here)
			end
		end
	end)
end
