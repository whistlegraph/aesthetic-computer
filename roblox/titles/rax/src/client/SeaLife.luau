--!native
-- 🐟 What rides the wave besides its water (client/Sea.luau draws that), on this screen, by rax's rules:
--   the oil      every fourth wave's lip burns (rax/bowl-wash.mjs:451 waveFire; smoke.mjs:243 wavePixel):
--                a ridge of flame across the bowl on the sheet's edge, 0.85 m to each side of it and a
--                tongue 1.55 m over it, from 4.97 s in. Who it kills is the room's (server/Oil.luau).
--   the mist     washMist (bowl-wash.mjs:412), spindrift (:433) and seaMist (:353): soft white puffs low
--                over the rushing front, thrown from the breaker's lip, and at the hull's waterline and
--                on the crests offshore. rax's colours for a puff in full light (smoke.mjs:264).
--   the jet      the wave's dye from its pipe in the bank (bowl-jet.mjs, spray-particles.mjs), 12 s to
--                17.6 s in, and the pipe itself (bowl-wash.mjs:60 paintDyePipe).
--   the fish     a school and a guest each wave (pool-life.mjs): over the lip from 9.6 s, each on its own
--                round of the pool, and round and down the drain after the bell.
--   the bubbles  four near the head each 95 ms of anybody swimming with the eye under water
--                (water-motion.mjs:243, :39, :94), rising by their size, carried by the drain.
--
-- All of it is on the room's clock (shared/Tide.luau), so every screen has the same. Nothing is made
-- until the wave that needs it, and little is: a share of rax's puffs and grains (one in four), and each
-- animal as a few of its program's larger parts.
--
-- Not here: the flame on the breaker offshore (the port draws no breaker), the flame's light on the
-- bowl, the animals' eyes, small fins, skins and second joints, the bubbles the pool seeds by itself and
-- a splash's, the spray on the lens, and every sound.
return function(shared)
	local Run, Assets, Players = game:GetService("RunService"), game:GetService("AssetService"), game:GetService("Players")
	local Tide = require(shared:WaitForChild("Tide"))
	local Wash = require(script.Parent:WaitForChild("Wash"))
	local METRE = 1 / 0.3
	local smooth, OUTER, INNER = Tide.smooth, Wash.OUTER, Wash.INNER
	local sin, cos, sqrt, exp, floor, clamp, pi = math.sin, math.cos, math.sqrt, math.exp, math.floor, math.clamp, math.pi
	local function unit(x) return clamp(x, 0, 1) end
	local function hex(n) return Color3.fromRGB(bit32.rshift(n, 16), bit32.band(bit32.rshift(n, 8), 255), bit32.band(n, 255)) end
	local tell = shared:FindFirstChild("Tell")

	local folder = Instance.new("Folder")
	folder.Name, folder.Parent = "SeaLife", workspace
	local function block(shape, size, color)
		local p = Instance.new(if shape == "Wedge" then "WedgePart" else "Part")
		if shape == "Cylinder" then p.Shape = Enum.PartType.Cylinder end
		p.Size, p.Color, p.Material = size, color, Enum.Material.SmoothPlastic
		p.Anchored, p.CanCollide, p.CanQuery, p.CanTouch, p.CastShadow = true, false, false, false, false
		p.TopSurface, p.BottomSurface = Enum.SurfaceType.Smooth, Enum.SurfaceType.Smooth
		if shape == "Orb" then
			local round = Instance.new("SpecialMesh")
			round.MeshType, round.Parent = Enum.MeshType.Sphere, p
		end
		return p
	end

	-- 🌊 The open sea's own height off its level (client/Surface.luau `sea`, rax/bowl-ship.mjs swells):
	-- for the mist that stands on it. → height, and how much of a crest is there
	local SEA, swells = -1.4, {}
	for i, s in { { 0.77, 11, 0.28, 0.08 }, { 0.46, 7.3, 1.96, 0.12 }, { 0.82, 5.2, -0.39, 0.28 }, { 0.48, 3.95, 0.81, 0.29 }, { 0.29, 3.16, -1.28, 0.31 }, { 0.18, 2.56, 0.18, 0.32 } } do
		local w = 2 * pi / s[2]
		local k = w * w / 9.81
		swells[i] = { h = s[1], sharp = s[4], w = w, kx = k * sin(s[3]), kz = k * cos(s[3]), k = k, way = k * cos(s[3]) * 1.8 }
	end
	local function swell(x, z, t)
		local y, crest = 0, 0
		for _, s in swells do
			local c = cos(s.w * t + s.way * t + x * s.kx + z * s.kz)
			y += s.h * (c + s.sharp * (c * c - 0.5))
			crest += s.h * s.k * c
		end
		return y, crest
	end
	-- (bowl-ship.mjs:298 tub, :301 hullRadius: how wide the hull is at a height.)
	local TUB = { { 16.4, 3.88 }, { 16.25, 2.3 }, { 15.5, 0.4 }, { 14.65, -0.75 }, { 14.1, -1.5 }, { 13.3, -2.75 }, { 12.6, -3.45 }, { 10.4, -4.7 }, { 0, -5.1 } }
	local function hullRadius(y)
		if y >= TUB[1][2] then return TUB[1][1] end
		for i = 2, #TUB do
			local r, h = TUB[i][1], TUB[i][2]
			if y >= h then return r + (TUB[i - 1][1] - r) * (y - h) / (TUB[i - 1][2] - h) end
		end
		return 0
	end
	-- (bowl-ship.mjs:545 breaker, :550 breakerRise: the wave offshore, by the bearing off its middle.)
	local function breaker(t, a)
		local crest = OUTER + (5 - t) * 6 + 3 * (1 - cos(a)) + 0.45 * sin(7 * a + t)
		local height = (14.8 + 0.85 * cos(19 * a + 3 * t)) * (0.42 + 0.58 * cos(a) ^ 2) * smooth((1.48 - math.abs(a)) / 0.45) * smooth((t + 24) / 4) * smooth((8 - t) / 2)
		return crest, height
	end
	local function breakerRise(crest, height, r)
		local band = (r - crest) / (if r < crest then 3.7 else 8.5)
		return height * exp(-band * band) - 0.4
	end

	-- ☁️ Mist. A puff is a picture that faces the eye. Four of rax's puffs are drawn once (smoke.mjs:264
	-- cloudPixel, in full daylight, at its thickest): rax's own billow by the second is left out.
	local TILE = 32
	local atlas
	local function bake()
		local pixels = buffer.create(TILE * 4 * TILE * 4)
		for tile = 0, 3 do
			local t = 512 + 7 * 32 + tile * 6
			for py = 0, TILE - 1 do
				for px = 0, TILE - 1 do
					local x, y = ((px + 0.5) / TILE - 0.5) * 2, (0.5 - (py + 0.5) / TILE) * 2
					local bend = sin(x * 3.1 + y * 1.8 + t * 0.63)
					local roll = sin(y * 4.9 - x * 1.7 - t * 0.9 + 2.2 * bend)
					local ripple = sin(x * 8.2 + y * 6.3 + t * 0.8 + 2.7 * roll)
					local fine = sin(y * 17 - x * 13 - t * 1.2 + 2 * ripple)
					local billow = 0.5 + 0.24 * bend + 0.16 * roll + 0.075 * ripple + 0.025 * fine
					local rim = 1 - smooth((sqrt(x * x + y * y) + 0.35 * (0.5 - billow) - 0.20) / 0.74)
					local alpha = (1 - exp(-0.475 * rim * (0.25 + 2.7 * billow))) * 0.88
					local milk = 0.32 + 0.48 + 0.12 * billow
					local i = (py * TILE * 4 + tile * TILE + px) * 4
					buffer.writeu8(pixels, i, floor(unit(milk * 0.96) * 255))
					buffer.writeu8(pixels, i + 1, floor(unit(milk) * 255))
					buffer.writeu8(pixels, i + 2, floor(unit(milk + 0.03) * 255))
					buffer.writeu8(pixels, i + 3, floor(alpha * 255))
				end
			end
		end
		local image = Assets:CreateEditableImage({ Size = Vector2.new(TILE * 4, TILE) })
		image:WritePixelsBuffer(Vector2.zero, Vector2.new(TILE * 4, TILE), pixels)
		return image
	end
	local host
	local function cloud(limit)
		local c = { puffs = {}, used = 0, limit = limit }
		return c
	end
	local waveMist, seaMist = cloud(56), cloud(40)
	local eye, ahead = Vector3.zero, Vector3.zAxis
	-- (view.mjs:6651 mist: a puff fades as it nears the eye; its thickness is a sixth of what it is asked.)
	local function puff(c, x, y, z, size, roll, alpha)
		local far = (Vector3.new(x, y, z) - eye):Dot(ahead)
		local strength = math.min(1, 0.288 * alpha * unit((far - 0.35) / 1.45))
		if strength < 0.006 or c.used >= c.limit then return end
		c.used += 1
		local p = c.puffs[c.used]
		if not p then
			if not host then
				host = block("Block", Vector3.new(0.2, 0.2, 0.2), Color3.new(1, 1, 1))
				host.Name, host.Transparency, host.CFrame, host.Parent = "Mist", 1, CFrame.new(0, 0, 0), folder
				local ok, made = pcall(bake)
				atlas = if ok then made else nil
			end
			local gui = Instance.new("BillboardGui")
			gui.Adornee, gui.LightInfluence, gui.ClipsDescendants = host, 0, false
			local label = Instance.new("ImageLabel")
			label.Size, label.BackgroundTransparency, label.BorderSizePixel = UDim2.fromScale(1, 1), 1, 0
			if atlas then
				label.ImageContent = Content.fromObject(atlas)
				label.ImageRectSize, label.ImageRectOffset = Vector2.new(TILE, TILE), Vector2.new(TILE * (c.used % 4), 0)
			else
				-- (No picture may be made here: a plain round patch.)
				label.BackgroundColor3 = Color3.new(0.83, 0.86, 0.89)
				local round = Instance.new("UICorner")
				round.CornerRadius, round.Parent = UDim.new(1, 0), label
			end
			label.Parent, gui.Parent = gui, host
			p = { gui = gui, label = label }
			c.puffs[c.used] = p
		end
		p.gui.StudsOffsetWorldSpace = Vector3.new(x, y, z) * METRE
		p.gui.Size = UDim2.fromScale(size * METRE, size * METRE)
		p.label.Rotation = math.deg(roll) % 360
		if atlas then p.label.ImageTransparency = 1 - strength / 0.475 else p.label.BackgroundTransparency = 1 - 0.47 * strength / 0.475 end
		p.gui.Enabled = true
	end
	local function settle(c)
		for i = c.used + 1, #c.puffs do
			if c.puffs[i].gui.Enabled then c.puffs[i].gui.Enabled = false end
		end
		c.used = 0
	end
	-- (One puff in four of rax's 136, 128 and 176.)
	local function washMist(cycle, t)
		if t < 4.55 or t > 13 then return end
		local front = Wash.angle(cycle)
		local c, s = cos(front), sin(front)
		for i = 0, 135, 4 do
			local age, burst = (t * 0.5 + i * 0.75487766) % 1, i % 3 == 0
			local x = 15 * sin(17.3 * i) + age * 0.74
			local z = OUTER - (t - 4.97) * 6.1 + age * (if burst then 3 else 7) + sin(i * 34.1)
			local r = sqrt(x * x + z * z)
			if r <= OUTER then
				local alpha = smooth(age / 0.15) * smooth((1 - age) / 0.65) * smooth((OUTER - r) / 1.5)
				puff(waveMist, c * x + s * z, Wash.bed(r) + 0.62 + age * (1.3 + 0.65 * cos(i * 7)), c * z - s * x,
					if burst then 0.4 + 1.4 * age else 1.9 + 4.4 * age, i + age, alpha * (if burst then 1.65 else 0.84))
			end
		end
	end
	local function spindrift(cycle, t, clock)
		if t < 1 or t > 7.5 then return end
		local front = Wash.angle(cycle)
		for i = 0, 127, 4 do
			local age = (t + i * 0.618034) % 1.25
			local a = 1.27 * sin(17.31 * i)
			local crest, height = breaker(t - age, a)
			if height >= 2 and crest >= OUTER - 6 then
				local x, z, lip = sin(front + a), cos(front + a), math.max(OUTER, crest)
				-- (The sea is drawn with its z turned about: client/Surface.luau.)
				local level = SEA + swell(lip * x, -lip * z, clock) + breakerRise(crest, height, lip)
				local r = lip - age * (6 + 2 * sin(7 * i))
				puff(waveMist, x * r, level + age * (3.4 + 2 * cos(15 * i)) - 4.9 * age * age, z * r, 0.9 + 2.9 * age, i + age,
					smooth(age / 0.18) * smooth((1.25 - age) / 0.85) * smooth(height / 9))
			end
		end
	end
	-- (The tub's bow is along the sea's own z, and the mist blows aft of it. Places are the sea's, then turned.)
	local function seaSpray(t, clock)
		for i = 0, 175, 4 do
			local rim = i < 64
			if rim or i % 8 == 0 then
				local a = i * 2.399963
				local u, v = sin(a), cos(a)
				local r = if rim then 15 else 18 + 36 * ((i * 0.75487766) % 1)
				local high, crest = swell(r * u, r * v, clock)
				local power = if rim then smooth(0.32 + 0.39 * high + 0.13 * cos(a)) else smooth((crest - 0.15) / 0.15)
				if power >= 0.045 then
					local age = (t * 0.5 + i * 0.618034) % 1
					local lift = sin(age * pi)
					local radius = if rim then hullRadius(SEA + high) + 0.55 + age * (1.2 + power) else r
					local x, z = u * radius, v * radius - 1.6 * age
					local surface = SEA + swell(x, z, clock)
					puff(seaMist, x, surface + 0.08 + lift * (0.16 + 0.54 * power), -z, 1.6 + age * 3 + power, i + age * 0.6, lift * power)
					if power > 0.46 then
						local flight = (age * 3) % 1
						local arc = 4 * flight * (1 - flight)
						puff(seaMist, x + v * flight, surface + 0.12 + arc * power, -(z - u * flight), 0.28 + 0.88 * flight, i - flight, arc * power * 1.6)
					end
				end
			end
		end
	end

	-- 🔥 The oil. One sheet of 65 cross sections along the lip, each a foot on the water, a skirt down
	-- each slope and a tongue over it, wearing rax's flame (smoke.mjs:243 wavePixel) as a picture made
	-- again twenty times a second. rax's flame is lit by nothing; this one is a surface in the room's light.
	local FW, FH, SECTIONS = 192, 24, 32
	local flame = nil -- { mesh, part, image, pixels, spots, row }
	local making = false
	local function makeFlame()
		if flame or making then return end
		making = true
		task.spawn(function()
			local ok, why = pcall(function()
				local mesh, spots = require(script.Parent:WaitForChild("Slim")).new(), {}
				local function tri(a, b, c) mesh:SetFaceUVs(mesh:AddTriangle(a.v, b.v, c.v), { a.uv, b.uv, c.uv }) end
				local prev
				for i = -SECTIONS, SECTIONS do
					-- (Made as wide and tall as it will ever be, and even about the middle, so its box holds it wherever the lip is.)
					local u, far = (i + SECTIONS) / (2 * SECTIONS), if i % 2 == 0 then OUTER else -OUTER
					local function spot(y, v) return { v = mesh:AddVertex(Vector3.new(i * 0.52, y, far) * METRE), uv = mesh:AddUV(Vector2.new(u, v)) } end
					local row = { spot(-9, 0), spot(0, 0.5), spot(-9, 0), spot(9, 1) }
					if prev then
						for _, pair in { { 1, 2 }, { 2, 3 }, { 2, 4 } } do
							local j, k = pair[1], pair[2]
							tri(prev[j], row[j], row[k])
							tri(prev[j], row[k], prev[k])
						end
					end
					spots[i] = row
					prev = row
				end
				local image = Assets:CreateEditableImage({ Size = Vector2.new(FW, FH) })
				mesh = require(script.Parent:WaitForChild("Slim")).fix(mesh)
				local part = Assets:CreateMeshPartAsync(Content.fromObject(mesh.mesh))
				part.Name, part.Anchored, part.CanCollide, part.CanQuery, part.CanTouch, part.CastShadow = "Oil", true, false, false, false, false
				part.DoubleSided, part.Color, part.Material = true, Color3.new(1, 1, 1), Enum.Material.SmoothPlastic
				local skin = Assets:CreateSurfaceAppearanceAsync({ ColorMap = Content.fromObject(image) })
				skin.AlphaMode = Enum.AlphaMode.Transparency
				skin.Parent = part
				part.CFrame = CFrame.new(0, 0, 0)
				flame = { mesh = mesh, part = part, image = image, pixels = buffer.create(FW * FH * 4), spots = spots, row = 0, t = 0 }
			end)
			if not ok then warn("rax oil: " .. tostring(why)) end
			if tell then tell:FireServer("oil " .. (if ok then "ok" else "no flame: " .. tostring(why):sub(1, 120))) end
			making = false
		end)
	end
	local function paintFlame(f, t)
		if f.row == 0 then f.t = t end
		t = f.t
		local pixels = f.pixels
		for py = f.row, math.min(FH, f.row + 8) - 1 do
			local v = -1 + 2 * (py + 0.5) / FH
			local h = math.abs(v)
			local fade = unit((1 - h) * 8)
			for px = 0, FW - 1 do
				local x = -SECTIONS + 2 * SECTIONS * (px + 0.5) / FW
				local curl = sin(1.7 * x + 6 * h - 3 * t) + 0.5 * sin(3.1 * x - 9 * h + 6 * t)
				local w = x + (0.04 + 0.24 * h) * curl
				local fold = sin(5.2 * w - 6 * h + 3 * t + 1.3 * curl)
				local lick = sin(11.3 * w - 15 * h + 9 * t + 1.5 * fold)
				local spark = sin(26 * w - 37 * h + 22 * t + 2.4 * lick)
				local flow = 0.27 * curl + 0.41 * fold + 0.23 * lick + 0.09 * spark
				local fuel = 0.81 + 0.36 * flow - h * (if v < 0 then 3.6 + 0.48 * spark else 1.68 - 0.52 * flow)
				local hot = unit(fuel * 1.32)
				local glow = (1 - h) ^ 4 * (0.86 + 0.25 * flow)
				local alpha = (1 - exp(-5 * hot - 1.8 * glow)) * fade
				local i = (py * FW + px) * 4
				if alpha < 0.013 then
					buffer.writeu32(pixels, i, 0)
				else
					buffer.writeu8(pixels, i, 255)
					buffer.writeu8(pixels, i + 1, floor(unit(0.105 + 0.14 * glow + 1.04 * hot * hot) * 255))
					buffer.writeu8(pixels, i + 2, floor(unit(0.019 + 0.58 * hot ^ 5) * 255))
					buffer.writeu8(pixels, i + 3, floor(alpha * 255))
				end
			end
		end
		f.row += 8
		if f.row >= FH then
			f.row = 0
			f.image:WritePixelsBuffer(Vector2.zero, Vector2.new(FW, FH), pixels)
		end
	end
	-- → whether any of it is in the bowl
	local function shapeFlame(f, cycle, t)
		local front = Wash.angle(cycle)
		local s, c, along, level = sin(front), cos(front), Wash.oilFront(t), Tide.level(t)
		local reach = OUTER * OUTER - along * along
		if reach <= 0 then return false end
		-- (A section past the walk's edge lies on the last one that is inside it.)
		local last = math.min(SECTIONS, floor(sqrt(reach) / 0.52))
		local mesh = f.mesh
		for i = -SECTIONS, SECTIONS do
			local n = clamp(i, -last, last)
			local x = n * 0.52
			local r = sqrt(x * x + along * along)
			local u, v = c * x + s * along, c * along - s * x
			local bed = Wash.bed(r)
			local y = Wash.front(t, along, bed, level) + 0.06
			local w, h = 0.85, 1.55 + 0.15 * sin(n * 1.4 + t * 4)
			local lean = w * (0.21 * sin(1.8 * n + 3 * t) + 0.11 * sin(4.9 * n - 7 * t))
			local row = f.spots[i]
			mesh:SetPosition(row[1].v, Vector3.new(u - s * w, y - 0.17 * h, v - c * w) * METRE)
			mesh:SetPosition(row[2].v, Vector3.new(u, y, v) * METRE)
			mesh:SetPosition(row[3].v, Vector3.new(u + s * w, y - 0.17 * h, v + c * w) * METRE)
			mesh:SetPosition(row[4].v, Vector3.new(u + s * lean, y + h * (1 + 0.1 * sin(2.3 * n + 5 * t)), v + c * lean) * METRE)
		end
		return true
	end

	-- 🚿 The dye's pipe and its jet. The jet is rax's spray can's cloud (spray-particles.mjs SprayCloud
	-- emit, draw), its grains born once by rax's own dice and found again by the wave's age, so a late
	-- comer sees the same specks in flight. As in rax, the cloud keeps its last 2400 grains, which are
	-- those born from 202 ms on, and the jet draws the 300 about now: the first fifth of a second is dry.
	local MOUTH = Vector3.new(13.18, 3.29, 0) -- bowl-wash.mjs:59 mouth
	local pipe, pipeCycle = nil, nil
	local function layPipe(cycle)
		if pipeCycle == cycle then return end
		pipeCycle = cycle
		local ink = hex(Tide.ink(cycle))
		if not pipe then
			pipe = {}
			-- (paintDyePipe's profile, as discs: { from, to, radius, colour }, lengths out from the mouth.)
			for _, ring in { { 0.235, 0.39, 0.15, 0x9caaba }, { 0.12, 0.235, 0.079, 0xe5edf2 }, { 0.053, 0.12, 0.094, false }, { 0, 0.053, 0.072, 0x8296a4 }, { -0.004, 0, 0.046, 0x152137 } } do
				local p = block("Cylinder", Vector3.new(ring[2] - ring[1], 2 * ring[3], 2 * ring[3]) * METRE, if ring[4] then hex(ring[4]) else ink)
				p.Name, p.Parent = "Pipe", folder
				table.insert(pipe, { part = p, out = (ring[1] + ring[2]) / 2, inked = not ring[4] })
			end
		end
		local px, pz = Tide.port(cycle)
		for _, ring in pipe do
			local x = MOUTH.X + ring.out
			ring.part.CFrame = CFrame.fromMatrix(Vector3.new(x * px, MOUTH.Y, x * pz) * METRE, Vector3.new(px, 0, pz), Vector3.yAxis)
			if ring.inked then ring.part.Color = ink end
		end
	end
	local SPRAY_END, KEPT, EVERY = Tide.FULL + 5.6, 2400, 4
	local grains, specks = nil, {}
	local function births()
		local seed = 73
		local function random()
			seed = seed * 16807 % 2147483647
			return seed / 2147483647
		end
		local radius = (0.082 + 0.056 * (MOUTH.X - Tide.DYE_X)) * 1.65 -- bowl-paint.mjs:83 sprayRadius, 1.65 of it
		local all, lastX, lastZ = {}, nil, nil
		local function grain(tx, tz)
			local dx, dy, dz = tx - MOUTH.X, Tide.DEEP - MOUTH.Y, tz
			local range = sqrt(dx * dx + dy * dy + dz * dz)
			local yaw = math.atan2(dx, dz)
			local s, c = sin(yaw), cos(yaw)
			local a = random() * 2 * pi
			local r = radius * random() ^ 0.7
			local u, v = r * cos(a), r * sin(a)
			local flight = 0.045 + range / (18 + random() * 12)
			local tail = if random() < 0.24 then 0.13 + random() * 0.24 else 0
			local size = 0.008 + 0.014 * random()
			table.insert(all, { dx = dx + c * u - s * v * dy / range, dy = dy, dz = dz - s * u - c * v * dy / range, flight = flight, tail = tail,
				size = size, vx = cos(a) * 0.62, vy = 0.55 + random() * 0.65, vz = sin(a) * 0.62 })
		end
		for ms = 0, 5000, 50 do
			local tx, tz = Tide.DYE_X + 0.17 * sin(ms * 0.015), 0.29 * sin(ms * 0.007)
			-- (The first puff's grains are the 16 ms before it; after, one each 2 ms, aimed between the last tip and this.)
			for born = if ms == 0 then -16 else ms - 48, ms, 2 do
				local k = if ms == 0 then 0 else (ms - born) / 50
				grain(tx + k * ((lastX or tx) - tx), tz + k * ((lastZ or tz) - tz))
			end
			lastX, lastZ = tx, tz
		end
		return table.move(all, #all - KEPT + 1, #all, 1, table.create(KEPT))
	end
	local function jet(cycle, age)
		local ms = (age - Tide.FULL) * 1000
		local live = 0
		if ms >= 0 and age <= SPRAY_END then
			grains = grains or births()
			local ink = hex(Tide.ink(cycle))
			local px, pz = Tide.port(cycle)
			local first = math.max(0, floor((ms - 600) / 2))
			first += (EVERY - first % EVERY) % EVERY
			for j = first, math.min(KEPT - 1, floor(ms / 2)), EVERY do
				local g = grains[j + 1]
				local old = (ms - (202 + 2 * j)) / 1000
				if old >= 0 and old < g.flight + g.tail then
					local t = math.min(1, old / g.flight)
					local bounce = math.max(0, old - g.flight)
					local x, z = MOUTH.X + g.dx * t + g.vx * bounce, g.dz * t + g.vz * bounce
					local y, size = MOUTH.Y + g.dy * t, g.size * (0.68 + 1.15 * t)
					local shown = true
					if bounce > 0 then
						local lift = bounce * (g.vy - 3.4 * bounce)
						shown = lift > 0
						y, size = MOUTH.Y + g.dy + lift, size * (1 - bounce / g.tail)
					else
						y += 2.4 * g.flight * g.flight * t * (1 - t)
					end
					if shown and live < 64 then
						-- (The coarsest flakes flash once as they turn.)
						local glint = g.size > 0.019 and math.abs(t - (0.25 + 0.5 * sin(g.dx * 47 + g.dz * 23) ^ 2)) < 0.09
						if glint then size *= 1.32 end
						live += 1
						local p = specks[live]
						if not p then
							p = block("Block", Vector3.one, ink)
							p.Name = "Jet"
							specks[live] = p
						end
						local side = size * 1.45 * METRE
						p.Size, p.Color = Vector3.new(side, side, side), if glint then Color3.fromRGB(255, 249, 228) else ink
						p.Position = Vector3.new(x * px - z * pz, y, x * pz + z * px) * METRE
						if p.Parent ~= folder then p.Parent = folder end
					end
				end
			end
		end
		for i = live + 1, #specks do
			if specks[i].Parent then specks[i].Parent = nil end
		end
	end

	-- 🐠 The animals. Each is its KidLisp program's larger parts (pool-life.mjs POOL_LIFE), in the
	-- program's own inks and sizes, metres, facing +z about its own middle:
	--   { shape, ink, size, where it is and how it is turned (from the animal's middle), its joint }
	-- A joint swings what hangs from it: { where, axis, how far, how fast }, as the program's `time` does.
	local function ink(r, g, b) return Color3.fromRGB(r, g, b) end
	local function orb(color, r, sx, sy, sz, x, y, z, joint) -- (scale sx sy sz (orb x y z r))
		return { "Orb", color, Vector3.new(2 * r * sx, 2 * r * sy, 2 * r * sz), CFrame.new(x * sx, y * sy, z * sz), joint }
	end
	local function slab(color, x0, y0, z0, x1, y1, z1, turn, joint) -- (rotate x turn (slab …))
		return { "Block", color, Vector3.new(x1 - x0, y1 - y0, z1 - z0), CFrame.Angles(turn or 0, 0, 0) * CFrame.new((x0 + x1) / 2, (y0 + y1) / 2, (z0 + z1) / 2), joint }
	end
	local function rod(color, at, long, r, along, joint) -- (a capsule, its ends' rounds as length)
		return { "Cylinder", color, Vector3.new(long + 2 * r, 2 * r, 2 * r), CFrame.new(at) * (if along == "y" then CFrame.Angles(0, 0, pi / 2) else CFrame.Angles(0, pi / 2, 0)), joint }
	end
	local KINDS = {
		goldfish = { big = 1, joints = { { Vector3.new(0, 0, -0.26), "y", 0.5, 9 } }, parts = {
			orb(ink(255, 132, 24), 0.2, 0.62, 1, 1.5, 0, 0, 0),
			orb(ink(255, 190, 70), 0.17, 0.5, 0.7, 1, 0, -0.03, 0.12),
			{ "Orb", ink(255, 96, 20), Vector3.new(0.1, 0.16, 0.2), CFrame.new(0, 0, -0.32), 1 },
			slab(ink(255, 170, 60), -0.012, -0.17, -0.64, 0.012, 0.17, -0.38, 0, 1), -- (its two lobes as one fin)
		} },
		angelfish = { big = 0.9, joints = { { Vector3.new(0, 0, -0.24), "y", 0.4, 7 } }, parts = {
			orb(ink(245, 240, 225), 0.26, 0.32, 1.25, 1, 0, 0, 0),
			slab(ink(30, 34, 60), -0.088, -0.27, 0.1, 0.088, 0.27, 0.15),
			slab(ink(30, 34, 60), -0.092, -0.31, -0.03, 0.092, 0.31, 0.03),
			slab(ink(30, 34, 60), -0.07, -0.24, -0.17, 0.07, 0.24, -0.12),
			slab(ink(255, 214, 80), -0.012, 0.22, -0.2, 0.012, 0.62, -0.02, -0.5),
			slab(ink(255, 214, 80), -0.012, -0.62, -0.2, 0.012, -0.22, -0.02, 0.5),
			slab(ink(255, 214, 80), -0.012, -0.15, -0.46, 0.012, 0.15, -0.24, 0, 1), -- (the tail's two lobes as one fin)
		} },
		minnow = { big = 1.1, joints = { { Vector3.new(0, 0, -0.24), "y", 0.6, 13 } }, parts = {
			orb(ink(120, 235, 255), 0.15, 0.5, 0.62, 1.7, 0, 0, 0),
			slab(ink(255, 80, 150), -0.066, -0.012, -0.13, 0.066, 0.012, 0.15),
			slab(ink(190, 245, 255), -0.01, -0.1, -0.41, 0.01, 0.1, -0.24, 0, 1),
		} },
		turtle = { big = 0.85, parts = {
			orb(ink(46, 132, 88), 0.5, 1, 0.42, 1.2, 0, 0, 0),
			orb(ink(122, 196, 110), 0.34, 1, 0.34, 1, 0, 0.12, 0),
			slab(ink(244, 226, 160), -0.34, -0.2, -0.44, 0.34, -0.14, 0.44),
			{ "Orb", ink(96, 170, 112), Vector3.new(0.32, 0.28, 0.44), CFrame.new(0, 0.02, 0.73) },
			-- (The front flippers at the middle of their stroke.)
			{ "Orb", ink(96, 170, 112), Vector3.new(0.88, 0.14, 0.37), CFrame.new(0.42, -0.04, 0.3) * CFrame.Angles(0, 0.5, 0) * CFrame.new(0.42, 0, 0) },
			{ "Orb", ink(96, 170, 112), Vector3.new(0.88, 0.14, 0.37), CFrame.new(-0.42, -0.04, 0.3) * CFrame.Angles(0, -0.5, 0) * CFrame.new(-0.42, 0, 0) },
		} },
		jellyfish = { big = 0.85, parts = {
			orb(ink(255, 150, 220), 0.46, 1, 0.68, 1, 0, 0.1, 0),
			rod(ink(255, 255, 255), Vector3.new(0.08, -0.35, 0), 0.6, 0.06, "y"),
			rod(ink(255, 255, 255), Vector3.new(0.08 * cos(2.0944), -0.35, -0.08 * sin(2.0944)), 0.6, 0.06, "y"),
			rod(ink(255, 255, 255), Vector3.new(0.08 * cos(4.1888), -0.35, -0.08 * sin(4.1888)), 0.6, 0.06, "y"),
		} },
		dolphin = { big = 0.9, joints = { { Vector3.new(0, 0, -0.7), "x", 0.3, 6 } }, parts = {
			orb(ink(88, 132, 176), 0.4, 0.7, 0.78, 2.1, 0, 0, 0),
			orb(ink(232, 240, 246), 0.36, 0.56, 0.5, 1.8, 0, -0.12, 0.06),
			orb(ink(88, 132, 176), 0.24, 0.7, 0.7, 1, 0, 0.04, 0.78),
			rod(ink(110, 150, 190), Vector3.new(0, -0.04, 1.07), 0.34, 0.13, "z"),
			-- (The back fin: a wedge, its height at the rear as the program's triangle has it.)
			{ "Wedge", ink(70, 108, 150), Vector3.new(0.03, 0.38, 0.52), CFrame.new(0, 0.45, -0.08) * CFrame.Angles(0, pi, 0) },
			{ "Orb", ink(88, 132, 176), Vector3.new(0.242, 0.264, 0.66), CFrame.new(0, 0, -1), 1 },
			slab(ink(70, 108, 150), -0.44, -0.015, -1.56, 0.44, 0.015, -1.16, 0, 1), -- (the flukes, stiff on the stalk)
		} },
		ray = { big = 0.9, joints = { { Vector3.new(0.4, 0, 0), "z", 0.5, 2.6 }, { Vector3.new(-0.4, 0, 0), "z", -0.5, 2.6 } }, parts = {
			orb(ink(40, 52, 86), 0.52, 1, 0.22, 1.1, 0, 0, 0),
			slab(ink(226, 236, 244), -0.36, -0.12, -0.36, 0.36, -0.09, 0.4),
			-- (Each wing's two panels as two slabs, and stiff at the second joint.)
			slab(ink(40, 52, 86), 0.4, 0, -0.38, 1.1, 0.02, 0.33, 0, 1),
			slab(ink(62, 78, 122), 1.1, 0, -0.25, 1.72, 0.02, 0.07, 0, 1),
			slab(ink(40, 52, 86), -1.1, 0, -0.38, -0.4, 0.02, 0.33, 0, 2),
			slab(ink(62, 78, 122), -1.72, 0, -0.25, -1.1, 0.02, 0.07, 0, 2),
			rod(ink(40, 52, 86), Vector3.new(0, 0, -0.95), 0.9, 0.04, "z"),
		} },
		duck = { big = 0.9, parts = {
			orb(ink(255, 214, 40), 0.34, 1, 0.8, 1.3, 0, 0.26, 0),
			orb(ink(255, 196, 30), 0.24, 0.3, 0.6, 1, 1, 0.5, -0.04), -- ((move ±.3 .3 -.04 (scale .3 .6 1 (orb 0 0 0 .24))))
			orb(ink(255, 196, 30), 0.24, 0.3, 0.6, 1, -1, 0.5, -0.04),
			{ "Orb", ink(255, 214, 40), Vector3.new(0.5, 0.5, 0.5), CFrame.new(0, 0.62, 0.26) },
			{ "Orb", ink(255, 112, 30), Vector3.new(0.28, 0.112, 0.28), CFrame.new(0, 0.596, 0.53) },
			{ "Orb", ink(20, 20, 30), Vector3.new(0.08, 0.08, 0.08), CFrame.new(0.13, 0.7, 0.45) },
			{ "Orb", ink(20, 20, 30), Vector3.new(0.08, 0.08, 0.08), CFrame.new(-0.13, 0.7, 0.45) },
		} },
	}
	local SCHOOLS, GUESTS = { "goldfish", "minnow", "angelfish" }, { { "turtle", 1 }, { "jellyfish", 4 }, { "dolphin", 2 }, { "ray", 1 }, { "duck", 3 } }
	local function poolCast(cycle) -- pool-life.mjs:441
		local school, guest = SCHOOLS[cycle % 3 + 1], GUESTS[cycle % 5 + 1]
		local cast = {}
		for _ = 1, if school == "angelfish" then 5 else 7 do table.insert(cast, school) end
		for _ = 1, guest[2] do table.insert(cast, guest[1]) end
		return cast
	end
	local function scatter(cycle, i, n)
		local v = sin(cycle * 12.9898 + i * 78.233 + n * 37.719) * 43758.5453
		return v - floor(v)
	end
	local LIFE_IN, GAP, HOP, SETTLE, LAND = Tide.FULL - 2.4, 0.22, 1.1, 6, 10.2 -- pool-life.mjs:450-452
	local CLEAR, FAR = Wash.DRAIN_RADIUS + 1.3, 8.4
	-- pool-life.mjs:459 track: an animal's own round with the bowl full for ever.
	-- → x, z, how far under the surface, how far thrown over that, how it floats (a duck), how it turns in place (a jellyfish)
	local function track(kind, cycle, i, n, t)
		local function a(k) return scatter(cycle, i, k) end
		local turn = if cycle % 2 == 1 then -1 else 1
		local function hop(rate, power, k) return math.max(0, sin(t * rate + 6.2832 * a(k))) ^ power end
		if kind == "jellyfish" then
			local at, r = a(0) * 6.2832, CLEAR + (FAR - CLEAR) * a(1)
			return sin(at + 0.03 * t) * r, cos(at + 0.03 * t) * r, 0.3 + 0.22 * sin(t * 1.1 + 6 * a(2)), 0, nil, 0.25 * turn
		elseif kind == "duck" then
			local at, r = a(0) * 6.2832 + turn * 0.07 * t, CLEAR + 0.4 + (FAR - CLEAR - 0.4) * a(1)
			return sin(at) * r, cos(at) * r, 0, 0, 0.05 * sin(t * 1.9 + 6 * a(2)), nil
		elseif kind == "turtle" then
			local at, r = a(0) * 6.2832 + turn * 0.13 * t, FAR - 0.6 + 0.8 * sin(t * 0.21)
			return sin(at) * r, cos(at) * r, 0.14 + 0.08 * sin(t * 0.8), 0, nil, nil
		elseif kind == "ray" then
			local p = a(0) * 6.2832 + turn * 0.2 * t
			return 8.6 * sin(p), (CLEAR + 1.6) * cos(p), 0.12, 2 * hop(0.55, 10, 1), nil, nil
		elseif kind == "dolphin" then
			local at, r = a(0) * 0.5 + n * 0.34 + turn * 0.46 * t, CLEAR + 1.6 + n * 1.1
			return sin(at) * r, cos(at) * r, 0.5, 3 * math.max(0, sin(t * 1.05 + n * 0.8 + 6 * a(1))) ^ 2, nil, nil
		end
		local lane, at = CLEAR + 0.5 + (FAR - CLEAR - 1) * a(1), cycle * 2.4 + (a(0) - 0.5) * 0.9 + turn * (0.3 + 0.04 * a(2)) * t
		local r = lane + 0.5 * sin(t * 0.7 + 6 * a(3))
		local minnow = kind == "minnow"
		return sin(at) * r, cos(at) * r, 0.14 + (if kind == "angelfish" then 0.2 else 0) + 0.1 * a(4) + 0.07 * sin(t * 0.9 + 6 * a(5)),
			(if minnow then 0.8 else 1.1) * hop(if minnow then 2.1 else 1.5, 8, 6), nil, nil
	end
	-- pool-life.mjs:493 centre: where one is at a wave age → x, y, z, size, its turn in place (nil when it is not in the pool)
	local function centre(kind, cycle, i, n, age)
		local begin, finish = LIFE_IN + GAP * i, Tide.DRAIN + 5 + 5 * scatter(cycle, i, 9)
		if age < begin or age >= finish then return nil end
		local x, z, under, leap, afloat, still = track(kind, cycle, i, n, age)
		local size = 1
		if age > Tide.DRAIN then
			-- (Round and down the drain.)
			local k = smooth((age - Tide.DRAIN - 0.4) / (finish - Tide.DRAIN - 0.4))
			local r, at = sqrt(x * x + z * z) * (1 - k), math.atan2(x, z) + 7 * k * k
			x, z = sin(at) * r, cos(at) * r
			size = math.min(1, r / 1.6 + 0.08)
			leap *= 1 - k
		end
		-- (In over the lip at the wave's bearing, and from the splash out to its round.)
		local from = Wash.angle(cycle) + (scatter(cycle, i, 7) - 0.5) * 1.1
		local s, c = sin(from), cos(from)
		local out = smooth((age - begin - HOP) / SETTLE)
		x, z = s * LAND + (x - s * LAND) * out, c * LAND + (z - c * LAND) * out
		leap *= out
		local floorAt, top = Wash.bed(sqrt(x * x + z * z)), Wash.pool(age, x, z)
		local y
		if top and top - floorAt > 0.12 then
			y = if afloat then top + afloat - 0.1 else math.max(floorAt + 0.1, top - under) + leap
			if age > Tide.DRAIN then size = math.min(size, (top - floorAt - 0.1) / 0.8) end
		elseif age > Tide.DRAIN then
			return nil -- (the water has left it)
		else
			y = floorAt + 0.15
		end
		local k = (age - begin) / HOP
		if k < 1 then
			local sx, sz, sy = s * (INNER - 0.2), c * (INNER - 0.2), Wash.WALK_Y + 0.5
			x, z = sx + (x - sx) * k, sz + (z - sz) * k
			y = sy + (y - sy) * k * k + 1.1 * 4 * k * (1 - k)
			size = math.min(1, 0.4 + k * 1.5)
		end
		return x, y, z, size, still
	end
	local animals, castCycle = {}, nil
	local function clearAnimals()
		for _, a in animals do
			for _, p in a.parts do p.part:Destroy() end
		end
		table.clear(animals)
		castCycle = nil
	end
	local function makeAnimals(cycle)
		clearAnimals()
		castCycle = cycle
		local first = {}
		for i, kind in poolCast(cycle) do
			first[kind] = first[kind] or i
			local made = { kind = kind, i = i - 1, n = i - first[kind], parts = {}, scale = 0, shown = false }
			for _, def in KINDS[kind].parts do
				local p = block(def[1], Vector3.one, def[2])
				p.Name = kind
				if kind == "jellyfish" and def[1] == "Orb" then p.Transparency = 0.3 end
				table.insert(made.parts, { part = p, size = def[3], at = def[4].Position, turn = def[4].Rotation, joint = def[5] })
			end
			table.insert(animals, made)
		end
	end
	local function life(cycle, age)
		if age < LIFE_IN or age >= Tide.END then
			if castCycle then clearAnimals() end
			return
		end
		if castCycle ~= cycle then makeAnimals(cycle) end
		for _, a in animals do
			local kind = KINDS[a.kind]
			local x, y, z, size, still = centre(a.kind, cycle, a.i, a.n, age)
			if not x or size <= 0.02 then
				if a.shown then
					a.shown = false
					for _, p in a.parts do p.part.Parent = nil end
				end
				continue
			end
			-- (Heading is to where it will be a moment on: a leap noses over and a turn is followed.)
			local nx, ny, nz = centre(a.kind, cycle, a.i, a.n, age + 0.06)
			if not nx then nx, ny, nz = x, y, z end
			local dx, dy, dz = nx - x, ny - y, nz - z
			local run = sqrt(dx * dx + dz * dz)
			local yaw = if still then still * age + a.i * 1.7 else math.atan2(dx, dz)
			local pitch = if a.kind == "duck" or still then 0 else -clamp(math.atan2(dy, math.max(run, 0.02)), -1.2, 1.2)
			local k = size * kind.big
			local body = CFrame.new(Vector3.new(x, y, z) * METRE) * CFrame.Angles(0, yaw, 0) * CFrame.Angles(pitch, 0, 0)
			local sized = math.abs(k - a.scale) > 0.02
			if sized then a.scale = k end
			local swing = nil
			if kind.joints then
				swing = {}
				for j, joint in kind.joints do
					local by = joint[3] * sin(age * joint[4])
					local about = CFrame.new(joint[1] * (a.scale * METRE))
					swing[j] = body * about * (if joint[2] == "x" then CFrame.Angles(by, 0, 0) elseif joint[2] == "y" then CFrame.Angles(0, by, 0) else CFrame.Angles(0, 0, by)) * about:Inverse()
				end
			end
			for _, p in a.parts do
				if sized then p.part.Size = p.size * (a.scale * METRE) end
				p.part.CFrame = (if p.joint then swing[p.joint] else body) * CFrame.new(p.at * (a.scale * METRE)) * p.turn
				if not a.shown then p.part.Parent = folder end
			end
			a.shown = true
		end
	end

	-- 🫧 Bubbles (water-motion.mjs:39 bubble, :94 their step, :243 a swimmer's breath). The newest 48.
	local PEARL = { 0x86cad3, 0xd9f9ff, 0xffffff, 0xc0f7fe, 0x73acbe, 0x5799ad, 0x9de5ef, 0x57a2b3 } -- water-motion.mjs:25
	local bubbles, spare, breath = {}, {}, setmetatable({}, { __mode = "k" })
	local function bubble(x, y, z, size, vx, vz)
		if #bubbles >= 48 then
			local gone = table.remove(bubbles, 1)
			gone.part.Parent = nil
			table.insert(spare, gone.part)
		end
		local p = table.remove(spare)
		if not p then
			p = block("Block", Vector3.one, Color3.new(1, 1, 1))
			p.Shape, p.Name, p.Transparency = Enum.PartType.Ball, "Bubble", 0.25
		end
		p.Color = hex(PEARL[math.random(#PEARL)])
		table.insert(bubbles, { part = p, x = x, y = y, z = z, size = size, vx = vx, vz = vz, vy = 0.22 + size * 16, life = 2.8 })
	end
	local function breathe(age, now)
		for _, player in Players:GetPlayers() do
			local body = player.Character
			local head, root, human = body and body:FindFirstChild("Head"), body and body:FindFirstChild("HumanoidRootPart"), body and body:FindFirstChildOfClass("Humanoid")
			if head and root and human and human.Health > 0 and now >= (breath[body] or 0) then
				local at = head.Position * 0.3
				local level = Wash.pool(age, at.X, at.Z)
				-- (A swimmer, by client/Sea.luau's rule for deep water, with the eye under.)
				if level and at.Y < level and level - Wash.bed(sqrt(at.X * at.X + at.Z * at.Z)) >= Tide.SWIM then
					breath[body] = now + 0.095
					local look = root.CFrame.LookVector
					for _ = 1, 4 do
						bubble(at.X + look.X * 0.22 + (math.random() - 0.5) * 0.36, at.Y - math.random() * 0.4, at.Z + look.Z * 0.22 + (math.random() - 0.5) * 0.36,
							0.014 + 0.037 * math.random(), math.random() - 0.5, math.random() - 0.5)
					end
				end
			end
		end
	end
	local function rise(age, dt)
		local flow, drag = Tide.drain(age), exp(-5 * dt)
		for i = #bubbles, 1, -1 do
			local b = bubbles[i]
			b.life -= dt
			local cx, cz = nil, nil
			if flow > 0 then cx, cz = Wash.current(age, b.x, b.z) end
			b.vx *= drag
			b.vz *= drag
			b.x += ((cx or 0) + b.vx + 0.06 * sin(9 * b.life + b.z)) * dt
			b.z += ((cz or 0) + b.vz + 0.06 * cos(8 * b.life + b.x)) * dt
			local r = sqrt(b.x * b.x + b.z * b.z)
			-- (Air drawn into the grate is lost.)
			local inlet = math.abs(r - Wash.DRAIN_RADIUS)
			b.y += (b.vy - (if cx then flow * 2.6 / (1 + 12 * inlet * inlet) else 0)) * dt
			local level = Wash.pool(age, b.x, b.z)
			if b.life <= 0 or not level or b.y < Wash.bed(r) then
				b.part.Parent = nil
				table.insert(spare, b.part)
				table.remove(bubbles, i)
			else
				if b.y >= level - b.size * 0.3 then
					-- (It breaks through, rests on the water and pops.)
					b.y, b.life = level, math.min(b.life, 0.18)
				end
				local wide = 2 * b.size * unit(b.life / 0.14) * METRE
				b.part.Size = Vector3.new(wide, wide, wide)
				b.part.Position = Vector3.new(b.x, b.y, b.z) * METRE
				if b.part.Parent ~= folder then b.part.Parent = folder end
			end
		end
	end

	local PERIOD, APPROACH = Tide.PERIOD, 24 -- bowl-ship.mjs:45
	local waveAt, seaAt = 0, 0
	local cost, costs = 0, 0
	Run.Heartbeat:Connect(function(dt)
		local began = os.clock()
		local cycle, age = Tide.now()
		local camera = workspace.CurrentCamera
		eye, ahead = camera.CFrame.Position * 0.3, camera.CFrame.LookVector
		local clock = workspace:GetServerTimeNow() % 86400

		-- The oil: made as its wave nears, drawn while its lip is in the bowl.
		local burning = Wash.oilWave(cycle) and age >= 4.97 and age < 11
		if (Wash.oilWave(cycle) and age < 11) or (Wash.oilWave(cycle + 1) and age > PERIOD - APPROACH) then makeFlame() end
		if flame then
			local shown = burning and shapeFlame(flame, cycle, age)
			if shown then paintFlame(flame, age) end
			if shown ~= (flame.part.Parent ~= nil) then flame.part.Parent = if shown then folder else nil end
			-- (sound: rax sfx.mjs foghorn, twice and shorter for a burning wave, :2085; not played here)
		end

		-- Mist: the wave's twenty times a second, the open sea's ten.
		if began - waveAt >= 1 / 20 then
			waveAt = began
			-- (The wave that is coming is already offshore: bowl-ship.mjs:47 incomingWave.)
			local t, c = age, cycle
			if age >= PERIOD - APPROACH then t, c = age - PERIOD, cycle + 1 end
			if t >= 1 and t <= 13 then
				spindrift(c, t, clock)
				washMist(c, t)
			end
			settle(waveMist)
		end
		if began - seaAt >= 1 / 10 then
			seaAt = began
			seaSpray(age, clock)
			settle(seaMist)
		end

		layPipe(cycle)
		if (age >= Tide.FULL and age <= SPRAY_END + 0.1) or (specks[1] and specks[1].Parent) then jet(cycle, age) end
		life(cycle, age)
		if Tide.level(age) > 0 then breathe(age, began) end
		if #bubbles > 0 then rise(age, math.min(dt, 0.1)) end

		cost, costs = cost + (os.clock() - began) * 1000, costs + 1
		if costs >= 600 then
			if tell then tell:FireServer(string.format("sealife cost %.2f ms a frame", cost / costs)) end
			cost, costs = 0, 0
		end
	end)
end
