--!native
-- 🌊 The wave in the bowl, on this screen (rax/bowl-ship.mjs, bowl-wash.mjs, basement.mjs floatInPool):
--   the water    a disc at the tide's level, out to where the bank meets it, dipping over the drain as it
--                empties (drainSurface); in rax's water colours, and the wave's dye let in at its port,
--                spreading 1.55 m/s and turned by the drain (pipeInk).
--   swimming     where the water is 1.22 m deep or more a body floats, its eye 0.48 m over the surface, on
--                a spring of 6.5 (floatInPool); it moves 2.4 m/s; A leaps out at 12 m/s.
--   the patina   the stones keep the dye of the last four waves in rings (poolPatina, tideMark), the newest
--                coming in as its water drains.
-- Not here: the wave's burning oil, the lean of the pool with the sea, mist, fish, diving, wading's drag, the iris over the mat and its clock, the skimboard.
return function(shared)
	local Run, Input, Assets = game:GetService("RunService"), game:GetService("UserInputService"), game:GetService("AssetService")
	local Tide, Stones = require(shared:WaitForChild("Tide")), require(shared:WaitForChild("Stones"))
	local me = game:GetService("Players").LocalPlayer
	local METRE = 1 / 0.3
	local function rgb(n) return bit32.rshift(n, 16) / 255, bit32.band(bit32.rshift(n, 8), 255) / 255, bit32.band(n, 255) / 255 end

	-- 🌊 The water is one picture on one sheet (rax/bowl-ship.mjs oceanPixel, pipePlume, frontHeight):
	--   the sheet    before the pool, a wave runs in across the bowl from the wave's bearing at 6.1 m/s, a
	--                crest of 0.83 m behind its edge and a spill of up to 3.1 m where it comes over the rim,
	--                leaving a film on the stones; then the pool rises under it.
	--   the picture  128 pixels across the bowl, each one the water there: clear (three eighths there) and
	--                deep blue to aqua, foam where it is shallow and at the wave's edge, and the dye as a
	--                folded plume from its port, which thickens the water to full.
	-- rax lights the water by the eye and the sun, a pixel of the screen at a time; this is a pixel of
	-- the bowl at a time, without the reflections.
	local SIZE, SPAN = 128, 16.4
	local RINGS, SECTORS = 14, 48
	local STEP = -math.pi * (3 - math.sqrt(5))
	local smooth = Tide.smooth
	local function lattice(ix, iz, seed)
		local n = bit32.bxor(ix * 374761393 + iz * 668265263, seed * 1274126177)
		n = bit32.bxor(n, bit32.rshift(n, 13)) * 1274126177
		return bit32.band(bit32.bxor(n, bit32.rshift(n, 16)), 0xffff) / 0xffff
	end
	-- (seaNoise: smooth noise, −0.5 to 0.5)
	local function noise(x, z, seed)
		local ix, iz = math.floor(x), math.floor(z)
		local fx, fz = x - ix, z - iz
		local ux, uz = fx * fx * (3 - 2 * fx), fz * fz * (3 - 2 * fz)
		local a, b, c, d = lattice(ix, iz, seed), lattice(ix + 1, iz, seed), lattice(ix, iz + 1, seed), lattice(ix + 1, iz + 1, seed)
		return (a + (b - a) * ux) + ((c + (d - c) * ux) - (a + (b - a) * ux)) * uz - 0.5
	end
	local function bedAt(r) return if r < 14 then Stones.height(math.min(r, 13.6)) else 4.1 end
	-- → the water's top at a place, or nil where there is none; and how much of the wave's crest is there
	local function surface(x, z, r, age, level, angle, flow)
		local bed = bedAt(r)
		local fill = nil
		if r < 14 and level > bed then
			fill = level - math.min(0.32, 0.16 * level) * flow * flow / (1 + r * r / (3.6 * 3.6))
		end
		if age < 4 or age >= 13 or r >= SPAN then
			return if fill and fill > bed then fill else nil, 0, bed
		end
		local along = x * math.sin(angle) + z * math.cos(angle)
		local a = age - (4.55 + (SPAN - along) / 6.1)
		if a <= 0 then return if fill and fill > bed then fill else nil, 0, bed end
		local wet = smooth(a / 0.48)
		local crest = 0.83 * math.exp(-((a - 0.42) ^ 2) / 0.13)
		local spill = 3.1 * math.exp(-((age - 5.55) ^ 2) / 1.7) * math.max(0, along / SPAN) ^ 3
		local film = (bed + 0.34 / (1 + bed)) * (1 - smooth((age - 10) / 3))
		local top = wet * (math.max(fill or -1e9, film) + crest + spill) + (1 - wet) * (bed - 0.075)
		return if top > bed + 0.01 then top else nil, crest / 0.83 + spill / 3.1, bed
	end
	local function plume(x, z, cycle, age)
		local t = age - Tide.DYE
		if t <= 0 or age >= Tide.END then return 0 end
		local spin = math.max(age - Tide.DRAIN, 0) * 9 / (3 + x * x + z * z)
		local px, pz = Tide.port(cycle)
		local vx = math.cos(spin) * x + math.sin(spin) * z - px * Tide.DYE_X
		local vz = math.cos(spin) * z - math.sin(spin) * x - pz * Tide.DYE_X
		local spread = t * 1.55
		local u, w = noise(vx + t * 0.34, vz + t * 0.14, 13), noise(vz - t * 0.23, vx + t * 0.18, 16)
		local reach = math.min(4.5, spread * 0.94)
		local fx, fz = vx + reach * u, vz + reach * w
		local detail = noise(fx - 0.2 * t, fz - 0.09 * t, 39)
		local band = math.sqrt(fx * fx + fz * fz) + 1.65 * detail - spread
		local grain, dust = noise((fx - 0.16 * t) * 3, (fz - 0.06 * t) * 3, 596), noise(fx + 0.07 * t, fz + 0.12 * t, 193)
		local soft = 1 - smooth((band + 2.2) / 3.4)
		local mist = soft * math.sqrt(soft)
		local edge = smooth((mist + 0.83 * grain + 0.4 * dust - 0.28) / 0.16)
		edge = (edge + (1 - edge) * mist) * (1 - smooth((band - 0.7) / 1.6))
		local thick = math.clamp(0.86 + 0.18 * u + 0.16 * w + 0.24 * detail + 0.15 * grain, 0.34, 1)
		return edge * thick * smooth(t / 0.45) * (1 - smooth((age - (Tide.END - 5)) / 5))
	end

	local image, pixels = nil, buffer.create(SIZE * SIZE * 4)
	local Slim = require(script.Parent:WaitForChild("Slim"))
	local mesh, part, spots = Slim.new(), nil, {}
	local function spot(x, z, y)
		local s = { x = x, z = z, r = math.sqrt(x * x + z * z), v = mesh:AddVertex(Vector3.new(x, y, z) * METRE), uv = mesh:AddUV(Vector2.new(0.5 + x / (2 * SPAN), 0.5 + z / (2 * SPAN))) }
		table.insert(spots, s)
		return #spots
	end
	local function at(ring, s) return if ring == 0 then 1 else 2 + (ring - 1) * SECTORS + s % SECTORS end
	spot(0, 0, 3)
	for ring = 1, RINGS do
		for s = 0, SECTORS - 1 do
			local a, r = s / SECTORS * 2 * math.pi, ring / RINGS * SPAN
			spot(math.cos(a) * r, math.sin(a) * r, if ring == RINGS then -3 else 0)
		end
	end
	local function tri(a, b, c) mesh:SetFaceUVs(mesh:AddTriangle(spots[a].v, spots[b].v, spots[c].v), { spots[a].uv, spots[b].uv, spots[c].uv }) end
	for s = 0, SECTORS - 1 do
		tri(1, at(1, s + 1), at(1, s))
		for ring = 1, RINGS - 1 do
			tri(at(ring, s), at(ring, s + 1), at(ring + 1, s + 1))
			tri(at(ring, s), at(ring + 1, s + 1), at(ring + 1, s))
		end
	end
	-- (Tried a few times: a room just begun can refuse a mesh or a skin, and then there was no water at all.
	-- The sheet stays in the world once made; between waves its picture is clear.)
	mesh = Slim.fix(mesh) -- (client/Slim.luau)
	local made, why
	for _ = 1, 6 do
		made, why = pcall(function()
			image = image or Assets:CreateEditableImage({ Size = Vector2.new(SIZE, SIZE) })
			local sheet = Assets:CreateMeshPartAsync(Content.fromObject(mesh.mesh))
			sheet.Name, sheet.Anchored, sheet.CanCollide, sheet.CanQuery, sheet.CanTouch, sheet.CastShadow = "Sea", true, false, false, false, false
			sheet.DoubleSided, sheet.Color, sheet.Material = true, Color3.new(1, 1, 1), Enum.Material.SmoothPlastic
			local skin = Assets:CreateSurfaceAppearanceAsync({ ColorMap = Content.fromObject(image) })
			skin.AlphaMode = Enum.AlphaMode.Transparency
			skin.Parent = sheet
			sheet.CFrame, sheet.Parent = CFrame.new(0, 0, 0), workspace
			part = sheet
		end)
		if made then break end
		warn("rax sea: " .. tostring(why))
		task.wait(2)
	end
	local tell = shared:FindFirstChild("Tell")
	if tell then tell:FireServer("sea " .. (if made then "ok" else "no water: " .. tostring(why):sub(1, 120))) end

	-- The picture is made a quarter of its rows a frame, and sent when it is whole; the sheet is shaped then too.
	local row, pass = 0, nil
	local function draw(cycle, age, level, t)
		if row == 0 then pass = { cycle = cycle, age = age, level = level, angle = math.pi - cycle * STEP, flow = Tide.drain(age), t = t } end
		local q = pass
		local ink = Tide.ink(q.cycle)
		local ir, ig, ib = bit32.rshift(ink, 16), bit32.band(bit32.rshift(ink, 8), 255), bit32.band(ink, 255)
		for y = row, math.min(SIZE, row + SIZE / 4) - 1 do
			local z = ((y + 0.5) / SIZE * 2 - 1) * SPAN
			for x = 0, SIZE - 1 do
				local wx = ((x + 0.5) / SIZE * 2 - 1) * SPAN
				local r = math.sqrt(wx * wx + z * z)
				local top, crest, bed = nil, 0, 0
				if r < SPAN then top, crest, bed = surface(wx, z, r, q.age, q.level, q.angle, q.flow) end
				local i = (y * SIZE + x) * 4
				if not top then
					buffer.writeu32(pixels, i, 0)
				else
					local depth = top - bed
					local wind = noise(wx * 0.55 + q.t * 0.31, z * 0.55 - q.t * 0.22, 7)
					local shear = noise(wx * 1.7 - q.t * 0.4, z * 1.7 + q.t * 0.27, 23)
					local scatter = math.clamp(0.5 + 0.55 * wind + 0.3 * shear + 0.12 * math.sin(1.3 * wx + z + 4 * q.t), 0, 1)
					scatter *= scatter
					local cr, cg, cb = 0.012, 0.14 + 0.54 * scatter, 0.24 + 0.45 * scatter
					local foam = math.clamp((1 - smooth(depth / 0.2)) * (0.55 + 0.9 * (shear + 0.5)) + crest * (0.5 + 0.8 * (wind + 0.5)) + smooth((wind + shear - 0.42) / 0.2) * 0.5, 0, 1)
					local dye = if r < 14 and depth > 0.05 then plume(wx, z, q.cycle, q.age) else 0
					local k = 0.94 * dye
					cr, cg, cb = cr * (1 - k) + ir / 255 * k, cg * (1 - k) + ig / 255 * k, cb * (1 - k) + ib / 255 * k
					cr, cg, cb = cr + (0.78 - cr) * foam, cg + (0.975 - cg) * foam, cb + (0.98 - cb) * foam
					local alpha = math.min(8, 3 + math.floor(3 * foam + 3.6 * dye + 1.2 * math.min(1, depth / 2.55))) / 8
					buffer.writeu8(pixels, i, math.floor(cr * 255))
					buffer.writeu8(pixels, i + 1, math.floor(cg * 255))
					buffer.writeu8(pixels, i + 2, math.floor(cb * 255))
					buffer.writeu8(pixels, i + 3, math.floor(alpha * 255))
				end
			end
		end
		row += SIZE / 4
		if row >= SIZE then
			row = 0
			image:WritePixelsBuffer(Vector2.zero, Vector2.new(SIZE, SIZE), pixels)
			for _, s in spots do
				local top, _, bed = surface(s.x, s.z, math.min(s.r, SPAN - 0.01), q.age, q.level, q.angle, q.flow)
				local ripple = if top then 0.012 * (math.sin(1.3 * s.x + s.z + 4 * q.t) + math.sin(1.7 * s.z - s.x - 3 * q.t + 0.9 * math.cos(s.z + 0.6 * q.t))) else 0
				mesh:SetPosition(s.v, Vector3.new(s.x, (top or (bed - 0.06)) + ripple, s.z) * METRE)
			end
		end
	end

	-- 🪨 The stones' patina: what the last four waves left (poolPatina). t is how far the newest has drained.
	local function hash(x, z) return (math.sin(x * 127.1 + z * 311.7) * 43758.5453) % 1 end
	local function mark(r, ink, phase, grain)
		local d = math.abs((r * (0.29 + 0.21 * phase) + 0.12 * math.sin(r * 1.3 + phase * 6.283185) + phase + 0.5) % 1 - 0.5)
		local edge, band = 1 - Tide.smooth((d - 0.008) / 0.038), 1 - Tide.smooth((d - 0.03) / 0.19)
		local rim = 1 - Tide.smooth((math.abs(r - 13.18 + 0.16 * phase) - 0.025) / 0.165)
		local amount = 0.24 + (0.38 * edge + 0.19 * band + 0.45 * rim) * (0.78 + 0.44 * grain)
		local cr, cg, cb = rgb(ink)
		return cr * amount, cg * amount, cb * amount, amount
	end
	local function patina(cycle, t)
		if not Stones.tint then return end
		local weights = { t, 1 - 0.52 * t, 0.48 - 0.28 * t, 0.2 * (1 - t) }
		Stones.tint(function(x, z, stone)
			local radius = math.sqrt(x * x + z * z)
			if radius > 13.48 then return stone end
			local grain = hash(x * 94, z * 94) - 0.5
			local r = radius + 0.32 * (hash(math.floor(x * 1.2), math.floor(z * 1.2)) - 0.5) + 0.06 * grain
			local sr, sg, sb, sa = 0, 0, 0, 0
			for n, w in weights do
				local c = cycle - (n - 1)
				local mr, mg, mb, ma = mark(r, Tide.ink(c), (c % 12) / 12, grain)
				sr, sg, sb, sa = sr + mr * w, sg + mg * w, sb + mb * w, sa + ma * w
			end
			local strength = math.min(0.89, sa) * (1 - Tide.smooth((radius - 13.29) / 0.19))
			local k = 1 / math.max(sa, 0.001)
			return stone:Lerp(Color3.new(math.min(1, sr * k * (0.26 + 0.74 * stone.R)), math.min(1, sg * k * (0.26 + 0.74 * stone.G)), math.min(1, sb * k * (0.26 + 0.74 * stone.B))), strength)
		end)
	end

	-- 🔊 The wave's sounds (rax/sfx.mjs breaker, drain, waterAt): the foghorn 7 s before it, the wave's bed as it
	-- comes in, the drain's bell at 42 s and the drain's bed until the bowl is dry. And an ear under the water
	-- hears everything dulled: rax's mixer (client/Audio.luau) is told how far under the ear is (all of it 0.35 m down).
	-- All of these are in the room's air (sfx.mjs:2106, 2178, 2214). The drain's bell and bed are heard from the
	-- grate at the bowl's middle, full to 4 m and to 2 m. The wave's bed and the foghorn have no place here: rax's
	-- bed is two ends of the crest, each full to 14 m, that move with it.
	local Audio = require(script.Parent:WaitForChild("Audio"))
	local heard = require(shared:WaitForChild("Baked")).sounds or {}
	local GRATE = Vector3.new(0, 0.02, 0) * METRE
	local function loop(name, at, ref)
		return Audio.loop(name, { at = at, ref = ref, volume = 0, lane = "environment", playing = false })
	end
	local function once(name, volume, at, ref)
		Audio.play(name, { at = at, ref = ref, volume = volume, lane = "environment", life = 4 })
	end
	local waveBed, drainBed, wasAge = loop("waveBed"), loop("drainBed", GRATE, 2), nil
	local function unit(x) return math.clamp(x, 0, 1) end
	local function sounds(age, level)
		if wasAge then
			if wasAge < Tide.PERIOD - 7 and age >= Tide.PERIOD - 7 then once("foghorn", 0.7) end
			if wasAge < Tide.DRAIN and age >= Tide.DRAIN then once("drainBell", 0.5, GRATE, 4) end
		end
		wasAge = age
		if waveBed then
			local strength = unit((age - 1) / 2.4) * unit((12 - age) / 5)
			local foam = unit((age - 3.8) / 1.8) * unit((10 - age) / 3)
			waveBed.volume(strength * 0.9)
			waveBed.speed(0.84 + 0.14 * foam)
			waveBed.run(strength > 0)
		end
		if drainBed then
			local flow = if age >= Tide.DRAIN and age < Tide.END then Tide.drain(age) else 0
			drainBed.volume(0.5 * flow ^ (1 / 3))
			drainBed.speed(0.84 + 0.24 * flow - 0.08 * unit(level / Tide.DEEP) + 0.045 * math.sin(3.7 * age))
			drainBed.run(flow > 0)
		end
		local camera = workspace.CurrentCamera
		local ear = camera.CFrame.Position * 0.3
		local wet = if ear.X * ear.X + ear.Z * ear.Z < 13.6 * 13.6 then unit((level - ear.Y) / 0.35) else 0
		Audio.water(wet) -- (rax/sfx.mjs:1040 waterAt, client.mjs:11718)
	end

	local drawn, stained, floating, leapt, vy = 0, nil, false, 0, 0
	local cost, costs = 0, 0
	local wasWet, swum, nextStroke = false, 0, 0
	local function splash(name, power, speed)
		if not heard[name] then return end
		-- (In the room's air, from where the body is, full to 2 m: sfx.mjs:1991, 2000.)
		local root = me.Character and me.Character:FindFirstChild("HumanoidRootPart")
		Audio.play(name, { at = root and root.Position, ref = 2, volume = 0.25 + 1.1 * math.sqrt(power), speed = speed + 0.09 * (math.random() - 0.5), lane = "environment", life = 4 })
	end
	Run.Heartbeat:Connect(function(dt)
		local cycle, age = Tide.now()
		local level, now = Tide.level(age), os.clock()
		sounds(age, level)
		if part and image then
			-- (There is water from the sheet's first edge, 4 s in, until the bowl is dry.)
			if (age >= 4 and age < Tide.END + 1) or row > 0 then
				local began = os.clock()
				draw(cycle, age, level, now)
				cost, costs = cost + (os.clock() - began) * 1000, costs + 1
				if tell and costs >= 600 then
					tell:FireServer(string.format("sea cost %.2f ms a frame", cost / costs))
					cost, costs = 0, 0
				end
			end
		end
		-- (The stain is laid as the water leaves, a step a second, and once when the screen first looks. Before
		-- this wave's water has been, the newest stain is the wave before's.)
		local wet = age >= Tide.DRAIN
		local shown = if wet then cycle else cycle - 1
		local t = if wet then Tide.smooth((age - Tide.DRAIN) / (Tide.END - Tide.DRAIN)) else 1
		local key = shown .. ":" .. math.floor(t * 12)
		if key ~= stained and Stones.tint then
			stained = key
			patina(shown, t)
		end

		-- 🏊 A body in the pool.
		local body = me.Character
		local root, head, human = body and body:FindFirstChild("HumanoidRootPart"), body and body:FindFirstChild("Head"), body and body:FindFirstChildOfClass("Humanoid")
		if not (root and head and human) or human.Health <= 0 or body:GetAttribute("Riding") then
			floating = false
			return
		end
		local p = root.Position * 0.3
		local r = math.sqrt(p.X * p.X + p.Z * p.Z)
		local eye = head.Position.Y * 0.3
		local feet = p.Y - (human.HipHeight + root.Size.Y / 2) * 0.3
		local inPool = r < 13.6 and level - Stones.height(r) >= Tide.SWIM and feet < level - 0.6 and now > leapt
		-- 💦 (water-motion.mjs:201: into the water from a fall, a stroke each 0.52 m swum at the surface and no
		-- more than one in 410 ms, and the leap out. sfx.mjs:1977: a little slower the deeper and the harder.)
		local vel = root.AssemblyLinearVelocity * 0.3
		local flat = math.sqrt(vel.X * vel.X + vel.Z * vel.Z)
		local wetNow = r < 13.6 and feet < level and level - Stones.height(r) > 0.3
		if wetNow and not wasWet and (-vel.Y > 1 or flat > 0.6) then
			local power = math.clamp(0.09 + 0.047 * math.max(0, -vel.Y) + 0.023 * flat, 0, 1)
			splash(if power < 0.34 then "splashJump" else "splashEntry", power, 1.06 - 0.11 - 0.045 * power)
		end
		wasWet = wetNow
		if inPool and floating and eye >= level - 0.12 then
			swum += flat * dt
			if swum > 0.52 then
				swum = 0
				if now >= nextStroke then
					nextStroke = now + 0.41
					splash("splashStroke", 0.12 + 0.28 * math.clamp(flat / 3, 0, 1), 1.06 - 0.11 - 0.045 * 0.3)
				end
			end
		end
		if inPool and not floating then vy = root.AssemblyLinearVelocity.Y * 0.3 end
		floating = inPool
		me:SetAttribute("Swimming", inPool or nil)
		if not inPool then return end
		local pads = Input:GetConnectedGamepads()
		local move = human.MoveDirection
		-- 🤿 Diving (basement.mjs:88): duck held (rax's button 2: B, or C, Shift or Left Ctrl, INPUT.md:110,
		-- :453), or swimming forward with the look more than 25° down.
		local gaze = workspace.CurrentCamera.CFrame.LookVector
		local diving = Input:IsKeyDown(Enum.KeyCode.C) or Input:IsKeyDown(Enum.KeyCode.LeftShift) or Input:IsKeyDown(Enum.KeyCode.LeftControl)
			or (#pads > 0 and Input:IsGamepadButtonDown(pads[1], Enum.KeyCode.ButtonB))
			or (move.X * gaze.X + move.Z * gaze.Z > 0.1 and require(script.Parent.Gait).look.pitch < -math.rad(25))
		-- (basement.mjs:89: the leap is from the surface, and not while diving.)
		if not diving and eye > level and (Input:IsKeyDown(Enum.KeyCode.Space) or (#pads > 0 and Input:IsGamepadButtonDown(pads[1], Enum.KeyCode.ButtonA))) then
			-- (A leaps out.)
			splash("splashJump", math.clamp(0.12 + 0.036 * 12 + 0.13, 0, 1), 1)
			leapt, floating = now + 0.6, false
			root.AssemblyLinearVelocity = Vector3.new(root.AssemblyLinearVelocity.X, 12 * METRE, root.AssemblyLinearVelocity.Z)
			human:ChangeState(Enum.HumanoidStateType.Freefall)
			return
		end
		-- (The spring: the eye to 0.48 m over the water. Diving moves where it rests half a metre down a step
		-- (basement.mjs:98): no lower than an eye's height, 1.55 m, over the bed, nor higher than 0.45 m under.)
		local step = math.min(dt, 1 / 30)
		local rest = if diving then math.max(Stones.height(r) + 1.55, math.min(level - 0.45, eye - 0.5)) else level + 0.48
		vy += (6.5 * 6.5 * (rest - eye) - 2 * 6.5 * vy) * step
		local v = root.AssemblyLinearVelocity
		local keep = 0.88 ^ (step * 60)
		-- (world.mjs:1241: the emptying pool's own way carries a swimmer at half its strength. bowl-ship.mjs:272)
		local cx, cz = require(script.Parent.Wash).current(age, p.X, p.Z)
		local wx, wz = move.X * 2.4 + 0.5 * (cx or 0), move.Z * 2.4 + 0.5 * (cz or 0)
		human:ChangeState(Enum.HumanoidStateType.Freefall)
		root.AssemblyLinearVelocity = Vector3.new(v.X * keep + wx * METRE * (1 - keep), vy * METRE, v.Z * keep + wz * METRE * (1 - keep))
	end)
end
