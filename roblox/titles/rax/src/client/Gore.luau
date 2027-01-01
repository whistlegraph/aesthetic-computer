--!native
-- 🩸 What a death leaves on a screen, by rax's rules (rax/gore.mjs): pieces thrown as a firework (:317),
-- each one falling at 18 m/s², keeping 0.65 of its speed off a surface and lying still under 0.6 m/s;
-- drops of blood falling at 22 m/s² and slowed 0.6 a second across; and splats that stay 40 s and shrink
-- over their last 6. The caps are rax's for pieces (48) and splats (96); drops are capped at 160, not 380.
-- A zombie's own body is the room's (server/Horde.luau): this is the blood and the meat off it.
local Run = game:GetService("RunService")
local METRE = 1 / 0.3
local PIECES, DROPS, SPLATS = 48, 160, 96
-- (Not rax's reds: here what flies is rainbow, rax's own seven (skate-bowl.mjs RAINBOW), and what it leaves is
-- black ink that is gone in six seconds. Red blood that splatters and stains is "realistic" by Roblox's content
-- ratings and shuts a room to players under 16; blood of an unnatural colour is not.)
local BLOOD = { Color3.fromHex("ff2048"), Color3.fromHex("ff8700"), Color3.fromHex("ffdf00"), Color3.fromHex("36e740"), Color3.fromHex("00dfff"), Color3.fromHex("315cff"), Color3.fromHex("bf3dff") }
local INK = { Color3.fromHex("0c0c10"), Color3.fromHex("15151b"), Color3.fromHex("1d1b24") }
local STAYS, FADES = 6, 2
local HEAD = { "b3202a", "7d141c", "b3202a", "f2f2f2", "10131c", "fff3c4" } -- (the red head's colours, for every kind: view.mjs:3749)
local MEAT = { "ff2048", "ff8700", "ffdf00", "36e740", "00dfff", "315cff", "bf3dff" }

local Gore = {}
local folder, pieces, drops, splats, params = nil, {}, {}, {}, nil
local rnd = function(a, b) return a + math.random() * (b - a) end

local function block(size, color)
	local p = Instance.new("Part")
	p.Size, p.Color, p.Material = size, color, Enum.Material.SmoothPlastic
	p.Anchored, p.CanCollide, p.CanQuery, p.CanTouch, p.CastShadow = true, false, false, false, false
	p.TopSurface, p.BottomSurface = Enum.SurfaceType.Smooth, Enum.SurfaceType.Smooth
	p.Parent = folder
	return p
end

local function splat(at, normal, size)
	if #splats >= SPLATS then table.remove(splats, 1).part:Destroy() end
	local wide = (0.5 + math.random() * 0.9) * size * 0.42 * METRE
	local p = block(Vector3.new(0.04, wide, wide * rnd(0.7, 1.1)), INK[math.random(3)])
	p.Shape = Enum.PartType.Cylinder
	p.CFrame = CFrame.lookAlong(at + normal * 0.03, normal) * CFrame.Angles(0, math.pi / 2, rnd(0, 6.28))
	table.insert(splats, { part = p, born = os.clock(), size = p.Size })
end

local function drop(at, vel, size)
	if #drops >= DROPS then table.remove(drops, 1).part:Destroy() end
	local s = (0.5 + math.random() * 0.8) * (size or 1) * 0.05 * METRE
	local p = block(Vector3.new(s, s, s), BLOOD[math.random(#BLOOD)])
	p.Position = at
	table.insert(drops, { part = p, at = at, vel = vel, born = os.clock(), size = size or 1 })
end

local function piece(at, vel, size, color, trail, kind)
	if #pieces >= PIECES then table.remove(pieces, 1).part:Destroy() end
	local p = block(size, color)
	p.Position = at
	table.insert(pieces, { part = p, at = at, vel = vel, spin = Vector3.new(rnd(-8, 8), rnd(-8, 8), rnd(-8, 8)), turn = CFrame.Angles(rnd(0, 6), rnd(0, 6), rnd(0, 6)),
		born = os.clock(), life = 5, trail = trail and 0.8 or 0, next = 0, kind = kind, bounces = 0, resting = false })
end

-- Pieces thrown evenly over a sphere (gore.mjs firework). All in studs.
local function firework(at, way, off, count, speed, each, blood)
	local turn, lean = math.random() * 6.283, (way * 3 - off * 2.5) * METRE
	for i = 0, count - 1 do
		local y = 1 - 2 * (i + 0.5) / count
		local r, a = math.sqrt(1 - y * y), turn + i * 2.399963
		local out = Vector3.new(r * math.cos(a), y, r * math.sin(a))
		each(at + out * 0.15 * METRE, lean + out * speed * rnd(0.75, 1.25) * METRE, i)
	end
	for _ = 1, blood do
		local out = Vector3.new(rnd(-1, 1), rnd(-1, 1), rnd(-1, 1))
		drop(at, lean + (if out.Magnitude > 0 then out.Unit else Vector3.yAxis) * speed * rnd(0.3, 1) * METRE)
	end
end

local function step(dt)
	local now = os.clock()
	for i = #pieces, 1, -1 do
		local g = pieces[i]
		if now - g.born > g.life then
			g.part:Destroy()
			table.remove(pieces, i)
		elseif not g.resting then
			g.vel -= Vector3.new(0, 18 * METRE * dt, 0)
			local move = g.vel * dt
			local hit = workspace:Raycast(g.at, move, params)
			if hit then
				local speed = g.vel.Magnitude / METRE
				g.at = hit.Position + hit.Normal * 0.08
				g.vel = (g.vel - 2 * g.vel:Dot(hit.Normal) * hit.Normal) * 0.65
				g.spin = Vector3.new(rnd(-7, 7), rnd(-7, 7), rnd(-7, 7))
				g.bounces += 1
				if speed > 2.5 and g.kind ~= "dry" then splat(hit.Position, hit.Normal, if g.kind == "bit" then 0.5 else 0.7) end
				if g.vel.Magnitude / METRE < 0.6 and hit.Normal.Y > 0.5 then g.resting = true end
			else
				g.at += move
			end
			g.turn *= CFrame.Angles(g.spin.X * dt, g.spin.Y * dt, g.spin.Z * dt)
			g.part.CFrame = CFrame.new(g.at) * g.turn
			if g.trail > 0 and now - g.born < g.trail and now >= g.next then
				g.next = now + 0.08
				drop(g.at, g.vel * 0.3)
			end
			if g.at.Y < -300 then g.life = 0 end
		end
	end
	local drag = math.exp(-0.6 * dt)
	for i = #drops, 1, -1 do
		local d = drops[i]
		d.vel = Vector3.new(d.vel.X * drag, d.vel.Y - 22 * METRE * dt, d.vel.Z * drag)
		local move = d.vel * dt
		local hit = workspace:Raycast(d.at, move, params)
		if hit or now - d.born > 4 or d.at.Y < -300 then
			if hit and math.random() < 0.3 then splat(hit.Position, hit.Normal, 0.35 * d.size) end
			d.part:Destroy()
			table.remove(drops, i)
		else
			d.at += move
			d.part.Position = d.at
		end
	end
	for i = #splats, 1, -1 do
		local s = splats[i]
		local age = now - s.born
		if age > STAYS then
			s.part:Destroy()
			table.remove(splats, i)
		elseif age > STAYS - FADES then
			local k = (STAYS - age) / FADES
			s.part.Size = Vector3.new(s.size.X, s.size.Y * k, s.size.Z * k)
		end
	end
end

local function ready()
	if folder then return end
	folder = Instance.new("Folder")
	folder.Name, folder.Parent = "Gore", workspace
	params = RaycastParams.new()
	params.FilterType, params.IgnoreWater = Enum.RaycastFilterType.Exclude, true
	Run.RenderStepped:Connect(function(dt)
		local list = { folder }
		for _, name in { "Horde", "Heads", "Bodies" } do
			local f = workspace:FindFirstChild(name)
			if f then table.insert(list, f) end
		end
		for _, player in game:GetService("Players"):GetPlayers() do
			if player.Character then table.insert(list, player.Character) end
		end
		params.FilterDescendantsInstances = list
		step(math.min(dt, 0.05))
	end)
end

-- A zombie shot dead (view.mjs:3734): 26 drops off the round's way, and five pieces of meat at 5 m/s that leave no trail.
function Gore.zombie(at, way)
	ready()
	for _ = 1, 26 do
		drop(at, (Vector3.new(rnd(-2.5, 2.5), rnd(0, 4), rnd(-2.5, 2.5)) + way * rnd(2, 6)) * METRE)
	end
	firework(at, way, Vector3.zero, 5, 5, function(from, vel)
		local s = rnd(0.6, 1.4) * 0.14 * METRE
		piece(from, vel, Vector3.new(s, s * 0.7, s), Color3.fromHex(MEAT[math.random(#MEAT)]), false, "meat")
	end, 0)
end

-- A head burst (view.mjs:3749): 14 cubes of 0.13 m in the red head's colours, 32 drops, at 8 m/s.
function Gore.pop(at)
	ready()
	firework(at, Vector3.zero, Vector3.zero, 14, 8, function(from, vel, i)
		local s = 0.13 * METRE
		piece(from, vel, Vector3.new(s, s, s), Color3.fromHex(HEAD[i % #HEAD + 1]), true, "bit")
	end, 32)
end

-- A stump bleeding (gore.mjs:260) for 3.2 s: a heart at 1.7 Hz, 40% of each beat on.
function Gore.bleed(part, seconds)
	ready()
	local born = os.clock()
	task.spawn(function()
		while part.Parent and os.clock() - born < seconds do
			local left = 1 - (os.clock() - born) / seconds
			local beat = if ((os.clock() - born) * 1.7) % 1 < 0.4 then 1 else 0
			local flying = if part.AssemblyLinearVelocity.Magnitude > 4 then 1 else 0
			local n = (26 * flying + 34 * beat * left) * left * 0.05
			for _ = 1, math.floor(n + math.random()) do
				drop(part.Position, part.AssemblyLinearVelocity * 0.5 + Vector3.new(rnd(-1, 1), rnd(0.5, 2.5), rnd(-1, 1)) * METRE * (0.4 + beat))
			end
			task.wait(0.05)
		end
	end)
end

return Gore
