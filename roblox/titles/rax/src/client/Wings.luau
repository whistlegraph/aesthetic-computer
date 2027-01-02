-- 🦋 The butterfly-wing bag on this screen (rax/wings.mjs; view.mjs:3943 drawWings, :3983 wornWings, :7677 the
-- prize; footwork.mjs:274; sfx.mjs:2461 flap, :2468 flutter). The room keeps who wears one and where the loose
-- ones lie (server/Wings.luau); the numbers and the shapes are rax's own (shared/WingsBaked.luau, which wings.mjs
-- writes from rax's module), and the rules are shared/WingsFly.luau, held to rax's answers.
--
--   the bag     rax's pack and its four wings (wings.mjs:114 wingModel, :154 packModel), each wing one mesh with a
--               colour to a corner, or a plain thin part until that mesh is made and where it cannot be. It hangs from a hinge 0.13 m behind the wearer's back and 0.18 m under its
--               shoulders: the pack lies against the back from there and the straps go over the shoulders and
--               down the chest, so nothing of it floats. rax's trunk is 0.275 m deep from the back to the chest's
--               straps; the straps are made as long as this body's own trunk is deep.
--   the wings   turned back about the hinge and tipped up, a frame at a time: folded and breathing on the ground,
--               spread in the air, one beat back and out at each flap, a fast flutter while gliding, hanging shut
--               when ruined (WingsFly.pose). Their colour goes by how face-on the eye sees each (wings.mjs:148):
--               the wing's part is tinted for it (WingsFly.tints), ten times a second at the most.
--
-- 🧮 What it costs a screen (2027-01-01: a PlayStation 5 fell over loading the room with this in it).
-- It was: a mesh for every wing in every one of its eight colours, 32 for one bag and 128 for the four states
-- of one, each asked for as its colour first came up, so up to 32 were being made at once, each holding one of
-- the screen's few growing meshes (client/Slim.luau) while the room's own were still being made; and a wing's
-- mesh was changed for another (MeshPart:ApplyMesh) up to ten times a second, forty a second for one bag.
-- It is: nothing at all until a bag is in the room. Then four meshes for a bag (one for each wing: 42
-- triangles), made one after another and never two at once, and none in the room's first twenty seconds; the
-- bag is there at once with plain parts for wings, and takes each mesh as it comes. A mesh that cannot be made
-- leaves its plain part. A colour is a part's tint. Thirty seconds after the last bag has gone the meshes are
-- let go, and made again when one comes.
--   flying      this screen's own body, sixty steps a second as rax's room takes them (WingsFly.step): jump
--               pressed in the air is a flap, jump held while falling a glide, and each hold a flutter. The
--               rules change the body's rise, and how heavy the step is; the room's own fall is 28 m/s² already
--               (shared/Feel.luau GRAVITY), so what a step takes off that is given back to the rise.
--               With whole wings on, the second jump is the flap (footwork.mjs:170; client/Gun.luau `again`).
--   the prize   a bag off a back: out of the butterfly's stone over 1.9 s, unfolding, then beating slowly over
--               a turning ring of gold on the floor until it is taken or its 30 s are up (view.mjs:7677-7690)
--   sounds      a flap, lower and softer with each of a run; the flutter, louder on its envelope's push; the
--               stone's spit; the pickup (sounds.mjs wings). Those with no sample yet are silent.
--
-- Not here, of rax's: the glide's own steering (any way pushed is had toward 6 m/s at 14 m/s², wings.mjs:13: the
-- body steers in the air as it always does here); the bag on a skateboard (footwork.mjs:54 boardWings: a board's
-- air is client/Board.luau's own); wings torn by a round (the room: server/Wings.luau); the leading edges
-- tilted over the shoulders when the wearer looks down in its own eye (view.mjs:3998 glance); the cheap wing of
-- a small screen (wings.mjs:113 `cheap`); the puff of dust when a bag is gone (view.mjs:3772).
local Players, Run, Input, Assets = game:GetService("Players"), game:GetService("RunService"), game:GetService("UserInputService"), game:GetService("AssetService")
local M = 1 / 0.3
local LOUD = 29 -- (a Roblox volume to one of rax's, as client/Obby.luau)
local BACK, UNDER, TRUNK = 0.13, 0.18, 0.275 -- (packModel: the pack's face 0.13 m ahead of the hinge, the straps' underside 0.18 m over it, and the chest's straps 0.275 m ahead of the back)
local SWAP_EVERY, SWAP_NEAR = 0.1, 24 -- (a wing's colour is looked at ten times a second, within 24 m of the eye)
local SETTLE, IDLE = 20, 30 -- (seconds after this starts before a mesh is made; seconds with no bag before they are let go)

return function(shared)
	local Baked, Fly, Course, Tide, Stones = require(shared:WaitForChild("WingsBaked")), require(shared:WaitForChild("WingsFly")), require(shared:WaitForChild("ObbyCourse")), require(shared:WaitForChild("Tide")), require(shared:WaitForChild("Stones"))
	local Audio, Slim, Io = require(script.Parent:WaitForChild("Audio")), require(script.Parent:WaitForChild("Slim")), require(script.Parent:WaitForChild("Io"))
	local player = Players.LocalPlayer
	local event = shared:WaitForChild("Wings")
	local folder = workspace:WaitForChild("Wings")

	-- 🔈 A sound of sounds.mjs's wings, at one of rax's levels (Baked.peaks: the loudest each is, at a level of 1).
	local function level(name, much) return math.min(10, LOUD * (much or 1) * ((Baked.peaks or {})[name] or 0)) end
	local function sound(name, at, much)
		if level(name, much) <= 0 then return nil end
		return Audio.play(name, { at = at, volume = level(name, much), life = 2 })
	end

	-- 🧱 A mesh with a colour to a corner, handed over as plain content, its box even about its own origin so it
	-- turns about it (client/Bells.luau sculpt). build(tri): tri(a, b, c, colourA, colourB, colourC), points in studs.
	local function sculpt(name, build)
		local mesh = Slim.new()
		local fine, part = pcall(function()
			local inks, far = {}, Vector3.zero
			local function ink(color)
				if not inks[color] then inks[color] = mesh:AddColor(Color3.fromHex(color), 1) end
				return inks[color]
			end
			local function point(p)
				far = far:Max(p:Abs())
				return mesh:AddVertex(p)
			end
			build(function(a, b, c, ia, ib, ic)
				mesh:SetFaceColors(mesh:AddTriangle(point(a), point(b), point(c)), { ink(ia), ink(ib or ia), ink(ic or ia) })
			end)
			mesh:AddVertex(far)
			mesh:AddVertex(-far)
			local content = Content.fromObject(mesh)
			local made, result, fixed = pcall(function() return Assets:CreateDataModelContentAsync(content) end)
			local kept = made and result == Enum.CreateContentResult.Success
			if kept then content = fixed end
			local part = Assets:CreateMeshPartAsync(content)
			if kept then mesh:Destroy() end
			part.Name, part.CanCollide, part.CanQuery, part.CanTouch, part.CastShadow, part.Massless = name, false, false, false, false, true
			part.DoubleSided, part.Color, part.Material = true, Color3.new(1, 1, 1), Enum.Material.SmoothPlastic
			return part
		end)
		-- (One that could not be finished is let go: a screen has few growing meshes to hold.)
		if not fine then
			pcall(mesh.Destroy, mesh)
			error(part)
		end
		return part
	end
	-- One of each is made, when a bag that is there first wants it, and copied after: one at a time, in the order
	-- asked, and never while the room's own meshes are being made. → the part; nil while it is not made, and for
	-- good where it cannot be
	local made, waiting, working = {}, {}, false -- key → the part, or false: it cannot be made here
	local ready = os.clock() + SETTLE
	local bags = 0 -- the bags drawn on this screen now
	local function work()
		if working then return end
		working = true
		task.spawn(function()
			while #waiting > 0 do
				if os.clock() < ready then task.wait(ready - os.clock()) end
				local job = table.remove(waiting, 1)
				if bags > 0 then
					local ok, part = pcall(sculpt, job.key, job.build)
					made[job.key] = if ok and part then part else false
				else
					made[job.key] = nil -- (nobody has a bag any more: it is asked for again when one comes)
				end
				task.wait(0.1)
			end
			working = false
		end)
	end
	local function want(key, build)
		local have = made[key]
		if have == nil then
			made[key] = 0 -- (asked for)
			table.insert(waiting, { key = key, build = build })
			work()
			return nil
		end
		return if typeof(have) == "Instance" then have else nil
	end
	-- With no bag about for a while, what was made is let go.
	local idle
	local function spare(now)
		if bags > 0 then idle = nil return end
		idle = idle or now
		if now - idle < IDLE or working or next(made) == nil then return end
		for key, part in made do
			if typeof(part) == "Instance" then part:Destroy() end
			made[key] = nil
		end
	end

	-- A wing, for a part ("upper", "lower"), a side (1, -1) and the hits taken (wings.mjs:114): its one mesh, each
	-- corner that changes by the angle in the brightest it is (WingsFly.tints).
	local plans = {}
	for _, plan in Baked.wings do plans[`{plan.part} {plan.side} {plan.lost}`] = plan end
	local function shades(plan)
		if not plan.tints then
			local ref, tints, flat = Fly.tints(plan)
			local function colors(list)
				local out = {}
				for i, c in list do out[i] = Color3.new(math.min(1, c[1]), math.min(1, c[2]), math.min(1, c[3])) end
				return out
			end
			plan.ref, plan.tints, plan.flat = ref, colors(tints), colors(flat)
			-- (Its box, for the plain part that stands for it: its middle and its size, in studs.)
			local low, high = Vector3.one * math.huge, Vector3.one * -math.huge
			local p = plan.points
			for i = 1, #p, 3 do
				local at = Vector3.new(p[i], p[i + 1], -p[i + 2]) * M
				low, high = low:Min(at), high:Max(at)
			end
			plan.middle, plan.box = (low + high) / 2, (high - low):Max(Vector3.one * 0.05)
		end
		return plan
	end
	local function wing(plan)
		return want(`{plan.part} {plan.side} {plan.lost}`, function(tri)
			local inks = {}
			for i = 1, #plan.inks / 6 do inks[i] = plan.inks:sub(i * 6 - 5, i * 6) end
			for k, corner in plan.moving do inks[corner] = string.format("%02x%02x%02x", plan.ref[k][1], plan.ref[k][2], plan.ref[k][3]) end
			local p = plan.points
			local function at(i) return Vector3.new(p[i * 3 - 2], p[i * 3 - 1], -p[i * 3]) * M end
			for i = 1, #p / 3, 3 do tri(at(i), at(i + 1), at(i + 2), inks[i], inks[i + 1], inks[i + 2]) end
		end)
	end
	-- 💫 The ring that marks a prize on the floor: twenty-four dashes of gold in a ring 0.73 to 0.78 m out, and six
	-- small spinning-top marks standing over it at 0.93 m, each a step higher (view.mjs:3967 prizeHalo).
	local function halo()
		return want("halo", function(tri)
			local function point(a, r, h) return Vector3.new(math.sin(a) * r, h or 0, -math.cos(a) * r) * M end
			for i = 0, 23 do
				local a, b = i * math.pi / 12, i * math.pi / 12 + 0.18
				local ink = if i % 4 ~= 0 then "ffcc5b" else "fff3be"
				tri(point(a, 0.73), point(b, 0.73), point(b, 0.78), ink)
				tri(point(a, 0.73), point(b, 0.78), point(a, 0.78), ink)
				if i % 4 == 0 then
					local h = 0.27 + (i % 12) * 0.104
					local rim = { point(a - 0.04, 0.93, h), point(a, 0.97, h), point(a + 0.04, 0.93, h), point(a, 0.89, h) }
					for j = 1, 4 do
						local p, q = rim[j], rim[j % 4 + 1]
						tri(p, q, point(a, 0.93, h + 0.095), ink)
						tri(q, p, point(a, 0.93, h - 0.095), "ff9d65")
					end
				end
			end
		end)
	end

	-- 🎒 A bag: a hinge, the pack's boxes and the four wings, all of one piece with the hinge. `deep`: how deep the
	-- trunk it is strapped to is, in metres (rax's own for a bag off a back). Welded to `onto` at `seat`, or standing free.
	local PARTS = { { "upper", 1, 1 }, { "upper", -1, 1 }, { "lower", 1, 0.8 }, { "lower", -1, 0.8 } } -- (part, side, how much of the fold it takes: view.mjs:3947)
	local function bag(lost, deep, onto, seat)
		local self = { lost = lost, pose = {}, wings = {}, pieces = {}, scale = 1, swapped = 0 }
		bags += 1
		function self.gone()
			if self.left then return end
			self.left = true
			bags -= 1
			self.model:Destroy()
		end
		local model = Instance.new("Model")
		model.Name = "WingBag"
		local hinge = Instance.new("Part")
		hinge.Name, hinge.Size, hinge.Transparency = "Hinge", Vector3.one * 0.2, 1
		hinge.CanCollide, hinge.CanQuery, hinge.CanTouch, hinge.Massless, hinge.CastShadow = false, false, false, true, false
		hinge.Anchored, hinge.Parent = onto == nil, model
		self.model, self.hinge = model, hinge
		local function join(part, at)
			part.Anchored = false
			local weld = Instance.new("Weld")
			weld.Part0, weld.Part1, weld.C0, weld.Parent = hinge, part, at, part
			part.Parent = model
			return weld
		end
		-- The pack (wings.mjs:154): what is ahead of the back's face is made as long as the trunk is deep.
		local function ahead(z) return if z > BACK then BACK + (z - BACK) * deep / TRUNK else z end
		for i, box in Baked.pack do
			local x, y, z, w, h, d, color = table.unpack(box)
			local z0, z1 = ahead(z - d / 2), ahead(z + d / 2)
			local p = Instance.new("Part")
			p.Name, p.Size, p.Color, p.Material = "Pack" .. i, Vector3.new(w, h, z1 - z0) * M, Color3.fromHex(color), Enum.Material.SmoothPlastic
			p.CanCollide, p.CanQuery, p.CanTouch, p.Massless, p.CastShadow = false, false, false, true, false
			p.TopSurface, p.BottomSurface = Enum.SurfaceType.Smooth, Enum.SurfaceType.Smooth
			local at = CFrame.new(Vector3.new(x, y, -(z0 + z1) / 2) * M)
			table.insert(self.pieces, { part = p, size = p.Size, at = at, weld = join(p, at) })
		end
		-- A wing is a plain thin part in its colour, there at once; it is changed for its mesh when that is made.
		for i, spec in PARTS do
			local plan = shades(plans[`{spec[1]} {spec[2]} {lost}`])
			local p = Instance.new("Part")
			p.Name, p.Size, p.Color, p.Material = "Wing" .. i, plan.box, plan.flat[Baked.bins], Enum.Material.SmoothPlastic
			p.CanCollide, p.CanQuery, p.CanTouch, p.Massless, p.CastShadow = false, false, false, true, false
			p.TopSurface, p.BottomSurface = Enum.SurfaceType.Smooth, Enum.SurfaceType.Smooth
			self.wings[i] = { part = p, size = p.Size, at = plan.middle, turned = CFrame.new(), weld = join(p, CFrame.new(plan.middle)), side = spec[2], turn = spec[3], name = spec[1], bin = Baked.bins - 1, plan = plan }
		end
		local function mesh(w)
			local template = wing(w.plan)
			if not template then return end
			local p = template:Clone()
			p.Name, p.Color, p.Size = w.part.Name, w.plan.tints[w.bin + 1], p.Size * self.scale
			w.part:Destroy()
			w.part, w.size, w.at, w.meshed = p, template.Size, Vector3.zero, true
			w.weld = join(p, w.turned)
		end
		if onto then
			local weld = Instance.new("Weld")
			weld.Name, weld.Part0, weld.Part1, weld.C0, weld.Parent = "Back", onto, hinge, seat, hinge
		end

		-- The wings as they are held now: turned back about the hinge by `fold`, and their tips tipped up by `lift`
		-- (view.mjs:3944 drawWings: the upper by the whole of each, the lower by 0.8 of the fold and 0.4 of the lift the other way).
		function self.set(fold, lift)
			for _, w in self.wings do
				local tip = if w.name == "upper" then lift else -lift * 0.4
				w.turned = CFrame.Angles(0, -w.side * fold * w.turn, 0) * CFrame.Angles(0, 0, w.side * tip)
				w.weld.C0 = w.turned * CFrame.new(w.at * self.scale) -- (a plain part's middle is off the hinge; a mesh's is on it)
			end
		end
		-- Their colours, by how face-on the eye at `eye` sees each, a bin either way while they beat (view.mjs:3959).
		function self.tint(eye, shimmer, now)
			if now - self.swapped < SWAP_EVERY then return end
			self.swapped = now
			local near = (eye - hinge.Position).Magnitude <= SWAP_NEAR * M
			for _, w in self.wings do
				if not w.meshed then mesh(w) end
				if near then
					local facing = w.part.CFrame.ZVector:Dot((eye - w.part.Position).Unit)
					local bin = Fly.bin(facing)
					if shimmer then bin = (bin + math.round(math.sin(now * 1000 / 70 + w.side + w.turn * 3)) + Baked.bins) % Baked.bins end
					if bin ~= w.bin then
						w.bin = bin
						w.part.Color = (if w.meshed then w.plan.tints else w.plan.flat)[bin + 1]
					end
				end
			end
		end
		-- How large it is drawn (a prize comes out of the stone small: view.mjs:7686).
		function self.size(scale)
			if math.abs(scale - self.scale) < 0.02 then return end
			self.scale = scale
			for _, piece in self.pieces do
				piece.part.Size, piece.weld.C0 = piece.size * scale, CFrame.new(piece.at.Position * scale)
			end
			for _, w in self.wings do
				w.part.Size = w.size * scale
				w.weld.C0 = w.turned * CFrame.new(w.at * scale)
			end
		end
		return self
	end

	-- 🧍 Who wears one: a body's `Wings` (server/Wings.luau). Its bag is made here and hung on its back.
	local worn = {} -- body → its bag
	local function dress(body)
		local old = worn[body]
		if old then
			worn[body] = nil
			old.gone()
		end
		local hits = body:GetAttribute("Wings")
		local owner = Players:GetPlayerFromCharacter(body)
		if hits == nil or not body.Parent or (owner and owner:GetAttribute("Camera")) then return end
		local trunk = body:FindFirstChild("UpperTorso") or body:FindFirstChild("Torso") or body:WaitForChild("UpperTorso", 5)
		if not trunk then return end
		-- The hinge: behind the back's face, under the shoulders' line (the straps lie on the shoulders).
		-- (Two centimetres in on each, so a rounded back or shoulder still meets the pack and the straps.)
		local seat = CFrame.new(0, trunk.Size.Y / 2 - (UNDER + 0.02) * M, trunk.Size.Z / 2 + (BACK - 0.02) * M)
		-- (The trunk may have been waited for: the body may have let the bag go, or been torn, meanwhile.)
		if body:GetAttribute("Wings") ~= hits or not body.Parent or worn[body] then return end
		local made = bag(Baked.hp - math.clamp(hits, 0, Baked.hp), trunk.Size.Z * 0.3, trunk, seat)
		made.model.Parent = body
		worn[body] = made
	end
	local function watch(body)
		body:GetAttributeChangedSignal("Wings"):Connect(function() task.spawn(dress, body) end)
		body.AncestryChanged:Connect(function() if not body.Parent and worn[body] then worn[body].gone() worn[body] = nil end end)
		task.spawn(function()
			body:WaitForChild("HumanoidRootPart", 10)
			dress(body)
		end)
	end
	local function meet(other)
		other.CharacterAdded:Connect(watch)
		if other.Character then watch(other.Character) end
	end
	Players.PlayerAdded:Connect(meet)
	for _, other in Players:GetPlayers() do meet(other) end

	-- 🎁 The bags off a back (workspace.Wings): each drawn where it is, with its ring once it has come down.
	local loose = {} -- the room's part → { bag, ring }
	local function show(part)
		if not part:IsA("BasePart") then return end
		if loose[part] or not part.Parent then return end
		local made = bag(Baked.hp - math.clamp(part:GetAttribute("Hp") or Baked.hp, 0, Baked.hp), TRUNK, nil, nil)
		made.model.Parent = workspace
		loose[part] = { bag = made } -- (its ring is hung on it when the ring's mesh is made: below)
	end
	folder.ChildAdded:Connect(show)
	folder.ChildRemoved:Connect(function(part)
		local was = loose[part]
		loose[part] = nil
		if was then was.bag.gone() end
	end)
	for _, part in folder:GetChildren() do show(part) end

	event.OnClientEvent:Connect(function(what, who)
		if what == "pop" and typeof(who) == "Vector3" then
			-- (The stone spits it 0.52 s after it begins to open: obby.mjs:28 spitAt; client.mjs:9083.)
			task.delay(Baked.pop.spit / Fly.HZ, sound, "obbyPrize", who)
		elseif what == "take" and who == player then
			Audio.play("pickup", { volume = 0.5, life = 1 }) -- (as a gun taken up: client/Gun.luau; sfx.pickup, client.mjs:9077)
		end
	end)

	-- 🪽 This screen's own body in the air.
	local me, owed, was, asked = {}, 0, false, -1
	local told, toldAt, flutter = "", 0, nil
	Input.JumpRequest:Connect(function() asked = os.clock() end) -- (Jump on the glass is Roblox's own button)
	local function tell(now)
		local push = math.round(Fly.level(me) * 4) / 4
		local line = `{me.flaps or 0} {me.glide and 1 or 0} {push}`
		if line == told or now - toldAt < 0.1 then return end
		told, toldAt = line, now
		event:FireServer("air", me.flaps or 0, me.glide == true, push)
	end
	local function hush()
		if flutter then
			flutter[1].stop()
			flutter[2].stop()
			flutter = nil
		end
	end
	-- (⏩ Before the frame's physics, not after it: a flap pressed in a frame lifts the body in that frame's step.)
	Run.PreSimulation:Connect(function(dt)
		local now = os.clock()
		local body = player.Character
		local root, human = body and body:FindFirstChild("HumanoidRootPart"), body and body:FindFirstChildOfClass("Humanoid")
		local hits = body and body:GetAttribute("Wings")
		local held = Io.held("jump") or (Input.PreferredInput == Enum.PreferredInput.Touch and now - asked < 0.12)
		local pressed = held and not was
		was = held
		local aloft = hits ~= nil and root ~= nil and human ~= nil and human.Health > 0 and human.FloorMaterial == Enum.Material.Air
			and human:GetState() ~= Enum.HumanoidStateType.Swimming and not player:GetAttribute("Swimming") and not body:GetAttribute("Riding")
		if not aloft then
			-- Down, or the bag off: the count for this time in the air starts over (wings.mjs:23).
			if me.wings ~= nil then
				Fly.land(me)
				me.wings, owed = if hits ~= nil then hits else nil, 0
				if hits ~= nil then tell(now) end
			end
			me.wings = hits
			return hush()
		end
		me.wings = hits
		local v = root.AssemblyLinearVelocity
		me.vy = v.Y * 0.3
		owed = math.min(owed + dt * Fly.HZ, 6)
		local given, flaps, pinned = 0, me.flaps or 0, false
		while owed >= 1 do
			owed -= 1
			-- (Ducked, a hold is not a glide: footwork.mjs:275.)
			local gravity = Fly.step(me, held and not Io.held("duck"), pressed)
			pressed = false
			given += (Fly.GRAVITY - gravity) / Fly.HZ
			pinned = me.glide == true and gravity == 0
		end
		-- (Held at the glide's fall, the body is given half a frame's fall less, so its fall over the frame is the glide's own.)
		if pinned then given -= Fly.GRAVITY * dt / 2 end
		local rise = (me.vy + given) / 0.3
		if math.abs(rise - v.Y) > 1e-3 then root.AssemblyLinearVelocity = Vector3.new(v.X, rise, v.Z) end
		-- A flap: a soft whoosh and a low push, each of a run a little lower and softer (sfx.mjs:2462; client.mjs:11705).
		if (me.flaps or 0) > flaps then sound("flap" .. math.clamp(me.flaps, 1, 4)) end
		-- Fluttering, for as long as it lasts, louder as its envelope pushes (sfx.mjs:2468; client.mjs:11707): two
		-- loops, the one at rest and the one at the full push, faded from the one to the other.
		local push = Fly.level(me)
		if me.glide or push > 0 then
			if not flutter and level("flutter") > 0 then
				flutter = { Audio.loop("flutter", { volume = 0 }), Audio.loop("flutterPush", { volume = 0 }) }
				if not flutter[1] or not flutter[2] then
					if flutter[1] then flutter[1].stop() end
					if flutter[2] then flutter[2].stop() end
					flutter = nil
				end
			end
			if flutter then
				flutter[1].volume(level("flutter", 1 - push))
				flutter[2].volume(level("flutterPush", push))
			end
		else
			hush()
		end
		tell(now)
	end)

	-- Every bag on this screen, a frame at a time.
	local airs = setmetatable({}, { __mode = "k" }) -- a body's `WingAir`, read once for each change
	Run.RenderStepped:Connect(function(dt)
		local now, clock = os.clock(), workspace:GetServerTimeNow()
		spare(now)
		if bags == 0 then return end
		local camera = workspace.CurrentCamera
		local eye = if camera then camera.CFrame.Position else Vector3.zero
		for body, made in worn do
			local human = body:FindFirstChildOfClass("Humanoid")
			local p
			if body == player.Character then
				p = { wings = me.wings, flaps = me.flaps, glide = me.glide, push = Fly.level(me) }
			else
				local said = body:GetAttribute("WingAir")
				local air = airs[body]
				if not air or air.said ~= said then
					local flaps, glide, push = string.match(said or "", "^(%d+) (%d) ([%d%.]+)$")
					air = { said = said, flaps = tonumber(flaps) or 0, glide = glide == "1", push = tonumber(push) or 0 }
					airs[body] = air
				end
				p = { wings = body:GetAttribute("Wings"), flaps = air.flaps, glide = air.glide, push = air.push }
			end
			p.ground = human ~= nil and human.FloorMaterial ~= Enum.Material.Air
			local fold, lift, shimmer = Fly.pose(made.pose, p, now, dt)
			made.set(fold, lift)
			made.tint(eye, shimmer, now)
		end
		-- A prize (view.mjs:7677-7690): out of the stone small and shut, opening over the first quarter of its
		-- flight; then 0.94 m over its foot, beating slowly and turning a little, over its ring.
		local b = Course.button
		local _, age = Tide.now()
		local pool = Tide.level(age) - Fly.FLOAT
		for part, drawn in loose do
			local made, popAt = drawn.bag, part:GetAttribute("PopAt")
			local x, y, z, t
			if popAt then
				x, y, z, t = Fly.drop((clock - popAt) * Fly.HZ, b.x, b.y, b.z, b.bearing, math.max(0, pool))
			else
				x, z, t = part.Position.X * 0.3, -part.Position.Z * 0.3, 1
				y = math.max(Stones.height(math.min(math.sqrt(x * x + z * z), 14)), pool)
			end
			local open = math.min(1, t * 4)
			local beat, turn = math.sin(clock * 6), 0.34 * math.sin(clock * 1.9)
			local high = y + (0.94 + 0.09 * beat) * t * t
			local yaw = b.bearing + math.pi + turn * t
			-- (rax's turn is from north toward east, and its north is Roblox's -z; it leans back (1 - open)·0.65 as it comes out.)
			local at = Vector3.new(x, high, -z) * M
			made.hinge.CFrame = CFrame.lookAt(at, at + Vector3.new(math.sin(yaw), 0, -math.cos(yaw))) * CFrame.Angles((1 - open) * 0.65, 0, 0)
			made.model.Parent = if t > 0 then workspace else nil
			made.size(0.27 + 0.73 * open)
			made.set(1.25 - open * (0.96 + 0.22 * beat), 0.18 * open)
			made.tint(eye, true, now)
			if not drawn.ring then
				local ring = halo()
				if ring then
					drawn.ring = ring:Clone()
					drawn.ring.Anchored, drawn.ring.Transparency, drawn.ring.Parent = true, 1, made.model
				end
			end
			if drawn.ring then
				drawn.ring.Transparency = if popAt then 1 else 0
				drawn.ring.CFrame = CFrame.new(Vector3.new(x, y + 0.065, -z) * M) * CFrame.Angles(0, -clock * 1.15, 0)
			end
		end
	end)
end
