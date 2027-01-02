-- 🚀 Rocket Fight on this screen (rax/rocket-show.mjs, rocket-fire.mjs, scheme-line.mjs:109 duelObjective,
-- sfx.mjs:2521 rocketLaunch, :2626 rocketBlast, client.mjs:5779 the count, :5954 the win): the rockets, their
-- exhaust, their bursts, the board at the top and the sounds. The fight is the room's (server/Rox.luau): it flies
-- every rocket and decides every burst, and this draws what it says. A trigger pulled here only asks.
--
--   the rocket  rax's missile (rocket-show.mjs:63): nine rings of hull, a berry nose, four fins and the jet behind
--               it, rolling as it flies. It is drawn where the room's word puts it at this moment, from where it
--               left, which way, and when by the room's clock, so every screen has it in one place
--   the wake    the exhaust it leaves (rocket-show.mjs:112 rocketWake): 0.64 s of it, widening and thinning
--   the burst   the fire (rocket-show.mjs:125 rocketPlume): one front that swells and goes, and lobes that are
--               thrown out, rise and cool to soot, gone after 2.25 s; its glare lights the room for a moment
--   the board   ROCKET FIGHT, the two's health or Solo, the count, and the line under it (scheme-line.mjs:109)
--   the sounds  the launch at the tube, the burst where it was, the beats of the count, the winner's four notes.
--               Each is silent until its render has an id (sounds.mjs `rox`)
--   the throw   a burst's push on this screen's own body, which the room measures and this body takes
--
-- Nothing is built until a rocket flies, all of it is plain parts, and all of it is destroyed when it is over:
-- sixteen parts and a trail to a rocket, and to a burst a front and six lobes of fire and soot, rax's own cheap count
-- (rocket-show.mjs:137; it draws eleven on a fast machine).
--
-- Not here: the sparks and the scorch (rocket-show.mjs:155 rocketSparks); the pressure wave that bends the view
-- (rocket-wave.mjs); the whistle of a rocket going by (sfx.mjs:2533); the titles over a hit and the announcer
-- (rocket-show.mjs:243, rocket-calls.mjs); the fins' sweep (they are flat slabs) and the jet's taper (it is a rod);
-- the board in rax's own card: it is laid out as this room's Raxball board is.
local Players, Run = game:GetService("Players"), game:GetService("RunService")
local M = 1 / 0.3
local LOUD = 8 -- (as client/Raxball.luau: a sample is rendered at full level, and rax's own volume is put on it here)

local Rox = {}
local event -- the room's remote, once this has started

-- The trigger, pulled afresh with a Rox in the hand (client/Gun.luau). cast: the eye's line, as Gun.luau casts it.
-- The room decides whether a rocket leaves (server/Rox.luau pull); this says where the eye looks and where this
-- screen has the tube's mouth.
local asked = 0
function Rox.pull(tool, cast)
	local now = os.clock()
	if not event or now - asked < 0.05 then return end
	asked = now
	local camera = workspace.CurrentCamera
	local from, way = camera.CFrame.Position, camera.CFrame.LookVector * (require(game.ReplicatedStorage.Rax.Rox).duel.aim * M)
	local hit = cast(from, way, false)
	local barrel = tool:FindFirstChild("Barrel")
	event:FireServer(if hit then hit.Position else from + way, if barrel then (barrel.CFrame * CFrame.new(0, 0, -barrel.Size.Z / 2)).Position else nil)
end

function Rox.start(shared)
	local me = Players.LocalPlayer
	local Rules, Type = require(shared:WaitForChild("Rox")), require(shared:WaitForChild("Type"))
	local Audio, Rumble = require(script.Parent:WaitForChild("Audio")), require(script.Parent:WaitForChild("Rumble"))
	local bowl = workspace:WaitForChild("Bowl")
	local function ink(c) return Color3.fromRGB(c // 65536, c // 256 % 256, c % 256) end
	local SPEED, FIRE, MISSILE = Rules.rocket.speed * M, Rules.fire, Rules.missile

	local function part(into, size, color, neon)
		local p = Instance.new("Part")
		p.Size, p.Color, p.Material = size, color, if neon then Enum.Material.Neon else Enum.Material.SmoothPlastic
		p.Anchored, p.CanCollide, p.CanQuery, p.CanTouch, p.CastShadow, p.Massless = false, false, false, false, false, true
		p.TopSurface, p.BottomSurface = Enum.SurfaceType.Smooth, Enum.SurfaceType.Smooth
		p.Parent = into
		return p
	end
	local folder
	local function home()
		if not folder or not folder.Parent then
			folder = Instance.new("Folder")
			folder.Name, folder.Parent = "Rox", workspace
		end
		return folder
	end

	-- 🚀 The missile, built round an unseen root that is all this moves: the rest is welded to it. Its nose is -Z.
	local function missile()
		local model = Instance.new("Model")
		model.Name = "Rocket"
		local root = part(model, Vector3.one * 0.2, Color3.new())
		root.Anchored, root.Transparency = true, 1
		local function fix(p, at)
			p.CFrame = at
			local weld = Instance.new("WeldConstraint")
			weld.Part0, weld.Part1, weld.Parent = root, p, p
		end
		local along = CFrame.Angles(0, math.pi / 2, 0) -- (a cylinder lies along its own x)
		for _, ring in MISSILE.hull do
			local p = part(model, Vector3.new(ring[2] - ring[1], 2 * ring[3], 2 * ring[3]) * M, ink(ring[4]))
			p.Shape = Enum.PartType.Cylinder
			fix(p, CFrame.new(0, 0, -(ring[1] + ring[2]) / 2 * M) * along)
		end
		-- (The nose: rax's cone from the hull's end to its point, drawn as a ball that reaches the point.)
		local nose = part(model, Vector3.one * 2 * MISSILE.nose[1] * M, ink(MISSILE.berry))
		nose.Shape = Enum.PartType.Ball
		fix(nose, CFrame.new(0, 0, -(MISSILE.nose[3] - MISSILE.nose[1]) * M))
		local fin = MISSILE.fin
		for i = 0, 3 do
			local p = part(model, Vector3.new(fin.tip - fin.root, 0.012, fin.front - fin.back) * M, ink(MISSILE.mint))
			fix(p, CFrame.Angles(0, 0, i * math.pi / 2) * CFrame.new((fin.root + fin.tip) / 2 * M, 0, -(fin.front + fin.back) / 2 * M))
		end
		local jet = MISSILE.jet
		local flame = part(model, Vector3.new(jet.short, 1.4 * jet.r, 1.4 * jet.r) * M, ink(jet.inks[1]), true)
		flame.Shape, flame.Transparency = Enum.PartType.Cylinder, 0.25
		fix(flame, CFrame.new(0, 0, (jet.back + jet.short / 2) * M) * along)
		-- The wake (rocket-show.mjs:112): 0.64 s of exhaust from the tail, 0.23 m wide and widening, thinning to nothing.
		local wake, a, b = Instance.new("Trail"), Instance.new("Attachment"), Instance.new("Attachment")
		local wide = Rules.wake.wide * M
		a.Position, b.Position = Vector3.new(0, wide, jet.back * M), Vector3.new(0, -wide, jet.back * M)
		a.Parent, b.Parent = root, root
		wake.Attachment0, wake.Attachment1, wake.Lifetime, wake.FaceCamera, wake.LightEmission = a, b, Rules.wake.life, true, 0.35
		wake.Color = ColorSequence.new(ink(FIRE.exhaust), ink(FIRE.smoke))
		wake.WidthScale = NumberSequence.new(1, (Rules.wake.wide + Rules.wake.grows) / Rules.wake.wide)
		wake.Transparency = NumberSequence.new({ NumberSequenceKeypoint.new(0, 1 - Rules.wake.seen), NumberSequenceKeypoint.new(0.5, 1 - Rules.wake.seen / 4), NumberSequenceKeypoint.new(1, 1) })
		wake.Parent = root
		model.PrimaryPart = root
		return model, root
	end

	local rockets, bursts = {}, {} -- rockets by the room's id; bursts: { at, born, seed, parts }
	local function drop(id)
		local r = rockets[id]
		if not r then return end
		rockets[id] = nil
		r.model:Destroy()
	end
	local function sound(name, loud, at, ref)
		Audio.play(name, { at = at, volume = math.min(10, loud * LOUD), ref = ref or 2, life = 3 })
	end

	-- 💥 A burst: the front, and six lobes each of fire and soot (rocket-show.mjs:125 rocketPlume).
	local function burst(at, id)
		local made = { at = at, born = os.clock(), seed = id * 0.735, lobes = {} }
		local into = home()
		local function ball(color, neon)
			local p = part(into, Vector3.one, color, neon)
			p.Shape, p.Anchored, p.Transparency = Enum.PartType.Ball, true, 1
			return p
		end
		made.front = ball(ink(FIRE.new), true)
		for i = 1, 6 do made.lobes[i] = { fire = ball(ink(FIRE.half), true), soot = ball(ink(FIRE.soot)) } end
		table.insert(bursts, made)
		pcall(function() require(script.Parent.Light).flash(at, Rules.burst.glare) end)
	end
	local function smooth(x)
		x = math.clamp(x, 0, 1)
		return x * x * (3 - 2 * x)
	end
	local function show(p, at, radius, seen)
		if seen <= 0.02 then
			p.Transparency = 1
			return
		end
		p.Size, p.Position, p.Transparency = Vector3.one * 2 * radius * M, at, 1 - seen
	end
	local function plume(e, age)
		local B, scale = Rules.burst, Rules.burst.scale
		local lift = age * age * 0.76
		if age < B.front then
			local t, r = age / B.front, B.r0 + B.r1 * (1 - math.exp(-B.rate * age))
			e.front.Color = ink(FIRE.new):Lerp(ink(FIRE.dying), t)
			show(e.front, e.at + Vector3.new(0, (0.2 + lift) * M, 0), r * scale, 0.8 * (1 - smooth((t - 0.56) / 0.44)))
		else
			e.front.Transparency = 1
		end
		for n, lobe in e.lobes do
			local i = n - 1
			local a = e.seed + 2.39996 * i
			local k, b, dt = math.sin(a * 3.14), math.cos(a * 2.06), age - 0.018 * (i % 5)
			if dt > 0 then
				-- (Drag stops the first spread; the hot parcels then rise through the cooler smoke. rocket-show.mjs:141-149)
				local reach = (1 - math.exp(-10 * dt)) * (1.29 + 0.52 * k) * scale
				local x, z = reach * math.cos(a), reach * math.sin(a)
				local y = 0.15 + (0.54 + 0.65 * b) * reach + dt * (0.75 + 0.38 * k)
				local flame, soot = dt / (0.61 + 0.14 * b), dt / (1.89 + 0.25 * k)
				local radius = scale * (0.24 + (0.96 + 0.28 * b) * (1 - math.exp(-11 * dt)))
				lobe.fire.Color = ink(FIRE.new):Lerp(ink(FIRE.dying), math.min(1, flame))
				show(lobe.fire, e.at + Vector3.new(x, y, -z) * M, radius, if flame < 1 then 0.85 * (1 - smooth((flame - 0.57) / 0.43)) else 0)
				show(lobe.soot, e.at + Vector3.new(x + 0.28 * dt * dt, y + dt * 0.71, -(z + 0.14 * dt)) * M, radius * (1 + 0.66 * soot),
					if soot < 1 and dt > 0.14 then 0.6 * smooth((dt - 0.14) / 0.37) * (1 - smooth((soot - 0.27) / 0.73)) else 0)
			end
		end
	end

	event = shared:WaitForChild("Rocket") -- (the room's remote: server/Rox.luau)
	event.OnClientEvent:Connect(function(cue, a, b, c, d, e)
		if cue == "launch" then
			-- a: its id · b: where it left · c: its way · d: the room's clock then · e: who fired it
			if typeof(a) ~= "number" or typeof(b) ~= "Vector3" or typeof(c) ~= "Vector3" or typeof(d) ~= "number" then return end
			drop(a)
			local fine, model, root = pcall(missile)
			if not fine then return warn(model) end
			model.Parent = home()
			rockets[a] = { model = model, root = root, from = b, way = c, at = d, born = d }
			-- (client.mjs:5938: the launch is heard at the tube, and in the head by the one who fired; :5944 its kick.)
			sound("roxLaunch", 0.13, if e == me then nil else b, 7)
			Audio.duck()
			pcall(function() require(script.Parent.Light).flash(b, 0.085) end)
			if e == me then
				Rumble.shot(false)
				me:SetAttribute("Shot", os.clock()) -- (for the pulse: Hud.luau)
			end
		elseif cue == "bounce" then
			local r = rockets[a]
			if r and typeof(b) == "Vector3" and typeof(c) == "Vector3" and typeof(d) == "number" then r.from, r.way, r.at = b, c, d end
		elseif cue == "blast" then
			drop(a)
			if typeof(b) ~= "Vector3" then return end
			burst(b, if typeof(a) == "number" then a else 0)
			sound("roxBlast", 0.19, b, 10)
			Audio.duck()
		elseif cue == "gone" then
			drop(a)
		elseif cue == "clear" then
			for id in rockets do drop(id) end
		elseif cue == "knock" then
			-- 🤸 The burst's throw on this body (match.mjs:4343): added to its own pace, off its feet.
			local body = me.Character
			local root, human = body and body:FindFirstChild("HumanoidRootPart"), body and body:FindFirstChildOfClass("Humanoid")
			if root and human and human.Health > 0 and typeof(a) == "Vector3" and a == a and a.Magnitude < 40 * M then
				human:ChangeState(Enum.HumanoidStateType.Freefall)
				root.AssemblyLinearVelocity += a
				Rumble.play({ strong = 0.9, weak = 0.5, ms = 260 }) -- (rumble.mjs:68 blast)
			end
		end
	end)

	-- The board.
	local gui = Instance.new("ScreenGui")
	gui.Name, gui.ResetOnSpawn, gui.IgnoreGuiInset, gui.DisplayOrder = "RaxRox", false, true, 6
	gui.Parent = me:WaitForChild("PlayerGui")
	local unit = 3
	local panel = Instance.new("Frame")
	panel.BorderSizePixel, panel.AnchorPoint, panel.Position, panel.Visible = 0, Vector2.new(0.5, 0), UDim2.new(0.5, 0, 0, 40), false
	panel.Parent = gui
	local shown
	local function board(fill, lines)
		local key = fill:ToHex()
		for _, line in lines do
			for _, span in line do key ..= "|" .. span[1] .. span[2]:ToHex() end
			key ..= "\n"
		end
		if key == shown then return end
		shown = key
		panel:ClearAllChildren()
		panel.BackgroundColor3 = fill
		local drawn, widest = {}, 0
		for _, line in lines do
			local x, row = 0, {}
			for _, span in line do
				local letters, wide = Type.draw(panel, span[1], span[2], unit, nil, true)
				table.insert(row, { letters, x })
				x += wide + 6
			end
			widest = math.max(widest, x - 6)
			table.insert(drawn, { row, x - 6 })
		end
		panel.Size = UDim2.fromOffset((widest + 12) * unit, (#lines * 12 + 6) * unit)
		for n, line in drawn do
			for _, span in line[1] do
				span[1].Position = UDim2.fromOffset(((widest + 12 - line[2]) / 2 + span[2]) * unit, (4 + (n - 1) * 12) * unit)
			end
		end
	end
	local function named(id)
		local player = Players:GetPlayerByUserId(id)
		return if player then player.DisplayName else "P" .. tostring(id):sub(-2)
	end
	local function health(id)
		local player = id and Players:GetPlayerByUserId(id)
		local human = player and player.Character and player.Character:FindFirstChildOfClass("Humanoid")
		return if human then math.ceil(human.Health) else 0
	end
	local STONE = require(shared:WaitForChild("Bank")).stone("rocket")
	local Bank = require(shared:WaitForChild("Bank"))
	local WHITE, COOL, GOLD = Color3.fromHex("f3f7ff"), Color3.fromHex("a5bbd9"), Color3.fromHex("ffd561")
	local counted, won

	Run.RenderStepped:Connect(function()
		local now, clock = workspace:GetServerTimeNow(), os.clock()
		-- The rockets, each where the room's word has it now, rolling (rocket-show.mjs:238).
		for id, r in rockets do
			local age = math.max(0, now - r.at)
			if now - r.born > Rules.rocket.fuse + 1 then
				drop(id) -- (its burst was never heard of: it is not left hanging)
			else
				local at = r.from + r.way * SPEED * age
				r.root.CFrame = CFrame.lookAlong(at, r.way) * CFrame.Angles(0, 0, (now - r.born) * MISSILE.spin)
			end
		end
		for i = #bursts, 1, -1 do
			local e = bursts[i]
			local age = clock - e.born
			if age >= Rules.burst.after then
				e.front:Destroy()
				for _, lobe in e.lobes do lobe.fire:Destroy() lobe.soot:Destroy() end
				table.remove(bursts, i)
			else
				plume(e, age)
			end
		end

		-- The board, the count and the win.
		local a, b, since = bowl:GetAttribute("RoxA"), bowl:GetAttribute("RoxB"), bowl:GetAttribute("RoxAt")
		local winner, loser = bowl:GetAttribute("RoxWinner"), bowl:GetAttribute("RoxLoser")
		if not a and not b and not winner then
			if panel.Visible then panel.Visible, shown = false, nil end
			counted, won = nil, nil
			return
		end
		local mine = a == me.UserId or b == me.UserId
		-- (client.mjs:5779: each beat of the count is heard by the two, a higher and longer one at its end.)
		local count = if since then math.max(0, math.ceil(Rules.duel.lead - (now - since))) else nil
		if count ~= counted then
			if count and counted ~= nil and mine then sound(if count > 0 then "roxCount" else "roxGo", 0.09) end
			if count and counted == nil and mine then sound("roxCount", 0.09) end
			counted = count
		end
		if winner ~= won then
			won = winner
			if winner == me.UserId then sound("roxWin", 0.063) end -- (client.mjs:5954)
		end
		-- (scheme-line.mjs:111: shown to the two, to the result's two, and to a body standing at the stone.)
		local near = false
		local body = me.Character
		local root, human = body and body:FindFirstChild("HumanoidRootPart"), body and body:FindFirstChildOfClass("Humanoid")
		if root and human and not mine then
			local feet, look = (root.Position - Vector3.new(0, human.HipHeight + root.Size.Y / 2, 0)) * 0.3, root.CFrame.LookVector
			near = Bank.at(STONE, feet.X, feet.Y, -feet.Z, look.X, -look.Z)
		end
		local use = if game:GetService("UserInputService").PreferredInput.Name == "Gamepad" then "RT" elseif game:GetService("UserInputService").PreferredInput.Name == "Touch" then "Tap" else "F"
		local card = Rules.words({ holders = { a or false, b or false }, since = if since then (now - since) * Rules.hz else nil, winner = winner, loser = loser,
			health = { health(a), health(b) }, me = me.UserId, near = near, use = use, named = named })
		if not card then
			if panel.Visible then panel.Visible, shown = false, nil end
			return
		end
		local accent = ink(Rules.inks[if b == me.UserId then 2 else 1])
		local top = { { card.title, WHITE } }
		if card.progress ~= "" then table.insert(top, { card.progress, COOL }) end
		if card.count > 0 then table.insert(top, { tostring(card.count), accent }) end
		board(if card.result then Color3.fromHex("48321f") else Color3.fromHex("1b1436"), { top, { { card.action, if card.won then GOLD else WHITE } } })
		panel.Visible = true
	end)
end

return Rox
