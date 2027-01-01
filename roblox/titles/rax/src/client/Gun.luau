-- The gun in the hand, with rax's controls (rax/INPUT.md, sections 5 and 8).
-- While it is held the eye is ours, not Roblox's: the right stick turns it at
-- rax's rates, with no aim assist.
--
--   RT            fire, for as long as it is held
--   LT            the lens: the zoom follows the pressure, and slows the turn and the walk
--   Y             tap for first or third person. Held, the left stick reels the camera in and out
--   A, again      the second jump
--   L3            dash the way the left stick is tilted, from the ground
--   mouse         button fires, the other button or Z zooms, V changes the view, the wheel reels
--   keys          W, A, S or D twice is the dash
--
-- On a touch screen the camera stays Roblox's, and a tap fires.
local Players, Input, Run = game:GetService("Players"), game:GetService("UserInputService"), game:GetService("RunService")
local rad = math.rad
local SHOULDER = Vector3.new(1.6, 0.6, 0) -- in third person the eye is right of the head and above it
local SIGHT = Vector3.new(1.2, -0.3, 0) -- in first person a closed lens brings the eye to the gun
local cyan, white, ink = Color3.fromHex("00ffff"), Color3.new(1, 1, 1), Color3.fromHex("181818")
local red, hit = Color3.fromHex("ff2020"), Color3.fromHex("ff3b3b")
local pink = Color3.fromRGB(255, 138, 216)
local kept = { RightUpperArm = true, RightLowerArm = true, RightHand = true }

return function(shared)
	local player, shot, Feel = Players.LocalPlayer, shared:WaitForChild("Shot"), require(shared:WaitForChild("Feel"))
	local yaw, pitch, kick, boom, lens = 0, 0, 0, Feel.BOOM, 1
	local owned, rim, broke, spare, last, flash = false, 0, false, true, 0, 0
	local kicked, gripBase = 0, setmetatable({}, { __mode = "k" })
	local Haptics, rumbleTill, rumble = game:GetService("HapticService"), 0, 0
	game:GetService("RunService").Heartbeat:Connect(function()
		if rumble > 0 and os.clock() >= rumbleTill then
			rumble = 0
			pcall(function()
				Haptics:SetMotor(Enum.UserInputType.Gamepad1, Enum.VibrationMotor.Large, 0)
				Haptics:SetMotor(Enum.UserInputType.Gamepad1, Enum.VibrationMotor.Small, 0)
			end)
		end
	end)
	local yDown, yFrom, was = nil, 0, {}
	local trail, meet, out = nil, nil, nil -- third person: where the eye trails, how far the sightline meets, the boom as it eases
	local Gait, Kite = require(script.Parent.Gait), require(script.Parent.Kite)
	local lineSaid, lineAt = nil, 0
	local METRE = 1 / 0.3
	local dashWay, dashFrom, tapped, tappedAt = nil, 0, nil, 0
	local taps = { W = { 0, 1 }, S = { 0, -1 }, A = { -1, 0 }, D = { 1, 0 } } -- right and ahead
	local bases = setmetatable({}, { __mode = "k" }) -- each shoulder's own C0

	-- The sights are rax's crosshair (rax/SCREEN.md, section 5.5): four cyan corners round a point,
	-- each square with its ink one pixel right and down. Lengths are HUD pixels, y up from the middle.
	local gui = Instance.new("ScreenGui")
	gui.Name, gui.ResetOnSpawn, gui.IgnoreGuiInset, gui.Enabled = "Sights", false, true, false
	local function square(color, over)
		local frame = Instance.new("Frame")
		frame.BackgroundColor3, frame.BorderSizePixel, frame.ZIndex, frame.Parent = color, 0, over, gui
		return frame
	end
	local arms = {}
	for n = 1, 8 do arms[n] = { shade = square(ink, 1), face = square(cyan, 2) } end
	local plate, point = square(ink, 1), square(white, 2)
	local function lay(frame, unit, mid, left, bottom, wide, tall)
		frame.Position = UDim2.fromOffset(mid.X + left * unit, mid.Y - (bottom + tall) * unit)
		frame.Size = UDim2.fromOffset(wide * unit, tall * unit)
	end
	gui.Parent = player:WaitForChild("PlayerGui")

	local function cast(from, way, solid)
		local params = RaycastParams.new()
		params.FilterDescendantsInstances, params.IgnoreWater, params.RespectCanCollide = { player.Character }, true, solid
		return workspace:Raycast(from, way, params)
	end

	-- A shot is seen as a line of light that is gone at once.
	local function trace(from, to)
		local long = (to - from).Magnitude
		if long < 0.1 then return end
		local line = Instance.new("Part")
		line.Anchored, line.CanCollide, line.CanQuery, line.CanTouch, line.CastShadow = true, false, false, false, false
		line.Material, line.Color, line.Size = Enum.Material.Neon, pink, Vector3.new(0.15, 0.15, long)
		line.CFrame = CFrame.lookAt(from, to) * CFrame.new(0, 0, -long / 2)
		line.Parent = workspace
		task.delay(0.07, line.Destroy, line)
	end
	-- rax's sounds (sounds.mjs). One in the world is heard from where it happened. The holder's own
	-- round is heard at once, and not again when the room says it.
	local heard = require(shared:WaitForChild("Baked")).sounds
	local LOUD, STEPS = { shot = 0.7, ricochet = 0.35, pickup = 0.5 }, { 0, 2, 4, 7, 9, 7, 4, 2 }
	local function sound(kind, at, step)
		local s = Instance.new("Sound")
		s.SoundId, s.Volume, s.RollOffMode = heard[kind], LOUD[kind] or 1, Enum.RollOffMode.InverseTapered
		s.RollOffMinDistance, s.RollOffMaxDistance = 12, 200 -- (heard to 60 m, as rax's panners are)
		if step then s.PlaybackSpeed = 2 ^ (STEPS[step % #STEPS + 1] / 12) end
		local holder = nil
		if at then
			holder = Instance.new("Attachment")
			holder.WorldPosition, holder.Parent = at, workspace.Terrain
		end
		s.Parent = holder or game:GetService("SoundService")
		s:Play()
		task.delay(1, function() (holder or s):Destroy() end)
	end
	local run, ranAt = 0, 0
	local Gore = require(script.Parent:WaitForChild("Gore"))
	-- ✴️ The muzzle's flare (rax/view.mjs:4798, 8031): a star of eight points across the barrel, 0.36 m wide, and a
	-- point ahead to 0.15 m, white going amber. The SMG's is three quarters of the size and lasts 85 ms.
	local function flare(at, way)
		local star = Instance.new("Model")
		local born, bars = os.clock(), {}
		for i = 0, 4 do
			local p = Instance.new("Part")
			p.Material, p.Color = Enum.Material.Neon, Color3.fromHex("ffffec")
			p.Anchored, p.CanCollide, p.CanQuery, p.CanTouch, p.CastShadow = true, false, false, false, false
			p.Parent = star
			bars[i + 1] = p
		end
		star.Parent = workspace
		local face = CFrame.lookAlong(at, way)
		local conn
		conn = game:GetService("RunService").RenderStepped:Connect(function()
			local age = (os.clock() - born) / 0.085
			if age >= 1 then
				conn:Disconnect()
				star:Destroy()
				return
			end
			local size, color = 0.75 * (1 - age * age) * (1 / 0.3), Color3.fromHex("ffffec"):Lerp(Color3.fromHex("ffaa36"), age)
			for i = 1, 4 do
				bars[i].Size, bars[i].Color = Vector3.new(0.36 * size * (if i % 2 == 1 then 1 else 0.62), 0.03 * size, 0.02 * size), color
				bars[i].CFrame = face * CFrame.new(0, 0, -0.025 * size) * CFrame.Angles(0, 0, (i - 1) * math.pi / 4)
			end
			bars[5].Size, bars[5].Color = Vector3.new(0.03 * size, 0.03 * size, 0.15 * size), color
			bars[5].CFrame = face * CFrame.new(0, 0, -0.075 * size)
		end)
	end
	-- 🟡 Rounds, as this screen sees them (rax/match.mjs stepBullets, the same rule the room flies them by):
	-- straight at 32 m/s, off every surface, ended by a body. The room says when one is truly gone.
	local rounds, mine = {}, {}
	local function fly(from, way, id, by)
		local part = Instance.new("Part")
		part.Name, part.Shape, part.Size = "Round", Enum.PartType.Ball, Vector3.new(0.45, 0.45, 0.45)
		part.Material, part.Color = Enum.Material.Neon, Color3.fromHex("ffe066")
		part.Anchored, part.CanCollide, part.CanQuery, part.CanTouch, part.CastShadow = true, false, false, false, false
		part.Position, part.Parent = from, workspace
		local r = { part = part, at = from, v = way * Feel.ROUND, bounces = 0, born = os.clock(), by = by, id = id }
		table.insert(rounds, r)
		return r
	end
	local function gone(r)
		local at = table.find(rounds, r)
		if at then table.remove(rounds, at) end
		r.part:Destroy()
	end
	game:GetService("RunService").RenderStepped:Connect(function(dt)
		local now, heads = os.clock(), workspace:FindFirstChild("Heads")
		for i = #rounds, 1, -1 do
			local r, left = rounds[i], Feel.ROUND * dt
			local params = RaycastParams.new()
			params.IgnoreWater = true
			params.FilterDescendantsInstances = if now - r.born < 0.25 and r.by then { r.by } else {}
			local dead = now - r.born > 20
			while left > 0.01 and not dead do
				local way = r.v.Unit
				local hit = workspace:Raycast(r.at, way * left, params)
				if not hit then
					r.at += way * left
					break
				end
				local model = hit.Instance:FindFirstAncestorOfClass("Model")
				local horde, bodies = workspace:FindFirstChild("Horde"), workspace:FindFirstChild("Bodies")
				if (heads and hit.Instance:IsDescendantOf(heads)) or (horde and hit.Instance:IsDescendantOf(horde)) or (bodies and hit.Instance:IsDescendantOf(bodies)) then
					-- (A head: the room says whether the round stays in it.)
					left -= (hit.Position - r.at).Magnitude + 0.5
					r.at = hit.Position + way * 0.5
				elseif model and model:FindFirstChildOfClass("Humanoid") then
					dead = true
				else
					left -= (hit.Position - r.at).Magnitude
					r.at = hit.Position + hit.Normal * 0.05
					r.v -= 2 * r.v:Dot(hit.Normal) * hit.Normal
					r.bounces += 1
					dead = r.bounces > 16
				end
			end
			if dead or r.at.Y < -200 or r.at.Magnitude > 4000 then gone(r) else r.part.Position = r.at end
		end
	end)
	shot.OnClientEvent:Connect(function(kind, at, who, step, way, id)
		if kind == "gone" then
			for _, r in rounds do
				if r.id == at then gone(r) break end
			end
			return
		end
		if kind == "gib" then
			-- (A zombie shot dead: its blood and meat, and its stump's, and the soft pop. rax/client.mjs:9067 gibBurst 0.8)
			-- (at: its middle. who: the round's way. step: the part torn off, if one was. way: its trunk.)
			Gore.zombie(at, who)
			if typeof(step) == "Instance" then Gore.bleed(step, 3.2) end
			if typeof(step) == "Instance" and typeof(way) == "Instance" then Gore.bleed(way, 3.2) end
			sound("headpop", at)
			-- (The shooter hears the kill: 330 Hz, then 247. rax/sfx.mjs hitDing)
			if id == player and heard.killDing then sound("killDing") end
			return
		end
		if kind == "shot" and typeof(way) == "Vector3" then
			flare(at, way)
			-- (This screen's own round is already flying: it takes the room's number for it.)
			if who == player then
				local r = table.remove(mine, 1)
				if r then r.id = id end
			else
				fly(at, way, id, who and who.Character)
			end
		end
		if kind == "shot" and who == player then return end
		if heard[kind] then sound(kind, if typeof(at) == "Vector3" then at else nil, if kind == "shot" then step else nil) end
	end)

	-- The shooter sees the shot at once. The server does the harm, and shows it to the others.
	local function shoot()
		local body, now = player.Character, os.clock()
		local tool = body and body:FindFirstChild(Feel.GUN)
		if not tool or now - last < Feel.EVERY or (player:GetAttribute("Rounds") or Feel.CLIP) <= 0 then return end
		last = now
		local camera = workspace.CurrentCamera
		local from, way = camera.CFrame.Position, camera.CFrame.LookVector * Feel.FAR
		local hit = cast(from, way, false)
		local to, barrel, horde = if hit then hit.Position else from + way, tool:FindFirstChild("Barrel"), workspace:FindFirstChild("Horde")
		-- 🔫 The round leaves the barrel's end, where the gun is in this player's own hands (rax/world.mjs
		-- muzzleOf: the face that reaches furthest forward). The server has the body but not its pose, so it is told.
		local muzzle = if barrel then (barrel.CFrame * CFrame.new(0, 0, -barrel.Size.Z / 2)).Position else nil
		shot:FireServer(to, muzzle)
		if muzzle and (to - muzzle).Magnitude > 0.1 then
			table.insert(mine, fly(muzzle, (to - muzzle).Unit, nil, body))
			flare(muzzle, (to - muzzle).Unit)
		end
		kicked = now
		-- 📳 The pad (rax/rumble.mjs:49): 85 ms at full for a shot, 45 ms at 0.55 for each round of a run.
		local auto = now - ranAt < 0.4
		rumbleTill, rumble = now + (if auto then 0.045 else 0.085), if auto then 0.55 else 1
		pcall(function()
			Haptics:SetMotor(Enum.UserInputType.Gamepad1, Enum.VibrationMotor.Large, rumble)
			Haptics:SetMotor(Enum.UserInputType.Gamepad1, Enum.VibrationMotor.Small, rumble)
		end)
		run = if now - ranAt < 0.4 then run + 1 else 0
		ranAt = now
		sound("shot", nil, run)
		player:SetAttribute("Shot", now) -- (for the pulse: Hud.luau)
		if hit and horde and hit.Instance:IsDescendantOf(horde) then flash = now end
	end

	-- A touch screen fires with the tool's own tap.
	local armed = setmetatable({}, { __mode = "k" })
	local function arm(tool)
		if armed[tool] or not tool:IsA("Tool") or tool.Name ~= Feel.GUN then return end
		armed[tool] = true
		tool.Activated:Connect(function()
			if Input.PreferredInput.Name == "Touch" then shoot() end
		end)
	end
	local function watch(body)
		body.ChildAdded:Connect(arm)
		for _, child in body:GetChildren() do arm(child) end
	end
	player.CharacterAdded:Connect(watch)
	if player.Character then watch(player.Character) end

	-- The pad as it is now: both sticks, both triggers, and which of Y, L3 and A are down.
	-- The buttons are read here and not from events, which a console can keep for itself.
	local function pad()
		local look, move, lt, rt, down = Vector3.zero, Vector3.zero, 0, 0, {}
		local pads = Input:GetConnectedGamepads()
		if #pads > 0 then
			for _, input in Input:GetGamepadState(pads[1]) do
				local key = input.KeyCode
				if key == Enum.KeyCode.Thumbstick2 then look = input.Position
				elseif key == Enum.KeyCode.Thumbstick1 then move = input.Position
				elseif key == Enum.KeyCode.ButtonL2 then lt = input.Position.Z
				elseif key == Enum.KeyCode.ButtonR2 then rt = input.Position.Z
				elseif input.UserInputState == Enum.UserInputState.Begin then down[key.Name] = true end
			end
		end
		return look, move, lt, rt, down
	end
	-- A dead zone is a circle. The travel outside it is scaled to the full range.
	local function stick(at)
		local reach = math.sqrt(at.X * at.X + at.Y * at.Y)
		if reach < Feel.DEAD then return 0, 0 end
		local scale = math.min(1, (reach - Feel.DEAD) / (1 - Feel.DEAD)) / reach
		return at.X * scale, at.Y * scale
	end

	local function flip() boom = if boom < Feel.BOOM_NEAR then Feel.BOOM else 0 end

	-- The dash: a low hop at one speed, the way the stick is tilted. Only from the ground.
	local function dash(right, ahead)
		local body = player.Character
		local human, root = body and body:FindFirstChildOfClass("Humanoid"), body and body:FindFirstChild("HumanoidRootPart")
		if not owned or not human or not root or human.FloorMaterial == Enum.Material.Air or body:GetAttribute("Riding") then return end
		local way = Vector3.new(math.cos(yaw) * right - math.sin(yaw) * ahead, 0, -math.sin(yaw) * right - math.cos(yaw) * ahead)
		if way.Magnitude < 0.01 then return end
		dashWay, dashFrom = way.Unit, os.clock()
		human:ChangeState(Enum.HumanoidStateType.Freefall)
		root.AssemblyLinearVelocity = dashWay * Feel.DASH + Vector3.new(0, Feel.DASH_LIFT, 0)
	end

	-- The second jump, anytime before landing.
	local function again()
		local body = player.Character
		local human, root = body and body:FindFirstChildOfClass("Humanoid"), body and body:FindFirstChild("HumanoidRootPart")
		if not human or not root or not spare or human.FloorMaterial ~= Enum.Material.Air then return end
		if human:GetState() == Enum.HumanoidStateType.Swimming then return end
		spare = false
		local v = root.AssemblyLinearVelocity
		root.AssemblyLinearVelocity = Vector3.new(v.X, Feel.LIFT, v.Z)
	end

	Input.InputBegan:Connect(function(input, taken)
		if not owned then return end
		local key = input.KeyCode
		if input.UserInputType == Enum.UserInputType.MouseButton1 and not taken then
			shoot()
		elseif key == Enum.KeyCode.V and not taken then
			flip()
		elseif taps[key.Name] and not taken then
			-- The same key twice in a quarter second.
			local now = os.clock()
			if tapped == key and now - tappedAt < Feel.TAP then
				tapped = nil
				dash(taps[key.Name][1], taps[key.Name][2])
			else
				tapped, tappedAt = key, now
			end
		elseif key == Enum.KeyCode.Space and not taken then
			again()
		end
	end)
	Input.InputChanged:Connect(function(input)
		if owned and input.UserInputType == Enum.UserInputType.MouseWheel then
			boom = math.clamp(boom - input.Position.Z * 3, 0, Feel.BOOM_FAR)
		end
	end)

	-- The eye becomes ours, and goes back to Roblox.
	local function take(camera, human)
		local x, y = camera.CFrame:ToOrientation()
		yaw, pitch, kick, lens, broke = y, x, 0, 1, true
		Input.MouseIconEnabled, human.AutoRotate = false, false
		pcall(function() game:GetService("StarterGui"):SetCoreGuiEnabled(Enum.CoreGuiType.Backpack, false) end)
	end
	local function give(camera)
		camera.CameraType, camera.FieldOfView = Enum.CameraType.Custom, Feel.FOV
		Input.MouseIconEnabled, Input.MouseBehavior = true, Enum.MouseBehavior.Default
		for shoulder, base in bases do shoulder.C0 = base end
		local body = player.Character
		local human = body and body:FindFirstChildOfClass("Humanoid")
		if human then human.AutoRotate = true end
		if not body then return end
		for _, part in body:GetDescendants() do
			if part:IsA("BasePart") or part:IsA("Decal") then part.LocalTransparencyModifier = 0 end
		end
	end

	Run:BindToRenderStep("RaxGun", Enum.RenderPriority.Last.Value, function(dt)
		local camera, body = workspace.CurrentCamera, player.Character
		local human = body and body:FindFirstChildOfClass("Humanoid")
		local root, head = body and body:FindFirstChild("HumanoidRootPart"), body and body:FindFirstChild("Head")
		local tool = body and body:FindFirstChild(Feel.GUN)
		gui.Enabled = tool ~= nil
		local own = human ~= nil and root ~= nil and head ~= nil and human.Health > 0 and Input.PreferredInput.Name ~= "Touch"
		if own ~= owned then
			owned = own
			if own then take(camera, human) else give(camera) end
		end
		if not own then return end

		local look, move, lt, rt, down = pad()
		-- Y: a tap changes the view, whatever the left stick is doing. Held longer, the stick reels the camera.
		local now = os.clock()
		if down.ButtonY and not was.ButtonY then
			yDown, yFrom = now, boom
		elseif was.ButtonY and not down.ButtonY and yDown then
			if now - yDown < 0.35 then
				boom = yFrom
				flip()
			end
			yDown = nil
		end
		if down.ButtonL3 and not was.ButtonL3 and not down.ButtonR3 then dash(stick(move)) end -- (both sticks in is the debug layer)
		if down.ButtonA and not was.ButtonA then again() end
		was = down
		-- 🔫 The gun's kick (rax/view.mjs:7736, armory.mjs smg): back 0.02 m by |sin(14·t)|, t a half sine of 0.12 over
		-- 170 ms, and no turn. The hand holds the grip, so the arm goes with it.
		local grip = tool and body:FindFirstChild("RightGrip", true)
		if grip and grip:IsA("Weld") and grip.Part0 then
			gripBase[grip] = gripBase[grip] or grip.C0
			local f, muzzleEnd = (now - kicked) / 0.17, tool:FindFirstChild("Barrel")
			local back = if f < 1 then 0.02 * math.abs(math.sin(14 * 0.12 * math.sin(math.pi * f))) * METRE else 0
			grip.C0 = if back > 0 and muzzleEnd then CFrame.new(grip.Part0.CFrame:VectorToObjectSpace(-muzzleEnd.CFrame.LookVector * back)) * gripBase[grip] else gripBase[grip]
		end
		-- The lens. LT is analog, and the other mouse button or Z gives the full pressure.
		local squeeze = if lt > Feel.LENS_START then (lt - Feel.LENS_START) / (1 - Feel.LENS_START) else 0
		if Input:IsMouseButtonPressed(Enum.UserInputType.MouseButton2) or Input:IsKeyDown(Enum.KeyCode.Z) then squeeze = 1 end
		lens += (1 + (Feel.LENS - 1) * squeeze - lens) * (1 - math.exp(-math.min(0.1, dt) * 9))
		local raise = math.clamp((lens - 1) / (Feel.AIM_FULL - 1), 0, 1)

		-- The right stick turns the eye. The lens divides the turn. The yaw doubles after a while at the rim.
		-- (The stick's reach is raised to 1.6, so a small tilt is a slow turn. The rim is past 0.92.)
		local x, y = stick(look)
		local reach = math.sqrt(x * x + y * y)
		if reach > 0 then x, y = x * reach ^ 0.6, y * reach ^ 0.6 end
		rim = if math.abs(look.X) > 0.92 then rim + dt else 0
		yaw -= rad(x * Feel.YAW * (if rim > Feel.RIM_AFTER then 2 else 1) * dt / lens)
		pitch += rad(y * Feel.PITCH * dt / lens)
		if Input.PreferredInput.Name == "KeyboardAndMouse" then
			Input.MouseBehavior = Enum.MouseBehavior.LockCenter
			local moved = Input:GetMouseDelta()
			yaw -= rad(moved.X * Feel.MOUSE / lens)
			pitch -= rad(moved.Y * Feel.MOUSE / lens)
		end
		pitch = math.clamp(pitch, rad(-85), rad(85))

		-- Y held: the left stick reels the camera, and the body waits.
		local _, push = stick(move)
		if yDown and now - yDown >= 0.35 and math.abs(push) > 0.2 then
			boom = math.clamp(boom - push * Feel.REEL * dt, 0, Feel.BOOM_FAR)
		end
		local first = boom < Feel.BOOM_NEAR

		-- RT fires from the break for as long as it is held, until it comes back under the reset.
		if not broke and rt > Feel.BREAK then
			broke = true
		elseif broke and rt < Feel.RESET then
			broke = false
		end
		if broke or Input:IsMouseButtonPressed(Enum.UserInputType.MouseButton1) then shoot() end

		-- The body faces where the eye looks, and walks slower with the gun up.
		human.WalkSpeed = if yDown and now - yDown >= 0.35 then 0 else Feel.PACE * (1 - (1 - Feel.AIM_PACE) * raise)
		if human.FloorMaterial ~= Enum.Material.Air then spare = true end
		if not root.Parent:GetAttribute("Riding") then root.CFrame = CFrame.new(root.Position) * CFrame.Angles(0, yaw, 0) end -- (a board turns its rider)
		-- A dash keeps its speed for as long as rax's hop lasts, or until it lands.
		if dashWay then
			local gone = os.clock() - dashFrom
			if gone > Feel.DASH_TIME or (gone > 0.12 and human.FloorMaterial ~= Enum.Material.Air) then
				dashWay = nil
			else
				root.AssemblyLinearVelocity = Vector3.new(dashWay.X * Feel.DASH, root.AssemblyLinearVelocity.Y, dashWay.Z * Feel.DASH)
			end
		end
		local turn = CFrame.Angles(0, yaw, 0) * CFrame.Angles(pitch, 0, 0)
		local eye = head.Position + Vector3.new(0, 0.2, 0)
		local dir, flat = turn.LookVector, CFrame.Angles(0, yaw, 0)
		Gait.look.pitch, Gait.look.raise = pitch, raise
		local at
		if first then
			-- The eye bobs with the stride: up twice a stride and aside once, less with the gun up.
			-- The head rolls a little on to the sights.
			local rig = Gait.own
			local amp, phase = if rig then rig.amp * (1 - raise) else 0, (if rig then rig.phase else 0) + math.pi / 4
			local bob = flat.RightVector * math.cos(phase) * 0.022 * amp * METRE + Vector3.new(0, math.sin(2 * phase) * 0.03 * amp * METRE, 0)
			-- 👁️ Through its own eye the body is drawn, all but its head (rax/view.mjs:8795): the eye is 20 cm ahead
			-- of the neck, so looking down the chest is under the chin, the hands are in view and the legs stride
			-- out in front; and further ahead still the more it looks down, 12 cm more at straight down, so the
			-- eye is never inside the top of its own chest.
			local down = math.clamp(-pitch / rad(80), 0, 1)
			local ahead = flat.LookVector * (0.20 + 0.12 * down * down) * METRE
			at = CFrame.new(eye + ahead + bob) * turn * CFrame.new(SIGHT * raise) * CFrame.Angles(0, 0, -0.065 * raise)
			trail, meet = nil, nil
		else
			-- rax's third person (view.mjs 5579) is the POVkite's lens: the eye trails the head, and sits back along the look and a
			-- little over it, off the right shoulder. It looks at what the body's own sightline meets.
			trail = if trail and (trail - eye).Magnitude < 8 * METRE then trail:Lerp(eye, 1 - math.exp(-11 * dt)) else eye
			if (trail - eye).Magnitude > 3 * METRE then trail = eye + (trail - eye).Unit * 3 * METRE end
			out = if out then out + (boom - out) * (1 - math.exp(-dt * 16)) else boom
			local metres = out / METRE
			local back = (-dir + Vector3.new(0, 0.22, 0)).Unit
			local want = trail + back * out + flat.RightVector * math.min(1.1, 0.26 * metres) * METRE
				+ Vector3.new(0, 0.22 * (1 - math.min(1, metres / 1.2)) * METRE, 0)
			local feet = root.Position.Y - human.HipHeight - root.Size.Y / 2
			want = Vector3.new(want.X, math.max(want.Y, feet + 0.3 * METRE), want.Z)
			-- (No further back than what is in the way: Roblox cannot cut a wall open as rax does.)
			local wall = cast(eye, want - eye, true)
			if wall then want = wall.Position + (eye - want).Unit * 0.16 * METRE end
			local seen = cast(eye, dir * 160 * METRE, false)
			local far = math.max(3 * METRE, if seen then (seen.Position - eye).Magnitude else 160 * METRE)
			meet = if meet then meet + (far - meet) * (1 - math.exp(-dt * 21)) else far
			-- The kite drifts and tilts in its breeze, more with more line, and zoom steadies it.
			local side, rise, roll = Kite.drift(now, player.UserId % 4, metres, lens)
			want += flat.RightVector * side * METRE + Vector3.new(0, rise * METRE, 0)
			at = CFrame.lookAt(want, eye + dir * meet) * CFrame.Angles(0, 0, roll)
		end
		camera.CameraType, camera.CFrame, camera.Focus = Enum.CameraType.Scriptable, at, CFrame.new(eye)
		-- The others are told how much line is out, so they see this body's kite.
		local line = if first then 0 else math.round(boom)
		if line ~= lineSaid and now - lineAt > 0.4 then
			lineSaid, lineAt = line, now
			shared:WaitForChild("Line"):FireServer(line)
		end
		-- rax's view is 85 degrees on the shorter side of the screen, and the lens divides its tangent.
		local size = camera.ViewportSize
		local half = math.tan(rad(Feel.FOV) / 2) / math.min(1, size.X / size.Y) / lens
		camera.FieldOfView = math.min(120, math.deg(2 * math.atan(half)))

		-- In first person the head is not drawn, nor what is worn on it: the rest of the body is. (Posed in Gait.luau.)
		for _, part in body:GetDescendants() do
			if part:IsA("BasePart") or part:IsA("Decal") then
				local worn = part:FindFirstAncestorOfClass("Accessory")
				local onHead = part.Name == "Head" or (part.Parent and part.Parent.Name == "Head") or (worn ~= nil and not (tool and part:IsDescendantOf(tool)))
				part.LocalTransparencyModifier = if first and onHead then 1 else 0
			end
		end

		-- The corners stand 7 out, and further with the walk while the lens is open. A shot throws
		-- them 3 further, white, for a tenth of a second. Down the sights there is one red point.
		local view, now = camera.ViewportSize, os.clock()
		local unit = math.max(2, math.floor(view.Y / 360))
		local mid = Vector2.new(math.floor(view.X / 2), math.floor(view.Y / 2))
		local zoom = math.clamp((lens - 1) / 1.2, 0, 1)
		local pace = if root then (root.AssemblyLinearVelocity * Vector3.new(1, 0, 1)).Magnitude * 0.3 else 0
		local fired, struck = now - last < 0.1, now - flash < 0.1
		local half = 7 + math.round(pace * 5 * (1 - zoom)) + (if fired then 3 else 0)
		local sight, n = first and zoom > 0.12, 0
		for _, sx in { -1, 1 } do
			for _, sy in { -1, 1 } do
				local x, y = if sx < 0 then -half - 1 else half, if sy < 0 then -half - 1 else half
				for _, at in { { if sx < 0 then x else x - 3, y, 4, 1 }, { x, if sy < 0 then y else y - 3, 1, 4 } } do
					n += 1
					local arm = arms[n]
					arm.face.Visible, arm.shade.Visible = not sight, not sight
					arm.face.BackgroundColor3 = if fired then white else cyan
					lay(arm.shade, unit, mid, at[1] + 1, at[2] - 1, at[3], at[4])
					lay(arm.face, unit, mid, at[1], at[2], at[3], at[4])
				end
			end
		end
		lay(plate, unit, mid, -2, -2, 4, 4)
		lay(point, unit, mid, -1, -1, 2, 2)
		point.BackgroundColor3 = if sight then red elseif struck then hit else white
	end)
end
