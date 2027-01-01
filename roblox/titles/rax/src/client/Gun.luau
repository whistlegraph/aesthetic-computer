-- The gun in the hand, with rax's controls (rax/INPUT.md, sections 5 and 8).
-- While it is held the eye is ours, not Roblox's: the right stick turns it at
-- rax's rates, with no aim assist.
--
--   RT            fire, once a press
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
	local yDown, yFrom, was = nil, 0, {}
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
	shot.OnClientEvent:Connect(function(who, from, to)
		if who ~= player and typeof(from) == "Vector3" and typeof(to) == "Vector3" then trace(from, to) end
	end)

	-- The shooter sees the shot at once. The server does the harm, and shows it to the others.
	local function shoot()
		local body, now = player.Character, os.clock()
		local tool = body and body:FindFirstChild(Feel.GUN)
		if not tool or now - last < Feel.EVERY then return end
		last = now
		local camera = workspace.CurrentCamera
		local from, way = camera.CFrame.Position, camera.CFrame.LookVector * Feel.FAR
		local hit = cast(from, way, false)
		local to, barrel, horde = if hit then hit.Position else from + way, tool:FindFirstChild("Barrel"), workspace:FindFirstChild("Horde")
		trace(if barrel then barrel.Position else from, to)
		shot:FireServer(to)
		player:SetAttribute("Shot", now) -- (for the pulse: Hud.luau)
		if owned then kick = rad(Feel.KICK) end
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
		if not owned or not human or not root or human.FloorMaterial == Enum.Material.Air then return end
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
		local own = tool ~= nil and human ~= nil and root ~= nil and head ~= nil and human.Health > 0 and Input.PreferredInput.Name ~= "Touch"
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
		if down.ButtonL3 and not was.ButtonL3 then dash(stick(move)) end
		if down.ButtonA and not was.ButtonA then again() end
		was = down
		-- The lens. LT is analog, and the other mouse button or Z gives the full pressure.
		local squeeze = if lt > Feel.LENS_START then (lt - Feel.LENS_START) / (1 - Feel.LENS_START) else 0
		if Input:IsMouseButtonPressed(Enum.UserInputType.MouseButton2) or Input:IsKeyDown(Enum.KeyCode.Z) then squeeze = 1 end
		lens += (1 + (Feel.LENS - 1) * squeeze - lens) * math.min(1, dt * 16)
		local raise = math.clamp((lens - 1) / (Feel.AIM_FULL - 1), 0, 1)

		-- The right stick turns the eye. The lens divides the turn. The yaw doubles after a while at the rim.
		local x, y = stick(look)
		rim = if math.abs(x) > 0.95 then rim + dt else 0
		yaw -= rad(x * Feel.YAW * (if rim > Feel.RIM_AFTER then 2 else 1) * dt / lens)
		pitch += rad(y * Feel.PITCH * dt / lens)
		if Input.PreferredInput.Name == "KeyboardAndMouse" then
			Input.MouseBehavior = Enum.MouseBehavior.LockCenter
			local moved = Input:GetMouseDelta()
			yaw -= rad(moved.X * Feel.MOUSE / lens)
			pitch -= rad(moved.Y * Feel.MOUSE / lens)
		end
		pitch = math.clamp(pitch, rad(-85), rad(85))
		kick *= math.exp(-dt * 12)

		-- Y held: the left stick reels the camera, and the body waits.
		local _, push = stick(move)
		if yDown and now - yDown >= 0.35 and math.abs(push) > 0.2 then
			boom = math.clamp(boom - push * Feel.REEL * dt, 0, Feel.BOOM_FAR)
		end
		local first = boom < Feel.BOOM_NEAR

		-- RT fires past the break, and not again until it is let up.
		if not broke and rt > Feel.BREAK then
			broke = true
			shoot()
		elseif broke and rt < Feel.RESET then
			broke = false
		end

		-- The body faces where the eye looks, and walks slower with the gun up.
		human.WalkSpeed = if yDown and now - yDown >= 0.35 then 0 else Feel.PACE * (1 - (1 - Feel.AIM_PACE) * raise)
		if human.FloorMaterial ~= Enum.Material.Air then spare = true end
		root.CFrame = CFrame.new(root.Position) * CFrame.Angles(0, yaw, 0)
		-- A dash keeps its speed for as long as rax's hop lasts, or until it lands.
		if dashWay then
			local gone = os.clock() - dashFrom
			if gone > Feel.DASH_TIME or (gone > 0.12 and human.FloorMaterial ~= Enum.Material.Air) then
				dashWay = nil
			else
				root.AssemblyLinearVelocity = Vector3.new(dashWay.X * Feel.DASH, root.AssemblyLinearVelocity.Y, dashWay.Z * Feel.DASH)
			end
		end
		local turn = CFrame.Angles(0, yaw, 0) * CFrame.Angles(pitch + kick, 0, 0)
		local eye = head.Position + Vector3.new(0, 0.2, 0)
		local at
		if first then
			at = CFrame.new(eye) * turn * CFrame.new(SIGHT * raise)
		else
			-- Behind and right of the head, and no further than what is in the way.
			local from = eye + Vector3.new(0, SHOULDER.Y, 0)
			local want = (CFrame.new(from) * turn * CFrame.new(SHOULDER.X, 0, boom)).Position
			local hit = cast(from, want - from, true)
			at = CFrame.new(if hit then hit.Position + (from - want).Unit * 0.6 else want) * turn
		end
		camera.CameraType, camera.CFrame, camera.Focus = Enum.CameraType.Scriptable, at, CFrame.new(eye)
		camera.FieldOfView = math.deg(2 * math.atan(math.tan(rad(Feel.FOV) / 2) / lens))

		-- The arm points where the eye looks. In first person only it and the gun are seen.
		local upper = body:FindFirstChild("RightUpperArm")
		local shoulder = upper and upper:FindFirstChild("RightShoulder")
		if shoulder then
			bases[shoulder] = bases[shoulder] or shoulder.C0
			shoulder.C0 = bases[shoulder] * CFrame.Angles(pitch + kick, 0, 0)
		end
		for _, part in body:GetDescendants() do
			if part:IsA("BasePart") or part:IsA("Decal") then
				part.LocalTransparencyModifier = if first and not (kept[part.Name] or part:IsDescendantOf(tool)) then 1 else 0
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
