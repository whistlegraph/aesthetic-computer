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
local mint, white = Color3.fromRGB(141, 255, 208), Color3.new(1, 1, 1)
local pink = Color3.fromRGB(255, 138, 216)
local kept = { RightUpperArm = true, RightLowerArm = true, RightHand = true }

return function(shared)
	local player, shot, Feel = Players.LocalPlayer, shared:WaitForChild("Shot"), require(shared:WaitForChild("Feel"))
	local yaw, pitch, kick, boom, lens = 0, 0, 0, Feel.BOOM, 1
	local owned, rim, broke, spare, last, flash = false, 0, false, true, 0, 0
	local yDown, yMoved = nil, false
	local dashWay, dashFrom, tapped, tappedAt = nil, 0, nil, 0
	local taps = { W = { 0, 1 }, S = { 0, -1 }, A = { -1, 0 }, D = { 1, 0 } } -- right and ahead
	local bases = setmetatable({}, { __mode = "k" }) -- each shoulder's own C0

	-- The sights are rax's mint brackets. They close in with the lens.
	local gui = Instance.new("ScreenGui")
	gui.Name, gui.ResetOnSpawn, gui.IgnoreGuiInset, gui.Enabled = "Sights", false, true, false
	local marks = {}
	local function mark(wide, tall, side, out, up)
		local frame = Instance.new("Frame")
		frame.Size, frame.AnchorPoint, frame.BackgroundColor3, frame.BorderSizePixel = UDim2.fromOffset(wide, tall), Vector2.new(0.5, 0.5), mint, 0
		frame.Position, frame.Parent = UDim2.fromScale(0.5, 0.5), gui
		table.insert(marks, { frame = frame, side = side, out = out, up = up })
	end
	mark(3, 3, 0, 0, 0)
	for _, side in { -1, 1 } do
		mark(3, 24, side, 0, 0)
		mark(9, 3, side, -3, -11)
		mark(9, 3, side, -3, 11)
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

	-- The pad as it is now: both sticks and both triggers.
	local function pad()
		local look, move, lt, rt = Vector3.zero, Vector3.zero, 0, 0
		local pads = Input:GetConnectedGamepads()
		if #pads > 0 then
			for _, input in Input:GetGamepadState(pads[1]) do
				local key = input.KeyCode
				if key == Enum.KeyCode.Thumbstick2 then look = input.Position
				elseif key == Enum.KeyCode.Thumbstick1 then move = input.Position
				elseif key == Enum.KeyCode.ButtonL2 then lt = input.Position.Z
				elseif key == Enum.KeyCode.ButtonR2 then rt = input.Position.Z end
			end
		end
		return look, move, lt, rt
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

	Input.InputBegan:Connect(function(input, taken)
		if not owned then return end
		local key = input.KeyCode
		if input.UserInputType == Enum.UserInputType.MouseButton1 and not taken then
			shoot()
		elseif key == Enum.KeyCode.ButtonY then
			yDown, yMoved = os.clock(), false
		elseif key == Enum.KeyCode.V and not taken then
			flip()
		elseif key == Enum.KeyCode.ButtonL3 then
			local _, move = pad()
			dash(stick(move))
		elseif taps[key.Name] and not taken then
			-- The same key twice in a quarter second.
			local now = os.clock()
			if tapped == key and now - tappedAt < Feel.TAP then
				tapped = nil
				dash(taps[key.Name][1], taps[key.Name][2])
			else
				tapped, tappedAt = key, now
			end
		elseif key == Enum.KeyCode.ButtonA or (key == Enum.KeyCode.Space and not taken) then
			-- The second jump, anytime before landing.
			local body = player.Character
			local human, root = body and body:FindFirstChildOfClass("Humanoid"), body and body:FindFirstChild("HumanoidRootPart")
			if not human or not root or not spare or human.FloorMaterial ~= Enum.Material.Air then return end
			if human:GetState() == Enum.HumanoidStateType.Swimming then return end
			spare = false
			local v = root.AssemblyLinearVelocity
			root.AssemblyLinearVelocity = Vector3.new(v.X, Feel.LIFT, v.Z)
		end
	end)
	Input.InputEnded:Connect(function(input)
		if input.KeyCode ~= Enum.KeyCode.ButtonY or not yDown then return end
		if owned and not yMoved and os.clock() - yDown < 0.35 then flip() end
		yDown = nil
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

		local look, move, lt, rt = pad()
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
		if yDown and math.abs(push) > 0.2 then
			yMoved = true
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
		human.WalkSpeed = if yDown then 0 else Feel.PACE * (1 - (1 - Feel.AIM_PACE) * raise)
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

		local gap, color = 24 - 12 * raise, if os.clock() - flash < 0.1 then white else mint
		for _, m in marks do
			m.frame.Position = UDim2.new(0.5, m.side * (gap + m.out), 0.5, m.up)
			m.frame.BackgroundColor3 = color
		end
	end)
end
