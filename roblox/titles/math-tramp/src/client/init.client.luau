local Players = game:GetService("Players")
local RunService = game:GetService("RunService")
local MarketplaceService = game:GetService("MarketplaceService")
local Shared = game.ReplicatedStorage:WaitForChild("MathTramp")
local Court, Round, Baked, Title = require(Shared:WaitForChild("Court")), require(Shared:WaitForChild("Round")), require(Shared:WaitForChild("Baked")), require(Shared:WaitForChild("Title"))
local remote = Shared:WaitForChild("Tramp")
local player = Players.LocalPlayer
while not player:GetAttribute("Seat") do player:GetAttributeChangedSignal("Seat"):Wait() end
local seat = player:GetAttribute("Seat")
local court = workspace:WaitForChild("MathTramp"):WaitForChild("Court" .. seat)

local ink, white = Color3.fromRGB(20, 14, 48), Color3.new(1, 1, 1)
local gui = Instance.new("ScreenGui")
gui.Name, gui.ResetOnSpawn, gui.Parent = "MathTramp", false, player:WaitForChild("PlayerGui")
local function label(parent, size, position, color)
	local l = Instance.new("TextLabel")
	l.Size, l.Position, l.AnchorPoint = size, position, Vector2.new(0.5, 0)
	l.BackgroundTransparency, l.TextColor3, l.TextStrokeColor3, l.TextStrokeTransparency = 1, color, ink, 0
	l.Font, l.TextScaled, l.Text, l.Parent = Enum.Font.FredokaOne, true, "", parent
	return l
end
local sum = label(gui, UDim2.fromScale(0.7, 0.14), UDim2.fromScale(0.5, 0.07), white)
local count = label(gui, UDim2.fromScale(0.4, 0.07), UDim2.fromScale(0.5, 0.21), Color3.fromRGB(255, 234, 104))
local why = label(gui, UDim2.fromScale(0.8, 0.055), UDim2.fromScale(0.5, 0.29), Color3.fromRGB(100, 255, 224))
sum.Text = "Bounce to start!"

local faces = {}
for pad = 1, 3 do
	local board = Instance.new("BillboardGui")
	board.Adornee, board.AlwaysOnTop = court:WaitForChild("Pad" .. pad), true
	board.Size, board.StudsOffsetWorldSpace, board.MaxDistance = UDim2.new(10, 70, 6, 42), Vector3.new(0, 3, 0), 2000
	board.Parent = gui
	faces[pad] = label(board, UDim2.fromScale(1, 1), UDim2.fromScale(0.5, 0), Court.colors[pad])
end

local function note(streak, good)
	local s = Instance.new("Sound")
	s.SoundId, s.Volume = "rbxasset://sounds/electronicpingshort.wav", 0.6
	local midi = if good then Baked.notes[math.clamp(streak, 1, #Baked.notes)] else 45
	s.PlaybackSpeed, s.PlayOnRemove, s.Parent = 2 ^ ((midi - 69) / 12), true, gui
	s:Destroy()
end

local saver = Title.products.saver
local buttons = Instance.new("Frame")
buttons.Size, buttons.Position, buttons.BackgroundTransparency = UDim2.fromOffset(150, 150), UDim2.new(0, 10, 0.5, -75), 1
buttons.Parent = gui
Instance.new("UIListLayout", buttons).Padding = UDim.new(0, 6)
local function button(text, press)
	local b = Instance.new("TextButton")
	b.Size, b.BackgroundColor3, b.TextColor3, b.Font, b.TextScaled = UDim2.new(1, 0, 0, 44), ink, white, Enum.Font.FredokaOne, true
	b.Text, b.Parent = text, buttons
	Instance.new("UICorner", b)
	b.Activated:Connect(press)
	return b
end
if saver.id ~= 0 then
	local b = button("", function() MarketplaceService:PromptProductPurchase(player, saver.id) end)
	local function show() b.Text = "🛟 Streak Saver ×" .. (player:GetAttribute("Savers") or 0) end
	player:GetAttributeChangedSignal("Savers"):Connect(show)
	show()
end
for key, pass in Title.passes do
	if pass.id ~= 0 and not player:GetAttribute(key) then
		local b = button(pass.name, function() MarketplaceService:PromptGamePassPurchase(player, pass.id) end)
		MarketplaceService.PromptGamePassPurchaseFinished:Connect(function(who, id, bought)
			if who == player and id == pass.id and bought then b:Destroy(); player:SetAttribute(key, true) end
		end)
	end
end
local function dress()
	if player:GetAttribute("gold") then court.Net.Color, court.Net.Material = Color3.fromRGB(255, 200, 60), Enum.Material.Metal end
end
player:GetAttributeChangedSignal("gold"):Connect(dress)
dress()

local trail
local function wear(root)
	local a, b = Instance.new("Attachment"), Instance.new("Attachment")
	a.Position, b.Position, a.Parent, b.Parent = Vector3.new(-0.8, 0, 0), Vector3.new(0.8, 0, 0), root, root
	trail = Instance.new("Trail")
	trail.Attachment0, trail.Attachment1, trail.Lifetime, trail.LightEmission = a, b, 0.9, 0.6
	trail.Transparency, trail.Parent = NumberSequence.new(0.2, 1), root
end
local rainbow = {}
for i = 0, 6 do rainbow[i + 1] = ColorSequenceKeypoint.new(i / 6, Color3.fromHSV(i / 7, 0.7, 1)) end

-- The camera hangs over the rider and tips to keep the pads in view: from high
-- up they are straight below. The sticks steer by it, so every court feels the same.
local camera = workspace.CurrentCamera
RunService:BindToRenderStep("MathTramp", Enum.RenderPriority.Camera.Value + 1, function()
	local root = player.Character and player.Character:FindFirstChild("HumanoidRootPart")
	if not root then return end
	camera.CameraType = Enum.CameraType.Scriptable
	camera.CFrame = CFrame.lookAt(root.Position + Vector3.new(0, 30, 16), root.Position:Lerp(Court.centre(seat), 0.5))
end)

-- Coming down: tell the server where, press into the mat for as long as rax's
-- cloth takes, then go. The wait for the answer hides inside the press.
local pressed, body
local function land(root)
	local p = root.Position
	if not Court.at(seat, p.X, p.Z) then return end
	pressed = { at = os.clock(), sent = os.clock() }
	remote:FireServer(p.X, p.Z)
end
local function launch(result)
	local root = body and body:FindFirstChild("HumanoidRootPart")
	local humanoid = body and body:FindFirstChildOfClass("Humanoid")
	pressed = nil
	if not root or not humanoid then return end
	humanoid:ChangeState(Enum.HumanoidStateType.Freefall)
	local v = root.AssemblyLinearVelocity
	root.AssemblyLinearVelocity = Vector3.new(v.X, result.launch, v.Z)
	if trail then
		trail.Color = if player:GetAttribute("rainbow") then ColorSequence.new(rainbow) else ColorSequence.new(Court.colors[(result.streak % 3) + 1])
	end
	sum.Text = result.ask.line
	for pad = 1, 3 do faces[pad].Text = tostring(result.ask.answers[pad] or "") end
end
remote.OnClientEvent:Connect(function(result)
	local good = result.kind ~= "miss"
	count.Text = if result.streak > 0 then "Streak " .. result.streak elseif (result.lost or 0) > 0 then "Streak over: " .. result.lost else ""
	why.Text = if result.why then result.line .. " = " .. result.n .. ".  " .. result.why else ""
	if result.kind == "saved" then count.Text = "🛟 Saved! Streak " .. result.streak end
	note(result.streak, good)
	task.wait(math.max(0, Baked.press - (os.clock() - (if pressed then pressed.at else 0))))
	launch(result)
end)

local function embody(character)
	body, pressed = character, nil
	local root = character:WaitForChild("HumanoidRootPart")
	wear(root)
end
player.CharacterAdded:Connect(embody)
if player.Character then task.spawn(embody, player.Character) end

RunService.Heartbeat:Connect(function()
	local root = body and body:FindFirstChild("HumanoidRootPart")
	local humanoid = body and body:FindFirstChildOfClass("Humanoid")
	if not root or not humanoid or humanoid.Health <= 0 then return end
	if pressed then
		-- Nothing came back (a lost or refused landing): land again.
		if os.clock() - pressed.sent > 1 then pressed = nil end
	elseif humanoid.FloorMaterial ~= Enum.Material.Air and root.AssemblyLinearVelocity.Y < 5 then
		land(root)
	end
	-- Off the edge: back over the middle, not a death.
	if root.Position.Y < Court.top - 20 then
		root.CFrame, root.AssemblyLinearVelocity = CFrame.new(Court.centre(seat) + Vector3.new(0, 12, 0)), Vector3.zero
	end
end)
