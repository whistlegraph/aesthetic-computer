local Players = game:GetService("Players")
local RunService = game:GetService("RunService")
local MarketplaceService = game:GetService("MarketplaceService")
local Shared = game.ReplicatedStorage:WaitForChild("MathTramp")
local Court, Round, Baked, Title = require(Shared:WaitForChild("Court")), require(Shared:WaitForChild("Round")), require(Shared:WaitForChild("Baked")), require(Shared:WaitForChild("Title"))
local remote = Shared:WaitForChild("Tramp")
local Ink = require(Shared:WaitForChild("Ink"))
local Cloth, Mat = require(Shared:WaitForChild("Cloth")), require(script:WaitForChild("Mat"))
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
	l.RichText, l.Font, l.TextScaled, l.Text, l.Parent = true, Enum.Font.FredokaOne, true, "", parent
	return l
end
local sum = label(gui, UDim2.fromScale(0.38, 0.14), UDim2.fromScale(0.5, 0.07), white)
local run = label(gui, UDim2.fromScale(0.4, 0.07), UDim2.fromScale(0.5, 0.21), Color3.fromRGB(255, 234, 104))
local why = label(gui, UDim2.fromScale(0.8, 0.07), UDim2.fromScale(0.5, 0.88), white)
-- The bounces nobody is asking about, counted large under the mat, clear of the answers,
-- with rax's two ways to make the number either side.
local tally = label(gui, UDim2.fromScale(0.2, 0.17), UDim2.fromScale(0.5, 0.76), white)
local ways = { label(gui, UDim2.fromScale(0.16, 0.075), UDim2.fromScale(0.31, 0.81), white), label(gui, UDim2.fromScale(0.16, 0.075), UDim2.fromScale(0.69, 0.81), white) }
sum.Text = "Bounce to start!"
-- The pads need the middle. A wide screen puts the sum up beside Roblox's own
-- buttons; a small one gives up the list of people.
local function fit()
	local view = workspace.CurrentCamera.ViewportSize
	local wide = view.X > view.Y
	gui.IgnoreGuiInset = wide
	sum.Size, sum.Position = UDim2.fromScale(0.38, if wide then 0.13 else 0.08), UDim2.fromScale(0.5, 0.01)
	run.Size, run.Position = UDim2.fromScale(0.4, if wide then 0.065 else 0.045), UDim2.fromScale(0.5, if wide then 0.14 else 0.09)
	game:GetService("StarterGui"):SetCoreGuiEnabled(Enum.CoreGuiType.PlayerList, math.min(view.X, view.Y) > 500)
end
workspace.CurrentCamera:GetPropertyChangedSignal("ViewportSize"):Connect(fit)
fit()

local faces = {}
for pad = 1, 3 do
	local board = Instance.new("BillboardGui")
	board.Adornee, board.AlwaysOnTop = court:WaitForChild("Pad" .. pad), true
	board.Size, board.StudsOffsetWorldSpace, board.MaxDistance = UDim2.new(10, 24, 6, 18), Vector3.new(0, 3, 0), 2000
	board.Name, board.ResetOnSpawn, board.Parent = "Face" .. pad, false, player.PlayerGui
	faces[pad] = label(board, UDim2.fromScale(1, 1), UDim2.fromScale(0.5, 0), white)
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
for _, name in { "Net", "Rim", "Pad1", "Pad2", "Pad3" } do court:WaitForChild(name) end
local cloth = Cloth.new(Court.netRadius)
local mat = Mat.new(court, seat, cloth)
local function dress()
	if player:GetAttribute("gold") then mat:paint(Color3.fromRGB(255, 200, 60), Enum.Material.Metal) end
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

-- The camera hangs over the rider, leaning to the middle of the court, and never
-- turns: left stays left. The sticks steer by it, so every court feels the same.
local camera = workspace.CurrentCamera
-- Where the body would come down now: from the air nothing else tells you.
local spot = Instance.new("Part")
spot.Shape, spot.Size, spot.Material, spot.Color = Enum.PartType.Cylinder, Vector3.new(0.2, 5, 5), Enum.Material.Neon, white
spot.Anchored, spot.CanCollide, spot.CanTouch, spot.CanQuery, spot.Transparency, spot.Parent = true, false, false, false, 0.25, workspace
local watching
RunService:BindToRenderStep("MathTramp", Enum.RenderPriority.Camera.Value + 1, function(dt)
	local root = player.Character and player.Character:FindFirstChild("HumanoidRootPart")
	if not root then return end
	local p, middle = root.Position, Court.centre(seat)
	-- It drifts after the body sideways, and is all but tied to it up and down.
	local want = Vector3.new((p.X + middle.X) / 2, p.Y + 36, (p.Z + middle.Z) / 2 + 6)
	if not watching or (watching - want).Magnitude > 120 then watching = want end
	local side, rise = 1 - math.exp(-5 * dt), 1 - math.exp(-14 * dt)
	watching = Vector3.new(watching.X + (want.X - watching.X) * side, watching.Y + (want.Y - watching.Y) * rise, watching.Z + (want.Z - watching.Z) * side)
	camera.CameraType = Enum.CameraType.Scriptable
	camera.CFrame = CFrame.new(watching) * CFrame.Angles(math.rad(-82), 0, 0)
	mat:draw()
	local under = Court.at(seat, p.X, p.Z)
	local y = if under then Court.top + cloth:height(p.X - middle.X, p.Z - middle.Z) + 0.9 else -500
	spot.CFrame = CFrame.new(p.X, y, p.Z) * CFrame.Angles(0, 0, math.pi / 2)
end)

-- Coming down: tell the server where, then ride the cloth down and up for as
-- long as rax's does, and go. The wait for the answer hides at the bottom.
local pressed, body
local function launch(root, humanoid, result)
	humanoid:ChangeState(Enum.HumanoidStateType.Freefall)
	local v = root.AssemblyLinearVelocity
	root.AssemblyLinearVelocity = Vector3.new(v.X, result.launch, v.Z)
	if trail then
		trail.Color = if player:GetAttribute("rainbow") then ColorSequence.new(rainbow) else ColorSequence.new(Court.colors[(result.streak % 3) + 1])
	end
end
local function count(n)
	tally.Text = if n then tostring(n) else ""
	local pair = n and Baked.counts[n] or {}
	for i = 1, 2 do ways[i].Text = Ink(pair[i] or "") end
end
local function tell(result)
	count(result.count)
	run.Text = if result.kind == "saved" then "🛟 Saved! Streak " .. result.streak
		elseif result.streak > 0 then "Streak " .. result.streak
		elseif (result.lost or 0) > 0 then "Streak over: " .. result.lost else ""
	why.Text = if result.why then Ink(result.line .. " = " .. result.n) .. ".  " .. result.why else ""
	note(result.count or result.streak, result.kind ~= "miss")
	if result.ask then
		sum.Text = Ink(result.ask.line)
		for pad = 1, 3 do faces[pad].Text = tostring(result.ask.answers[pad] or "") end
	end
end
remote.OnClientEvent:Connect(function(result)
	if pressed then pressed.result = result end
	tell(result)
end)

local function embody(character)
	body, pressed = character, nil
	local root = character:WaitForChild("HumanoidRootPart")
	wear(root)
end
player.CharacterAdded:Connect(embody)
if player.Character then task.spawn(embody, player.Character) end

-- From the middle of the body to the soles.
local function soles(root, humanoid) return humanoid.HipHeight + root.Size.Y / 2 end
local STEER, EASE = 32, 7
RunService.Stepped:Connect(function(_, dt)
	cloth:step(dt)
	local root = body and body:FindFirstChild("HumanoidRootPart")
	local humanoid = body and body:FindFirstChildOfClass("Humanoid")
	if not root or not humanoid or humanoid.Health <= 0 then return end
	local p, v, middle = root.Position, root.AssemblyLinearVelocity, Court.centre(seat)
	-- One way of steering, in the air and on the cloth: ease toward the stick.
	local want, ease = humanoid.MoveDirection * STEER, 1 - math.exp(-EASE * dt)
	local x, z = v.X + (want.X - v.X) * ease, v.Z + (want.Z - v.Z) * ease
	local feet = p.Y - soles(root, humanoid)
	if not pressed and v.Y < 0 and feet <= Court.top and feet > Court.top - 12 and Court.at(seat, p.X, p.Z) then
		-- A fast body is already into the cloth when it is noticed. Carry on from there.
		local depth = Cloth.depth(-v.Y)
		local into = math.asin(math.clamp((Court.top - feet) / depth, 0, 1)) / (math.pi / 2)
		pressed = { at = os.clock() - into * Baked.press / 2, depth = depth, sent = os.clock() }
		remote:FireServer(p.X, p.Z)
	end
	if pressed then
		local half, t = Baked.press / 2, os.clock() - pressed.at
		if pressed.result and not pressed.rising then
			-- Turn at the bottom, never before it.
			if t >= half then pressed.rising = os.clock() end
		end
		local down
		if pressed.rising then
			local up = (os.clock() - pressed.rising) / half
			down = math.cos(math.min(1, up) * math.pi / 2)
			if up >= 1 then
				local result = pressed.result
				pressed = nil
				root.AssemblyLinearVelocity = Vector3.new(x, 0, z)
				return launch(root, humanoid, result)
			end
		else
			down = math.sin(math.min(1, t / half) * math.pi / 2)
			-- Not answered yet: ask again, and in the end hop and land again.
			if os.clock() - pressed.sent > 0.3 then
				pressed.sent = os.clock()
				remote:FireServer(p.X, p.Z)
			end
			if t > 1 then
				pressed = nil
				root.CFrame += Vector3.new(0, Court.top + soles(root, humanoid) - p.Y, 0)
				root.AssemblyLinearVelocity = Vector3.new(x, 60, z)
				return
			end
		end
		local depth = pressed.depth * down
		cloth:press(p.X - middle.X, p.Z - middle.Z, depth)
		root.AssemblyLinearVelocity = Vector3.new(x * 0.5, 0, z * 0.5)
		root.CFrame += Vector3.new(0, Court.top + soles(root, humanoid) - depth - p.Y, 0)
		return
	end
	root.AssemblyLinearVelocity = Vector3.new(x, v.Y, z)
	if p.Y < Court.top - 20 then
		-- Off the edge: back over the middle, not a death.
		root.CFrame, root.AssemblyLinearVelocity = CFrame.new(middle + Vector3.new(0, 12, 0)), Vector3.zero
	end
end)
