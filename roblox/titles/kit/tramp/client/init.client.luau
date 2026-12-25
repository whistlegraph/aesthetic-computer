local Players = game:GetService("Players")
local RunService = game:GetService("RunService")
local UserInputService = game:GetService("UserInputService")
local MarketplaceService = game:GetService("MarketplaceService")
local Shared = game.ReplicatedStorage:WaitForChild("MathTramp")
local Court, Round, Baked, Title = require(Shared:WaitForChild("Court")), require(Shared:WaitForChild("Round")), require(Shared:WaitForChild("Baked")), require(Shared:WaitForChild("Title"))
local remote = Shared:WaitForChild("Tramp")
local Ink = require(Shared:WaitForChild("Ink"))
local Letters = require(Shared:WaitForChild("Letters")).use(require(Shared:WaitForChild("Glyphs")), require(Shared:WaitForChild("Signs")))
local Peek = require(Shared:WaitForChild("Peek"))
local Cloth, Mat = require(Shared:WaitForChild("Cloth")), require(script:WaitForChild("Mat"))
local player = Players.LocalPlayer
local world = workspace:WaitForChild("MathTramp")
local here, from = 0, 0 -- the tramp we are on, or on the way to; and the one before

local ink, white = Color3.fromRGB(20, 14, 48), Color3.new(1, 1, 1)
local gui = Instance.new("ScreenGui")
gui.Name, gui.ResetOnSpawn, gui.Parent = "MathTramp", false, player:WaitForChild("PlayerGui")
local function label(parent, size, position, color)
	local l = Instance.new("TextLabel")
	l.Size, l.Position, l.AnchorPoint = size, position, Vector2.new(0.5, 0)
	l.BackgroundTransparency, l.TextColor3, l.TextStrokeColor3, l.TextStrokeTransparency = 1, color, ink, 0
	l.RichText, l.Font, l.TextScaled, l.Text, l.Parent = true, Enum.Font.FredokaOne, true, "", parent
	return Letters.label(l, ink)
end
local sum = label(gui, UDim2.fromScale(0.38, 0.14), UDim2.fromScale(0.5, 0.07), white)
local run = label(gui, UDim2.fromScale(0.4, 0.07), UDim2.fromScale(0.5, 0.21), Color3.fromRGB(255, 234, 104))
local why = label(gui, UDim2.fromScale(0.8, 0.07), UDim2.fromScale(0.5, 0.88), white)
-- The bounces nobody is asking about, counted large under the mat, clear of the answers,
-- with rax's two ways to make the number either side.
local tally = label(gui, UDim2.fromScale(0.2, 0.17), UDim2.fromScale(0.5, 0.76), white)
local ways = { label(gui, UDim2.fromScale(0.16, 0.075), UDim2.fromScale(0.31, 0.81), white), label(gui, UDim2.fromScale(0.16, 0.075), UDim2.fromScale(0.69, 0.81), white) }
sum.Text = "Bounce!"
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
for pad = 1, Court.roads do
	local board = Instance.new("BillboardGui")
	board.AlwaysOnTop, board.Size, board.MaxDistance = true, UDim2.new(10, 24, 6, 18), 2000
	board.Name, board.ResetOnSpawn, board.Parent = "Face" .. pad, false, player.PlayerGui
	faces[pad] = { board = board, label = label(board, UDim2.fromScale(1, 1), UDim2.fromScale(0.5, 0), white) }
end
-- Put what is written on the pads onto a tramp's pads.
local function write(id, words)
	local court = world:WaitForChild("Court" .. id)
	-- One sign has a whole pad to itself.
	local size = if id == 0 then UDim2.new(14, 30, 10, 24) else UDim2.new(10, 24, 6, 18)
	for pad, face in faces do
		face.board.Size = size
		local disk = pad <= Court.pads(id) and court:WaitForChild("Pad" .. pad)
		face.board.Enabled = disk and words[pad] ~= nil
		if disk then
			-- The disk is a cylinder on its side, and the offset turns with it: ask for up.
			face.board.Adornee, face.board.StudsOffsetWorldSpace = disk, disk.CFrame:VectorToObjectSpace(Vector3.yAxis * 3)
			face.label.Text = tostring(words[pad] or "")
		end
	end
end
write(0, Court.signs)

local Gongs = require(Shared:WaitForChild("Gongs"))
local Talk = require(Shared:WaitForChild("Talk"))
local glow = require(Shared:WaitForChild("Sky")).new(0.62)
local function note(streak, good) Gongs.sing(if good then Baked.notes[math.clamp(streak, 1, #Baked.notes)] else 45) end

local scream, falling = require(Shared:WaitForChild("Scream")).new(gui, Letters), nil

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
-- Two cloths: the start's stays there, the other goes from tramp to tramp with us.
local start, road = Mat.new(0, Cloth.new(Court.netRadius)), Mat.new(Court.first, Cloth.new(Court.netRadius))
local function matFor(id)
	if id == 0 then return start end
	if road.id ~= id then road:move(id) end
	return road
end
local function dress()
	if player:GetAttribute("gold") then for _, mat in { start, road } do mat:paint(Color3.fromRGB(255, 200, 60), Enum.Material.Metal) end end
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

-- The camera hangs over the rider, leaning toward the tramp they are bound for, and never
-- turns: left stays left. The sticks steer by it, so every court feels the same.
local camera = workspace.CurrentCamera
local lens = require(Shared:WaitForChild("Lens")).new(70, Court.blur or 0.4)
local mark = require(Shared:WaitForChild("Mark")).new(5)
local Moves = require(Shared:WaitForChild("Moves"))
local next_move = Moves.new()
-- Where a touch points to, at the height of the tramp we are bound for.
local Drag = require(Shared:WaitForChild("Drag"))
local drag = Drag.new(function(at)
	local ray = camera:ScreenPointToRay(at.X, at.Y)
	return ray.Origin + ray.Direction * ((Court.level(here) - ray.Origin.Y) / math.min(-0.05, ray.Direction.Y))
end, function(place)
	local c = Court.centre(here)
	if Court.find(place.X, place.Z, c.Y) then return place end
	local x, z = Drag.edge(place.X - c.X, place.Z - c.Z, Court.netRadius, 9)
	return Vector3.new(c.X + x, place.Y, c.Z + z)
end)
-- Point at an answer and hear it.
local answers, asked = {}, nil -- what is on the pads, and the tramp and line they belong to
local keys
function drag.tapped(place)
	keys:clear()
	drag.target = place
	local _, pad = Court.find(place.X, place.Z, Court.centre(here).Y)
	local n = pad and here ~= 0 and tonumber(answers[pad])
	if n then Talk.number(n, Gongs.note(pad)) end
end
-- Or type it: the number finishes the sum on the screen, and the body goes to that answer.
local typist = false
keys = require(Shared:WaitForChild("Keys")).new(function() return if asked then answers else {} end, function(text, pad)
	if not asked then return end
	typist = true
	sum.Text = Ink(asked.line .. (if text == "" then "" else "=" .. text))
	drag.target = pad and Court.pad(asked.at, pad)
end, function(n, pad) Talk.number(n, pad and Gongs.note(pad)) end)
-- How long until the body is down at the height of where it is bound.
local function falls(y, up)
	return (up + math.sqrt(math.max(0, up * up + 2 * Round.gravity * (y - Court.level(here))))) / Round.gravity
end
local watching
local drift, steer = Vector3.zero, Vector3.zero -- what the launch gave it, what the stick adds
RunService:BindToRenderStep("MathTramp", Enum.RenderPriority.Camera.Value + 1, function(dt)
	local root = player.Character and player.Character:FindFirstChild("HumanoidRootPart")
	if not root then return end
	local p, v, middle = root.Position, root.AssemblyLinearVelocity, Court.centre(here)
	-- It drifts after the body sideways, and is all but tied to it up and down.
	local back, tight = Peek.over(p.Y - Court.level(if v.Y > 0 then from else here))
	local mine = 0.5 + 0.4 * tight
	local ahead = Vector3.new(middle.X - p.X, 0, middle.Z - p.Z)
	if ahead.Magnitude > Court.apart then ahead = ahead.Unit * Court.apart end
	local want = Vector3.new(p.X, p.Y + back, p.Z + back / 6) + ahead * (1 - mine)
	-- Carried along by the flight, or a long one would leave it behind.
	if watching then watching += drift * (if ahead.Magnitude >= Court.apart then 1 else mine) * dt end
	if not watching or (watching - want).Magnitude > 120 then watching = want end
	local side, rise = 1 - math.exp(-9 * dt), 1 - math.exp(-14 * dt)
	watching = Vector3.new(watching.X + (want.X - watching.X) * side, watching.Y + (want.Y - watching.Y) * rise, watching.Z + (want.Z - watching.Z) * side)
	-- Close in, the pads fill the screen, and a count beside an answer reads as a power.
	-- And away from the start nobody is counting.
	local counting = tight < 0.4 and here == 0
	tally.Visible = counting
	for i = 1, 2 do ways[i].Visible = counting end
	-- Over the top of the flight, the next tramp gets the cloth: the last has stopped shaking.
	if here ~= 0 and road.id ~= here and v.Y < 0 then road:move(here) end
	start:draw()
	road:draw()
	local left = falls(p.Y, v.Y)
	local x, z = p.X + drift.X * left, p.Z + drift.Z * left
	-- As far toward the touch as there is time to go.
	local dx, dz = drag:left(x, z)
	local some = math.min(1, Drag.most * left / math.max(0.01, math.sqrt(dx * dx + dz * dz)))
	x, z = x + dx * some, z + dz * some
	local id = Court.find(x, z, middle.Y)
	local y = middle.Y + 0.9
	if id then
		local under, c = if id == 0 then start elseif id == road.id then road else nil, Court.centre(id)
		y = c.Y + (if under then under.cloth:height(x - c.X, z - c.Z) else 0) + 0.9
	end
	local spot = Vector3.new(x, y, z)
	mark(spot, left, id ~= nil)
	-- The focus goes up with the body and stays for the wave, then drops to where it will land.
	local flying = v.Y > -16
	lens:frame(CFrame.new(watching) * CFrame.Angles(math.rad(-82), 0, 0), dt, if flying then "body" else "landing",
		(watching - (if flying then p else spot)).Magnitude, Moves.hang(v.Y), -(steer.X + dx * 3) / 40)
end)

-- Coming down: tell the server where, then ride the cloth down and up for as
-- long as rax's does, and go. The wait for the answer hides at the bottom.
local pressed, body, unsaid
local function launch(root, humanoid, result)
	-- Dropped: through the cloth, and up again wherever the server says.
	if result.drop then
		here, falling, drift = result.at, os.clock(), Vector3.zero
		if result.kind ~= "finish" then scream(result.line and `{result.line} = {result.n}`) end
		return Gongs.fall()
	end
	humanoid:ChangeState(Enum.HumanoidStateType.Freefall)
	-- Bound for another tramp, the launch throws it to the middle of that one.
	local p, to = root.Position, Court.centre(result.at)
	drift = if result.at == result.from then Vector3.zero else Vector3.new(to.X - p.X, 0, to.Z - p.Z) / Round.flight(result.launch, to.Y - Court.level(result.from))
	-- A court may throw it short, and leave the rest to the steering.
	if Court.carry then drift *= Court.carry(result.at) end
	from, here = result.from, result.at
	-- A tap meant for the last tramp is not meant for this one.
	if from ~= here then drag:clear() end
	keys:again()
	-- The sum is read on the way up, once; one given in a fall waits for the next
	-- bounce. The start counts instead.
	if result.at == 0 then unsaid = nil; if result.count then Talk.number(result.count, Baked.notes[math.min(result.count, #Baked.notes)]) end
	elseif unsaid then Talk.sum(unsaid, Gongs.chord()); unsaid = nil end
	root.AssemblyLinearVelocity = Vector3.new(drift.X, result.launch, drift.Z)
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
	if result.kind == "miss" or result.kind == "fell" then next_move(player, "oops") end
	local place = Court.place(result.at)
	run.Text = if place then place .. (if result.streak > 0 then `   Streak {result.streak}` else "")
		elseif result.streak > 0 then "Streak " .. result.streak
		elseif (result.lost or 0) > 0 then "Streak over: " .. result.lost else ""
	-- A bounce with no answer leaves the last lesson up to be read.
	if result.why then why.Text = Ink(result.line .. " = " .. result.n) .. ".  " .. result.why elseif result.kind ~= "again" then why.Text = "" end
	if result.kind ~= "stray" and result.kind ~= "again" and result.kind ~= "fell" then note(result.count or result.streak, result.kind ~= "miss") end
	if result.ask then
		sum.Text = Ink(result.ask.line)
		answers = result.ask.answers
		asked = { at = result.at, line = result.ask.line }
		keys:reset()
		if #answers > 0 and not typist and why.Text == "" and UserInputService.PreferredInput == Enum.PreferredInput.KeyboardAndMouse then
			why.Text = "Type the answer, or steer to it!"
		end
		write(result.at, answers)
	elseif result.at == 0 then
		asked = nil
		keys:reset()
		sum.Text = Court.lost[result.kind] or if (result.count or 0) > 3 then "Pick a pad!" else "Bounce!"
		write(0, Court.signs)
	end
end
remote.OnClientEvent:Connect(function(result)
	unsaid = result.ask and result.ask.line or unsaid
	if pressed then result.from = pressed.id; pressed.result = result end
	if result.kind == "fell" or falling then here = result.at end
	tell(result)
end)

local function embody(character)
	body, pressed, falling, here, from, drift, steer = character, nil, nil, 0, 0, Vector3.zero, Vector3.zero
	watching, asked = nil, nil
	drag:clear()
	keys:reset()
	sum.Text = "Bounce!"
	run.Text = ""
	write(0, Court.signs)
	local root = character:WaitForChild("HumanoidRootPart")
	wear(root)
end
player.CharacterAdded:Connect(embody)
if player.Character then task.spawn(embody, player.Character) end

-- From the middle of the body to the soles.
local function soles(root, humanoid) return humanoid.HipHeight + root.Size.Y / 2 end
local STEER, EASE = 32, 7
local before = -math.huge -- the soles, a step ago
RunService.Stepped:Connect(function(_, dt)
	start.cloth:step(dt)
	road.cloth:step(dt)
	local root = body and body:FindFirstChild("HumanoidRootPart")
	local humanoid = body and body:FindFirstChildOfClass("Humanoid")
	if not root or not humanoid or humanoid.Health <= 0 then return end
	local p, v = root.Position, root.AssemblyLinearVelocity
	-- One way of steering, in the air and on the cloth: ease toward the stick.
	-- Roblox keeps the left and right arrows for its own camera; here they steer.
	local lean = 0
	if not UserInputService:GetFocusedTextBox() then
		if UserInputService:IsKeyDown(Enum.KeyCode.Left) then lean -= 1 end
		if UserInputService:IsKeyDown(Enum.KeyCode.Right) then lean += 1 end
	end
	local push = humanoid.MoveDirection + Vector3.new(lean, 0, 0)
	if push.Magnitude > 1 then push = push.Unit end
	steer = steer:Lerp(push * STEER, 1 - math.exp(-EASE * dt))
	local x, z = drift.X + steer.X, drift.Z + steer.Z
	local feet = p.Y - soles(root, humanoid)
	-- A slow device can carry a fast body clean through between two steps.
	local id, pad = Court.find(p.X, p.Z, feet)
	local level = if id then Court.level(id) else 0
	local crossed = before > level or feet > level - 12
	before = feet
	if not pressed and not falling and v.Y < 0 and id and feet <= level and crossed then
		-- A fast body is already into the cloth when it is noticed. Carry on from there.
		local depth = Cloth.depth(-v.Y)
		local into = math.asin(math.clamp((level - feet) / depth, 0, 1)) / (math.pi / 2)
		pressed = { id = id, at = os.clock() - into * Baked.press / 2, depth = depth, sent = os.clock() }
		remote:FireServer(p.X, p.Z)
		drag:clear()
		Gongs.strike(pad, depth / Cloth.dip)
		glow(depth / Cloth.dip)
		lens:hit(depth / Cloth.dip)
		drift = Vector3.zero
		local c = Court.centre(id)
		matFor(id).pixels:ring(p.X - c.X, p.Z - c.Z)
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
				root.CFrame += Vector3.new(0, Court.level(id or here) + soles(root, humanoid) - p.Y, 0)
				root.AssemblyLinearVelocity = Vector3.new(x, 60, z)
				return
			end
		end
		local depth = pressed.depth * down
		local c = Court.centre(pressed.id)
		matFor(pressed.id).cloth:press(p.X - c.X, p.Z - c.Z, depth)
		root.AssemblyLinearVelocity = Vector3.new(steer.X * 0.5, 0, steer.Z * 0.5)
		root.CFrame += Vector3.new(0, c.Y + soles(root, humanoid) - depth - p.Y, 0)
		return
	end
	local left = falls(p.Y, v.Y)
	local dx, dz = drag:take(dt, p.X + drift.X * left, p.Z + drift.Z * left)
	x, z = x + dx, z + dz
	root.AssemblyLinearVelocity = Vector3.new(x, v.Y, z)
	-- Off the edge: the scream takes the screen, then back to where the server says.
	if not falling and v.Y < 0 and p.Y < math.min(Court.level(from), Court.level(here)) - 4 then
		falling = os.clock()
		scream()
		remote:FireServer("fall")
		Gongs.fall()
	end
	if falling then
		root.AssemblyLinearVelocity = Vector3.new(x, -25, z)
		if os.clock() - falling > 1.2 then
			falling, from = nil, here
			before, drift, steer, watching = -math.huge, Vector3.zero, Vector3.zero, nil
			drag:clear()
			root.CFrame, root.AssemblyLinearVelocity = CFrame.new(Court.centre(here) + Vector3.new(0, 12, 0)), Vector3.zero
		end
	end
end)
