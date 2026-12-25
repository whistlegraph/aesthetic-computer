local Players = game:GetService("Players")
local MarketplaceService = game:GetService("MarketplaceService")
local Shared = game.ReplicatedStorage:WaitForChild("Game")
local Baked, Title = require(Shared:WaitForChild("Baked")), require(Shared:WaitForChild("Title"))
local Ink = require(Shared:WaitForChild("Ink"))
local Letters = require(Shared:WaitForChild("Letters")).use(require(Shared:WaitForChild("Glyphs")), require(Shared:WaitForChild("Signs")))
local Gongs = require(Shared:WaitForChild("Gongs"))
local Talk = require(Shared:WaitForChild("Talk"))
local glow = require(Shared:WaitForChild("Sky")).new(0.35)
local remote = Shared:WaitForChild("Jump")
local player = Players.LocalPlayer
local ink, white = Color3.fromRGB(20, 14, 48), Color3.new(1, 1, 1)

local gui = Instance.new("ScreenGui")
gui.Name, gui.ResetOnSpawn, gui.Parent = "MathJump", false, player:WaitForChild("PlayerGui")
local say = Instance.new("TextLabel")
say.AnchorPoint, say.Position, say.Size = Vector2.new(0.5, 0), UDim2.fromScale(0.5, 0.74), UDim2.fromScale(0.7, 0.08)
say.BackgroundTransparency, say.TextScaled, say.Font = 1, true, Enum.Font.FredokaOne
say.TextColor3, say.TextStrokeColor3, say.TextStrokeTransparency = white, ink, 0
local typing = game:GetService("UserInputService").PreferredInput == Enum.PreferredInput.KeyboardAndMouse
say.RichText, say.Text, say.Parent = true, if typing then "Type the answer, or jump to it!" else "Jump to the right answer!", gui
Letters.label(say, ink)
local Scream, Climb = require(Shared:WaitForChild("Scream")), require(Shared:WaitForChild("Climb"))
local scream = Scream.new(gui, Letters)
local Moves = require(Shared:WaitForChild("Moves"))
Moves.speed = math.huge -- a jump is not a launch: nobody turns round in the middle of one
local _, cheer = Moves.new()
-- Only the next question is up, drawn in pixels; a wide screen has room for the one after.
local stage = player:WaitForChild("leaderstats"):WaitForChild("Stage")
local tower, drawn = workspace:WaitForChild("Tower"), {}
local function near()
	local view = workspace.CurrentCamera.ViewportSize
	local last = stage.Value + (if view.X > view.Y then 2 else 1)
	for _, words in tower:GetChildren() do
		local step = tonumber(words.Name:match("^Words(%d+)$"))
		if not step then continue end
		local up, board = step > stage.Value and step <= last, words:WaitForChild("BillboardGui")
		board.Enabled = up
		if up and not drawn[words] then
			drawn[words] = Letters.label(board:WaitForChild("TextLabel"), ink).Letters
		elseif drawn[words] and not up then
			drawn[words]:Destroy()
			drawn[words] = nil
		end
	end
end
stage.Changed:Connect(near)
workspace.CurrentCamera:GetPropertyChangedSignal("ViewportSize"):Connect(near)
near()
-- The question ahead, read aloud. A checkpoint asks none.
local keys, asked -- `asked`: the line of the question ahead
local function ask()
	asked = nil
	keys:reset()
	local words = tower:FindFirstChild("Words" .. stage.Value + 1)
	for _, o in tower:GetChildren() do
		local label = words and o.Name == words.Name and o:FindFirstChild("TextLabel", true)
		local line = label and label:GetAttribute("Line")
		if line then
			asked = line
			return Talk.sum(line, Gongs.chord())
		end
	end
end
-- Type an answer, and the body hops to it.
local hop = require(script:WaitForChild("Hop"))(player, stage)
local function answers()
	local list = {}
	for side = 1, 2 do
		local tile = asked and tower:FindFirstChild(`Tile{stage.Value + 1}-{side}`)
		list[side] = tile and tile:GetAttribute("Answer")
	end
	return if #list == 2 then list else {}
end
keys = require(Shared:WaitForChild("Keys")).new(answers, function(text, side)
	if not asked then return end
	say.Text = if text == "" then "" else Ink(asked .. "=" .. text)
	hop(side)
end, function(n, side) Talk.number(n, side and Gongs.note(side)) end)
stage.Changed:Connect(ask)
task.delay(2, ask)
require(script:WaitForChild("View"))(player, stage, tower)
-- A small screen gives up the list of people: it would cover an answer.
local function fit()
	local view = workspace.CurrentCamera.ViewportSize
	game:GetService("StarterGui"):SetCoreGuiEnabled(Enum.CoreGuiType.PlayerList, math.min(view.X, view.Y) > 500)
end
workspace.CurrentCamera:GetPropertyChangedSignal("ViewportSize"):Connect(fit)
fit()

local run, told = 0, 0
remote.OnClientEvent:Connect(function(event)
	told += 1
	local mine = told
	if event.kind == "right" then
		run += 1
		Gongs.strike((run - 1) % 3 + 1, 0.4)
		glow(0.6)
		Gongs.sing(Baked.notes[math.min(run, #Baked.notes)])
		say.Text = ""
		cheer(player, "cheer", if Climb.checkpoint(event.step) then 2.2 else 1.3)
	elseif event.kind == "wrong" then
		run = 0
		hop(nil)
		Gongs.sing(45)
		say.Text = Ink(event.line .. " = " .. event.n) .. ".  " .. event.why
		-- Once the scream is off the screen, and it stands at the checkpoint.
		task.delay(Scream.hold, cheer, player, "oops", 1.6)
	else
		cheer(player, "cheer", 2.6)
		say.Text = "You reached the top!"
	end
	task.delay(5, function() if told == mine then say.Text = "" end end)
end)

local function button(order, words, press)
	local b = Instance.new("TextButton")
	b.Size, b.Position = UDim2.fromOffset(150, 44), UDim2.new(0, 10, 0.5, order * 50)
	b.BackgroundColor3, b.TextColor3, b.Font, b.TextScaled = ink, white, Enum.Font.FredokaOne, true
	b.Text, b.Parent = words, gui
	Instance.new("UICorner", b)
	b.Activated:Connect(press)
	return b
end
local skip = Title.products.skip
if skip.id ~= 0 then
	local function left() return player:GetAttribute("Skips") or 0 end
	local b = button(0, "", function()
		if left() > 0 then remote:FireServer() else MarketplaceService:PromptProductPurchase(player, skip.id) end
	end)
	local function show() b.Text = "⏭ Skip Ahead ×" .. left() end
	player:GetAttributeChangedSignal("Skips"):Connect(show)
	show()
end
local function trail(character)
	local root = character:WaitForChild("HumanoidRootPart")
	if not player:GetAttribute("rainbow") or root:FindFirstChild("Rainbow") then return end
	local a, b, t = Instance.new("Attachment"), Instance.new("Attachment"), Instance.new("Trail")
	a.Position, b.Position, a.Parent, b.Parent = Vector3.new(-0.8, 0, 0), Vector3.new(0.8, 0, 0), root, root
	local keys = {}
	for i = 0, 6 do keys[i + 1] = ColorSequenceKeypoint.new(i / 6, Color3.fromHSV(i / 7, 0.7, 1)) end
	t.Name, t.Attachment0, t.Attachment1, t.Lifetime, t.Color = "Rainbow", a, b, 0.9, ColorSequence.new(keys)
	t.Transparency, t.Parent = NumberSequence.new(0.2, 1), root
end
local pass = Title.passes.rainbow
if pass.id ~= 0 then
	local b = button(1, pass.name, function() MarketplaceService:PromptGamePassPurchase(player, pass.id) end)
	local function owned() if player:GetAttribute("rainbow") then b.Visible = false; if player.Character then trail(player.Character) end end end
	player:GetAttributeChangedSignal("rainbow"):Connect(owned)
	MarketplaceService.PromptGamePassPurchaseFinished:Connect(function(who, id, bought)
		if who == player and id == pass.id and bought then player:SetAttribute("rainbow", true) end
	end)
	owned()
end
-- Off the stair: the scream covers the way back to the checkpoint.
local falling = 0
game:GetService("RunService").Heartbeat:Connect(function()
	local root = player.Character and player.Character:FindFirstChild("HumanoidRootPart")
	if not root or os.clock() - falling < 2 then return end
	if root.AssemblyLinearVelocity.Y < -30 and root.Position.Y < stage.Value * Climb.rise - 4 then
		falling = os.clock()
		hop(nil)
		scream()
		Gongs.fall()
	end
end)
-- A jump asked for just past the edge still counts.
local left, jumped = 0, false
local function sure(character)
	local humanoid = character:WaitForChild("Humanoid")
	humanoid.StateChanged:Connect(function(was, now)
		if now == Enum.HumanoidStateType.Jumping then jumped = true
		elseif now == Enum.HumanoidStateType.Landed or now == Enum.HumanoidStateType.Running then jumped = false
		elseif now == Enum.HumanoidStateType.Freefall and was == Enum.HumanoidStateType.Running then left = os.clock() end
	end)
end
local function late()
	local humanoid = player.Character and player.Character:FindFirstChildOfClass("Humanoid")
	if humanoid and not jumped and humanoid:GetState() == Enum.HumanoidStateType.Freefall and os.clock() - left < 0.12 then
		jumped = true
		humanoid:ChangeState(Enum.HumanoidStateType.Jumping)
	end
end
game:GetService("UserInputService").JumpRequest:Connect(late)
require(Shared:WaitForChild("Thumb")).new(late)
player.CharacterAdded:Connect(sure)
if player.Character then task.spawn(sure, player.Character) end
player.CharacterAdded:Connect(trail)
