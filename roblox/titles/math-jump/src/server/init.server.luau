local Players = game:GetService("Players")
local Shared = game.ReplicatedStorage:WaitForChild("Game")
local Climb, Baked, Title, Answers = require(Shared.Climb), require(Shared.Baked), require(Shared.Title), require(Shared.Answers)
local Ink = require(Shared.Ink)
local Letters = require(Shared.Letters).use(require(Shared.Glyphs), require(Shared.Signs))
local Store, Shop = require(script.Store), require(script.Shop)

local REROLL = 8 * 60
local remote = Instance.new("RemoteEvent")
remote.Name, remote.Parent = "Jump", Shared
local store, random = Store.new(Title.slug), Random.new()
local climbers, tiles, signs, set = {}, {}, {}, {}
local white, ink = Color3.new(1, 1, 1), Color3.fromRGB(20, 14, 48)

local world = Instance.new("Model")
world.Name = "Tower"
local function text(parent, class, size)
	local gui = Instance.new(class)
	if class == "SurfaceGui" then
		gui.Face, gui.CanvasSize = Enum.NormalId.Top, Vector2.new(400, 400)
	else
		-- Near enough for this jump, and little of the next.
		gui.Size, gui.MaxDistance = size, 34
	end
	gui.Parent = parent
	local label = Instance.new("TextLabel")
	label.Size, label.BackgroundTransparency, label.TextScaled = UDim2.fromScale(1, 1), 1, true
	label.Font, label.TextColor3, label.TextStrokeColor3, label.TextStrokeTransparency = Enum.Font.FredokaOne, white, ink, 0
	-- A top's writing runs along the stair; turn it to face the climber.
	label.Rotation = if class == "SurfaceGui" then 90 else 0
	label.RichText, label.Text, label.Parent = true, "", gui
	return label
end
local function block(step, side, size, color)
	local x, y, z, a = Climb.place(step, side)
	local p = Instance.new("Part")
	p.Anchored, p.Size, p.Color, p.Material = true, size, color, Enum.Material.SmoothPlastic
	p.TopSurface = Enum.SurfaceType.Smooth
	p.CFrame, p.Parent = CFrame.new(x, y, z) * CFrame.Angles(0, -a + math.pi, 0), world
	return p
end
-- Words that hang in the air. From the step below, a platform's top is edge on.
local function sign(step, side, up, size)
	local x, y, z = Climb.place(step, side)
	local post = Instance.new("Part")
	post.Anchored, post.CanCollide, post.CanTouch, post.CanQuery, post.Transparency = true, false, false, false, 1
	post.Name = "Words" .. step
	post.Size, post.CFrame, post.Parent = Vector3.one, CFrame.new(x, y + up, z), world
	return text(post, "BillboardGui", size)
end
-- A check of big square pixels on a platform's top, as on the tramps.
local function check(part)
	local gui = Instance.new("SurfaceGui")
	gui.Name, gui.Face, gui.CanvasSize, gui.LightInfluence, gui.Parent = "Check", Enum.NormalId.Top, Vector2.new(300, 300), 1, part
	for i = 0, 5 do for j = i % 2, 5, 2 do
		local dot = Instance.new("Frame")
		dot.Size, dot.Position = UDim2.fromScale(1 / 6, 1 / 6), UDim2.fromScale(i / 6, j / 6)
		dot.BackgroundColor3, dot.BackgroundTransparency, dot.BorderSizePixel, dot.Parent = white, 0.72, 0, gui
	end end
	return gui
end
local sides = { Color3.fromRGB(255, 110, 185), Color3.fromRGB(80, 225, 200) }

local function climberOf(hit)
	local character = hit:FindFirstAncestorOfClass("Model")
	local player = character and Players:GetPlayerFromCharacter(character)
	return player and climbers[player]
end
local function arrive(climber, step)
	if not Climb.follows(climber.at, step) then return end
	climber.at = step
	climber.stats.Stage.Value = step
	remote:FireClient(climber.player, { kind = "right", step = step })
	if step == Climb.steps then
		climber.wins += 1
		climber.stats.Wins.Value += 1
		climber.at = 0
		remote:FireClient(climber.player, { kind = "win" })
		task.delay(3, function()
			if climbers[climber.player] == climber then climber.stats.Stage.Value = 0; climber.home() end
		end)
	end
end

for step = 0, Climb.steps do
	if Climb.checkpoint(step) then
		local wide = Climb.apart + Climb.size
		local p = block(step, nil, Vector3.new(wide, Climb.thick, Climb.size + 2), Color3.fromHSV(step / Climb.steps * 0.8, 0.55, 1))
		local label = text(p, "SurfaceGui")
		label.Text = if step == 0 then "START" elseif step == Climb.steps then "TOP!" else tostring(step)
		-- Square pixels, and the words along the platform's long side.
		label.Parent.SizingMode, label.Parent.PixelsPerStud = Enum.SurfaceGuiSizingMode.PixelsPerStud, 20
		label.AnchorPoint, label.Position, label.Size = Vector2.new(0.5, 0.5), UDim2.fromScale(0.5, 0.5), UDim2.fromOffset(wide * 17, Climb.size * 17)
		Letters.label(label, ink)
		p.Touched:Connect(function(hit) local c = climberOf(hit); if c then arrive(c, step) end end)
	else
		tiles[step] = {}
		for side = 1, 2 do
			local p = block(step, side, Vector3.new(Climb.size, Climb.thick, Climb.size), sides[side])
			p.Name = `Tile{step}-{side}`
			local tile = { part = p, check = check(p), label = sign(step, side, 3, UDim2.fromScale(6, 3.2)), down = false }
			tiles[step][side] = tile
			p.Touched:Connect(function(hit)
				local climber = climberOf(hit)
				local q = set[step]
				-- A step already answered is safe on both sides.
				if not climber or not q or tile.down or climber.at >= step then return end
				if side == q.right then arrive(climber, step) return end
				tile.down, tile.check.Enabled = true, false
				p.CanCollide, p.Transparency, p.Color = false, 0.6, Color3.fromRGB(255, 70, 90)
				remote:FireClient(climber.player, { kind = "wrong", line = q.line, n = q.n, why = Baked.lessons[q.why] })
				task.delay(2.5, function()
					p.CanCollide, p.Transparency, p.Color, tile.down = true, 0, sides[side], false
					tile.check.Enabled = true
				end)
			end)
		end
		signs[step] = sign(step, nil, 8, UDim2.fromScale(11, 3.1))
	end
end
world.Parent = workspace

local function reroll()
	set = Climb.roll(Baked, Answers, random)
	for step, q in set do
		signs[step].Text = Ink(q.line .. " = ?")
		signs[step]:SetAttribute("Line", q.line)
		for side = 1, 2 do
			tiles[step][side].label.Text = tostring(q.answers[side])
			tiles[step][side].part:SetAttribute("Answer", q.answers[side])
		end
	end
end
reroll()

local function flush(climber)
	local change = { best = climber.stats.Wins.Value, right = climber.wins, savers = -climber.spent }
	if change.right == 0 and change.savers == 0 then return end
	climber.wins -= change.right
	climber.spent += change.savers
	if not store:save(climber.player.UserId, change) then
		climber.wins += change.right
		climber.spent -= change.savers
	end
end
local function join(player)
	local stats = Instance.new("Folder")
	stats.Name = "leaderstats"
	for _, name in { "Stage", "Wins" } do
		local value = Instance.new("IntValue")
		value.Name, value.Parent = name, stats
	end
	stats.Parent = player
	local climber = { player = player, stats = stats, at = 0, wins = 0, skips = 0, spent = 0 }
	function climber.home()
		local root = player.Character and player.Character:FindFirstChild("HumanoidRootPart")
		if not root then return end
		local x, y, z = Climb.place(Climb.back(climber.at))
		climber.at = Climb.back(climber.at)
		stats.Stage.Value = climber.at
		root.AssemblyLinearVelocity = Vector3.zero
		local ax, _, az = Climb.place(climber.at + 1)
		player.Character:PivotTo(CFrame.lookAt(Vector3.new(x, y + 5, z), Vector3.new(ax, y + 5, az)))
	end
	climbers[player] = climber
	local function seat(character)
		if character:WaitForChild("HumanoidRootPart", 10) then task.wait(); climber.home() end
	end
	player.CharacterAdded:Connect(seat)
	if player.Character then task.spawn(seat, player.Character) end
	local saved = store:load(player.UserId)
	if climbers[player] ~= climber then return end
	climber.skips += saved.savers
	stats.Wins.Value += saved.best
	player:SetAttribute("Skips", climber.skips)
	for key, pass in Title.passes do player:SetAttribute(key, Shop.owns(player, pass.id)) end
end
local function leave(player)
	local climber = climbers[player]
	if not climber then return end
	climbers[player] = nil
	flush(climber)
end

-- The one thing a client may ask for: to spend a skip it has.
remote.OnServerEvent:Connect(function(player)
	local climber = climbers[player]
	if not climber or climber.skips < 1 or climber.at >= Climb.steps - Climb.every then return end
	climber.skips -= 1
	climber.spent += 1
	player:SetAttribute("Skips", climber.skips)
	climber.at = Climb.back(climber.at) + Climb.every
	climber.home()
end)
Shop.open({
	[Title.products.skip.id] = function(player, receipt)
		local kept, repeated = store:save(player.UserId, { savers = 1, receipt = receipt })
		if not kept then return false end
		local climber = climbers[player]
		if climber and not repeated then
			climber.skips += 1
			player:SetAttribute("Skips", climber.skips)
		end
		return true
	end,
})

Players.PlayerAdded:Connect(join)
Players.PlayerRemoving:Connect(leave)
for _, player in Players:GetPlayers() do task.spawn(join, player) end
game:BindToClose(function() for player in table.clone(climbers) do task.spawn(leave, player) end; task.wait(3) end)

local since = 0
while true do
	since += task.wait(0.25)
	for player, climber in climbers do
		local root = player.Character and player.Character:FindFirstChild("HumanoidRootPart")
		if root and root.Position.Y < climber.at * Climb.rise - 14 then climber.home() end
	end
	if since > REROLL then
		since = 0
		reroll()
		for _, climber in table.clone(climbers) do task.spawn(flush, climber) end
	end
end
