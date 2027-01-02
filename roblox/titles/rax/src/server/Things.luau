-- 🧃 rax's things that lie about (rax/armory.mjs sprayCan, match.mjs washAshore, bike.mjs steppedOn):
-- the spray can and the skateboard. Neither is a control. Each lies in the room, and a body comes to it.
--
--   a spray can    three wash up on the walkway with each spray wave, at rax's rimDrop places: two colours
--                  and a pattern can between them. The wave is the sea clock's own (shared/Tide.luau): every
--                  other one, 10 s into it, as rax leaves them (shared/Bank.luau sprays, drop; match.mjs:687,
--                  :3346), so the cans lie where the same wave leaves them in rax. Walk over one with empty hands
--                  (within 1.1 m) and it is in the hand. X drops it. A dead hand lets it go.
--   its paint      the holder's screen says where the spray meets the marble, and how hard the trigger
--                  is pulled. The room checks the reach (10 m from the eye), joins the samples into
--                  strokes and gives them to every screen (shared/Paint.luau). It keeps them for whoever
--                  comes later.
--   a skateboard   one for each body, laid near where it first stands. Walk on to it (within 0.55 m,
--                  moving) and you ride it. X with empty hands steps off, and it lies where you were.
--
-- Not here from rax: the can's nozzle sizes and fan, drips, the arc of a spray out of reach, the wash
-- nozzle, the wave's fade, chalk, wheel marks, and the paint outliving the server.
local Players = game:GetService("Players")
local Things = {}
Things.__index = Things
local METRE = 1 / 0.3
local HZ = 60

-- rax's can (armory.mjs): an eight-sided body 0.282 high and 0.156 across, a pale shoulder, a crimp, a cap
-- of the can's colour and a dark nozzle ahead of it. A pattern can wears seven stripes.
local function hex(n) return Color3.fromRGB(bit32.band(bit32.rshift(n, 16), 255), bit32.band(bit32.rshift(n, 8), 255), bit32.band(n, 255)) end
local function canParts(into, at, color, fixed, Paint)
	local handle
	local function piece(name, size, middle, tint, round)
		local p = Instance.new("Part")
		p.Name, p.Size, p.Color, p.Material = name, size * METRE, tint, Enum.Material.SmoothPlastic
		p.TopSurface, p.BottomSurface = Enum.SurfaceType.Smooth, Enum.SurfaceType.Smooth
		p.CanCollide, p.CanQuery, p.CanTouch, p.Massless, p.Anchored = false, false, false, true, fixed
		if round then p.Shape = Enum.PartType.Cylinder end
		-- (A cylinder's length is its x: it stands on a turn.)
		p.CFrame = at * CFrame.new(middle * METRE) * (if round then CFrame.Angles(0, 0, math.pi / 2) else CFrame.new())
		if handle and not fixed then
			local weld = Instance.new("WeldConstraint")
			weld.Part0, weld.Part1, weld.Parent = handle, p, p
		end
		p.Parent = into
		return p
	end
	-- (The hand's own part: the can's up is its up, and the nozzle is ahead of it.)
	handle = piece("Handle", Vector3.new(0.05, 0.05, 0.05), Vector3.new(0, 0.135, 0), Color3.new(), false)
	handle.Transparency = 1
	local plain = color >= 0
	local c = if plain then hex(color) else Color3.fromHex("d8d8d8")
	piece("Body", Vector3.new(0.282, 0.156, 0.156), Vector3.new(0, 0.141, 0), if plain then Color3.new(c.R * 0.75, c.G * 0.75, c.B * 0.75) else Color3.fromHex("30303e"), true)
	if not plain then
		local stripes = if color == Paint.RAINBOW_CAN then Paint.RAINBOW else { 0, 0xffffff, 0, 0xffffff, 0, 0xffffff, 0 }
		for i, ink in stripes do
			piece("Stripe", Vector3.new(0.035, 0.16, 0.16), Vector3.new(0, 0.0375 + 0.035 * (i - 1), 0), hex(ink), true)
		end
	end
	piece("Shoulder", Vector3.new(0.05, 0.1, 0.1), Vector3.new(0, 0.307, 0), Color3.fromRGB(205, 222, 229), true)
	piece("Crimp", Vector3.new(0.05, 0.02, 0.05), Vector3.new(0, 0.329, 0), Color3.fromRGB(48, 48, 62), false)
	piece("Cap", Vector3.new(0.042, 0.039, 0.042), Vector3.new(0, 0.3525, 0), c, false)
	piece("Nozzle", Vector3.new(0.02, 0.017, 0.009), Vector3.new(0, 0.3525, -0.0255), Color3.fromRGB(36, 27, 53), false)
	return handle
end

-- rax's board (rax/skateboard-model.mjs): a deck 0.94 long and 0.30 wide whose ends turn up 7.5 cm, its
-- middle 0.175 over the ground, trucks 0.27 either side of it, wheels of 0.07 at 0.125 out. `at` is the
-- deck's middle. Lying, every part is fixed; ridden, they are one with the deck. → the deck
function Things.board(into, at, fixed)
	local deck
	local function piece(size, where, color, material, shape)
		local p = Instance.new("Part")
		p.Size, p.Color, p.Material, p.Massless, p.CanCollide, p.CanQuery, p.CanTouch, p.Anchored = size * METRE, Color3.fromHex(color), material, true, false, false, false, fixed
		if shape then p.Shape = shape end
		p.CFrame = at * where
		if deck and not fixed then
			local weld = Instance.new("WeldConstraint")
			weld.Part0, weld.Part1, weld.Parent = deck, p, p
		end
		p.Parent = into
		return p
	end
	local M = METRE
	deck = piece(Vector3.new(0.3, 0.014, 0.6), CFrame.new(0, 0.004 * M, 0), "2b2c33", Enum.Material.Slate)
	deck.Name = "Deck"
	piece(Vector3.new(0.3, 0.008, 0.6), CFrame.new(0, -0.007 * M, 0), "64281e", Enum.Material.Wood)
	piece(Vector3.new(0.302, 0.006, 0.24), CFrame.new(0, -0.009 * M, 0), "ffffff", Enum.Material.SmoothPlastic)
	for _, way in { -1, 1 } do
		-- (rax's nose is +z; a body here looks down -z.)
		local kick = CFrame.new(0, 0.034 * M, -way * 0.385 * M) * CFrame.Angles(way * 0.42, 0, 0)
		piece(Vector3.new(0.26, 0.014, 0.19), kick * CFrame.new(0, 0.004 * M, 0), "2b2c33", Enum.Material.Slate)
		piece(Vector3.new(0.26, 0.008, 0.19), kick * CFrame.new(0, -0.007 * M, 0), "64281e", Enum.Material.Wood)
		local axle = CFrame.new(0, -0.105 * M, -way * 0.27 * M)
		piece(Vector3.new(0.1, 0.011, 0.122), axle * CFrame.new(0, 0.085 * M, 0), "979fa9", Enum.Material.Metal)
		piece(Vector3.new(0.214, 0.08, 0.08), axle, "b4bcc3", Enum.Material.Metal, Enum.PartType.Cylinder)
		piece(Vector3.new(0.31, 0.016, 0.016), axle, "636b76", Enum.Material.Metal)
		for _, side in { -1, 1 } do
			piece(Vector3.new(0.056, 0.14, 0.14), axle * CFrame.new(side * 0.125 * M, 0, 0), "e9dfc2", Enum.Material.SmoothPlastic, Enum.PartType.Cylinder)
			piece(Vector3.new(0.006, 0.066, 0.066), axle * CFrame.new(side * 0.156 * M, 0, 0), "a94c42", Enum.Material.SmoothPlastic, Enum.PartType.Cylinder)
		end
	end
	return deck
end

function Things.new(shared, arms)
	local Paint, Stones, Type = require(shared:WaitForChild("Paint")), require(shared:WaitForChild("Stones")), require(shared:WaitForChild("Type"))
	local Bank, Tide = require(shared:WaitForChild("Bank")), require(shared:WaitForChild("Tide"))
	-- The wave whose cans are on the walk now, by the sea clock every screen and rax share.
	local function sprays() return Bank.sprays(workspace:GetServerTimeNow() - Tide.EPOCH + (workspace:GetAttribute("TideShift") or 0)) end
	local event = Instance.new("RemoteEvent")
	event.Name, event.Parent = "Spray", shared
	local weak = { __mode = "k" }
	local self = setmetatable({
		Paint = Paint, Stones = Stones, Type = Type, event = event, arms = arms,
		cans = {}, boards = {}, holds = setmetatable({}, weak), let = setmetatable({}, weak), tips = setmetatable({}, weak),
		riding = setmetatable({}, weak), strokes = {}, cycle = sprays(), sprays = sprays, Bank = Bank, note = function() end,
	}, Things)
	-- The gun's hands and these are the same hands.
	arms.busy = function(player) return self.holds[player] ~= nil end
	arms.held = function(player)
		if self.holds[player] then self:drop(player, 1.2) return true end
		if self.riding[player] then self.ride:FireClient(player, false) return true end
		return false
	end
	event.OnServerEvent:Connect(function(player, at, pressure) self:spray(player, at, pressure) end)
	-- 🤸 What a body's own screen says it is doing (client/Flip.luau, client/Board.luau): a flip, a duck, its
	-- board's flip. A body is its own player's to throw, so the room only passes the words on, on the body, for
	-- every screen to pose it by (client/Gait.luau).
	local trick = Instance.new("RemoteEvent")
	trick.Name, trick.Parent = "Trick", shared
	local SAID = { Flip = "^[%d%.%- ]+$", Kick = "^%a+ [%d%.]+$" }
	trick.OnServerEvent:Connect(function(player, what, value)
		local body = player.Character
		if not body or typeof(what) ~= "string" then return end
		if what == "Duck" then
			body:SetAttribute("Duck", value == true or nil)
		elseif SAID[what] then
			local fine = typeof(value) == "string" and #value <= 80 and string.match(value, SAID[what]) ~= nil
			body:SetAttribute(what, if fine then value else nil)
		end
	end)
	Players.PlayerAdded:Connect(function(player) self:greet(player) end)
	for _, player in Players:GetPlayers() do task.spawn(function() self:greet(player) end) end
	Players.PlayerRemoving:Connect(function(player) self:drop(player, 0) end)
	self:wash()
	return self
end

-- Whoever comes is told the paint so far, and dies letting go of what it holds.
function Things:greet(player)
	player.CharacterAdded:Connect(function(body)
		local human = body:WaitForChild("Humanoid", 5)
		if human then
			human.Died:Connect(function()
				self:drop(player, 0)
				if self.riding[player] then self:ridden(player, false) end
			end)
		end
	end)
	task.wait(3)
	if not player.Parent then return end
	for from = 1, #self.strokes, 300 do
		self.event:FireClient(player, table.move(self.strokes, from, math.min(from + 299, #self.strokes), 1, {}))
		task.wait(0.1)
	end
end

local function ground(at, skip)
	local params = RaycastParams.new()
	params.FilterDescendantsInstances, params.IgnoreWater = skip or {}, true
	local hit = workspace:Raycast(at + Vector3.new(0, 6, 0), Vector3.new(0, -60, 0), params)
	return if hit then hit.Position else at
end

function Things:label(item, part, text, color, lift)
	local label = Instance.new("BillboardGui")
	label.Name, label.Adornee, label.AlwaysOnTop, label.StudsOffset, label.LightInfluence = "Label", part, true, Vector3.new(0, lift, 0), 0
	local letters, wide
	if text:sub(1, 1) == "$" then letters, wide = self.Type.code(label, text, 3, nil, true) else letters, wide = self.Type.draw(label, text, color, 3, nil, true) end
	label.Size, label.Parent = UDim2.fromOffset((wide + 1) * 3, 33), item
	letters.Position = UDim2.fromOffset(0, 0)
end

-- A can lying at a place on the floor (studs), 1.28 of its size as rax shows a loose one.
function Things:layCan(color, floor, id)
	local item = Instance.new("Model")
	item.Name = "Spray paint"
	local handle = canParts(item, CFrame.new(floor), color, true, self.Paint)
	item:ScaleTo(1.28)
	-- (No words over it: rax tags only what has a $code, and a can has none. rax/view.mjs codeTags)
	item.PrimaryPart, item.Parent = handle, workspace
	table.insert(self.cans, { item = item, color = color, id = id, at = floor })
end

-- 🌊 A spray wave: the cans nobody holds go, and three come (match.mjs washAshore, rimDrop).
function Things:wash()
	for i = #self.cans, 1, -1 do
		self.cans[i].item:Destroy()
		table.remove(self.cans, i)
	end
	local held = {}
	for _, hold in self.holds do held[hold.color] = true end
	local cycle = self.cycle
	for lane, color in self.Paint.wave(cycle) do
		if not held[color] then
			-- (rax's place for it, and rax's z is this room's -Z.)
			local x, z = self.Bank.drop(cycle, (lane - 1) * 3)
			self:layCan(color, ground(Vector3.new(x, self.Stones.height(14) + 0.5, -z) * METRE), "spray-wave-" .. cycle .. "-" .. lane)
		end
	end
	self.note("wave " .. cycle)
end

function Things:take(player, can)
	local body = player.Character
	local human = body and body:FindFirstChildOfClass("Humanoid")
	if not human then return end
	table.remove(self.cans, table.find(self.cans, can))
	can.item:Destroy()
	local tool = Instance.new("Tool")
	tool.Name, tool.CanBeDropped, tool.ManualActivationOnly = "Spray paint", false, true
	tool:SetAttribute("Ink", can.color)
	canParts(tool, CFrame.new(), can.color, false, self.Paint)
	tool.Grip = CFrame.new()
	tool.Parent = body
	self.holds[player] = { tool = tool, color = can.color, id = can.id }
	self.arms.shot:FireClient(player, "pickup")
	self.note("took " .. can.color)
end

-- It leaves the hand and lies `ahead` metres in front, for whoever comes.
function Things:drop(player, ahead)
	local hold = self.holds[player]
	if not hold then return end
	self.holds[player], self.tips[player], self.let[player] = nil, nil, os.clock()
	local body = player.Character
	local root = body and body:FindFirstChild("HumanoidRootPart")
	hold.tool:Destroy()
	if not root then return end
	local over = root.Position + root.CFrame.LookVector * ahead * METRE
	self:layCan(hold.color, ground(over, { body }), hold.id)
end

-- 🎨 A sample of spray: where it meets the marble (metres) and how hard the trigger is pulled.
function Things:spray(player, at, pressure)
	local hold, body = self.holds[player], player.Character
	local head = body and body:FindFirstChild("Head")
	if not hold or not head or typeof(at) ~= "Vector3" or at ~= at or typeof(pressure) ~= "number" or pressure ~= pressure then return end
	pressure = math.clamp(pressure, 0, 1)
	if pressure == 0 then return end
	local Paint = self.Paint
	local x, z = math.round(at.X * 100) / 100, math.round(at.Z * 100) / 100
	local r = math.sqrt(x * x + z * z)
	local y = self.Stones.height(math.min(r, 14))
	local range = (head.Position * 0.3 - Vector3.new(x, y, z)).Magnitude
	if r > Paint.OUTER or r < 3.74 or math.abs(at.Y - y) > 0.4 or range > Paint.REACH + 0.5 then return end
	local now, tip = os.clock(), self.tips[player]
	local joined = tip and now - tip.at < 1 and math.sqrt((tip.x - x) ^ 2 + (tip.z - z) ^ 2) < 1.5
	-- (Held still it still lays paint, a few times a second, so a spot builds up.)
	if joined and math.sqrt((tip.x - x) ^ 2 + (tip.z - z) ^ 2) < 0.035 and now - tip.at < 1 / 18 then return end
	local tick = math.floor(now * HZ)
	local stroke = { if joined then tip.x else x, if joined then tip.z else z, x, z, Paint.ink(hold.color, tick), tick % 1000000 + player.UserId % 64, math.round(range * 100) / 100, math.round(pressure * 100) / 100 }
	self.tips[player] = { x = x, z = z, at = now }
	-- (Only the painter's own screen gets it, and the room keeps none. In rax every screen sees the paint;
	-- here Roblox counts paint that another player can see as free-form user creation, which shuts a room to
	-- players under 16: Content ratings, "Free-form user creation".)
	self.event:FireClient(player, { stroke }, player)
end

function Things:layBoard(at, yaw, owner)
	local item = Instance.new("Model")
	item.Name = "Skateboard"
	local deck = Things.board(item, CFrame.new(at + Vector3.new(0, 0.175 * METRE, 0)) * CFrame.Angles(0, yaw, 0), true)
	self:label(item, deck, "$m9o", Color3.fromHex("e9dfc2"), 2.6)
	item.PrimaryPart, item.Parent = deck, workspace
	table.insert(self.boards, { item = item, at = at, yaw = yaw, owner = owner, since = os.clock() })
end

-- The rider's own screen rides it (client/Board.luau). This is told when it is on and off.
function Things:ridden(player, on)
	local body = player.Character
	local root = body and body:FindFirstChild("HumanoidRootPart")
	local was = self.riding[player]
	self.riding[player] = on or nil
	if was and not on then
		self.let[player] = os.clock()
		local at = if root then root.Position else Vector3.new(0, 0, 0)
		local r = math.sqrt(at.X ^ 2 + at.Z ^ 2) * 0.3
		-- (A board lost over the rail or in the sea comes back to the court.)
		if r > self.Paint.OUTER or at.Y < -3 then at = Vector3.new(5 * METRE, 3, 0) end
		self:layBoard(ground(at, { body }), if root then select(2, root.CFrame:ToOrientation()) else 0, player)
	end
end

-- ⏩ A screen says its own feet are on a board, and rides it already (client/Board.luau): the room sees a body a
-- little behind where it is, so it is asked. A board that has lain a second, within the room's own reach of the
-- feet and 2 m more (shared/Ahead.luau), a second after the last thing was let go. → whether the room gave one
function Things:claim(player)
	local body = player.Character
	local root, human = body and body:FindFirstChild("HumanoidRootPart"), body and body:FindFirstChildOfClass("Humanoid")
	local now = os.clock()
	if not root or not human or human.Health <= 0 or player:GetAttribute("Shop") or now - (self.let[player] or -10) <= 1 then return false end
	local Ahead = require(game.ReplicatedStorage:WaitForChild("Rax"):WaitForChild("Ahead"))
	local feet = root.Position - Vector3.new(0, human.HipHeight + root.Size.Y / 2, 0)
	for i, board in self.boards do
		if now - board.since > 1 and Ahead.board(feet.X, feet.Y, feet.Z, board.at.X, board.at.Y, board.at.Z, Ahead.BEHIND) then
			board.item:Destroy()
			table.remove(self.boards, i)
			self.riding[player] = true
			return true
		end
	end
	return false
end

function Things:step()
	local now = os.clock()
	local wave = self.sprays()
	if wave ~= self.cycle then
		self.cycle = wave
		self:wash()
	end
	for _, player in Players:GetPlayers() do
		local body = player.Character
		local root, human = body and body:FindFirstChild("HumanoidRootPart"), body and body:FindFirstChildOfClass("Humanoid")
		if not root or not human or human.Health <= 0 or player:GetAttribute("Shop") then continue end
		local feet = root.Position - Vector3.new(0, human.HipHeight + root.Size.Y / 2, 0)
		local grounded = human.FloorMaterial ~= Enum.Material.Air
		-- Its own board, the first time it stands in the bowl: 2.55 m ahead and 0.85 m to the right.
		if not self.given then self.given = setmetatable({}, { __mode = "k" }) end
		if not self.given[player] and grounded and math.sqrt(feet.X ^ 2 + feet.Z ^ 2) * 0.3 < 14 then
			self.given[player] = true
			local ahead = root.Position + (root.CFrame.LookVector * 2.55 + root.CFrame.RightVector * 0.85) * METRE
			self:layBoard(ground(ahead, { body }), select(2, root.CFrame:ToOrientation()), player)
		end
		local free = now - (self.let[player] or -10) > 1
		-- A can: walked over with empty hands.
		if free and not self.holds[player] and not self.arms.has[player] and not self.riding[player] and grounded then
			for _, can in self.cans do
				local d = can.at - feet
				if math.sqrt(d.X ^ 2 + d.Z ^ 2) < 1.1 * METRE and math.abs(d.Y) < 1.2 * METRE then
					self:take(player, can)
					break
				end
			end
		end
		-- A board: stepped on to, moving.
		if free and not self.riding[player] and grounded and (root.AssemblyLinearVelocity * Vector3.new(1, 0, 1)).Magnitude > 1 then
			for i, board in self.boards do
				local d = board.at - feet
				if now - board.since > 1 and math.sqrt(d.X ^ 2 + d.Z ^ 2) < 0.55 * METRE and math.abs(d.Y) < 0.7 * METRE then
					board.item:Destroy()
					table.remove(self.boards, i)
					self.riding[player] = true
					self.ride:FireClient(player, true)
					break
				end
			end
		end
	end
end

return Things
