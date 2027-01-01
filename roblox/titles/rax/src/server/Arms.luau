-- The gun, rax's SMG: it fires for as long as its trigger is held. A client says where the middle of its screen looks, and the server
-- fires from the holder's head to there. Its numbers are in Feel.luau.
local Players = game:GetService("Players")
local Feel = require(game.ReplicatedStorage:WaitForChild("Rax").Feel)
local Type = require(game.ReplicatedStorage:WaitForChild("Rax").Type)
local Arms = {}
Arms.__index = Arms
Arms.NAME = Feel.GUN
Arms.CODE = "$754" -- (rax/armory.mjs houseSmg)

-- rax's SMG (rax/armory.mjs): short and square, a long magazine under it, a stock folded behind,
-- sights on top. Each slab is { colour, x0, y0, z0, x1, y1, z1 } in rax's metres: x to the right,
-- y up, z ahead. The first is the grip, which the hand holds.
local METRE = 1 / 0.3
local SLABS = {
	{ "1c1c20", -.035, 0, -.02, .035, .30, .06 },
	{ "282a30", -.045, .30, -.16, .045, .44, .30 },
	{ "1c1c20", -.03, -.02, .12, .03, .30, .20 },
	{ "464850", -.03, .44, -.12, .03, .47, .22 },
	{ "464850", -.03, .47, -.10, -.012, .53, -.07 },
	{ "464850", .012, .47, -.10, .03, .53, -.07 },
	{ "464850", -.007, .47, .17, .007, .49, .20 },
	{ "ff78c8", -.007, .49, .17, .007, .505, .20 },
	{ "5a5c62", -.03, .34, .30, .03, .40, .46, "Barrel" },
	{ "383a40", -.02, .36, -.40, .02, .40, -.16 },
	{ "383a40", -.03, .26, -.44, .03, .42, -.40 },
	{ "ff78c8", -.046, .36, .02, .046, .38, .22 },
}

-- The gun's slabs, built into `into` with the grip at `at`. → the grip
local function slabs(into, at, fixed)
	local handle, grip
	for i, slab in SLABS do
		local color, x0, y0, z0, x1, y1, z1, name = table.unpack(slab)
		local part = Instance.new("Part")
		part.Name, part.Color, part.Material = name or (if i == 1 then "Handle" else "Slab"), Color3.fromHex(color), Enum.Material.SmoothPlastic
		part.TopSurface, part.BottomSurface = Enum.SurfaceType.Smooth, Enum.SurfaceType.Smooth
		part.Size = Vector3.new(x1 - x0, y1 - y0, z1 - z0) * METRE
		part.CanCollide, part.Massless, part.CanQuery, part.Anchored = false, true, false, fixed
		-- (Roblox's ahead is -z)
		local middle = Vector3.new((x0 + x1) / 2, (y0 + y1) / 2, -(z0 + z1) / 2) * METRE
		if i == 1 then
			handle, grip = part, middle
			part.CFrame = at
		else
			part.CFrame = handle.CFrame * CFrame.new(middle - grip)
			if not fixed then
				local weld = Instance.new("WeldConstraint")
				weld.Part0, weld.Part1, weld.Parent = handle, part, part
			end
		end
		part.Parent = into
	end
	return handle
end

local function tool()
	local gun = Instance.new("Tool")
	gun.Name, gun.CanBeDropped = Arms.NAME, false
	slabs(gun, CFrame.new(), false)
	return gun
end

function Arms.new(shared)
	local shot = Instance.new("RemoteEvent")
	shot.Name, shot.Parent = "Shot", shared
	local weak = { __mode = "k" }
	local self = setmetatable({ shot = shot, on = false, last = setmetatable({}, weak), rounds = setmetatable({}, weak), has = setmetatable({}, weak), let = setmetatable({}, weak), items = {}, flying = {}, run = setmetatable({}, weak), handed = setmetatable({}, weak) }, Arms)
	shot.OnServerEvent:Connect(function(player, to, muzzle) self:fire(player, to, muzzle) end)
	-- X: drop what is held, or with empty hands take the nearest thing on the floor.
	local use = Instance.new("RemoteEvent")
	use.Name, use.Parent = "Use", shared
	use.OnServerEvent:Connect(function(player) self:use(player) end)
	game:GetService("RunService").Heartbeat:Connect(function(dt) self:fly(dt) end)
	Players.PlayerAdded:Connect(function(player) if self.on then self:hand(player) end end)
	return self
end

-- The gun is theirs from now on: in the hand at once, and again after each death.
function Arms:hand(player)
	local gear = player:FindFirstChild("StarterGear")
	if not gear then return end
	self.has[player] = true
	if not gear:FindFirstChild(Arms.NAME) then tool().Parent = gear end
	local function ready(body)
		local human, backpack = body:WaitForChild("Humanoid", 5), player:FindFirstChildOfClass("Backpack")
		if not human or not backpack or not self.has[player] then return end
		-- (Nothing is held in the Gib Shop: server/Midlife.luau. It is in the hand again back in the bowl.)
		while player:GetAttribute("Shop") and body.Parent do task.wait(0.5) end
		if not body.Parent then return end
		local held = body:FindFirstChild(Arms.NAME) or backpack:FindFirstChild(Arms.NAME)
		if not held then
			held = tool()
			held.Parent = backpack
		end
		if held.Parent ~= body then human:EquipTool(held) end
	end
	if not self.handed[player] then
		self.handed[player] = true
		player.CharacterAdded:Connect(function(body)
			task.wait(0.5)
			ready(body)
		end)
	end
	if player.Character then task.spawn(ready, player.Character) end
end

-- → how many were given it
function Arms:give()
	self.on = true
	for _, player in Players:GetPlayers() do self:hand(player) end
	return #Players:GetPlayers()
end

-- The gun leaves the hand and lies ahead on the floor, under its label, for whoever comes.
function Arms:drop(player)
	local body = player.Character
	local held, root = body and body:FindFirstChild(Arms.NAME), body and body:FindFirstChild("HumanoidRootPart")
	if not held or not root then return end
	self.has[player], self.let[player] = false, os.clock()
	for _, place in { body, player:FindFirstChildOfClass("Backpack"), player:FindFirstChild("StarterGear") } do
		local copy = place and place:FindFirstChild(Arms.NAME)
		if copy then copy:Destroy() end
	end
	local params = RaycastParams.new()
	params.FilterDescendantsInstances = { body }
	local over = root.Position + root.CFrame.LookVector * 5
	local ground = workspace:Raycast(over + Vector3.new(0, 4, 0), Vector3.new(0, -40, 0), params)
	local at = (if ground then ground.Position else over - Vector3.new(0, 3, 0)) + Vector3.new(0, 1, 0)
	self:lay(CFrame.new(at) * CFrame.Angles(0, select(2, root.CFrame:ToOrientation()), 0))
end

-- A gun lying at `at` under its label, for whoever comes. → it
function Arms:lay(at)
	local item = Instance.new("Model")
	item.Name = Arms.NAME
	local handle = slabs(item, at, true)
	-- Its label, as rax says a thing's name over it: the gun's code.
	local label = Instance.new("BillboardGui")
	label.Name, label.Adornee, label.AlwaysOnTop, label.StudsOffset, label.LightInfluence = "Label", handle, true, Vector3.new(0, 3.2, 0), 0
	local letters, wide = Type.code(label, Arms.CODE, 3, nil, true)
	label.Size, label.Parent = UDim2.fromOffset((wide + 1) * 3, 33), item
	letters.Position = UDim2.fromOffset(0, 0)
	item.PrimaryPart, item.Parent = handle, workspace
	table.insert(self.items, item)
	return item
end

function Arms:take(player, item)
	local at = table.find(self.items, item)
	if not at then return end
	table.remove(self.items, at)
	item:Destroy()
	self.shot:FireClient(player, "pickup")
	self:hand(player)
end

function Arms:use(player)
	local body = player.Character
	local root = body and body:FindFirstChild("HumanoidRootPart")
	if not root then return end
	if body:FindFirstChild(Arms.NAME) then return self:drop(player) end
	-- A can in the hand is dropped, and with empty hands a board is stepped off (server/Things.luau).
	if self.held and self.held(player) then return end
	-- With empty hands at a game's stone, X presses it (server/Scheme.luau).
	if self.press and self.press(player) then return end
	local near, best = nil, 14
	for _, item in self.items do
		local far = (item.PrimaryPart.Position - root.Position).Magnitude
		if far < best then near, best = item, far end
	end
	if near then self:take(player, near) end
end

-- Whoever walks over a gun on the floor with empty hands has it, a moment after letting one go.
function Arms:step()
	local now = os.clock()
	for _, item in table.clone(self.items) do
		for _, player in Players:GetPlayers() do
			local body = player.Character
			local root = body and body:FindFirstChild("HumanoidRootPart")
			if root and not self.has[player] and not (self.busy and self.busy(player)) and now - (self.let[player] or -10) > 1.5 and (item.PrimaryPart.Position - root.Position).Magnitude < 5 then
				self:take(player, item)
				break
			end
		end
	end
end

function Arms:fire(player, to, muzzle)
	local body = player.Character
	local held, head = body and body:FindFirstChild(Arms.NAME), body and body:FindFirstChild("Head")
	if not held or not head or typeof(to) ~= "Vector3" or to ~= to then return end
	local now, last = os.clock(), self.last[player]
	if last and now - last < Feel.EVERY then return end
	-- A magazine of rounds. Empty, it is full again after a while, and says so to its holder's screen.
	local rounds = self.rounds[player] or Feel.CLIP
	if rounds <= 0 then return end
	self.last[player] = now
	rounds -= 1
	self.rounds[player] = rounds
	player:SetAttribute("Rounds", rounds)
	if rounds == 0 then
		task.delay(Feel.RELOAD, function()
			self.rounds[player] = Feel.CLIP
			player:SetAttribute("Rounds", Feel.CLIP)
		end)
	end
	local barrel = held:FindFirstChild("Barrel")
	-- The round leaves the barrel's end toward where the eye looks (rax/world.mjs muzzleAt): where its holder
	-- sees that end, if that is a place a hand could be, else where the room has it. (From the head when
	-- the muzzle is in a wall: rax's clearHand.)
	local from = if barrel then (barrel.CFrame * CFrame.new(0, 0, -barrel.Size.Z / 2)).Position else head.Position
	if typeof(muzzle) == "Vector3" and muzzle == muzzle and (muzzle - head.Position).Magnitude < 8 then from = muzzle end
	local params = RaycastParams.new()
	params.FilterDescendantsInstances, params.IgnoreWater = { body }, true
	if workspace:Raycast(head.Position, from - head.Position, params) then from = head.Position end
	local way = to - from
	if not (way.Magnitude > 0.1) then return end
	-- The round is the room's to fly and to count (Arms:fly). What is seen of it is each screen's own: told
	-- where it left and which way, a screen flies it by the same rule at its own frames (client/Gun.luau),
	-- and the shooter's screen does not wait to be told.
	self.count = (self.count or 0) + 1
	local id = self.count
	table.insert(self.flying, { id = id, at = from, v = way.Unit * Feel.ROUND, bounces = 0, by = body, born = now })
	-- Each round of a run is a step further up an arpeggio and down again. A pause of 0.4 s starts it over.
	local run = self.run[player]
	run = if run and now - run.at < 0.4 then { n = run.n + 1, at = now } else { n = 0, at = now }
	self.run[player] = run
	self.shot:FireAllClients("shot", from, player, run.n, way.Unit, id)
	while #self.flying > 36 do self.shot:FireAllClients("gone", table.remove(self.flying, 1).id) end
end

-- rax's rounds (rax/match.mjs stepBullets): a round flies straight at 32 m/s with no clock on it,
-- and comes off every surface it meets until it meets a body, which it hurts. Sixteen bounces end it.
-- Its shooter is safe from it only for a moment.
function Arms:fly(dt)
	local now = os.clock()
	for i = #self.flying, 1, -1 do
		local r, left = self.flying[i], Feel.ROUND * dt
		local params = RaycastParams.new()
		params.IgnoreWater = true
		params.FilterDescendantsInstances = if now - r.born < 0.25 then { r.by } else {}
		local dead = false
		while left > 0.01 and not dead do
			local way = r.v.Unit
			local hit = workspace:Raycast(r.at, way * left, params)
			if not hit then
				r.at += way * left
				break
			end
			local model = hit.Instance:FindFirstAncestorOfClass("Model")
			local human = model and model:FindFirstChildOfClass("Humanoid")
			-- A flying head (server/Scheme.luau): a round ends a small one and flies on, and stays in a big one.
			local met = self.meet and self.meet(hit.Instance, r)
			if met == "through" then
				left -= (hit.Position - r.at).Magnitude
				r.at = hit.Position
			elseif met == "stop" then
				dead = true
			elseif human and self.fell and self.fell(model, hit.Instance, hit.Position, way, r.by) then
				-- (A zombie: any round kills it, and the round flies on. rax/match.mjs:2352)
				left -= (hit.Position - r.at).Magnitude + 0.5
				r.at = hit.Position + way * 0.5
			elseif human then
				dead = true
			else
				left -= (hit.Position - r.at).Magnitude
				r.at = hit.Position + hit.Normal * 0.05
				r.v -= 2 * r.v:Dot(hit.Normal) * hit.Normal
				r.bounces += 1
				self.shot:FireAllClients("ricochet", r.at)
				dead = r.bounces > 16
			end
		end
		if dead or r.at.Y < -200 or r.at.Magnitude > 4000 then
			self.shot:FireAllClients("gone", r.id)
			table.remove(self.flying, i)
		end
	end
end

return Arms
