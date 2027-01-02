-- 🦋 The butterfly-wing bag, as the room keeps it (rax/wings.mjs; match.mjs:1640 popWings, :1646 takeWings,
-- :1677 stepLoot, :1012 unwear, :1028 tearWings; obby.mjs:27 wingDrop, :37 wingPrize). 2027-01-01, @jeffrey:
-- "and the butterfly wings now".
--
-- The bag is the obby's prize. When a climb that was won folds, the butterfly's stone opens and spits one:
-- it flies 5.2 m in toward the middle over 1.9 s and comes down on the court, or on the water. It lies 30 s
-- and is gone. A body at it takes it on purpose, with X and empty hands (rax's action at a prize), and wears
-- it on its back: the hand is still free for a gun. X again, with empty hands, lets it go a little behind;
-- so does falling. One bag a back.
--
-- What every screen reads:
--   a body's `Wings`       the hits its wings have left, 3 whole and 0 ruined, while it wears a bag
--   a body's `WingAir`     "flaps glide push": how its wearer's own screen says it is flying (client/Wings.luau)
--   workspace.Wings        a part for each bag off a back, at its place on the floor: `Hp`, and `PopAt`, the
--                          room's clock when the stone opened, while it is still on its way out
-- and the remote "Wings" says "pop" (where), "take" (who), "drop" (who), "dust" (where) and "tear" (who, hits left).
--
-- How a bag flies is its wearer's own screen's to do (client/Wings.luau, by shared/WingsFly.luau), as a body
-- is its own player's to move.
--
-- Not here: a round through the wings, or a blast by them, takes a hit off them in rax (match.mjs:2219, :4340;
-- the slab is shared/WingsFly.luau `hit`, held to rax's answers). In this room a round that meets a body only
-- ends there and hurts nobody (server/Arms.luau fly), so nothing calls `tear` yet.
local Players, Run = game:GetService("Players"), game:GetService("RunService")
local Wings = {}
Wings.__index = Wings
local M = 1 / 0.3

-- A body's feet, in rax's metres and rax's places, or nil (as server/Obby.luau).
local function feet(player)
	local body = player.Character
	local root, human = body and body:FindFirstChild("HumanoidRootPart"), body and body:FindFirstChildOfClass("Humanoid")
	if not root or not human or human.Health <= 0 or player:GetAttribute("Shop") or player:GetAttribute("Camera") then return nil end
	local at = (root.Position - Vector3.new(0, human.HipHeight + root.Size.Y / 2, 0)) * 0.3
	return Vector3.new(at.X, at.Y, -at.Z), root, body
end

function Wings.new(shared, arms, scheme)
	local Fly, Course, Stones, Tide, Type = require(shared.WingsFly), require(shared.ObbyCourse), require(shared.Stones), require(shared.Tide), require(shared.Type)
	local Baked = require(shared.WingsBaked)
	local event = Instance.new("RemoteEvent")
	event.Name, event.Parent = "Wings", shared
	local folder = Instance.new("Folder")
	folder.Name, folder.Parent = "Wings", workspace
	local self = setmetatable({ event = event, folder = folder, bags = {}, worn = setmetatable({}, { __mode = "k" }), Fly = Fly }, Wings)

	-- Where a bag lying at (x, z) rests: on the marble, or on the water a little under its face (match.mjs:175 floatDepth, :1687).
	local function floor(x, z)
		local _, age = Tide.now()
		return math.max(Stones.height(math.min(math.sqrt(x * x + z * z), 14)), Tide.level(age) - Fly.FLOAT)
	end
	self.floor, self.button = floor, Course.button

	-- A bag off a back, at (x, z): a part nothing meets, under its $code (view.mjs:7689).
	local function lay(x, z, hp, popAt)
		local part = Instance.new("Part")
		part.Name, part.Anchored, part.CanCollide, part.CanQuery, part.CanTouch, part.Transparency = "Bag", true, false, false, false, 1
		part.Size, part.Position = Vector3.one, Vector3.new(x, floor(x, z), -z) * M
		part:SetAttribute("Hp", hp)
		part:SetAttribute("PopAt", popAt)
		local label = Instance.new("BillboardGui")
		label.Name, label.Adornee, label.AlwaysOnTop, label.LightInfluence, label.MaxDistance = "Label", part, true, 0, 8 * M
		label.StudsOffset, label.Enabled = Vector3.new(0, (0.94 + 0.84) * M, 0), popAt == nil
		local letters, wide = Type.code(label, "$" .. Baked.code, 3, nil, true)
		label.Size, label.Parent = UDim2.fromOffset((wide + 1) * 3, 33), part
		letters.Position = UDim2.fromOffset(0, 0)
		part.Parent = folder
		local bag = { part = part, x = x, z = z, hp = hp, popAt = popAt, lying = if popAt then nil else os.clock(), cool = setmetatable({}, { __mode = "k" }) }
		table.insert(self.bags, bag)
		return bag
	end
	self.lay = lay

	-- The stone opens when a won climb has folded (match.mjs:3323: the obby is over, and it had a summit).
	local bowl = workspace:WaitForChild("Bowl")
	local was = bowl:GetAttribute("Scheme")
	bowl:GetAttributeChangedSignal("Scheme"):Connect(function()
		local now = bowl:GetAttribute("Scheme")
		if was == "obby" and now ~= "obby" and bowl:GetAttribute("ObbySummit") ~= nil then self:pop() end
		was = now
	end)
	function self:pop()
		local b = Course.button
		lay(b.x, b.z, Baked.hp, workspace:GetServerTimeNow())
		event:FireAllClients("pop", Vector3.new(b.x, b.y, -b.z) * M)
		if self.note then self.note("wings popped") end
	end

	-- X with empty hands (server/Arms.luau use): a bag in reach is taken; then the stones have the press; then
	-- a bag on the back is let go (match.mjs:1753: the gun first, then the bag). While a bag is on its way out of
	-- the stone the stone is not pressed again (client.mjs:696).
	local press = arms.press
	arms.press = function(player)
		if self:take(player) then return true end
		if scheme.obby and scheme.obby:at(player) then
			for _, bag in self.bags do if bag.popAt then return true end end
		end
		if press and press(player) then return true end
		return self:unwear(player)
	end

	-- (In Studio, for a look at it without a climb: set `Pop` on workspace.Wings from the server's side.)
	if Run:IsStudio() then folder:GetAttributeChangedSignal("Pop"):Connect(function() self:pop() end) end

	Players.PlayerRemoving:Connect(function(player) self:unwear(player, true) end)
	-- A screen says how its own body is flying, for the others to draw its wings by.
	event.OnServerEvent:Connect(function(player, what, flaps, glide, push)
		if what ~= "air" or not self.worn[player] or typeof(flaps) ~= "number" or typeof(push) ~= "number" or flaps ~= flaps or push ~= push then return end
		local body = player.Character
		if body then body:SetAttribute("WingAir", `{math.clamp(math.floor(flaps), 0, #Baked.lifts)} {if glide == true then 1 else 0} {math.clamp(math.round(push * 4) / 4, 0, 1)}`) end
	end)
	local since = 0
	Run.Heartbeat:Connect(function(dt)
		since += dt
		if since < 0.1 then return end
		since = 0
		local ok, why = pcall(self.step, self)
		if not ok and self.note then self.note("wings broke " .. tostring(why):sub(1, 120)) end
	end)
	return self
end

-- A body takes the bag it stands at (match.mjs:1646 takeWings; obby.mjs:37 wingPrize). → whether it did
function Wings:take(player)
	local at = feet(player)
	if not at or self.worn[player] then return false end
	local best, reach, now = nil, nil, os.clock()
	for _, bag in self.bags do
		if not bag.popAt and now >= (bag.cool[player] or 0) then
			local far = self.Fly.reach(at.X, at.Y, at.Z, bag.x, self.floor(bag.x, bag.z), bag.z)
			if far and (not reach or far < reach) then best, reach = bag, far end
		end
	end
	if not best then return false end
	table.remove(self.bags, table.find(self.bags, best))
	best.part:Destroy()
	self.worn[player] = { hp = best.hp, body = player.Character }
	player.Character:SetAttribute("Wings", best.hp)
	self.event:FireAllClients("take", player)
	return true
end

-- The bag let go off the back, a little behind (match.mjs:1012 unwear: 0.4 m back of the body). → whether there was one
function Wings:unwear(player, gone)
	local worn = self.worn[player]
	if not worn then return false end
	self.worn[player] = nil
	local body = worn.body
	local root = body and body:FindFirstChild("HumanoidRootPart")
	if body and body.Parent then
		body:SetAttribute("Wings", nil)
		body:SetAttribute("WingAir", nil)
	end
	if root then
		local back = -root.CFrame.LookVector
		local x, z = root.Position.X * 0.3 + back.X * 0.4, -root.Position.Z * 0.3 - back.Z * 0.4
		local far = math.sqrt(x * x + z * z)
		if far > 16 then x, z = x / far * 16, z / far * 16 end -- (not out over the rail)
		local bag = self.lay(x, z, worn.hp, nil)
		bag.cool[player] = os.clock() + self.Fly.COOL
	end
	if not gone then self.event:FireAllClients("drop", player) end
	return true
end

-- A hit off a body's wings: at none the bag is ruined, and neither flaps nor glides (match.mjs:1028 tearWings).
function Wings:tear(player, hits)
	local worn = self.worn[player]
	if not worn or worn.hp <= 0 then return end
	worn.hp = math.max(0, worn.hp - (hits or 1))
	if worn.body and worn.body.Parent then worn.body:SetAttribute("Wings", worn.hp) end
	self.event:FireAllClients("tear", player, worn.hp)
end

function Wings:step()
	local now, clock = os.clock(), workspace:GetServerTimeNow()
	-- A wearer who leaves or falls lets the bag go (match.mjs:2581).
	for player, worn in self.worn do
		local body = player.Character
		local human = body and body:FindFirstChildOfClass("Humanoid")
		if body ~= worn.body or not human or human.Health <= 0 or not player.Parent then self:unwear(player) end
	end
	for i = #self.bags, 1, -1 do
		local bag = self.bags[i]
		if bag.popAt then
			-- Out of the stone and down (match.mjs:1679): 5.2 m in, along the stone's bearing.
			if (clock - bag.popAt) * self.Fly.HZ >= self.Fly.POP.ticks then
				local b = self.button
				bag.x, bag.z = b.x - self.Fly.THROW * math.sin(b.bearing), b.z - self.Fly.THROW * math.cos(b.bearing)
				bag.popAt, bag.lying = nil, now
				bag.part:SetAttribute("PopAt", nil)
				bag.part.Label.Enabled = true
			end
		elseif now - bag.lying >= self.Fly.LIES then
			-- (It has lain its 30 s: a puff of dust, and it is gone. match.mjs:1693)
			self.event:FireAllClients("dust", bag.part.Position)
			bag.part:Destroy()
			table.remove(self.bags, i)
			continue
		end
		-- (It rides the water as the wave comes and goes.)
		if not bag.popAt then
			local y = self.floor(bag.x, bag.z) * M
			local at = Vector3.new(bag.x * M, y, -bag.z * M)
			if (bag.part.Position - at).Magnitude > 0.05 then bag.part.Position = at end
		end
	end
end

return Wings
