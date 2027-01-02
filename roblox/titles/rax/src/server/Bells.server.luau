-- 🎐 Whose hand is on which bell of the rail (rax/match.mjs:1709, bell-grip.mjs): one hand to a bell.
-- A player asks for the nearest bell's cord (client/Bells.luau), and from then says how far it is
-- drawn, -1 to 1, and the octave its look picks. The room keeps that on the player, where every
-- screen reads it and swings its own clapper to it: Bell (0 to 4), BellPull, BellOct.
-- A hand lets go when it says so, when its body dies or leaves, takes a thing up, or is no longer near.
local Players = game:GetService("Players")
local Shared = game.ReplicatedStorage:WaitForChild("Rax")
local Places = require(Shared:WaitForChild("Places")) -- (rax's own numbers: places.mjs, from bell-grip.mjs CHIME and BELL_GRIP)
local RAIL_AT, ARM, POSTS, REACH = Places.walk.railAt, Places.bells.arm, Places.bells.posts, Places.bells.reach

-- Where the pins are, in rax's metres (bell-grip.mjs mount).
local pins = {}
for i, post in POSTS do
	local yaw = post * math.pi / 32
	local tx, tz = math.cos(yaw), -math.sin(yaw)
	pins[i] = { x = -tz * RAIL_AT + tx * ARM, z = tx * RAIL_AT + tz * ARM }
end
local function near(player, n)
	local body = player.Character
	local root, human = body and body:FindFirstChild("HumanoidRootPart"), body and body:FindFirstChildOfClass("Humanoid")
	if not root or not human or human.Health <= 0 or body:FindFirstChildOfClass("Tool") then return false end
	local pin = pins[n + 1]
	-- (A metre more than the hand's reach: the room sees a body a little behind where it is.)
	return math.sqrt((root.Position.X * 0.3 - pin.x) ^ 2 + (-root.Position.Z * 0.3 - pin.z) ^ 2) < REACH + 1
end
local function release(player)
	if player:GetAttribute("Bell") == nil then return end
	player:SetAttribute("Bell", nil)
	player:SetAttribute("BellPull", nil)
	player:SetAttribute("BellOct", nil)
end

local event = Instance.new("RemoteEvent")
event.Name, event.Parent = "Bell", Shared
event.OnServerEvent:Connect(function(player, n, pull, oct)
	local has = player:GetAttribute("Bell")
	if n == nil then return release(player) end
	if typeof(n) ~= "number" or n ~= n or n % 1 ~= 0 or n < 0 or n > 4 then return end
	if has == nil then
		for _, other in Players:GetPlayers() do
			if other:GetAttribute("Bell") == n then return end
		end
		if not near(player, n) then return end
		player:SetAttribute("BellPull", 0)
		player:SetAttribute("BellOct", 0)
		player:SetAttribute("Bell", n)
	elseif has == n then
		if typeof(pull) == "number" and pull == pull then
			pull = math.round(math.clamp(pull, -1, 1) * 100) / 100
			if player:GetAttribute("BellPull") ~= pull then player:SetAttribute("BellPull", pull) end
		end
		if oct == -1 or oct == 0 or oct == 1 then
			if player:GetAttribute("BellOct") ~= oct then player:SetAttribute("BellOct", oct) end
		end
	end
end)

task.spawn(function()
	while true do
		task.wait(0.5)
		for _, player in Players:GetPlayers() do
			local n = player:GetAttribute("Bell")
			if n and not near(player, n) then release(player) end
		end
	end
end)
