-- 🎼 The room's part in a note (shared/Notes.luau has the rule): a stone, a bell or a key one player has
-- struck is passed to every other as it comes, with its striker's stamp. The room plays nothing and works
-- nothing out again: it checks and passes on, in the same step it heard.
--
--   Note       an UnreliableRemoteEvent: a stone, a bell. One lost is lost, and none waits for another.
--   NoteSure   a RemoteEvent: a piano key and its letting go, which must both come.
--   up         the kind's number, the stamp, and the kind's own numbers (Notes.KINDS)
--   down       the striker's UserId, then the same
--
-- What is checked:
--   the kind   one of Notes.KINDS, on its own lane, with numbers it can have (Notes.fits)
--   the gate   40 a second from one player, 20 at once (Notes.gate)
--   the stamp  the room's own now if it is ahead of it; not passed on if half a second old (Notes.stamp)
--   the body   a stone: alive, and within the marble and a metre. A bell: the one the room has this
--              player's hand on (server/Bells.server.luau). A key: within 4 m of it, as far as rax lets a
--              foot have come since it was seen last (rax/stone-song.mjs:143). The room sees a body a
--              little behind where it is, so these are wide.
--   the room's camera plays nothing (shared/Cameras.luau).
local Players = game:GetService("Players")
local Shared = game.ReplicatedStorage:WaitForChild("Rax")
local Notes, Plan = require(Shared:WaitForChild("Notes")), require(Shared:WaitForChild("PianoPlan"))
local MARBLE, KEY_NEAR = 14 + 1, 4

local keys = {}
for _, key in Plan.keys do keys[key.k] = key end

-- A body's middle over the ground, in rax's metres and rax's places (its z is Roblox's -z), or nil.
local function place(player)
	local body = player.Character
	local root, human = body and body:FindFirstChild("HumanoidRootPart"), body and body:FindFirstChildOfClass("Humanoid")
	if not root or not human or human.Health <= 0 then return nil end
	return root.Position.X * 0.3, -root.Position.Z * 0.3
end
local function there(player, kind, a)
	if kind == "lift" then return true end
	if kind == "call" then return place(player) ~= nil end -- (the announcer's line of a body: only a live one has tricks)
	if kind == "bell" then return player:GetAttribute("Bell") == a end
	local x, z = place(player)
	if not x then return false end
	if kind == "stone" then return math.sqrt(x * x + z * z) < MARBLE end
	local key = keys[a]
	return key ~= nil and math.sqrt((x - key.x) ^ 2 + (z - key.z) ^ 2) < KEY_NEAR
end

local gates = setmetatable({}, { __mode = "k" })
local function lane(event, sure)
	event.OnServerEvent:Connect(function(player, code, stamp, a, b, c)
		if player:GetAttribute("Camera") then return end
		local kind = typeof(code) == "number" and Notes.KINDS[code]
		if not kind or (Notes.SURE[kind] == true) ~= sure then return end
		local gate = gates[player]
		if not gate then
			gate = {}
			gates[player] = gate
		end
		if not Notes.gate(gate, os.clock()) or not Notes.fits(kind, a, b, c, Plan.pad.count) then return end
		local at = Notes.stamp(stamp, workspace:GetServerTimeNow(), Notes.ALWAYS[kind])
		if not at or not there(player, kind, a) then return end
		for _, other in Players:GetPlayers() do
			if other ~= player then event:FireClient(other, player.UserId, code, at, a, b, c) end
		end
	end)
end

local quick, sure = Instance.new("UnreliableRemoteEvent"), Instance.new("RemoteEvent")
quick.Name, sure.Name = "Note", "NoteSure"
lane(quick, false)
lane(sure, true)
quick.Parent, sure.Parent = Shared, Shared
