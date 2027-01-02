-- The gun, rax's SMG: it fires for as long as its trigger is held. A client says where the middle of its screen looks, and the server
-- fires from the holder's head to there. Its numbers are in Feel.luau.
--
--   its rounds   are the gun's own (rax's it.ammo): 32, and never filled. One let go keeps what is left in it.
--   empty        the next fresh pull throws it (rax/match.mjs:1797), and it goes off on what it meets (Arms:throw, Arms:burst)
--   the safety   is the room's, not a button (rax/match.mjs:1111 gunSafe): Arms:safe
--
-- A gun is got from the `gun` word (server/Works.luau) and, in a round of heads, at the hatch (server/Scheme.luau). rax's
-- house gun is back at its own place 3 s after it breaks (match.mjs:2382); a gun here has no place of its own, so a thrown
-- one is gone.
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
	local self = setmetatable({ shot = shot, on = false, last = setmetatable({}, weak), rounds = setmetatable({}, weak), has = setmetatable({}, weak), let = setmetatable({}, weak), items = {}, flying = {}, run = setmetatable({}, weak), handed = setmetatable({}, weak), shared = shared, thrown = {}, clicked = setmetatable({}, weak) }, Arms)
	shot.OnServerEvent:Connect(function(player, to, muzzle, fresh, sighted, stamp) self:fire(player, to, muzzle, fresh, sighted, stamp) end)
	-- X: drop what is held, or with empty hands take the nearest thing on the floor.
	local use = Instance.new("RemoteEvent")
	use.Name, use.Parent = "Use", shared
	use.OnServerEvent:Connect(function(player) self:use(player) end)
	game:GetService("RunService").Heartbeat:Connect(function(dt) self:fly(dt) end)
	Players.PlayerAdded:Connect(function(player) if self.on then self:hand(player) end end)
	return self
end

-- The gun is theirs from now on: in the hand at once, and again after each death.
-- rounds: what is left in a gun taken from the floor. One given is full.
function Arms:hand(player, rounds)
	if player:GetAttribute("Camera") then return end -- (🎥 the room's camera has no hands: shared/Cameras.luau)
	local gear = player:FindFirstChild("StarterGear")
	if not gear then return end
	if rounds or not self.has[player] then
		self.rounds[player] = rounds or Feel.CLIP
		player:SetAttribute("Rounds", self.rounds[player])
	end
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

-- The gun is out of these hands, and not theirs again at the next life.
function Arms:loose(player, body)
	self.has[player], self.let[player] = false, os.clock()
	for _, place in { body, player:FindFirstChildOfClass("Backpack"), player:FindFirstChild("StarterGear") } do
		local copy = place and place:FindFirstChild(Arms.NAME)
		if copy then copy:Destroy() end
	end
end

-- The gun leaves the hand and lies ahead on the floor, under its label, for whoever comes.
function Arms:drop(player)
	local body = player.Character
	local held, root = body and body:FindFirstChild(Arms.NAME), body and body:FindFirstChild("HumanoidRootPart")
	if not held or not root then return end
	self:loose(player, body)
	local params = RaycastParams.new()
	params.FilterDescendantsInstances = { body }
	local over = root.Position + root.CFrame.LookVector * 5
	local ground = workspace:Raycast(over + Vector3.new(0, 4, 0), Vector3.new(0, -40, 0), params)
	local at = (if ground then ground.Position else over - Vector3.new(0, 3, 0)) + Vector3.new(0, 1, 0)
	-- (It lies with what is left in it: an empty one let go is empty when it is taken up.)
	self:lay(CFrame.new(at) * CFrame.Angles(0, select(2, root.CFrame:ToOrientation()), 0)):SetAttribute("Rounds", self.rounds[player] or Feel.CLIP)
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
	local rounds = item:GetAttribute("Rounds") or Feel.CLIP
	item:Destroy()
	self.shot:FireClient(player, "pickup")
	self:hand(player, rounds)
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
	-- (Every screen reads the safety here, for its card and its own click: client/Gun.luau, Card.luau.)
	self.shared:SetAttribute("Safe", self:safe())
end

-- 🔒 The safety is the room's, not a button (rax/match.mjs:1111 gunSafe). Of rax's rule, what this room has:
--   in a round of heads it is on while no head is in the air (match.mjs:1117)
--   else it is off with a zombie in the room, or with two bodies alive (match.mjs:1118-1119)
-- Not here, for this room has none of them: a match's countdown and its end (1112), the drone's training (1113-1114,
-- 1131), the balloons, the jungle and the fields (1116), a body near in the next block (1118 nearOpponent), the drones
-- (1118), the Beretta, the flower gun and the glass by the mat (1128-1130).
function Arms:safe()
	local bowl, heads, horde = workspace:FindFirstChild("Bowl"), workspace:FindFirstChild("Heads"), workspace:FindFirstChild("Horde")
	if bowl and bowl:GetAttribute("Scheme") == "flying-heads" then return not heads or #heads:GetChildren() == 0 end
	if horde and #horde:GetChildren() > 0 then return false end
	local alive = 0
	for _, player in Players:GetPlayers() do
		local human = player.Character and player.Character:FindFirstChildOfClass("Humanoid")
		if human and human.Health > 0 then alive += 1 end
	end
	return alive < 2
end

-- 🤾 An empty gun is thrown (rax/match.mjs:1059 throwItem, 1041 release): out of the hand toward what is sighted at
-- 17 m/s, with half its thrower's pace over the ground, lifted by what carries it to that point (8 m/s at most) or by
-- 2 m/s with nothing sighted, and turning. From then it is nobody's to take (rax's `spent`): Arms:fly has it.
function Arms:throw(player, to, sighted)
	local body = player.Character
	local held, head, root = body and body:FindFirstChild(Arms.NAME), body and body:FindFirstChild("Head"), body and body:FindFirstChild("HumanoidRootPart")
	if not held or not head then return end
	local barrel = held:FindFirstChild("Barrel")
	local from = if barrel then (barrel.CFrame * CFrame.new(0, 0, -barrel.Size.Z / 2)).Position else head.Position
	local params = RaycastParams.new()
	params.FilterDescendantsInstances, params.IgnoreWater = { body }, true
	if workspace:Raycast(head.Position, from - head.Position, params) then from = head.Position end -- (rax's clearHand)
	local way = to - from
	if not (way.Magnitude > 0.1) then return end
	local lift = if sighted == true then math.min(Feel.THROW_LIFT_MOST, Feel.THROW_FALL * (way.Magnitude / Feel.THROW + 1 / 60) / 2) else Feel.THROW_LIFT
	local pace = if root then root.AssemblyLinearVelocity * Vector3.new(0.5, 0, 0.5) else Vector3.zero
	self:loose(player, body)
	local item = Instance.new("Model")
	item.Name = Arms.NAME
	local yaw = math.atan2(-way.X, -way.Z)
	local handle = slabs(item, CFrame.new(from) * CFrame.Angles(0, yaw, 0), false)
	handle.Anchored = true -- (the room flies it: its other slabs are welded to this one)
	item.PrimaryPart, item.Parent = handle, workspace
	table.insert(self.thrown, { item = item, handle = handle, at = from, v = way.Unit * Feel.THROW + pace + Vector3.new(0, lift, 0), by = body, yaw = yaw, born = os.clock() })
	self.shot:FireAllClients("throw", from, player)
end

-- 💥 A thrown gun breaks on the first thing it meets (rax/match.mjs:2640-2646, 2372 breakGun): a zombie or a flying
-- head is struck as by a round, and the gun goes off there.
-- Not here: what rax's blast does to the bodies within 4 m of it (match.mjs:4309 explode: up to 80 of their health,
-- all of it struck directly, and thrown at up to 15 m/s). In this room nothing of one body's hurts another: a round
-- ends at a body and takes nothing (Arms:fly).
function Arms:burst(t, hit)
	local model = hit.Instance:FindFirstAncestorOfClass("Model")
	local met = self.meet and self.meet(hit.Instance, { by = t.by })
	if not met and model and model:FindFirstChildOfClass("Humanoid") and self.fell then self.fell(model, hit.Instance, hit.Position, t.v.Unit, t.by) end
	self.shot:FireAllClients("blast", t.at)
	t.item:Destroy()
end

-- fresh: the trigger was pulled for this, not held from the round before. sighted: the eye's line met something.
-- stamp: when the trigger was pulled, by the room's clock as that screen reads it (shared/Notes.luau).
function Arms:fire(player, to, muzzle, fresh, sighted, stamp)
	local body = player.Character
	local held, head = body and body:FindFirstChild(Arms.NAME), body and body:FindFirstChild("Head")
	if not held or not head or typeof(to) ~= "Vector3" or to ~= to then return end
	local now, last = os.clock(), self.last[player]
	-- A magazine of rounds, and no more: an empty gun is thrown by the next pull, and not by a trigger still held
	-- from its last round (rax/match.mjs:1797-1801). Only rax's sidearms reload (match.mjs:1919).
	local rounds = self.rounds[player] or Feel.CLIP
	if rounds <= 0 then
		if fresh == true then self:throw(player, to, sighted) end
		return
	end
	-- 🔒 With the safety on nothing is fired, and its holder's screen is told of the click (rax/match.mjs:1803, 1133).
	if self:safe() then
		self.shared:SetAttribute("Safe", true)
		if now - (self.clicked[player] or -10) >= Feel.SAFE_EVERY then
			self.clicked[player] = now
			self.shot:FireClient(player, "safety")
		end
		return
	end
	-- 🎼 Rounds are spaced by when they were fired, not by when word of them came: a held trigger's rounds are
	-- even on its own screen and come unevenly, and one that came early was refused, a hole in the run for all.
	-- A stamp is believed for a tenth of a second back at the most, and a fiftieth of the wait is let go, for
	-- a screen's reading of the room's clock runs a little off its own (Workspace:GetServerTimeNow, to 0.6%).
	local Notes = require(self.shared.Notes)
	local room = workspace:GetServerTimeNow()
	local fired = now - Notes.age(stamp, room)
	if last and fired - last < Feel.EVERY * 0.98 then return end
	self.last[player] = fired
	rounds -= 1
	self.rounds[player] = rounds
	player:SetAttribute("Rounds", rounds)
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
	-- (And with its stamp, for the others to hear the report in its place in time: client/Gun.luau.)
	self.shot:FireAllClients("shot", from, player, run.n, way.Unit, id, Notes.stamp(stamp, room) or room)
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
	-- 🤾 Thrown guns (rax/match.mjs:2618-2647): falling at 22 m/s², turning 9 radians a second (view.mjs:7721), and
	-- broken on the first thing met that is not their thrower. One fallen out of the world is gone without a blast.
	for i = #self.thrown, 1, -1 do
		local t = self.thrown[i]
		t.v -= Vector3.new(0, Feel.THROW_FALL * dt, 0)
		local params = RaycastParams.new()
		params.IgnoreWater = true
		params.FilterDescendantsInstances = if t.by then { t.item, t.by } else { t.item }
		local hit = workspace:Raycast(t.at, t.v * dt, params)
		if hit then
			t.at = hit.Position
			table.remove(self.thrown, i)
			self:burst(t, hit)
		elseif t.at.Y < -333 or t.at.Magnitude > 4000 then
			table.remove(self.thrown, i)
			t.item:Destroy()
		else
			t.at += t.v * dt
			t.handle.CFrame = CFrame.new(t.at) * CFrame.Angles(0, t.yaw + (now - t.born) * Feel.THROW_SPIN, 0)
		end
	end
end

return Arms
