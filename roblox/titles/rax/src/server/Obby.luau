-- 🦋 The obby (rax/obby.mjs, match.mjs pressObby): Butterfly Cosplayer's climb. Its stone is in the bank half
-- a radian to the right of north. Pressed, twenty pads come up in a spiral over the court, 1.36 m a step, and
-- the pool's floor grows teeth. A landing on a pad sings its note of the hook and draws its stroke of the
-- butterfly; the first landing on the last pad wins. With nobody on a pad for 30 s the course folds.
--
-- The room keeps the rules: the press, who is on which pad, the score, the summit, the teeth and the end.
-- The pads themselves are each screen's own to draw and to stand on (client/Obby.luau), at places both work
-- out from the clock (shared/ObbyRun.luau), so a screen tells the room where its own feet came down, and the
-- room takes its word only for a pad that is up and that the body is seen to be at.
--
-- What every screen reads is on workspace.Bowl, beside Scheme and SchemeAt:
--   ObbyHold     a foot is on a pad: the course stays up
--   ObbyUntil    the tick the run ends at, as of the last foot off
--   ObbySummit   the tick of the winning landing · ObbyWinner, whose it was (a UserId)
--   ObbyVisited  the pads ever landed on, a bit each
--   ObbySteps    "user:pad:tick:strength;…": who is on which pad, since when (no tick: in the air, off that pad)
--   ObbyScores   "user:bits;…": the pads each climber has landed on
-- and the remote "Obby" says each landing to every screen: "hit", whose, the pad, how firmly, how hard.
--
-- Not here: a pad's spring and tilt (obby-spring.mjs), hanging from a pad's rim (obby-grip.mjs), the wings
-- that come out of the stone after a win (match.mjs:1640 popWings), and Sad Campfire, the other climb.
local Shared = game.ReplicatedStorage:WaitForChild("Rax")
local Stones, Course, Rules = require(Shared.Stones), require(Shared.ObbyCourse), require(Shared.ObbyRun)
local Obby = {}
Obby.__index = Obby

local M, HZ, COUNT = 1 / 0.3, Rules.HZ, Rules.COUNT
local REACH, FACING, NEAR = 3.2, 0.34, 1 -- (bank-stone.mjs:21 atButton, :39 facesStone)

-- A body's feet, in rax's metres and rax's places, or nil.
local function feet(player)
	local body = player.Character
	local root, human = body and body:FindFirstChild("HumanoidRootPart"), body and body:FindFirstChildOfClass("Humanoid")
	if not root or not human or human.Health <= 0 or player:GetAttribute("Shop") then return nil end
	local at = (root.Position - Vector3.new(0, human.HipHeight + root.Size.Y / 2, 0)) * 0.3
	return Vector3.new(at.X, at.Y, -at.Z), root, human
end

function Obby.new(shared, bowl)
	local event = Instance.new("RemoteEvent")
	event.Name, event.Parent = "Obby", shared
	local self = setmetatable({ bowl = bowl, event = event, fell = setmetatable({}, { __mode = "k" }) }, Obby)

	-- The stone: a plug in the bank, as the Red Head's is (server/Scheme.luau). Its carving is each screen's to draw.
	local b = Course.button
	local r = math.sqrt(b.x * b.x + b.z * b.z)
	local rise = (Stones.height(r + 0.01) - Stones.height(r - 0.01)) / 0.02
	local out = Vector3.new(b.x, 0, -b.z).Unit
	local normal = (Vector3.yAxis - out * rise).Unit
	local plug = Instance.new("Part")
	plug.Name, plug.Shape, plug.Size = "ObbyStone", Enum.PartType.Cylinder, Vector3.new(0.08, 2 * b.radius, 2 * b.radius) * M
	plug.Color, plug.Material = Color3.fromHex("90b0a9"), Enum.Material.SmoothPlastic -- (stone-plug.mjs:82: a stone that can be pressed)
	plug.Anchored, plug.CanCollide = true, false
	plug.CFrame = CFrame.fromMatrix(Vector3.new(b.x, Stones.height(r), -b.z) * M, normal, normal:Cross(out).Unit)
	plug.Parent = bowl

	event.OnServerEvent:Connect(function(player, what, n, x, z, impact)
		if what == "land" then self:land(player, n, x, z, impact)
		elseif what == "off" then self:off(player, n == true) end
	end)
	return self
end

-- Whether a body is at the stone and looks its way (bank-stone.mjs:21 atButton, :39 facesStone).
function Obby:at(player)
	local at, root = feet(player)
	if not at then return false end
	local b = Course.button
	local dx, dz = b.x - at.X, b.z - at.Z
	local far = math.sqrt(dx * dx + dz * dz)
	if far >= REACH or math.abs(at.Y - Stones.height(math.min(math.sqrt(at.X * at.X + at.Z * at.Z), 14))) >= NEAR then return false end
	if far < 0.6 then return true end
	local look = root.CFrame.LookVector
	local lx, lz = look.X, -look.Z
	return dx * lx + dz * lz > FACING * far * math.sqrt(lx * lx + lz * lz)
end

function Obby:start(now)
	local bowl = self.bowl
	self.run = { start = now, delay = Rules.delay(now), till = Rules.LIFETIME, steps = {}, scores = {}, visited = 0, hold = false }
	bowl:SetAttribute("ObbyHold", false)
	bowl:SetAttribute("ObbyUntil", Rules.LIFETIME)
	bowl:SetAttribute("ObbySummit", nil)
	bowl:SetAttribute("ObbyWinner", nil)
	bowl:SetAttribute("ObbyVisited", 0)
	bowl:SetAttribute("ObbySteps", "")
	bowl:SetAttribute("ObbyScores", "")
end

function Obby:stop()
	self.run = nil
end

-- Who is on what, said again when it has changed.
function Obby:publish()
	local run, steps, scores = self.run, {}, {}
	for player, step in run.steps do
		table.insert(steps, `{player.UserId}:{step.n}:{if step.air then "" else string.format("%.2f", step.landed)}:{step.strength}`)
	end
	for player, bits in run.scores do table.insert(scores, `{player.UserId}:{bits}`) end
	table.sort(steps)
	table.sort(scores)
	local bowl = self.bowl
	local said, kept = table.concat(steps, ";"), table.concat(scores, ";")
	if bowl:GetAttribute("ObbySteps") ~= said then bowl:SetAttribute("ObbySteps", said) end
	if bowl:GetAttribute("ObbyScores") ~= kept then bowl:SetAttribute("ObbyScores", kept) end
	if bowl:GetAttribute("ObbyVisited") ~= run.visited then bowl:SetAttribute("ObbyVisited", run.visited) end
end

-- Whether a body is seen at pad `n`: over it or near, and about its height.
local function near(at, n, tick)
	local x, y, z = Rules.pose(n, tick, Rules.water())
	local stone = Course.stones[n]
	return math.sqrt((at.X - x) ^ 2 + (at.Z - z) ^ 2) <= stone.radius + 2 and math.abs(at.Y - y) <= 2.5
end

-- A screen says its own feet came down on pad `n`, at `x`, `z` from its middle, having fallen at `impact`
-- (obby.mjs:338 contact). Only the room can award the summit.
function Obby:land(player, n, x, z, impact)
	local run = self.run
	if not run or typeof(n) ~= "number" or typeof(x) ~= "number" or typeof(z) ~= "number" or typeof(impact) ~= "number" then return end
	if n ~= n or x ~= x or z ~= z or impact ~= impact or n % 1 ~= 0 then return end
	local tick = (workspace:GetServerTimeNow() - run.start) * HZ
	if n < 1 or n > Rules.settled(tick, run.till, run.delay) then return end
	local at = feet(player)
	if not at or not near(at, n, tick) then return end
	local prior = run.steps[player]
	if prior and prior.n == n and not prior.air then return end
	local stone = Course.stones[n]
	local far = math.sqrt(x * x + z * z)
	if far > stone.radius then x, z = x / far * stone.radius, z / far * stone.radius end
	if n == COUNT and not run.summitAt then
		run.summitAt, run.winner = tick, player
		run.till, run.hold = tick + Rules.CELEBRATION + Rules.FOLD, false
		self.bowl:SetAttribute("ObbyHold", false)
		self.bowl:SetAttribute("ObbyUntil", run.till)
		self.bowl:SetAttribute("ObbyWinner", player.UserId)
		self.bowl:SetAttribute("ObbySummit", tick)
		if self.note then self.note("summit " .. player.Name) end
	end
	local strength = Rules.strength(n, x, z)
	run.steps[player] = { n = n, landed = tick, strength = strength }
	local bit = bit32.lshift(1, n - 1)
	run.visited = bit32.bor(run.visited, bit)
	run.scores[player] = bit32.bor(run.scores[player] or 0, bit)
	self.event:FireAllClients("hit", player, n, strength, math.clamp(math.round(impact * 100) / 100, 0, 1))
	self:publish()
end

-- A screen says its feet have left their pad: into the air, which keeps its place in the climb, or on to
-- other ground, which ends it (obby.mjs:341-351).
function Obby:off(player, air)
	local run = self.run
	local prior = run and run.steps[player]
	if not prior then return end
	if air then
		prior.air, prior.landed = true, nil
	else
		-- (Its word that it is down may come before it is seen to be: the teeth are tried here too.)
		local at = feet(player)
		if at then self:bite(player, at, (workspace:GetServerTimeNow() - run.start) * HZ, Rules.water()) end
		run.steps[player] = nil
	end
	self:publish()
end

-- 🦷 Only a fall from the course arms the teeth (obby.mjs:263 spikeHit): a climber's feet within 0.75 m of
-- the court and inside it, with the teeth fully up, and a tooth within reach. → whether it was the end of them
function Obby:bite(player, at, tick, water)
	local run = self.run
	if run.summitAt or Rules.teeth(tick, run.till, run.delay, nil, water) < 1 then return false end
	if at.Y > 0.75 or math.sqrt(at.X * at.X + at.Z * at.Z) > Rules.COURT then return false end
	local spikes, span = Course.spikes, Rules.BODY + Rules.TOOTH
	for j = 1, #spikes, 3 do
		local x, z, h = spikes[j], spikes[j + 1], spikes[j + 2]
		if at.Y <= h and math.abs(x - at.X) <= span and math.abs(z - at.Z) <= span then
			local reach = Rules.BODY + Rules.TOOTH * (1 - math.clamp(at.Y / h, 0, 1))
			if (x - at.X) ^ 2 + (z - at.Z) ^ 2 <= reach * reach then
				local body = player.Character
				local human = body and body:FindFirstChildOfClass("Humanoid")
				if human then human.Health = 0 end
				run.steps[player] = nil
				return true
			end
		end
	end
	return false
end

-- One step of the run. → true when it is over
function Obby:tick()
	local run = self.run
	if not run then return true end
	local now = workspace:GetServerTimeNow()
	local tick = (now - run.start) * HZ
	local water = Rules.water()
	local occupied, changed = false, false
	for player, step in run.steps do
		local at = player.Parent and feet(player)
		if not at or (not step.air and not near(at, step.n, tick)) then
			run.steps[player] = nil
			changed = true
		elseif not step.air then
			occupied = true
		end
	end
	if changed then self:publish() end

	-- 🦷 A climber off its pad and coming down meets the teeth.
	for player, step in run.steps do
		local at = feet(player)
		local was = self.fell[player]
		if at and was ~= at then self.fell[player] = at end
		if at and was and step.air and at.Y < was.Y and self:bite(player, at, tick, water) then self:publish() end
	end

	-- A foot on a pad keeps the course up, until someone has won (obby.mjs:415).
	if occupied and not run.summitAt then run.till = tick + Rules.LIFETIME end
	local hold = occupied and not run.summitAt
	if hold ~= run.hold then
		run.hold = hold
		self.bowl:SetAttribute("ObbyUntil", run.till)
		self.bowl:SetAttribute("ObbyHold", hold)
	end
	return tick >= run.till
end

return Obby
