-- ⚽ Raxball (rax/bowl-soccer.mjs createBowlSoccer, ball.mjs; match.mjs:1365 pressStone 'soccer'): the stone in
-- the west bank is hatch and goal. Pressed by a body in the court, it counts three seconds, throws one ball out,
-- and whoever last kicked it when it goes back into the stone has a goal. Everybody in the court at the press
-- plays, each for themselves; one body alone can serve. The rules and the ball's flight are shared/Raxball.luau,
-- rax's own numbers and held to rax's own answers (raxball.mjs, tests/raxball.luau); this runs them on the room's
-- clock and says what every screen needs. The room owns the ball: a screen only draws it (client/Raxball.luau).
--
-- Nothing is built for the game until its stone is pressed but the stone's own lid, and what a serve builds
-- (the dark mouth behind the lid, and its lit rim) is destroyed when the serve ends. The ball and the glass are
-- each screen's own to draw, from plain parts.
--
-- What every screen reads is on workspace.Bowl, beside Scheme and SchemeAt:
--   RaxballPhase     "countdown", "pop", "play", "drop", "close", "scored"; nil between serves
--   RaxballAt        the room's clock at the press · RaxballEnded, at the goal
--   RaxballPlayers   "user,user…": who was in the court at the press · RaxballLast, who kicked it last (a UserId)
--   RaxballWinner    whose goal it was (a UserId; none: the ball went home untouched)
--   RaxballScores    "user:goals;…": kept from serve to serve, for as long as the room is up
-- the remote "RaxballCue" says each cue to every screen: "open", "pop", "kick", "net", "goal", where the ball is
-- (studs), how fast (rax's m/s), and the scorer; and the unreliable "RaxballAt" is the ball itself, every fourth
-- tick (ball.mjs:62 FLIGHT_TICKS) and at every kick: phase, x, y, z, vx, vy, vz (rax's metres and axes), the
-- seconds into the wave, and the room's clock. One lost is lost: the next is 67 ms behind it.
--
-- A body the room sees is a little behind where its own screen has it, so a kick lands a moment after the foot
-- is seen to reach the ball. rax's own room rewinds nobody for a kick either (ball.mjs:193).
--
-- Not here: head bops and their count on the board (this room has no bops); the paintings from the AC Mime
-- board printed on the ball, and their credit (bowl-soccer.mjs:43 ballGallery); the announcer's sung calls and
-- the names it sings (ball-calls.mjs, raxball-voice.mjs: takes kept on rax's own server); a pass let coast through
-- a stall (ball.mjs:135 clearPass); the mat put away for the serve (match.mjs:1205 lockBowlMat); fresh cans
-- every wave while a ball is out (match.mjs:684); a serve carried to another server (checkpoint, restore, flight).
local Players, Tweens = game:GetService("Players"), game:GetService("TweenService")
local Shared = game.ReplicatedStorage:WaitForChild("Rax")
local Rules, Places, Tide = require(Shared.Raxball), require(Shared.Places), require(Shared.Tide)
local Raxball = {}
Raxball.__index = Raxball

local M, S = 1 / 0.3, Rules.stone
local PHASES = { ready = 0, countdown = 1, pop = 2, play = 3, drop = 4, close = 5, scored = 6 }
local function ink(c) return Color3.fromRGB(c // 65536, c // 256 % 256, c % 256) end
-- rax's place as this room's, in studs.
local function studs(x, y, z) return Vector3.new(x, y, -z) * M end

-- The stone's face: its outline's middle and mean reach on the wall (bowl-soccer.mjs:12 wallStone), and the
-- way out of it into the court.
local FACE = {}
do
	local u, v, count = 0, 0, #S.corners // 2
	for i = 0, count - 1 do
		u += S.corners[2 * i + 1] / count
		v += S.corners[2 * i + 2] / count
	end
	local reach, low, high = 0, math.huge, -math.huge
	for i = 0, count - 1 do
		reach += math.sqrt((S.corners[2 * i + 1] - u) ^ 2 + (S.corners[2 * i + 2] - v) ^ 2) / count
		low, high = math.min(low, S.corners[2 * i + 2]), math.max(high, S.corners[2 * i + 2])
	end
	FACE.at = studs(Rules.wall(u, 0, v))
	FACE.out = Vector3.new(S.s, S.c, 0) -- (rax's (s, c, 0): it has no z to turn)
	FACE.along = Vector3.new(0, 0, -1) -- (rax's +z along the bank: stone-plug.mjs:102 slidingLid, for a stone due west)
	FACE.radius, FACE.width = reach, high - low + 0.05
end
local function disc(name, radius, back, color, material)
	local part = Instance.new("Part")
	part.Name, part.Shape, part.Size = name, Enum.PartType.Cylinder, Vector3.new(0.08, 2 * radius, 2 * radius) * M
	part.Color, part.Material = color, material or Enum.Material.SmoothPlastic
	part.Anchored, part.CanCollide, part.CanQuery, part.CanTouch, part.CastShadow = true, false, false, false, false
	part.CFrame = CFrame.fromMatrix(FACE.at - FACE.out * back * M, FACE.out, FACE.out:Cross(FACE.along).Unit)
	return part
end

function Raxball.new(shared, bowl)
	local event, at = Instance.new("RemoteEvent"), Instance.new("UnreliableRemoteEvent")
	event.Name, event.Parent = "RaxballCue", shared -- (not "Raxball": the rule's own module has that name in this folder, and a screen asking for one could be handed the other)
	at.Name, at.Parent = "RaxballAt", shared
	local self = setmetatable({ bowl = bowl, event = event, at = at, game = Rules.new(), on = false }, Raxball)
	-- The stone's lid: the one thing of the game that is always here. It is the goal's whole stone (soccer-panels.mjs:145).
	self.lid = disc("RaxballStone", FACE.radius, 0, ink(Places.inks.ready))
	self.shut = self.lid.CFrame
	self.lid.Parent = bowl
	Players.PlayerRemoving:Connect(function(player)
		self.game:leave(player)
		self.game.goals[player] = nil
	end)
	return self
end

-- Everybody here as the rules want them: rax's metres, rax's axes, the soles' height. The room's camera is no
-- body at all, and a shopper or a body that is down is here but not alive.
function Raxball:bodies()
	local out = {}
	for _, player in Players:GetPlayers() do
		if not player:GetAttribute("Camera") then
			local body = player.Character
			local root, human = body and body:FindFirstChild("HumanoidRootPart"), body and body:FindFirstChildOfClass("Humanoid")
			if root and human then
				local feet, v = (root.Position - Vector3.new(0, human.HipHeight + root.Size.Y / 2, 0)) * 0.3, root.AssemblyLinearVelocity * 0.3
				table.insert(out, { id = player, x = feet.X, feet = feet.Y, z = -feet.Z, vx = v.X, vz = -v.Z, alive = human.Health > 0 and not player:GetAttribute("Shop"), root = root, human = human })
			else
				table.insert(out, { id = player, x = 0, feet = -1000, z = 0, vx = 0, vz = 0, alive = false })
			end
		end
	end
	return out
end

-- Whether a body may press the stone (bowl-soccer.mjs:36 atServe): in the court, within 3.2 m, feet near the marble.
function Raxball:press(player)
	if player:GetAttribute("Camera") or player:GetAttribute("Shop") then return false end
	for _, p in self:bodies() do
		if p.id == player then return p.alive and Rules.serves(p.x, p.feet, p.z) end
	end
	return false
end

-- A stone that cannot be pressed is rax's plain grey (soccer-panels.mjs:163; stone-plug.mjs:82).
function Raxball:enable(can)
	self.lid.Color = ink(if can then Places.inks.ready else Places.inks.plain)
end

function Raxball:say()
	local serve, bowl = self.game, self.bowl
	local function set(name, value)
		if bowl:GetAttribute(name) ~= value then bowl:SetAttribute(name, value) end
	end
	local players, scores = {}, {}
	for player in serve.players do table.insert(players, tostring(player.UserId)) end
	for player, goals in serve.goals do table.insert(scores, `{player.UserId}:{goals}`) end
	table.sort(players)
	table.sort(scores)
	set("RaxballPhase", if serve.phase == "ready" then nil else serve.phase)
	set("RaxballPlayers", table.concat(players, ","))
	set("RaxballScores", table.concat(scores, ";"))
	set("RaxballLast", if serve.lastTouch then serve.lastTouch.UserId else nil)
	set("RaxballWinner", if serve.winner then serve.winner.UserId else nil)
end

-- The lid draws back into the stone and slides along the bank (stone-plug.mjs:101 slidingLid), and comes back.
function Raxball:slide(open, seconds)
	local to = if open then self.shut + (-FACE.out * 0.98 + FACE.along * FACE.width) * M else self.shut
	if self.tween then self.tween:Cancel() end
	self.tween = Tweens:Create(self.lid, TweenInfo.new(seconds, Enum.EasingStyle.Sine, Enum.EasingDirection.InOut), { CFrame = to })
	self.tween:Play()
end

function Raxball:start(now)
	local serve = self.game
	if not serve:open(self:bodies()) then return false end
	self.on, self.sent = true, 0
	local bowl = self.bowl
	bowl:SetAttribute("RaxballAt", now)
	bowl:SetAttribute("RaxballEnded", nil)
	-- The mouth behind the lid and its warm rim (soccer-panels.mjs:157 trim), for this serve only.
	local built, why = pcall(function()
		local mouth = disc("RaxballMouth", FACE.radius * 0.93, 0.2, Color3.fromHex("23193e"))
		local rim = disc("RaxballRim", FACE.radius * 0.99, 0.22, Color3.fromHex("ffad16"), Enum.Material.Neon)
		rim.Parent = mouth
		mouth.Parent = bowl
		self.mouth = mouth
	end)
	if not built then warn(why) end
	self:say()
	return true
end

-- The serve is over or called off: what it built is destroyed, and the lid is shut.
function Raxball:stop()
	if self.mouth then
		self.mouth:Destroy()
		self.mouth = nil
	end
	if self.tween then
		self.tween:Cancel()
		self.tween = nil
	end
	self.lid.CFrame = self.shut
	if not self.on then return end
	self.on = false
	if self.game.phase ~= "ready" then self.game:reset() end
	self.bowl:SetAttribute("RaxballAt", nil)
	self.bowl:SetAttribute("RaxballEnded", nil)
	self:say()
end

-- One tick of the room's clock. → true when the serve is over
function Raxball:tick()
	local serve, bodies = self.game, self:bodies()
	if not self.on then return true end
	local _, age = Tide.now()
	local before = serve.phase
	serve:step(bodies, age)
	local cue, b, now = serve.cue, serve.ball, workspace:GetServerTimeNow()
	if cue then
		local winner = if (cue == "net" or cue == "goal") and serve.winner then serve.winner.UserId else nil
		self.event:FireAllClients(cue, studs(b.x, b.y, b.z), math.sqrt(b.vx * b.vx + b.vy * b.vy + b.vz * b.vz), winner)
		if cue == "open" then self:slide(true, Rules.times.lid)
		elseif cue == "net" then
			self.bowl:SetAttribute("RaxballEnded", now)
			task.delay(Rules.times.drop, function()
				if self.on and self.game.phase ~= "ready" then self:slide(false, Rules.times.close) end
			end)
		end
		if self.note and cue ~= "kick" then self.note(`raxball {cue} {winner or ""}`) end
	end
	if serve.phase ~= before or cue then self:say() end
	-- The ball, to every screen: every fourth tick while it is out, and at once when it is kicked.
	local out = serve.phase == "pop" or serve.phase == "play" or serve.phase == "drop"
	if out and (cue == "kick" or serve.tick - self.sent >= Rules.every) then
		self.sent = serve.tick
		self.at:FireAllClients(PHASES[serve.phase], b.x, b.y, b.z, b.vx, b.vy, b.vz, age, now)
	end
	-- A body that is not playing and is inside the glass is put on the walk, facing the court (world.mjs:951 seatRaxball).
	if serve.phase ~= "ready" and serve.tick % 10 == 0 then
		for n, p in bodies do
			if p.alive and p.root and not serve.players[p.id] then
				local x, z = Rules.outside(p.x, p.feet, p.z, n)
				if x then
					local at = studs(x, Places.walk.y, z) + Vector3.new(0, p.human.HipHeight + p.root.Size.Y / 2, 0)
					p.root.AssemblyLinearVelocity = Vector3.zero
					p.root.CFrame = CFrame.lookAt(at, Vector3.new(0, at.Y, 0))
				end
			end
		end
	end
	return serve.phase == "ready"
end

return Raxball
