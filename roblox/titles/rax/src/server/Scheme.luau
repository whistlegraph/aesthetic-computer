-- Schemes: the things to play here, as rax has them (rax/schemes.mjs, match.mjs setStageScheme). The
-- room is in one at a time, "practice" unless a game is on. A game starts from its stone on the bank,
-- and goes back to practice when it is won, lost, or nobody is left.
--
--   flying-heads   rax's Flying Heads (match.mjs #pressHeads, the head step; heads-round.mjs): the
--                  Red Head stone at bearing π/4 (shared/Places.luau, rax's own place for it) spins three reels, and the three heads they name
--                  come from the sky, 0.9 s apart, 3 s after the press. A head makes for the nearest
--                  eye by its kind's law (enemies.mjs), and bites: it stops, warns, and a moment
--                  later the body is dead. One round ends a red head, a gnat or a kite and flies on;
--                  a bell or an anvil takes three. All gone is a win; nobody alive is a loss.
--   obby           rax's obby (match.mjs:1628 pressObby; obby.mjs): the butterfly's stone, half a radian
--                  to the right of north, raises a spiral of twenty pads to climb. It is in server/Obby.luau,
--                  and ends at a summit, or with nobody on a pad for 30 s. In rax it is not a stage scheme
--                  but a game of the bowl that no other stone starts over (match.mjs:1324 bowlScheme).
--   soccer         rax's Raxball (match.mjs:1365 pressStone; bowl-soccer.mjs): the stone in the west bank throws
--                  one ball out, and whoever kicks it back into the stone has a goal. It is in server/Raxball.luau,
--                  and ends with a goal, or left alone for a minute. A game of the bowl too, as the obby is.
--   rocket         rax's Rocket Fight (raxette.mjs:127 Duel; match.mjs:1357 pressStone): the stone in the southwest
--                  bank lends a Rox, to one body to practise with or to two to fight with until one falls. It is
--                  in server/Rox.luau; the room is in it for as long as a launcher is out (match.mjs:1329 bowlScheme).
--
-- What every screen reads is on workspace.Bowl: Scheme, SchemeAt (the server's clock at the press),
-- Reels ("head,gnat,kite"), Left, Result ("won" or "lost", for 3 s). Lengths here are rax's metres.
--
-- 🪨 Every other stone rax has on the bank is laid too, where rax has it, grey and dead, as rax draws a stone
-- that cannot be pressed (stone-plug.mjs:82): the saber duel, Freaky Flower, Sad Campfire,
-- the Jungle door, the drawing stone and the three doors to the zombie fields. Nothing answers a press at one.
--
-- Not here: the jaw that works and the eyes that flicker, the rainbow trail and the arrival ring, a
-- head's hum, going round a wall (there are none on the bowl), the court's lights, the arrows, and
-- the trampoline put away for the round. A head is kept over the bowl's marble, which rax leaves it
-- to fly through.
local Players, Run = game:GetService("Players"), game:GetService("RunService")
local Stones = require(game.ReplicatedStorage:WaitForChild("Rax").Stones)
local Places, Bank = require(game.ReplicatedStorage.Rax.Places), require(game.ReplicatedStorage.Rax.Bank) -- (rax's own places: places.mjs)
local Scheme = {}
Scheme.__index = Scheme

local M, HZ, LEAD, HALF = 1 / 0.3, 60, Places.lead, 14
local HEAD = { r = 0.42, speed = 3.2, fastest = 7, gap = 0.9, hp = 3, knock = 4, spring = 0.6 }
local FACES = { "head", "gnat", "kite", "head", "bell", "anvil" }
local STONE = Bank.stone("flying-heads") -- (rax's metres and rax's axes: its z is this room's -Z)
Scheme.LIST = { practice = "Sampler", ["flying-heads"] = "Flying Heads", obby = "Obby", soccer = "Raxball", rocket = "Rocket Fight" }

-- A kind's drawing: boxes and balls in metres, x right, y up, z ahead, as rax gives them.
local function slab(x0, y0, z0, x1, y1, z1, color, py, turn)
	local at = CFrame.new((x0 + x1) / 2, (y0 + y1) / 2, -(z0 + z1) / 2)
	if py then at = CFrame.new(0, py, 0) * CFrame.Angles(0, 0, turn) * at end
	return { at = at, size = Vector3.new(x1 - x0, y1 - y0, z1 - z0), color = color }
end
local function orb(x, y, z, r, color) return { at = CFrame.new(x, y, -z), size = Vector3.new(r, r, r) * 2, color = color, ball = true } end
local function box(x, y, z, w, h, d, color, neon) return { at = CFrame.new(x, y, -z), size = Vector3.new(w, h, d), color = color, neon = neon } end

-- The red head (rax/view.mjs enemyHeads, jaw open, drawn 2.4 times its model).
local red = { box(0, 0, 0, 0.3, 0.34, 0.3, "b3202a") }
for _, s in { -1, 1 } do
	table.insert(red, box(s * 0.075, 0.055, 0.152, 0.075, 0.06, 0.01, "fff07a", true))
	table.insert(red, box(s * 0.075, 0.05, 0.158, 0.022, 0.04, 0.004, "10131c"))
	table.insert(red, box(s * 0.105, 0.105, 0.158, 0.05, 0.022, 0.006, "4a0b10"))
	table.insert(red, box(s * 0.05, 0.088, 0.158, 0.05, 0.022, 0.006, "4a0b10"))
	table.insert(red, box(s * 0.16, 0.19, 0, 0.05, 0.07, 0.05, "7d141c"))
end
table.insert(red, box(0, -0.12, 0.152, 0.23, 0.13, 0.01, "10131c"))
table.insert(red, box(0, -0.12, 0.156, 0.15, 0.065, 0.004, "fff07a", true))
for _, x in { -0.085, -0.03, 0.03, 0.085 } do
	table.insert(red, box(x, -0.071, 0.16, 0.034, 0.032, 0.004, "f2f2f2"))
	table.insert(red, box(x + 0.027, -0.171, 0.16, 0.03, 0.028, 0.004, "e0e0e0"))
end

-- The kinds (rax/enemies.mjs): size, pace, law, rounds, and the body.
local KINDS = {
	head = { r = 0.42, pace = 1, move = "seek", hp = 1, scale = 2.4, body = red },
	gnat = { r = 0.3, pace = 1.35, move = "weave", hp = 1, body = {
		orb(0, 0, 0, 0.2, "d6dc5a"), slab(-0.44, 0.04, -0.1, -0.12, 0.08, 0.12, "f0faff"), slab(0.12, 0.04, -0.1, 0.44, 0.08, 0.12, "f0faff"),
		orb(-0.08, 0.05, 0.17, 0.05, "282c1e"), orb(0.08, 0.05, 0.17, 0.05, "282c1e"), slab(-0.02, -0.1, 0.16, 0.02, -0.04, 0.3, "c83c28"),
	} },
	kite = { r = 0.42, pace = 1, move = "swoop", hp = 1, up = 0.42, body = {
		slab(-0.08, 0.28, -0.35, 0.08, 0.42, 0.28, "283165"),
		slab(0.04, -0.01, -0.14, 0.67, 0.14, 0.16, "f04498", 0.3, 0.24), slab(0.19, -0.04, -0.35, 0.44, 0.14, -0.13, "f04498", 0.3, 0.24),
		slab(-0.67, -0.01, -0.14, -0.04, 0.14, 0.16, "f04498", 0.3, -0.24), slab(-0.44, -0.04, -0.35, -0.19, 0.14, -0.13, "f04498", 0.3, -0.24),
		slab(-0.16, -0.16, 0.16, 0.16, 0.16, 0.34, "ffde5e", 0.31, 0.785), slab(-0.075, 0.30, 0.33, 0.075, 0.35, 0.36, "283165"),
	} },
	anvil = { r = 0.6, pace = 0.75, move = "drift", hp = 3, body = {
		slab(-0.55, -0.1, -0.45, 0.55, 0.5, 0.45, "464c5c"), slab(-0.6, 0.5, -0.5, 0.6, 0.62, 0.5, "60687c"), slab(-0.5, -0.55, -0.35, 0.5, -0.2, 0.5, "323642"),
		orb(-0.25, 0.22, 0.46, 0.1, "ff6028"), orb(0.25, 0.22, 0.46, 0.1, "ff6028"),
		slab(-0.4, -0.2, 0.44, -0.25, -0.08, 0.5, "e6e6dc"), slab(-0.1, -0.2, 0.44, 0.1, -0.08, 0.5, "e6e6dc"), slab(0.25, -0.2, 0.44, 0.4, -0.08, 0.5, "e6e6dc"),
	} },
	bell = { r = 0.6, pace = 0.85, move = "pulse", hp = 3, up = 0.42, body = {
		slab(-0.23, 0.64, -0.23, 0.23, 0.81, 0.23, "6f472f"), slab(-0.36, 0.40, -0.30, 0.36, 0.65, 0.30, "e29938"), slab(-0.5, 0.32, -0.36, 0.5, 0.42, 0.36, "ffc348"),
		slab(-0.48, 0.1, -0.29, -0.40, 0.34, 0.29, "2f233f"), slab(0.40, 0.1, -0.29, 0.48, 0.34, 0.29, "2f233f"), orb(0, 0.15, 0.16, 0.12, "5ae2da"),
	} },
}

-- A kind built round `root`, which carries it.
local function draw(kind, root, into, scale)
	local rec = KINDS[kind]
	scale = (scale or rec.scale or 1) * M
	for _, shape in rec.body do
		local p = Instance.new("Part")
		p.Size, p.Color = shape.size * scale, Color3.fromHex(shape.color)
		p.Material = if shape.neon then Enum.Material.Neon else Enum.Material.SmoothPlastic
		if shape.ball then p.Shape = Enum.PartType.Ball end
		p.TopSurface, p.BottomSurface = Enum.SurfaceType.Smooth, Enum.SurfaceType.Smooth
		p.CanCollide, p.CanQuery, p.CanTouch, p.Massless = false, false, false, true
		local at = shape.at
		p.CFrame = root.CFrame * (at.Rotation + (at.Position - Vector3.new(0, rec.up or 0, 0)) * scale)
		local weld = Instance.new("WeldConstraint")
		weld.Part0, weld.Part1, weld.Parent = root, p, p
		p.Parent = into
	end
end

local function ground(x, z)
	local r = math.sqrt(x * x + z * z)
	return if r < 16 then Stones.height(math.min(r, 14)) else -100
end

function Scheme.new(shared, arms)
	local bowl = workspace:WaitForChild("Bowl")
	local folder, event = Instance.new("Folder"), Instance.new("RemoteEvent")
	folder.Name, folder.Parent = "Heads", workspace
	event.Name, event.Parent = "Heads", shared
	local self = setmetatable({ id = "practice", bowl = bowl, folder = folder, event = event, arms = arms, heads = {}, ticks = 0, owing = 0 }, Scheme)
	bowl:SetAttribute("Scheme", "practice")
	self.obby = require(script.Parent.Obby).new(shared, bowl) -- (🦋 its stone, and its run when it is on)
	self.raxball = require(script.Parent.Raxball).new(shared, bowl) -- (⚽ its stone, and its serve when one is on)
	self.rox = require(script.Parent.Rox).new(shared, bowl, arms) -- (🚀 its stone, its launchers and its rockets)

	-- A stone's plug in the bank, where rax has the stone (bank-stone.mjs:9 bankButton), lying on the bank's slope.
	-- → the plug, its middle, the bank's normal there, and the way out from the bowl's middle
	local function lay(stone, name, color)
		local r = math.sqrt(stone.x * stone.x + stone.z * stone.z)
		local rise = (Stones.height(r + 0.01) - Stones.height(r - 0.01)) / 0.02
		local out = Vector3.new(stone.x, 0, -stone.z).Unit
		local normal = (Vector3.yAxis - out * rise).Unit
		local top = Vector3.new(stone.x, stone.y, -stone.z) * M
		local plug = Instance.new("Part")
		plug.Name, plug.Shape, plug.Size, plug.Color, plug.Material = name, Enum.PartType.Cylinder, Vector3.new(0.08, 2 * stone.radius, 2 * stone.radius) * M, color, Enum.Material.SmoothPlastic
		plug.Anchored, plug.CanCollide = true, false
		plug.CFrame = CFrame.fromMatrix(top, normal, normal:Cross(out).Unit)
		plug.Parent = bowl
		return plug, top, normal, out
	end
	-- The Red Head stone: a plug in the bank with the head on it, and by it the hatch a gun comes out of.
	local plug, top, normal, out = lay(STONE, "RedHeadStone", Color3.fromHex("e63239"))
	local mark = Instance.new("Part")
	mark.Size, mark.Transparency, mark.Anchored, mark.CanCollide, mark.CanQuery = Vector3.one, 1, true, false, false
	mark.CFrame = CFrame.lookAt(top + normal * 0.25 * M, top + normal * 0.25 * M - out, normal)
	mark.Parent = plug
	draw("head", mark, plug, 1)
	-- (heads-round.mjs:36 hatchPoint, :43 HATCH_HOMES: where the gun comes to rest, at hand height, facing the court.)
	self.hatch = CFrame.new(Vector3.new(STONE.hatch.x, STONE.hatch.y, -STONE.hatch.z) * M) * CFrame.Angles(0, math.atan2(-out.X, -out.Z), 0)
	-- 🪨 The stones of what the room does not run: rax's place, rax's grey for a stone that cannot be pressed, and
	-- nothing to meet, touch or aim at. (The obby's is its own: server/Obby.luau.)
	for _, stone in Places.stones do
		if not stone.on then
			local grey = lay(stone, "GreyStone", Color3.fromRGB(Places.inks.plain // 65536, Places.inks.plain // 256 % 256, Places.inks.plain % 256))
			grey.CanQuery, grey.CanTouch, grey.CastShadow = false, false, false
			grey:SetAttribute("Stone", stone.id)
		end
	end

	arms.press = function(player) return self:press(player) end
	arms.meet = function(part, round) return self:meet(part, round) end
	local owed = 0
	Run.Heartbeat:Connect(function(dt)
		owed = math.min(owed + dt, 0.25)
		while owed >= 1 / HZ do
			owed -= 1 / HZ
			local fine, why = pcall(self.tick, self)
			if not fine then
				warn(why)
				if self.note then self.note("broke " .. tostring(why)) end
				self:set("practice")
			end
		end
	end)
	return self
end

-- X at the stone with empty hands (rax/bank-stone.mjs:19 atButton, :35 facesStone, by shared/Bank.luau: within
-- 3.2 m, the feet within a metre of the marble, and looking its way). → whether the stone took the press
function Scheme:press(player)
	if self.obby:at(player) then
		if self.id == "practice" then self:set("obby") end
		return true
	end
	if self.raxball:press(player) then
		if self.id == "practice" then self:set("soccer") end
		return true
	end
	-- (🚀 The first launcher taken makes the room Rocket Fight's; the second is taken in it.)
	if self.rox:at(player) then
		if self.id == "practice" then self:set("rocket") end
		if self.id == "rocket" then self.rox:take(player) end
		return true
	end
	local body = player.Character
	local root, human = body and body:FindFirstChild("HumanoidRootPart"), body and body:FindFirstChildOfClass("Humanoid")
	if not root or not human or human.Health <= 0 then return false end
	-- (The feet and the look in rax's metres and on rax's axes.)
	local feet, look = (root.Position - Vector3.new(0, human.HipHeight + root.Size.Y / 2, 0)) * 0.3, root.CFrame.LookVector
	if not Bank.at(STONE, feet.X, feet.Y, -feet.Z, look.X, -look.Z) then return false end
	if self.id == "practice" then self:set("flying-heads") end
	return true
end

local function alive()
	local out = {}
	for _, player in Players:GetPlayers() do
		local body = player.Character
		local head, human = body and body:FindFirstChild("Head"), body and body:FindFirstChildOfClass("Humanoid")
		if head and human and human.Health > 0 and not player:GetAttribute("Shop") then table.insert(out, { player = player, body = body, human = human, at = head.Position / M }) end
	end
	return out
end

function Scheme:clear()
	self.folder:ClearAllChildren()
	self.heads, self.queue, self.owing, self.wave = {}, {}, 0, 0
	self.obby:stop()
	self.raxball:stop()
	self.rox:stop()
end

-- The room goes into a scheme. What the last one left is put away first.
function Scheme:set(id, result)
	if not Scheme.LIST[id] or (id == self.id and id ~= "practice") then return false end
	self:clear()
	self.id = id
	local bowl, now = self.bowl, workspace:GetServerTimeNow()
	if id == "flying-heads" then
		local lineup = {}
		for i = 1, 3 do lineup[i] = FACES[math.random(#FACES)] end
		self.start, self.queue, self.owing, self.ticks = now, lineup, 3, 0
		bowl:SetAttribute("Result", nil)
		bowl:SetAttribute("Reels", table.concat(lineup, ","))
		bowl:SetAttribute("Left", 3)
		bowl:SetAttribute("SchemeAt", now)
	elseif id == "obby" then
		self.obby.note = self.note
		self.obby:start(now)
		bowl:SetAttribute("Result", nil)
		bowl:SetAttribute("Reels", nil)
		bowl:SetAttribute("SchemeAt", now)
	elseif id == "soccer" then
		self.raxball.note = self.note
		if not self.raxball:start(now) then id, self.id = "practice", "practice" end
		bowl:SetAttribute("Result", nil)
		bowl:SetAttribute("Reels", nil)
		bowl:SetAttribute("SchemeAt", now)
	elseif id == "rocket" then
		self.rox.note = self.note
		bowl:SetAttribute("Result", nil)
		bowl:SetAttribute("Reels", nil)
		bowl:SetAttribute("SchemeAt", now)
	else
		if result then
			bowl:SetAttribute("Result", result)
			bowl:SetAttribute("ResultAt", now)
			task.delay(3, function()
				if bowl:GetAttribute("ResultAt") == now then bowl:SetAttribute("Result", nil) end
			end)
		end
	end
	self.raxball:enable(id == "practice" or id == "soccer") -- (another game's court: its stone is plain)
	self.rox:enable(id == "practice" or id == "rocket")
	bowl:SetAttribute("Scheme", id)
	if self.note then self.note(id .. " " .. (result or bowl:GetAttribute("Reels") or "")) end
	return true
end

function Scheme:arrive(kind)
	local rec = KINDS[kind]
	local angle, far = math.random() * math.pi * 2, HALF + 6 + math.random() * 4
	local model, root = Instance.new("Model"), Instance.new("Part")
	model.Name = kind
	root.Name, root.Size, root.Transparency = "Hit", Vector3.one * rec.r * 2 * M, 1
	root.Anchored, root.CanCollide, root.CanTouch = true, false, false
	local h = { kind = kind, r = rec.r, pace = rec.pace, move = rec.move, shots = rec.hp, tough = rec.hp > 1, hp = HEAD.hp, x = math.sin(angle) * far, y = 9 + math.random() * 5, z = math.cos(angle) * far, vx = 0, vy = -1.5, vz = 0, model = model, root = root }
	root.CFrame = CFrame.new(Vector3.new(h.x, h.y, h.z) * M)
	root.Parent = model
	draw(kind, root, model)
	model.PrimaryPart, model.Parent = root, self.folder
	table.insert(self.heads, h)
end

function Scheme:pop(h, by)
	if h.burst then return end
	h.burst = true
	self.event:FireAllClients("pop", Vector3.new(h.x, h.y, h.z) * M)
	h.model:Destroy()
	local player = by and Players:GetPlayerFromCharacter(by)
	if player then player:SetAttribute("Kills", (player:GetAttribute("Kills") or 0) + 1) end
end

-- A round has met `part`. → "through" when it ends a head and flies on, "stop" when it stays in one
function Scheme:meet(part, round)
	local model = part.Parent
	if not model or model.Parent ~= self.folder then return nil end
	for _, h in self.heads do
		if h.model == model and not h.burst then
			h.shots -= 1
			if h.shots <= 0 then self:pop(h, round.by) end
			return if h.tough then "stop" else "through"
		end
	end
	return nil
end

function Scheme:knock(h, now)
	if now < (h.sore or 0) then return end
	h.sore = now + 1 / 3
	h.hp -= 1
	self.event:FireAllClients("bump", Vector3.new(h.x, h.y, h.z) * M)
	if h.hp <= 0 then self:pop(h) end
end

function Scheme:tick()
	-- (🚀 Every tick: a result stands its 2.4 s after the room has gone back to the Sampler. raxette.mjs:247)
	self.rox:tick()
	if self.id == "rocket" then
		if #Players:GetPlayers() == 0 or not self.rox:out() then self:set("practice") end
		return
	end
	if self.id == "obby" then
		if #Players:GetPlayers() == 0 or self.obby:tick() then self:set("practice") end
		return
	end
	if self.id == "soccer" then
		if #Players:GetPlayers() == 0 or self.raxball:tick() then self:set("practice") end
		return
	end
	if self.id ~= "flying-heads" then return end
	self.ticks += 1
	local now, t, DT = workspace:GetServerTimeNow(), self.ticks / HZ, 1 / HZ
	local bodies = alive()
	if #Players:GetPlayers() == 0 then return self:set("practice") end

	-- 🔫 One gun lies at the hatch for whoever has none, and another 0.35 s after it is taken.
	if not self.spare or not self.spare.Parent then
		local wanted = false
		for _, b in bodies do wanted = wanted or not self.arms.has[b.player] end
		if not wanted then self.spareAt = nil
		elseif not self.spareAt then self.spareAt = now + 0.35
		elseif now >= self.spareAt then self.spare, self.spareAt = self.arms:lay(self.hatch), nil end
	end

	if now - self.start < LEAD then return end
	if #bodies == 0 then return self:set("practice", "lost") end
	if self.wave == 0 then self.wave, self.nextAt = 1, now end
	if self.owing > 0 and now >= self.nextAt then
		self:arrive(table.remove(self.queue, 1) or "head")
		self.owing -= 1
		self.nextAt = now + HEAD.gap
	end

	local cruise = math.min(HEAD.fastest, HEAD.speed + self.wave * 0.25)
	for _, h in self.heads do
		if not h.bite and not h.burst then
			local speed = cruise * h.pace * (if math.max(math.abs(h.x), math.abs(h.z)) > HALF + 6 then 3 else 1)
			local to, near = nil, math.huge
			for _, b in bodies do
				local d = (b.at - Vector3.new(h.x, h.y, h.z)).Magnitude
				if d < near then near, to = d, b end
			end
			local dx, dy, dz, d = to.at.X - h.x, to.at.Y - h.y, to.at.Z - h.z, math.max(near, 0.001)
			local flat = math.sqrt(dx * dx + dz * dz)
			-- Where it makes for, by its law.
			local ax, ay, az = dx, dy, dz
			if h.move == "drift" and flat > 2.2 then ay = dy + 3.4
			elseif h.move == "swoop" then ay += math.sin(t * 4.2) * math.min(5, flat * 0.7)
			elseif h.move == "pulse" then speed *= 0.7 + ((1 + math.sin(t * 2.8)) / 2) ^ 8
			elseif h.move == "weave" then
				local w, n = math.sin(t * 5 + (h.x + h.z)) * 0.9, if flat > 0 then flat else 1
				ax, az = dx + (-dz / n) * w * math.min(4, d), dz + (dx / n) * w * math.min(4, d)
			end
			local gd = math.max(math.sqrt(ax * ax + ay * ay + az * az), 0.001)
			h.vx += (ax / gd * speed - h.vx) * 0.045
			h.vy += (ay / gd * speed - h.vy) * 0.045
			h.vz += (az / gd * speed - h.vz) * 0.045
			h.x += h.vx * DT
			h.y += h.vy * DT
			h.z += h.vz * DT
			-- The marble puts it back up: met hard it comes off it and is the worse for it, met softly it slides.
			local floor = ground(h.x, h.z) + h.r
			if h.y < floor then
				h.y = floor
				if h.vy < -HEAD.knock then
					h.vy *= -HEAD.spring
					self:knock(h, now)
				elseif h.vy < 0 then h.vy = 0 end
			end
		end
	end
	-- Two heads that meet are put apart, and each takes the other's push.
	for a = 1, #self.heads do
		for b = a + 1, #self.heads do
			local p, q = self.heads[a], self.heads[b]
			local gap = Vector3.new(q.x - p.x, q.y - p.y, q.z - p.z)
			local d, need = gap.Magnitude, p.r + q.r
			if d < need and not p.burst and not q.burst then
				local n = if d < 1e-6 then Vector3.xAxis else gap / d
				local over = (need - d) / 2
				p.x -= n.X * over p.y -= n.Y * over p.z -= n.Z * over
				q.x += n.X * over q.y += n.Y * over q.z += n.Z * over
				local closing = (p.vx - q.vx) * n.X + (p.vy - q.vy) * n.Y + (p.vz - q.vz) * n.Z
				if closing > 0 then
					p.vx -= closing * n.X p.vy -= closing * n.Y p.vz -= closing * n.Z
					q.vx += closing * n.X q.vy += closing * n.Y q.vz += closing * n.Z
					if closing > HEAD.knock then self:knock(p, now) self:knock(q, now)
					elseif closing > 0.6 then self.event:FireAllClients("bump", Vector3.new(p.x + q.x, p.y + q.y, p.z + q.z) / 2 * M) end
				end
			end
		end
	end
	-- 🦷 The bite: within its reach of a head it can see, it stops and warns, and after the windup the body is dead and the head spent.
	for _, h in self.heads do
		if not h.burst then
			local at = Vector3.new(h.x, h.y, h.z)
			local to, near = nil, h.r + 0.21
			for _, b in bodies do
				if not h.bite or h.bite.body == b.body then
					local d = (b.at - at).Magnitude
					if d <= near then near, to = d, b end
				end
			end
			if to then
				local params = RaycastParams.new()
				params.FilterDescendantsInstances = { self.folder, to.body }
				if workspace:Raycast(at * M, (to.at - at) * M, params) then to = nil end
			end
			if not to then h.bite = nil
			elseif not h.bite then
				h.bite = { body = to.body, at = now + (180 + math.min(170, to.player:GetNetworkPing() * 1000)) / 1000 }
				h.vx, h.vy, h.vz = 0, 0, 0
				self.event:FireAllClients("warn", at * M, to.player)
			elseif now >= h.bite.at then
				to.human.Health = 0
				h.done = true
				h.model:Destroy()
			end
			if not h.done then
				local v = Vector3.new(h.vx, 0, h.vz)
				local spot = at * M
				h.root.CFrame = if v.Magnitude > 0.05 then CFrame.lookAt(spot, spot + v) else h.root.CFrame.Rotation + spot
			end
		end
	end
	for i = #self.heads, 1, -1 do
		if self.heads[i].burst or self.heads[i].done then table.remove(self.heads, i) end
	end
	local left = #self.heads + self.owing
	if self.bowl:GetAttribute("Left") ~= left then self.bowl:SetAttribute("Left", left) end
	if left == 0 then self:set("practice", "won") end
end

return Scheme
