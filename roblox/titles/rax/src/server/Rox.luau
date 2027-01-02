-- 🚀 Rocket Fight (rax/raxette.mjs:127 Duel, kind 'rocket'; match.mjs:1357 pressStone, :1517 setLaunchers, :1533
-- rocketStart, :1951 fireGun, :4411 stepRocket, :4309 explode): the stone in the southwest bank lends a Rox. One
-- body alone practises with it; a second body at the stone takes the other, and the two are stood across the
-- court, counted in over three seconds, and fight until one falls. The rules are shared/Rox.luau, rax's own
-- numbers and held to rax's own answers (rox.mjs, tests/rox.luau); this runs them on the room's clock.
--
-- The room flies every rocket and decides every burst. A screen asks for one rocket with a pull of its trigger,
-- saying where the middle of it looks and where it sees the tube's mouth, as it does for a round (server/Arms.luau);
-- whether that is a rocket, when, what it meets, who is hurt by how much and who has won are all decided here.
-- A pull that comes a moment before the launcher is ready is kept and fired when it is, so a steady finger gets
-- rax's beat and not a refusal; nothing fires sooner than the rule allows.
--
-- What every screen reads is on workspace.Bowl:
--   RoxA, RoxB         who has the first launcher and the second (UserIds; nil for none)
--   RoxAt              the room's clock when the count began (nil while one practises)
--   RoxWinner, RoxLoser, RoxEnded   the result, for 2.4 s
-- and on a launcher (the Tool "Rox" in its holder's hand): Slot (1 or 2). The remote "Rocket" says to every screen:
--   "launch"  the rocket's id, where it left (studs), its way, the room's clock then, and who fired it
--   "bounce"  its id, where it came off the mat, its new way, the room's clock then
--   "blast"   its id, where it burst, whether it met a body, and the shooter
--   "gone"    its id: it is out of the air with no burst (the fight it was fired in is over)
-- and to one screen alone "knock", the throw a burst gave its body (studs a second): a body is its own screen's
-- to move, so its screen adds it to its own pace (client/Rox.luau).
--
-- Decided here, where rax does not or cannot say:
--   the stone is pressed with X, as every stone of this room is; rax's is pressed with the trigger's own button
--   a body's chest and eye are measured as rax measures them, from its soles (1.7 m to the eye), whatever its avatar
--   a rocket meets a body's own parts, where rax meets a capsule of its own measure (hitboxes.mjs)
--   a body's health is its Humanoid's, out of 100 as rax's is, and a holder's does not mend while it holds a launcher
--   the mat sends a rocket back only while the court is dry, as it only springs a body then (client/Tramp.luau)
--
-- Not here: the announcer and the crowd of titles over a hit (rocket-calls.mjs, rocket-show.mjs:243); the stone's
-- carved rocket and the hatch a launcher slides out of (stone-plug.mjs:140, view.mjs:6186): a launcher is in the
-- hand at once; the fight's own sky and the court's lights (sky-dome.mjs ROCKET_SKY); the cloth pressed down by a
-- rocket (match.mjs:4436 mat.press); the two stood on the water when the court is flooded (match.mjs:1543): they
-- are stood on the court; the launcher's face and its sliding sleeve (rox-model.mjs roxState face, armory.mjs:126).
local Players = game:GetService("Players")
local Shared = game.ReplicatedStorage:WaitForChild("Rax")
local Rules, Places, Bank, Stones, Tide = require(Shared.Rox), require(Shared.Places), require(Shared.Bank), require(Shared.Stones), require(Shared.Tide)
local Harm, Cameras = require(Shared.Harm), require(Shared.Cameras)
local Rox = {}
Rox.__index = Rox

local M, STONE = 1 / 0.3, Bank.stone("rocket")
local function ink(c) return Color3.fromRGB(c // 65536, c // 256 % 256, c % 256) end
-- rax's place as this room's, in studs.
local function studs(x, y, z) return Vector3.new(x, y, -z) * M end

-- 🔫 The Rox (rax/armory.mjs:121 ROX, by shared/RoxBaked.luau): its slabs and rods, welded to the grip the hand
-- holds, with the glass on its upper facet (rox-model.mjs:60-135) and an unseen block whose front is the tube's
-- mouth. Plain parts, twenty-eight of them, and never more than two launchers in the room.
local function piece(name, size, color, neon)
	local part = Instance.new("Part")
	part.Name, part.Size, part.Color = name, size, color
	part.Material = if neon then Enum.Material.Neon else Enum.Material.SmoothPlastic
	part.TopSurface, part.BottomSurface = Enum.SurfaceType.Smooth, Enum.SurfaceType.Smooth
	part.CanCollide, part.CanQuery, part.CanTouch, part.Massless, part.CastShadow = false, false, false, true, false
	return part
end
local function launcher(slot)
	local gun = Instance.new("Tool")
	gun.Name, gun.CanBeDropped = Rules.NAME, false
	gun:SetAttribute("Slot", slot)
	local g = Rules.rox[1]
	local grip = Vector3.new((g[2] + g[5]) / 2, (g[3] + g[6]) / 2, -(g[4] + g[7]) / 2) -- (Roblox's ahead is -z)
	local handle
	-- at: the part's place in the launcher's own metres.
	local function add(part, at)
		if not handle then
			handle, part.Name = part, "Handle"
		else
			part.CFrame = CFrame.new((at.Position - grip) * M) * at.Rotation
			local weld = Instance.new("WeldConstraint")
			weld.Part0, weld.Part1, weld.Parent = handle, part, part
		end
		part.Parent = gun
		return part
	end
	for _, p in Rules.rox do
		local a, b = Vector3.new(p[2], p[3], -p[4]), Vector3.new(p[5], p[6], -p[7])
		if p[8] then
			-- (A rod between its ends. rax rounds its ends, object-language.mjs:614; here they are flat.)
			local rod = piece("Rod", Vector3.new(math.max((b - a).Magnitude, 0.004), p[8], p[8]) * M, ink(p[1]))
			rod.Shape = Enum.PartType.Cylinder
			add(rod, CFrame.lookAt((a + b) / 2, b) * CFrame.Angles(0, math.pi / 2, 0))
		else
			add(piece("Slab", Vector3.new(math.abs(b.X - a.X), math.abs(b.Y - a.Y), math.abs(b.Z - a.Z)) * M, ink(p[1])), CFrame.new((a + b) / 2))
		end
	end
	-- The glass: a bezel, a dark pane and five cells on the facet that looks up and to the right.
	local glass = Rules.glass
	local out, up = Vector3.new(glass.nx, glass.ny, 0), Vector3.new(-glass.ny, glass.nx, 0)
	local function pad(name, u, v, wide, tall, h, color, neon)
		local at = Vector3.new(0, glass.y, u - glass.z) + out * h + up * v
		return add(piece(name, Vector3.new(0.006, tall, wide) * M, color, neon), CFrame.fromMatrix(at, out, up))
	end
	pad("Bezel", 0, 0, glass.bezel[1], glass.bezel[2], glass.bezel[3], ink(glass.bezel[4]))
	pad("Pane", 0, 0, glass.pane[1], glass.pane[2], glass.pane[3], ink(glass.pane[4]))
	local c = glass.cells
	for i = 1, Rules.gun.clip do pad("Cell" .. i, (i - 3) * c.pitch, c.row, c.wide, c.tall, c.out, ink(c.lit), true) end
	-- (world.mjs:1745 muzzleOf: the face that reaches furthest forward.)
	local barrel = add(piece("Barrel", Vector3.new(0.05, 0.05, 0.1) * M, Color3.new()), CFrame.new(0, Rules.muzzle.y, -(Rules.muzzle.z - 0.05)))
	barrel.Transparency = 1
	return gun
end
-- The cells lit (rox-model.mjs:135): the last one left is coral, the rest mint, and the spent ones dark.
local function light(gun, cells)
	if gun:GetAttribute("Cells") == cells then return end
	gun:SetAttribute("Cells", cells)
	local c = Rules.glass.cells
	for i = 1, Rules.gun.clip do
		local cell = gun:FindFirstChild("Cell" .. i)
		if cell then
			cell.Color = ink(if i > cells then c.dark elseif cells == 1 then c.last else c.lit)
			cell.Material = if i > cells then Enum.Material.SmoothPlastic else Enum.Material.Neon
		end
	end
end

function Rox.new(shared, bowl, arms)
	local event = Instance.new("RemoteEvent")
	event.Name, event.Parent = "Rocket", shared -- (not "Rox": that is the rules' own name in this folder)
	local self = setmetatable({ bowl = bowl, arms = arms, event = event, duel = Rules.new(), ticks = 0, tools = {}, lent = {}, waiting = {}, on = true }, Rox)
	-- The stone's plug, where rax has the stone (bank-stone.mjs:9 bankButton), lying on the bank's slope.
	local r = math.sqrt(STONE.x * STONE.x + STONE.z * STONE.z)
	local rise = (Stones.height(r + 0.01) - Stones.height(r - 0.01)) / 0.02
	local away = Vector3.new(STONE.x, 0, -STONE.z).Unit
	local normal = (Vector3.yAxis - away * rise).Unit
	local plug = Instance.new("Part")
	plug.Name, plug.Shape, plug.Size = "RoxStone", Enum.PartType.Cylinder, Vector3.new(0.08, 2 * STONE.radius, 2 * STONE.radius) * M
	plug.Color, plug.Material = ink(Places.inks.ready), Enum.Material.SmoothPlastic
	plug.Anchored, plug.CanCollide, plug.CanQuery, plug.CanTouch, plug.CastShadow = true, false, false, false, false
	plug.CFrame = CFrame.fromMatrix(studs(STONE.x, STONE.y, STONE.z), normal, normal:Cross(away).Unit)
	plug:SetAttribute("Stone", STONE.id)
	plug.Parent = bowl
	self.plug = plug
	event.OnServerEvent:Connect(function(player, to, muzzle) self:pull(player, to, muzzle) end)
	Players.PlayerRemoving:Connect(function(player)
		self.waiting[player] = nil
		if self.duel:leave(player) then self:say() end
	end)
	-- What the guns' keeper asks (server/Arms.luau): whether a body is in a fight, and X with a launcher in the hand.
	arms.fights = function(player) return self.duel:slot(player) ~= nil end
	arms.back = function(player) return self:x(player) end
	return self
end

-- A body as the rules want it: rax's metres and axes, `y` its eye, 1.7 m over its soles.
function Rox:body(player)
	if Cameras.is(player) or player:GetAttribute("Shop") then return nil end
	local model = player.Character
	local root, human = model and model:FindFirstChild("HumanoidRootPart"), model and model:FindFirstChildOfClass("Humanoid")
	if not root or not human or human.Health <= 0 then return nil end
	local feet, v = (root.Position - Vector3.new(0, human.HipHeight + root.Size.Y / 2, 0)) * 0.3, root.AssemblyLinearVelocity * 0.3
	return { x = feet.X, y = feet.Y + Rules.eye, z = -feet.Z, feet = feet.Y, health = math.ceil(human.Health), alive = true,
		air = human.FloorMaterial == Enum.Material.Air and math.abs(v.Y) > Rules.blast.air, model = model, root = root, human = human }
end

-- Whether a body may press the stone (raxette.mjs:152 take, :40 atRack; bank-stone.mjs:19 atButton, by
-- shared/Bank.luau): alive, at the stone and looking its way, and no fight begun. Its hands are empty: X with
-- anything in them is that thing's (server/Arms.luau use).
function Rox:at(player)
	if not self.on or self.duel.startedAt or self.duel:slot(player) then return false end
	local body = self:body(player)
	if not body or body.model:FindFirstChildOfClass("Tool") then return false end
	local look = body.root.CFrame.LookVector
	return Bank.at(STONE, body.x, body.feet, body.z, look.X, -look.Z)
end

-- A launcher is lent. → whether it was
function Rox:take(player)
	if not self:at(player) then return false end
	local body = self:body(player)
	local slot, began = self.duel:take(player, body.x, body.z, self.ticks)
	if not slot then return false end
	self.waiting = {}
	if began then
		-- (match.mjs:1533 rocketStart: both whole, stood 15 m apart across the court and facing, and nothing in the air.)
		self.event:FireAllClients("clear")
		for i = 1, 2 do
			local who = self.duel.holders[i]
			local b = who and self:body(who)
			if b then
				b.human.Health = b.human.MaxHealth
				local x, z, face = Rules.stand(i)
				local at = studs(x, Places.mat.y, z) + Vector3.new(0, b.human.HipHeight + b.root.Size.Y / 2, 0)
				b.root.AssemblyLinearVelocity = Vector3.zero
				b.root.CFrame = CFrame.lookAt(at, Vector3.new(face * M, at.Y, 0))
			end
		end
	end
	self.arms.shot:FireClient(player, "pickup") -- (rax's 'pickup', as for any thing taken up)
	self:say()
	if self.note then self.note(`rox {if began then "fight" else "solo"}`) end
	return true
end

-- X with a launcher in the hand (raxette.mjs:199): one alone gives it back, a fighter keeps it. → whether X was its
function Rox:x(player)
	if not self.duel:slot(player) then return false end
	if self.duel:drop(player) then self:say() end
	return true
end

-- The launchers are where the rule says they are, and every screen is told who has them.
function Rox:say()
	local duel, bowl = self.duel, self.bowl
	for slot = 1, 2 do
		local who, gun = duel.holders[slot], self.tools[slot]
		if gun and (not who or gun:GetAttribute("Holder") ~= who.UserId or not gun.Parent) then
			gun:Destroy()
			self.tools[slot], gun = nil, nil
			self:freed(slot)
		end
		if who and not gun then
			local model = who.Character
			local human, pack = model and model:FindFirstChildOfClass("Humanoid"), who:FindFirstChildOfClass("Backpack")
			if human and pack then
				gun = launcher(slot)
				gun:SetAttribute("Holder", who.UserId)
				gun.Parent = pack
				human:EquipTool(gun)
				self.tools[slot], self.lent[slot] = gun, who
				-- (rax's health does not mend: Roblox's own mending is put away for this life.)
				local mend = model:FindFirstChild("Health")
				if mend and mend:IsA("Script") then mend:Destroy() end
			end
		end
	end
	local function set(name, value)
		if bowl:GetAttribute(name) ~= value then bowl:SetAttribute(name, value) end
	end
	set("RoxA", if duel.holders[1] then duel.holders[1].UserId else nil)
	set("RoxB", if duel.holders[2] then duel.holders[2].UserId else nil)
	if not duel.startedAt then
		set("RoxAt", nil)
	elseif self.began ~= duel.startedAt then
		bowl:SetAttribute("RoxAt", workspace:GetServerTimeNow())
	end
	self.began = duel.startedAt
	local result = duel.result
	set("RoxWinner", if result then result.winner.UserId else nil)
	set("RoxLoser", if result then result.loser.UserId else nil)
	if not result then
		set("RoxEnded", nil)
	elseif self.ended ~= result then
		bowl:SetAttribute("RoxEnded", workspace:GetServerTimeNow())
	end
	self.ended = result
end
-- A launcher has gone back: a gun its holder had before is in the hand again (server/Arms.luau hand).
function Rox:freed(slot)
	local who = self.lent[slot]
	self.lent[slot] = nil
	local model = who and who.Parent and who.Character
	local human, pack = model and model:FindFirstChildOfClass("Humanoid"), who and who.Parent and who:FindFirstChildOfClass("Backpack")
	local gun = pack and pack:FindFirstChild(self.arms.NAME)
	if human and gun and human.Health > 0 then human:EquipTool(gun) end
end

-- Its trigger. to: where the middle of its screen looks. muzzle: where it sees the tube's mouth.
function Rox:pull(player, to, muzzle)
	if typeof(to) ~= "Vector3" or to ~= to or not self.duel:slot(player) then return end
	if typeof(muzzle) ~= "Vector3" or muzzle ~= muzzle then muzzle = nil end
	if self:launch(player, to, muzzle) then return end
	-- (A pull up to a tenth of a second early is kept for the tick the launcher is ready. One in the count is not.)
	local gun = self.duel.guns[self.duel:slot(player)]
	local count = self.duel:count(self.ticks)
	local early = gun.ready - self.ticks
	if (not count or count == 0) and early > 0 and early <= 6 then self.waiting[player] = { to = to, muzzle = muzzle, at = gun.ready } end
end

-- A rocket leaves, if the rule lets it (raxette.mjs:196 use; match.mjs:1951 fireGun, :2012 aimFrom). → whether it did
function Rox:launch(player, to, muzzle)
	local duel = self.duel
	local slot = duel:slot(player)
	local body, gun = self:body(player), slot and self.tools[slot]
	-- Only a living body with its launcher in its hand fires (shared/Harm.luau armed).
	if not body or not gun or gun.Parent ~= body.model then return false end
	local head = body.model:FindFirstChild("Head")
	if not head then return false end
	-- From the tube's mouth toward where the eye looks: where its holder sees that mouth, if that is a place a
	-- hand could be, else where the room has it; from the head when the mouth is in a wall (server/Arms.luau fire).
	local barrel = gun:FindFirstChild("Barrel")
	local from = if barrel then (barrel.CFrame * CFrame.new(0, 0, -barrel.Size.Z / 2)).Position else head.Position
	if muzzle and (muzzle - head.Position).Magnitude < 8 then from = muzzle end
	local params = RaycastParams.new()
	params.FilterDescendantsInstances, params.IgnoreWater = { body.model }, true
	if workspace:Raycast(head.Position, from - head.Position, params) then from = head.Position end
	local way = to - from
	if not (way.Magnitude > 0.1) then return false end
	if not duel:fire(player, self.ticks) then return false end
	way = way.Unit
	local at = from / M
	local r, out = duel:launch(player, at.X, at.Y, -at.Z, way.X, way.Y, -way.Z, self.ticks)
	r.at = workspace:GetServerTimeNow()
	for _, old in out do self.event:FireAllClients("gone", old.id) end
	self.event:FireAllClients("launch", r.id, from, way, r.at, player)
	return true
end

-- What a rocket's way meets that is not a body: the room's own things, and never the mat's cloth, which is
-- the rule's (shared/Rox.luau mat).
function Rox:world()
	local skip = { self.bowl:FindFirstChild("Mat"), workspace:FindFirstChild("Heads") }
	for _, player in Players:GetPlayers() do
		if player.Character then table.insert(skip, player.Character) end
	end
	local params = RaycastParams.new()
	params.FilterDescendantsInstances, params.IgnoreWater = skip, true
	return params
end

-- A rocket bursts (match.mjs:4309 explode). direct: whose body it met.
function Rox:burst(r, direct, world)
	local duel, bodies = self.duel, {}
	local owner = r.owner
	for i = 1, 2 do
		local who = duel.holders[i]
		if who then bodies[who] = self:body(who) end
	end
	local at = studs(r.x, r.y, r.z)
	-- (A wall between stops it: from the burst to the body's middle, less rax's slack. match.mjs:4336)
	local function clear(_, far, dx, dy, dz)
		local hit = workspace:Raycast(at, Vector3.new(dx, dy, -dz) * far * M, world)
		return not hit or (hit.Position - at).Magnitude / M >= far - Rules.blast.cover
	end
	local hits = duel:explode(r, direct, bodies, clear, self.ticks)
	if not hits then return self.event:FireAllClients("gone", r.id) end
	self.event:FireAllClients("blast", r.id, at, direct ~= nil, owner)
	for _, hit in hits do
		local body, who = bodies[hit.who], hit.who
		-- (What ends it is marked before its health is taken: its way back is the longer for a rocket. server/Midlife.luau; match.mjs:4353)
		if hit.ko then body.model:SetAttribute("Rox", true) end
		body.human.Health = body.health
		if hit.ko then
			-- 🩸 Ended by it: the death is a death like any other (server/Arms.luau ended, server/Midlife.luau), told
			-- to every screen the same way, and counted to its shooter's tally unless it ended itself (match.mjs:4291).
			local credit = Harm.credit(owner, who)
			if credit then owner:SetAttribute("Kills", (owner:GetAttribute("Kills") or 0) + 1) end
			local way = Vector3.new(hit.x, hit.y, -hit.z)
			self.arms.shot:FireAllClients("gib", body.root.Position, if way.Magnitude > 0 then way.Unit else Vector3.yAxis, nil, nil, if credit then owner else nil)
			self.arms.shot:FireAllClients("frag", nil, who, nil, nil, if credit then owner else nil)
		elseif hit.x ~= 0 or hit.y ~= 0 or hit.z ~= 0 then
			self.event:FireClient(who, "knock", Vector3.new(hit.x, hit.y, -hit.z) * M, at, hit.took)
		end
	end
	if self.note and duel.result then self.note("rox won") end
end

-- One rocket, one tick (match.mjs:4411 stepRocket). → whether it is still in the air
function Rox:fly(r, world, dry)
	local duel = self.duel
	if not duel:live(r) then
		self.event:FireAllClients("gone", r.id)
		return false
	end
	local travel, rival = Rules.STEP, duel:rival(r.owner)
	for _ = 1, 4 do
		local from, way = studs(r.x, r.y, r.z), Vector3.new(r.dx, r.dy, -r.dz)
		local far, direct = math.huge, nil
		local wall = workspace:Raycast(from, way * travel * M, world)
		if wall then far = (wall.Position - from).Magnitude / M end
		-- (A body: its rival's, and its own once it has come back off the mat. match.mjs:4418)
		local seen = {}
		for _, who in { rival or false, if r.bounces > 0 then r.owner else false } do
			local body = who and self:body(who)
			if body then seen[body.model] = who end
		end
		if next(seen) then
			local list = {}
			for model in seen do table.insert(list, model) end
			local only = RaycastParams.new()
			only.FilterType, only.FilterDescendantsInstances = Enum.RaycastFilterType.Include, list
			local met = workspace:Raycast(from, way * travel * M, only)
			local model = met and met.Instance:FindFirstAncestorOfClass("Model")
			while model and not seen[model] do model = model:FindFirstAncestorOfClass("Model") end
			if met and model and (met.Position - from).Magnitude / M < far then far, direct = (met.Position - from).Magnitude / M, seen[model] end
		end
		-- 🤸 The mat (match.mjs:4433): a rocket going down comes back up off the cloth, and is then its shooter's to meet.
		local mat = if dry then Rules.mat(r, math.min(travel, far)) else nil
		if mat and (mat < far or far == math.huge) then
			r.x += r.dx * mat; r.y += r.dy * mat; r.z += r.dz * mat
			r.dy = -r.dy
			r.bounces += 1
			r.at = workspace:GetServerTimeNow()
			self.event:FireAllClients("bounce", r.id, studs(r.x, r.y, r.z), Vector3.new(r.dx, r.dy, -r.dz), r.at)
			travel -= mat
			if travel <= 0 then return true end
		else
			-- (It bursts a hair short of a wall, so cover is measured from this side of it. match.mjs:4448)
			local met = far < travel
			local go = if met then math.max(0, far - 0.01) else travel
			r.x += r.dx * go; r.y += r.dy * go; r.z += r.dz * go
			if met or duel:spent(r, self.ticks) then
				self:burst(r, direct, world)
				return false
			end
			return true
		end
	end
	return true
end

-- One tick of the room's clock, every tick, whether or not a launcher is out.
function Rox:tick()
	local duel = self.duel
	if not duel:taken() and not duel.result and #duel.rockets == 0 then return end
	self.ticks += 1
	local before = duel.result
	-- (A holder is alive while its body is: one in the shop, or gone, is not. raxette.mjs:250)
	local verdict = duel:step(self.ticks, function(who) return who.Parent ~= nil and self:body(who) ~= nil end)
	-- Pulls kept for this tick.
	for player, pull in self.waiting do
		if self.ticks >= pull.at then
			self.waiting[player] = nil
			if duel:slot(player) then self:launch(player, pull.to, pull.muzzle) end
		end
	end
	if #duel.rockets > 0 then
		local world, dry = self:world(), Tide.level(select(2, Tide.now())) <= 0.05
		for _, r in table.clone(duel.rockets) do
			local at = table.find(duel.rockets, r)
			if at and not self:fly(r, world, dry) then
				at = table.find(duel.rockets, r)
				if at then table.remove(duel.rockets, at) end
			end
		end
	end
	-- The launchers' glass, and a launcher put away by its holder's own hand is in it again.
	for slot = 1, 2 do
		local who, gun = duel.holders[slot], self.tools[slot]
		if who and gun and gun.Parent then
			light(gun, Rules.cells(duel.guns[slot], self.ticks))
			local model = who.Character
			local human = model and model:FindFirstChildOfClass("Humanoid")
			if human and human.Health > 0 and gun.Parent ~= model and not who:GetAttribute("Shop") then human:EquipTool(gun) end
		end
	end
	if verdict or duel.result ~= before or self.told ~= duel:taken() then
		self.told = duel:taken()
		self:say()
		if self.note and verdict then self.note("rox " .. verdict) end
	end
end

-- Whether a launcher is out: the court is Rocket Fight's while one is (match.mjs:1329 bowlScheme).
function Rox:out() return self.duel:taken() end

-- Called off by the room: the launchers go back with nobody the winner. A result already given stands its 2.4 s.
function Rox:stop()
	if not self.duel:taken() then return end
	for _, r in self.duel.rockets do self.event:FireAllClients("gone", r.id) end
	self.duel:reset(self.duel.result)
	self.waiting = {}
	self:say()
end

-- A stone that cannot be pressed is rax's plain grey (stone-plug.mjs:82).
function Rox:enable(can)
	self.on = can
	self.plug.Color = ink(if can then Places.inks.ready else Places.inks.plain)
end

return Rox
