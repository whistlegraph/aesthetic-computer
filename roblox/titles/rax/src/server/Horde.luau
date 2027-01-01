-- Zombies: bodies of blocks that walk at whoever is nearest and bite. A dead one
-- comes apart, as a body does in rax.
local Players, Debris = game:GetService("Players"), game:GetService("Debris")
local Horde = {}
Horde.__index = Horde
Horde.MOST = 60 -- in the room at once
Horde.REACH, Horde.BITE, Horde.EVERY = 5, 12, 0.8 -- studs, health, and seconds between one zombie's bites

function Horde.new()
	local folder = Instance.new("Folder")
	folder.Name, folder.Parent = "Horde", workspace
	return setmetatable({ folder = folder, bit = setmetatable({}, { __mode = "k" }) }, Horde)
end

local function piece(model, root, name, size, offset, color, material)
	local p = Instance.new("Part")
	p.Name, p.Size, p.Color, p.Material = name, size, color, material or Enum.Material.SmoothPlastic
	p.TopSurface, p.BottomSurface = Enum.SurfaceType.Smooth, Enum.SurfaceType.Smooth
	p.CFrame, p.CanCollide, p.Massless = root.CFrame * offset, false, true
	local weld = Instance.new("WeldConstraint")
	weld.Part0, weld.Part1, weld.Parent = root, p, p
	p.Parent = model
end

-- at: where its middle is, two studs of leg above the ground.
function Horde:one(at, color)
	local model, human, root = Instance.new("Model"), Instance.new("Humanoid"), Instance.new("Part")
	model.Name = "Zombie"
	root.Name, root.Size, root.CFrame, root.Transparency = "HumanoidRootPart", Vector3.new(2, 2, 1), at, 1
	root.Parent = model
	local dark, red = color:Lerp(Color3.new(), 0.55), Color3.fromRGB(255, 40, 40)
	piece(model, root, "Chest", Vector3.new(2, 2, 1), CFrame.new(), dark)
	piece(model, root, "Head", Vector3.new(1.3, 1.3, 1.3), CFrame.new(0, 1.65, 0), color)
	for _, side in { -1, 1 } do
		-- The arms are held out ahead.
		piece(model, root, "Arm", Vector3.new(0.7, 0.7, 2.2), CFrame.new(side * 1.35, 0.5, -1), color)
		piece(model, root, "Leg", Vector3.new(0.9, 2, 0.9), CFrame.new(side * 0.5, -2, 0), dark)
		piece(model, root, "Eye", Vector3.new(0.25, 0.25, 0.1), CFrame.new(side * 0.3, 1.75, -0.66), red, Enum.Material.Neon)
	end
	human.RigType, human.HipHeight, human.RequiresNeck, human.BreakJointsOnDeath = Enum.HumanoidRigType.R15, 2, false, false
	human.MaxHealth, human.Health, human.WalkSpeed = 100, 100, 9 + math.random() * 7
	human.DisplayDistanceType, human.HealthDisplayType = Enum.HumanoidDisplayDistanceType.None, Enum.HumanoidHealthDisplayType.AlwaysOff
	human.DisplayDistanceType = Enum.HumanoidDisplayDistanceType.None
	human.Parent = model
	model.PrimaryPart = root
	model.Parent = self.folder
	-- The server walks it, so no player's machine has to.
	pcall(function() root:SetNetworkOwner(nil) end)
	return model
end

-- 🧟 A round kills it (rax/match.mjs:2352: any round, and the round flies on). What is left is a jointed
-- body (rax/gore.mjs bodyGib, gore-body.mjs), here on Roblox's own joints and physics: each part pushed
-- by the round, 6.5 m/s where it struck and none 1.1 m off; the trunk spun; and a limb or the head that
-- was struck torn off, thrown 4 to 7 m/s along the round and 2 to 4.5 up. It lies 9 seconds
-- (CORPSE_SECONDS) and is gone at once, and there are at most 8.
-- → where its middle was, and the part torn off (or nil)
local METRE = 1 / 0.3
local function rnd(a, b) return a + math.random() * (b - a) end
function Horde:kill(model, struck, at, way)
	if model:GetAttribute("Dead") or model.Parent ~= self.folder then return nil end
	model:SetAttribute("Dead", true)
	local root, chest, head = model.PrimaryPart, model:FindFirstChild("Chest"), model:FindFirstChild("Head")
	if not (root and chest and head) then model:Destroy() return nil end
	local middle = root.Position
	local torn = if struck == head or struck.Name == "Eye" then head elseif struck.Name == "Arm" or struck.Name == "Leg" then struck else nil
	local bodies = workspace:FindFirstChild("Bodies")
	if not bodies then
		bodies = Instance.new("Folder")
		bodies.Name, bodies.Parent = "Bodies", workspace
	end
	local body = Instance.new("Model")
	body.Name = "Body"
	local parts = {}
	for _, p in model:GetChildren() do
		if p:IsA("BasePart") and p ~= root then table.insert(parts, p) end
	end
	for _, p in parts do
		local weld = p:FindFirstChildOfClass("WeldConstraint")
		p.Massless = false
		if p.Name == "Eye" then
			if weld then weld.Part0 = head end
		else
			if weld then weld:Destroy() end
			p.CanCollide = true
			-- (It falls to its blocks, none hung from the trunk. In rax a body lies jointed, with a limb torn; a body
			-- that behaves like a real one, with wounds, is what Roblox's ratings count as realistic violence.)
			if false and p ~= chest and p ~= torn then
				-- (Where it hangs from the trunk: the neck, a shoulder, a hip.)
				local hang = if p == head then Vector3.new(0, -0.65, 0) elseif p.Name == "Arm" then Vector3.new(0, 0, 1.1) else Vector3.new(0, 1, 0)
				local a0, a1, joint, apart = Instance.new("Attachment"), Instance.new("Attachment"), Instance.new("BallSocketConstraint"), Instance.new("NoCollisionConstraint")
				a1.Position, a1.Parent = hang, p
				a0.Position, a0.Parent = chest.CFrame:PointToObjectSpace(p.CFrame:PointToWorldSpace(hang)), chest
				joint.Attachment0, joint.Attachment1, joint.LimitsEnabled, joint.UpperAngle, joint.Parent = a0, a1, true, 70, p
				apart.Part0, apart.Part1, apart.Parent = chest, p, p
			end
		end
		p.Parent = body
	end
	model:Destroy()
	body.Parent = bodies
	for _, p in parts do
		if p.Name ~= "Eye" then
			pcall(function() p:SetNetworkOwner(nil) end)
			local k = 6.5 * math.max(0, 1 - (p.Position - at).Magnitude / METRE / 1.1)
			p.AssemblyLinearVelocity = Vector3.new(way.X * k, way.Y * k * 0.4 + 0.3, way.Z * k) * METRE
		end
	end
	chest.AssemblyAngularVelocity = Vector3.new(rnd(-1.2, 1.2), rnd(-2.5, 2.5), rnd(-1.2, 1.2))
	if torn then
		local flat = Vector3.new(way.X, 0, way.Z)
		flat = if flat.Magnitude > 0.01 then flat.Unit else Vector3.zAxis
		torn.AssemblyLinearVelocity = (flat * rnd(4, 7) + Vector3.new(0, rnd(2, 4.5), 0)) * METRE
		torn.AssemblyAngularVelocity = Vector3.new(rnd(-11, 11), rnd(-11, 11), rnd(-11, 11))
	end
	local lying = bodies:GetChildren()
	for i = 1, #lying - 8 do lying[i]:Destroy() end
	Debris:AddItem(body, 9)
	return middle, torn, chest
end

-- A crowd around x, z, wider the more there are. → how many came
function Horde:spawn(count, x, z, color)
	local came = math.max(0, math.min(count, Horde.MOST - #self.folder:GetChildren()))
	for _ = 1, came do
		local turn, out = math.random() * math.pi * 2, math.sqrt(math.random()) * (3 + count)
		self:one(CFrame.new(x + math.cos(turn) * out, 3, z + math.sin(turn) * out), color)
	end
	return came
end

function Horde:clear() self.folder:ClearAllChildren() end

-- → { { root, human } } for each player who is alive
function Horde.players()
	local out = {}
	for _, player in Players:GetPlayers() do
		local body = player.Character
		local root, human = body and body:FindFirstChild("HumanoidRootPart"), body and body:FindFirstChildOfClass("Humanoid")
		if root and human and human.Health > 0 then table.insert(out, { root = root, human = human }) end
	end
	return out
end

-- Each zombie takes a step at the nearest of `targets`, the players if none are given.
function Horde:step(targets)
	targets = targets or Horde.players()
	local now = os.clock()
	for _, zombie in self.folder:GetChildren() do
		local human, root = zombie:FindFirstChildOfClass("Humanoid"), zombie.PrimaryPart
		if human and root and human.Health > 0 then
			local near, far = nil, math.huge
			for _, target in targets do
				local away = (target.root.Position - root.Position).Magnitude
				if away < far then near, far = target, away end
			end
			if near then
				human:MoveTo(near.root.Position)
				local last = self.bit[zombie]
				if far < Horde.REACH and (not last or now - last > Horde.EVERY) then
					self.bit[zombie] = now
					near.human:TakeDamage(Horde.BITE)
				end
			end
		end
	end
end

return Horde
