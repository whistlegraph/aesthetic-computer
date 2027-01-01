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
	human.Died:Connect(function()
		root:Destroy()
		for _, part in model:GetChildren() do
			if part:IsA("BasePart") then
				part.CanCollide, part.Massless = true, false
				part.AssemblyLinearVelocity = Vector3.new(math.random(-12, 12), math.random(18, 34), math.random(-12, 12))
			end
		end
		Debris:AddItem(model, 2.5)
	end)
	model.Parent = self.folder
	-- The server walks it, so no player's machine has to.
	pcall(function() root:SetNetworkOwner(nil) end)
	return model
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
