-- The gun. A client says where the middle of its screen looks, and the server
-- fires from the holder's head to there. Its numbers are in Feel.luau.
local Players = game:GetService("Players")
local Feel = require(game.ReplicatedStorage:WaitForChild("Rax").Feel)
local Arms = {}
Arms.__index = Arms
Arms.NAME = Feel.GUN

local night, pink = Color3.fromRGB(20, 14, 48), Color3.fromRGB(255, 138, 216)

local function tool()
	local gun, handle, barrel = Instance.new("Tool"), Instance.new("Part"), Instance.new("Part")
	gun.Name, gun.CanBeDropped = Arms.NAME, false
	handle.Name, handle.Size, handle.Color = "Handle", Vector3.new(0.5, 0.9, 1.4), night
	barrel.Name, barrel.Size, barrel.Color, barrel.Material = "Barrel", Vector3.new(0.3, 0.3, 1.6), pink, Enum.Material.Neon
	barrel.CFrame = handle.CFrame * CFrame.new(0, 0.35, -1.2)
	for _, part in { handle, barrel } do part.CanCollide, part.Massless, part.CanQuery = false, true, false end
	local weld = Instance.new("WeldConstraint")
	weld.Part0, weld.Part1, weld.Parent = handle, barrel, barrel
	handle.Parent, barrel.Parent = gun, gun
	return gun
end

function Arms.new(shared)
	local shot = Instance.new("RemoteEvent")
	shot.Name, shot.Parent = "Shot", shared
	local weak = { __mode = "k" }
	local self = setmetatable({ shot = shot, on = false, last = setmetatable({}, weak), handed = setmetatable({}, weak) }, Arms)
	shot.OnServerEvent:Connect(function(player, to) self:fire(player, to) end)
	Players.PlayerAdded:Connect(function(player) if self.on then self:hand(player) end end)
	return self
end

-- The gun is theirs from now on: in the hand at once, and again after each death.
function Arms:hand(player)
	local gear = player:FindFirstChild("StarterGear")
	if not gear then return end
	if not gear:FindFirstChild(Arms.NAME) then tool().Parent = gear end
	local function ready(body)
		local human, backpack = body:WaitForChild("Humanoid", 5), player:FindFirstChildOfClass("Backpack")
		if not human or not backpack then return end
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

function Arms:fire(player, to)
	local body = player.Character
	local held, head = body and body:FindFirstChild(Arms.NAME), body and body:FindFirstChild("Head")
	if not held or not head or typeof(to) ~= "Vector3" or to ~= to then return end
	local now, last = os.clock(), self.last[player]
	if last and now - last < Feel.EVERY then return end
	self.last[player] = now
	local from, way = head.Position, to - head.Position
	if not (way.Magnitude > 0.1) then return end
	-- A shot goes through water, and is not stopped by its own holder.
	local params = RaycastParams.new()
	params.FilterDescendantsInstances, params.IgnoreWater = { body }, true
	local hit = workspace:Raycast(from, way.Unit * Feel.FAR, params)
	local barrel = held:FindFirstChild("Barrel")
	-- The others see the shot. Its holder has drawn it already.
	self.shot:FireAllClients(player, if barrel then barrel.Position else from, if hit then hit.Position else from + way.Unit * Feel.FAR)
	local model = hit and hit.Instance:FindFirstAncestorOfClass("Model")
	local human = model and model:FindFirstChildOfClass("Humanoid")
	-- It hurts a zombie and no player.
	if human and not Players:GetPlayerFromCharacter(model) then human:TakeDamage(Feel.HIT) end
end

return Arms
