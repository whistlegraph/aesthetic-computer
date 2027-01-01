-- The bowl's stones sing (rax/stone-song.mjs). Every stone has a note that is its own for good:
-- higher the farther up the marble it lies. A foot that comes on to a stone strikes it, and it
-- glows, bright while the foot is on it and fading for 3.2 seconds after.
--
-- Each screen hears and lights the stones from the bodies it sees, so nothing is sent.
-- The note is one of three samples bent to its pitch (sounds.mjs): a room cannot make a tone.
local Players, Run, Debris = game:GetService("Players"), game:GetService("RunService"), game:GetService("Debris")
local METRE, MEMORY, VOICES = 1 / 0.3, 3.2, 9

return function(shared)
	local Stones = require(shared:WaitForChild("Stones"))
	local heard = require(shared:WaitForChild("Baked")).sounds or {}
	local made = Stones.build()
	local SAMPLES = { { "stoneLow", 4 }, { "stoneMid", 12 }, { "stoneHigh", 20 } }
	local me = Players.LocalPlayer
	local ringing = {}

	local function ring(cell, strength, mine)
		local sample = SAMPLES[if cell.step < 8 then 1 elseif cell.step < 16 then 2 else 3]
		local id = heard[sample[1]]
		if not id then return end
		while #ringing >= VOICES do
			local oldest = table.remove(ringing, 1)
			if oldest.Parent then oldest.Parent:Destroy() end
		end
		local at = Instance.new("Attachment")
		at.WorldPosition, at.Parent = Vector3.new(cell.x, cell.y, cell.z) * METRE, workspace.Terrain
		local s = Instance.new("Sound")
		s.SoundId, s.PlaybackSpeed = id, Stones.hz(cell.step) / Stones.hz(sample[2])
		s.Volume = (0.35 + 0.55 * strength) * (1 - 0.45 * cell.step / 23) * (if mine then 1 else 0.78)
		s.RollOffMode, s.RollOffMinDistance, s.RollOffMaxDistance = Enum.RollOffMode.InverseTapered, 14, 200
		s.Parent = at
		s:Play()
		table.insert(ringing, s)
		Debris:AddItem(at, 2.4)
	end

	local feet, lit, since = setmetatable({}, { __mode = "k" }), {}, 0
	Run.Heartbeat:Connect(function(dt)
		local now = os.clock()
		for _, cell in lit do cell.held = false end
		for _, player in Players:GetPlayers() do
			local body = player.Character
			local root, human = body and body:FindFirstChild("HumanoidRootPart"), body and body:FindFirstChildOfClass("Humanoid")
			if not root or not human or human.Health <= 0 then continue end
			local at = (root.Position - root.CFrame.UpVector * (human.HipHeight + root.Size.Y / 2)) * 0.3
			local r = math.sqrt(at.X * at.X + at.Z * at.Z)
			local on = r < 14 and math.abs(at.Y - Stones.height(r)) <= 0.45 and Stones.under(at.X, at.Z) or nil
			if on and feet[body] ~= on then
				local speed = root.AssemblyLinearVelocity.Magnitude * 0.3
				ring(on, math.clamp(0.35 + speed / 12, 0.35, 1), player == me)
				on.struck = now
			end
			feet[body] = on
			if on then
				on.held, on.lit = true, now
				lit[on.id] = on
			end
		end
		since += dt
		if since < 1 / 20 or not Stones.light then return end
		since = 0
		for id, cell in lit do
			local t = (now - cell.lit) / MEMORY
			local level = if cell.held then 1 elseif t < 1 then (1 - t) ^ 2 else 0
			if cell.shown ~= level then
				cell.shown = level
				pcall(Stones.light, cell, level)
			end
			if level == 0 then lit[id] = nil end
		end
	end)
	return made.stones
end
