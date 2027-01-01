-- 🚶 Wading (rax/world.mjs:1228-1240, :730 wadeWeight). On foot in water shallower than a swim, the run
-- comes down to a swimmer's 2.4 m/s by how deep the feet are (all of it at 1.22 m), and what speed the
-- body carries is dragged off it at 3 a second by the same weight.
--
-- The run is the body's WalkSpeed, which client/Gun.luau sets each frame as it draws. This is just before
-- each step of the physics, after that, so the step is taken at the waded pace and Gun's own is back
-- the frame after; where nothing else sets it, the pace found before the water is put back on leaving.
--
-- Not here: rax's walk of 1.7 m/s in water (this room has one pace, and the gun's aim slows it its own
-- way), and the 18% taken off the ground's push. The drag is on the root's speed, which the legs then
-- push back towards their pace, so it bites on a fast landing more than on a run.
return function(shared)
	local Run = game:GetService("RunService")
	local Tide = require(shared:WaitForChild("Tide"))
	local Wash = require(script.Parent:WaitForChild("Wash"))
	local me = game:GetService("Players").LocalPlayer
	local METRE = 1 / 0.3
	local base, wrote, whose = nil, nil, nil
	local function dry()
		if wrote and whose and whose.Parent and math.abs(whose.WalkSpeed - wrote) < 0.01 then whose.WalkSpeed = base end
		base, wrote, whose = nil, nil, nil
	end
	Run.PreSimulation:Connect(function(dt)
		local cycle, age = Tide.now()
		-- (There is water in the bowl from the sheet's first edge, 4 s in, until it is dry.)
		if age < 4 or age >= Tide.END then
			if wrote then dry() end
			return
		end
		local body = me.Character
		local root, human = body and body:FindFirstChild("HumanoidRootPart"), body and body:FindFirstChildOfClass("Humanoid")
		local wet = 0
		if root and human and human.Health > 0 and human.FloorMaterial ~= Enum.Material.Air and not body:GetAttribute("Riding") and not me:GetAttribute("Swimming") then
			local p = root.Position * 0.3
			local top = Wash.surface(cycle, age, p.X, p.Z)
			if top then wet = Wash.wade(top - (p.Y - (human.HipHeight + root.Size.Y / 2) * 0.3)) end
		end
		if wet <= 0 then
			if wrote then dry() end
			return
		end
		-- (A pace that is not the one left here last step is somebody's new one.)
		if whose ~= human or not wrote or math.abs(human.WalkSpeed - wrote) > 0.01 then base, whose = human.WalkSpeed, human end
		wrote = math.min(base, base + (2.4 * METRE - base) * wet)
		human.WalkSpeed = wrote
		wrote = human.WalkSpeed -- (as the engine keeps it)
		local drag, v = math.exp(-3 * wet * dt), root.AssemblyLinearVelocity
		root.AssemblyLinearVelocity = Vector3.new(v.X * drag, v.Y, v.Z * drag)
	end)
end
