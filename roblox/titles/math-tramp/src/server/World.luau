local Court = require(game.ReplicatedStorage.MathTramp.Court)
local World = {}

local function part(parent, name, shape, size, cframe, color, material)
	local p = Instance.new("Part")
	p.Name, p.Shape, p.Size, p.CFrame, p.Color = name, shape, size, cframe, color
	p.Material = material or Enum.Material.SmoothPlastic
	p.Anchored, p.Parent = true, parent
	return p
end
-- A cylinder's length runs along X, so it is stood up on end.
local function disk(parent, name, radius, thick, top, color, material)
	return part(parent, name, Enum.PartType.Cylinder, Vector3.new(thick, radius * 2, radius * 2),
		CFrame.new(top - Vector3.new(0, thick / 2, 0)) * CFrame.Angles(0, 0, math.pi / 2), color, material)
end

function World.build()
	local model = Instance.new("Model")
	model.Name = "MathTramp"
	for seat = 1, Court.count do
		local court = Instance.new("Model")
		court.Name, court.Parent = "Court" .. seat, model
		local centre = Court.centre(seat)
		disk(court, "Rim", Court.netRadius + 1.5, 1.6, centre - Vector3.new(0, 0.5, 0), Color3.fromRGB(255, 138, 60))
		disk(court, "Net", Court.netRadius, 1, centre, Color3.fromRGB(46, 36, 84), Enum.Material.Fabric)
		for pad = 1, 3 do
			disk(court, "Pad" .. pad, Court.padRadius, 1, Court.pad(seat, pad) + Vector3.new(0, 0.3, 0), Court.colors[pad])
		end
	end
	-- Marks to pass, one for each stretch of a run, off the far edge: over the
	-- middle the camera runs into them.
	for i, height in { 90, 160, 240, 330 } do
		for seat = 1, Court.count do
			local ring = disk(model, "Sky" .. i, 1.6, 1.6, Court.centre(seat) + Vector3.new(0, height, -Court.netRadius), Color3.fromHSV(i / 5, 0.6, 1), Enum.Material.Neon)
			ring.CanCollide, ring.CanTouch, ring.Transparency = false, false, 0.25
		end
	end
	model.Parent = workspace
	return model
end

return World
