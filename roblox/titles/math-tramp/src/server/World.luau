local Court = require(game.ReplicatedStorage.MathTramp.Court)
local World = {}

-- A cylinder's length runs along X, so it is stood up on end.
local function disk(parent, name, radius, thick, top, color, material)
	local p = Instance.new("Part")
	p.Name, p.Shape, p.Size, p.Color = name, Enum.PartType.Cylinder, Vector3.new(thick, radius * 2, radius * 2), color
	p.CFrame = CFrame.new(top - Vector3.new(0, thick / 2, 0)) * CFrame.Angles(0, 0, math.pi / 2)
	p.Material, p.Anchored, p.CastShadow, p.Parent = material or Enum.Material.SmoothPlastic, true, false, parent
	return p
end

function World.build()
	local model = Instance.new("Model")
	model.Name = "MathTramp"
	local function tramp(id, color)
		local court = Instance.new("Model")
		court.Name, court.Parent = "Court" .. id, model
		local centre = Court.centre(id)
		disk(court, "Rim", Court.netRadius + 1.5, 1.6, centre - Vector3.new(0, 0.5, 0), color)
		disk(court, "Net", Court.netRadius, 1, centre, Color3.fromRGB(46, 36, 84), Enum.Material.Fabric)
		for pad = 1, Court.pads(id) do
			disk(court, "Pad" .. pad, Court.padRadius(id), 1, Court.pad(id, pad) + Vector3.new(0, 0.3, 0), Court.colors[pad])
		end
		-- Riders land on the cloth their own screen draws; only the start holds a
		-- body up, until that is there.
		if id ~= 0 then for _, part in court:GetChildren() do part.CanCollide, part.CanTouch, part.CanQuery = false, false, false end end
	end
	tramp(0, Color3.fromRGB(255, 138, 60))
	for road = 1, Court.roads do for n = 1, Court.length do tramp(Court.id(road, n), Court.colors[road]) end end
	model.Parent = workspace
	return model
end

return World
