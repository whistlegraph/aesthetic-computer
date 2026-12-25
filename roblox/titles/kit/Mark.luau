-- Where the body will come down: a shadow in a bright ring, which closes in as the
-- landing comes. Red is a miss.
local ink, white, miss = Color3.fromRGB(20, 14, 48), Color3.new(1, 1, 1), Color3.fromRGB(255, 40, 60)
local function disk(color, material)
	local d = Instance.new("Part")
	d.Shape, d.Material, d.Color = Enum.PartType.Cylinder, material, color
	d.Anchored, d.CanCollide, d.CanTouch, d.CanQuery, d.CastShadow, d.Parent = true, false, false, false, false, workspace
	return d
end
local Mark = {}
-- → a function to place it: `left` seconds to go, `good` when there is something there.
function Mark.new(small)
	local ring, shadow = disk(white, Enum.Material.Neon), disk(ink, Enum.Material.SmoothPlastic)
	return function(place, left, good)
		local wide = small * (1 + 0.44 * math.clamp(left, 0, 3))
		ring.Size, shadow.Size, ring.Color = Vector3.new(0.2, wide, wide), Vector3.new(0.2, wide - 1.2, wide - 1.2), if good then white else miss
		ring.CFrame = CFrame.new(place) * CFrame.Angles(0, 0, math.pi / 2)
		shadow.CFrame = ring.CFrame + Vector3.new(0, 0.1, 0)
	end
end
return Mark
