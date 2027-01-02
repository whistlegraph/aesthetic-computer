-- 🪞 The bowl's glass (rax/glass.mjs; 2026-12-09, @jeffrey: "a standard 'glass mirror' in middle of bowl that
-- reflects everything … stand it by the mat"; 2027-01-01: "would be cool if we could have the mirror in the bowl
-- though"). A tall pane of silvered glass on the court, 4 m wide and 5 m tall, 6.6 m north of the mat's middle
-- and turned 66 degrees, in a rim of dark metal 0.08 m broad: a mirror on both its faces, solid as a wall
-- (glass.mjs:50 GLASS, :72 the solids, :115 glassMeshes). Its numbers are rax's own (shared/GlassBaked.luau).
--
-- Here it is only stood up: the pane and the four bars of its rim, which bodies and rounds meet. What it
-- shows is each screen's own to draw on it (client/Mirror.luau). With nothing drawn it is rax's `plain` face:
-- silvered grey (glass.mjs:113).
--
-- Not here: it does not break. In rax a round that meets it breaks it, and a body that slams into it at 16 mph
-- goes through it; it throws shards on the court and is whole again in 40 s (glass.mjs:20-37, :281 shardsFrom).
local Glass = {}
local M = 1 / 0.3

function Glass.build(shared)
	local G = require(shared.Glass)
	local model = Instance.new("Model")
	model.Name = "Glass"
	-- Its own frame: at its foot's middle, x along the pane (rax's way across it, glass.mjs:76 panePoint), y up,
	-- and its front the way its north face looks.
	local frame = CFrame.fromMatrix(Vector3.new(G.x, 0, -G.z) * M, Vector3.new(math.cos(G.yaw), 0, math.sin(G.yaw)), Vector3.yAxis)
	local function part(name, x0, x1, y0, y1, deep, color, material)
		local p = Instance.new("Part")
		p.Name, p.Anchored, p.Size = name, true, Vector3.new(x1 - x0, y1 - y0, deep) * M
		p.CFrame = frame * CFrame.new(Vector3.new((x0 + x1) / 2, (y0 + y1) / 2, 0) * M)
		p.Color, p.Material, p.CastShadow = Color3.fromHex(color), material, true
		p.TopSurface, p.BottomSurface, p.Parent = Enum.SurfaceType.Smooth, Enum.SurfaceType.Smooth, model
		return p
	end
	local half, left, right, low, high = G.w / 2, -G.w / 2 + G.rim, G.w / 2 - G.rim, G.rim, G.h - G.rim
	-- The faces: inside the rim. The rim: four bars, a centimetre deeper than the glass on either side (glass.mjs:129).
	local pane = part("Pane", left, right, low, high, G.thick, G.plain, Enum.Material.SmoothPlastic)
	pane.Reflectance = 0.3
	part("Rim", -half, left, 0, G.h, G.thick + 0.02, G.metal, Enum.Material.Metal)
	part("Rim", right, half, 0, G.h, G.thick + 0.02, G.metal, Enum.Material.Metal)
	part("Rim", left, right, 0, low, G.thick + 0.02, G.metal, Enum.Material.Metal)
	part("Rim", left, right, high, G.h, G.thick + 0.02, G.metal, Enum.Material.Metal)
	model.PrimaryPart = pane
	model.Parent = workspace
	return model
end

return Glass
