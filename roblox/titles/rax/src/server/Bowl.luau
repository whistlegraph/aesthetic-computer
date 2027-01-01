-- The raxbowl (rax/skate-bowl.mjs, bowl-walk.mjs, bowl-ship.mjs): a round marble court, a
-- quarter-pipe bank up to the coping, a walkway round it with a rail, and the sea it sails on.
-- Lengths here are rax's metres, with the court's top at 0. A stud is 0.3 m.
--
--   court     flat, 10.3 out from the middle
--   bank      3.3 wide, rising 4.1 along an arc of 1.4 rad, in 8 cone rings of 96 sides
--   coping    flat from the lip, 13.6, to the roof's edge, 14
--   walk      from 14 to 16.4 at the lip's height, with a rail 1 high at 16.15
--   sea       its face 1.4 under the court
--   mat       the court's own trampoline, 3.6 out from its middle, flush with the marble
--             A KidLisp piece runs on its cloth, and the feet that land on it paint it (client/Tramp.luau).
local Bowl = {}
local METRE = 1 / 0.3
local SIDES, HALF = 96, 14
local COURT, BANK, LIP_HIGH, LIP_ANGLE = 10.3, 3.3, 4.1, 1.4
local WALK_OUT, WALK_THICK, RAIL_HIGH, RAIL_AT = HALF + 2.4, 0.22, 1, HALF + 2.15
local SEA = -1.4 -- the sea's face
-- The court's mat: its middle, its height, its radius, what a landing and a standing jump get back, and where a full return starts.
Bowl.SEA = SEA
Bowl.MAT = { x = 0, z = 0, y = 0, half = 3.6, back = 3, start = 7, edge = 0.15, span = 0.65 }
local marble, stone, steel, hull = Color3.fromHex("ece8e0"), Color3.fromHex("cfc9bd"), Color3.fromHex("8d939c"), Color3.fromHex("3b3f48")

-- The bank's rings: { radius, height }, as skate-bowl.mjs makes its profile.
local function profile()
	local rings = {}
	for i = 0, 8 do
		local a = i / 8 * LIP_ANGLE
		table.insert(rings, { COURT + BANK * math.sin(a) / math.sin(LIP_ANGLE), LIP_HIGH * (1 - math.cos(a)) / (1 - math.cos(LIP_ANGLE)) })
	end
	return rings
end
Bowl.profile = profile

-- How high the marble is at a distance from the middle, in metres.
function Bowl.height(r)
	if r <= COURT then return 0 end
	local rings = profile()
	for i = 2, #rings do
		local a, b = rings[i - 1], rings[i]
		if r <= b[1] then return a[2] + (b[2] - a[2]) * (r - a[1]) / (b[1] - a[1]) end
	end
	return LIP_HIGH
end

function Bowl.build(parent)
	local folder = Instance.new("Folder")
	folder.Name = "Bowl"
	local origin = CFrame.new() -- where the bowl being built stands
	local function slab(name, size, at, color, material)
		local p = Instance.new("Part")
		p.Name, p.Anchored, p.Size, p.CFrame, p.Color, p.Material = name, true, size * METRE, origin * at, color, material
		p.TopSurface, p.BottomSurface, p.Parent = Enum.SurfaceType.Smooth, Enum.SurfaceType.Smooth, folder
		return p
	end
	-- A slab of one ring at one side: from (r0, y0) to (r1, y1), its top on that line, `thick` under it.
	local function ring(name, r0, y0, r1, y1, thick, color, material)
		local run, rise = r1 - r0, y1 - y0
		local long, slope = math.sqrt(run * run + rise * rise), math.atan2(rise, run)
		local wide = 2 * r1 * math.tan(math.pi / SIDES) * 1.01
		for side = 1, SIDES do
			local at = CFrame.Angles(0, side / SIDES * 2 * math.pi, 0) * CFrame.new(0, (y0 + y1) / 2 * METRE, -(r0 + r1) / 2 * METRE)
				* CFrame.Angles(slope, 0, 0) * CFrame.new(0, -thick / 2 * METRE - (if rise == 0 and side % 2 == 0 then 0.01 else 0), 0)
			-- (Level slabs overlap their neighbours a little: every other one lies 3 mm lower, so no two faces share a plane.)
			slab(name, Vector3.new(wide, thick, long), at, color, material)
		end
	end

	-- The court is one disc. It is the room's floor, for the orders that speak of one.
	local court = Instance.new("Part")
	court.Name, court.Shape, court.Anchored = "Floor", Enum.PartType.Cylinder, true
	court.Size = Vector3.new(0.6, 2 * COURT + 0.1, 2 * COURT + 0.1) * METRE
	court.CFrame = CFrame.new(0, -0.3 * METRE, 0) * CFrame.Angles(0, 0, math.pi / 2)
	court.Color, court.Material, court.Parent = marble, Enum.Material.Marble, folder

	local rings = profile()
	for i = 2, #rings do
		ring("Bank", rings[i - 1][1], rings[i - 1][2], rings[i][1], rings[i][2], 0.3, marble, Enum.Material.Marble)
	end
	local lip = rings[#rings][1]
	ring("Coping", lip, LIP_HIGH, HALF, LIP_HIGH, 0.3, marble, Enum.Material.Marble)
	ring("Walk", HALF, LIP_HIGH, WALK_OUT, LIP_HIGH, WALK_THICK, stone, Enum.Material.Slate)
	-- The rail: a bar round the walk, on a post at every fourth side.
	ring("Rail", RAIL_AT - 0.04, LIP_HIGH + RAIL_HIGH, RAIL_AT + 0.04, LIP_HIGH + RAIL_HIGH, 0.08, steel, Enum.Material.Metal)
	for side = 1, SIDES, 4 do
		slab("Post", Vector3.new(0.08, RAIL_HIGH, 0.08), CFrame.Angles(0, side / SIDES * 2 * math.pi, 0) * CFrame.new(0, (LIP_HIGH + RAIL_HIGH / 2) * METRE, -RAIL_AT * METRE), steel, Enum.Material.Metal)
	end
	-- The hull under the walk, down into the sea, as rax paints its tub.
	local foot = SEA - 6
	local tall, wide = LIP_HIGH - 0.03 - foot, 2 * WALK_OUT * math.tan(math.pi / SIDES) * 1.01
	for side = 1, SIDES do
		slab("Hull", Vector3.new(wide, tall, 0.4), CFrame.Angles(0, side / SIDES * 2 * math.pi, 0) * CFrame.new(0, (foot + tall / 2) * METRE, -(WALK_OUT - 0.2) * METRE), hull, Enum.Material.Metal)
	end
	-- The court's mat: teal cloth in a dark drain ring (rax/trampoline-props.mjs), a little proud of the stones.
	local function disc(name, radius, high, color, material, solid)
		local d = Instance.new("Part")
		d.Name, d.Shape, d.Anchored, d.CanCollide = name, Enum.PartType.Cylinder, true, solid
		d.Size = Vector3.new(high, 2 * radius, 2 * radius) * METRE
		d.CFrame = origin * CFrame.new(0, -high / 2 * METRE, 0) * CFrame.Angles(0, 0, math.pi / 2)
		d.Color, d.Material, d.Parent = color, material, folder
		return d
	end
	origin = CFrame.new(0, 0.05 * METRE, 0)
	disc("Drain", Bowl.MAT.half + 0.14, 0.05, Color3.fromHex("081620"), Enum.Material.Metal, false)
	origin = CFrame.new(0, 0.058 * METRE, 0)
	disc("Mat", Bowl.MAT.half - 0.09, 0.05, Color3.fromHex("559b98"), Enum.Material.Fabric, false)

	-- The picture on the mat lies on a square of cloth that nothing touches (client/Tramp.luau draws on it).
	local cloth = Instance.new("Part")
	cloth.Name, cloth.Anchored, cloth.CanCollide, cloth.CanQuery, cloth.CanTouch, cloth.Transparency = "TrampInk", true, false, false, false, 1
	cloth.Size = Vector3.new(2 * Bowl.MAT.half * METRE, 0.05, 2 * Bowl.MAT.half * METRE)
	cloth.CFrame = CFrame.new(0, 0.064 * METRE, 0)
	cloth.Parent = folder
	folder:SetAttribute("Mat", `{Bowl.MAT.x} {Bowl.MAT.y} {Bowl.MAT.z} {Bowl.MAT.half} {Bowl.MAT.back} {Bowl.MAT.start} {Bowl.MAT.edge} {Bowl.MAT.span}`)
	origin = CFrame.new()
	folder.Parent = parent or workspace

	-- Under the sea's moving face (client/Surface.luau draws it) lies its dark deep, as far as a part reaches.
	local deep = Instance.new("Part")
	deep.Name, deep.Anchored, deep.CanCollide, deep.Size = "Deep", true, false, Vector3.new(2048, 2, 2048)
	deep.Position, deep.Color, deep.Material = Vector3.new(0, (SEA - 4.2) * METRE, 0), Color3.fromHex("07283a"), Enum.Material.SmoothPlastic
	deep.Parent = folder
	return folder
end

return Bowl
