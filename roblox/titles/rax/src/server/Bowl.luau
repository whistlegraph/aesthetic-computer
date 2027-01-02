-- The raxbowl (rax/skate-bowl.mjs, bowl-walk.mjs, bowl-ship.mjs): a round marble court, a
-- quarter-pipe bank up to the coping, a walkway round it with a rail, and the sea it sails on.
-- Lengths here are rax's metres, with the court's top at 0. A stud is 0.3 m.
-- The numbers are rax's own, out of shared/Shapes.luau (shapes.mjs writes it from rax's modules).
--
--   court     flat, 10.3 out from the middle
--   bank      3.3 wide, rising 4.1 along an arc of 1.4 rad, in 8 cone rings of 96 sides
--   coping    flat from the lip, 13.6, to the roof's edge, 14
--   walk      from 14 to 16.4 at the lip's height
--   rail      48 panes of glass 1 high on a circle at 16.15, open 0.18 under them (bowl-walk.mjs:188)
--   hull      what a swimmer meets: 96 posts on the tub's circle at the waterline (bowl-ship.mjs:664)
--   sea       its face 1.4 under the court
--
-- These parts are what the feet and the rounds meet. A screen that can make meshes draws the stones, the
-- deck and the tub itself and hides the parts under them (client/Surface.luau), so nothing is drawn twice.
--   mat       the court's own trampoline, 3.6 out from its middle, flush with the marble
--             A KidLisp piece runs on its cloth, and the feet that land on it paint it (client/Tramp.luau).
local Bowl = {}
local METRE = 1 / 0.3
local Shapes = require(game:GetService("ReplicatedStorage"):WaitForChild("Rax"):WaitForChild("Shapes"))
local SIDES, HALF = Shapes.bowl.sides, Shapes.bowl.half
local COURT, LIP_HIGH = Shapes.bowl.court, Shapes.bowl.high
local WALK_OUT, WALK_THICK = Shapes.walk.outer, Shapes.walk.thick
local Places = require(game:GetService("ReplicatedStorage").Rax:WaitForChild("Places")) -- (rax's own places: places.mjs)
local SEA = Places.sea -- the sea's face (bowl-ship.mjs:13 SHIP_SEA)
-- The court's mat: its middle, its height, its radius, what a landing and a standing jump get back, and where a full return starts.
Bowl.SEA = SEA
Bowl.MAT = { x = Places.mat.x, z = -Places.mat.z, y = Places.mat.y, half = Shapes.mat.half, back = Places.mat.back, start = Places.mat.start, edge = Places.mat.edge, span = Places.mat.span } -- (trampoline.mjs:8 BOWL_TRAMPOLINE, :310)
local marble, stone, hull = Color3.fromHex("ece8e0"), Color3.fromHex("cfc9bd"), Color3.fromHex("3b3f48")

-- The bank's rings: { radius, height }, as skate-bowl.mjs makes its profile.
local function profile()
	local rings = {}
	for i = 1, #Shapes.bowl.rings, 2 do table.insert(rings, { Shapes.bowl.rings[i], Shapes.bowl.rings[i + 1] }) end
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
	-- The rail (bowl-walk.mjs:186 panels, :218 glassPanels): frameless panes of glass on the rail's circle, a hand
	-- apart at each joint and open under them. A pane is seen and not met. What is met is rax's own rail, which
	-- stands from the deck to the pane's top (bowl-walk.mjs:133, :147 railStop), a little wider so no joint is open.
	-- (rax tints a pane by the sky it mirrors, an eighth to three quarters there: here it is its edge's green, a quarter there.)
	local panes = Shapes.panes
	for i = 1, #panes, 6 do
		local x, z, wide, thick, low, high = panes[i], -panes[i + 1], panes[i + 2], panes[i + 3], panes[i + 4], panes[i + 5]
		local out = Vector3.new(x, 0, z).Unit
		local function pane(name, bottom, size)
			local at = Vector3.new(x, (bottom + high) / 2, z) * METRE
			return slab(name, size, CFrame.lookAt(at, at + out), Color3.fromHex("89dcd5"), Enum.Material.SmoothPlastic)
		end
		-- (The glass is a little inside its polished edges, which the screen draws on it: no face of the two is shared.)
		local glass = pane("Pane", low, Vector3.new(wide - 0.02, high - low - 0.02, thick - 0.012))
		glass.Transparency, glass.CanCollide, glass.CanQuery, glass.CanTouch, glass.CastShadow = 0.75, false, false, false, false
		pane("Rail", LIP_HIGH, Vector3.new(wide + 0.06, high - LIP_HIGH, thick)).Transparency = 1
	end
	-- The hull, which is what a swimmer meets under the bowl: rax's square posts shoulder to shoulder on the tub's
	-- circle at the waterline (bowl-ship.mjs:664). Here they stand on up to the deck's underside and down past
	-- the keel, so nothing swims in under the court. The tub that is seen is drawn by the screen (client/Surface.luau);
	-- where it cannot, these dark posts are seen, well inside the deck's edge, and share no face with it.
	local foot = SEA - 6
	local tall = LIP_HIGH - WALK_THICK - 0.05 - foot -- (a hand short of the deck's underside)
	for side = 1, Shapes.hull.posts do
		slab("Hull", Vector3.new(Shapes.hull.side, tall, Shapes.hull.side), CFrame.Angles(0, side / Shapes.hull.posts * 2 * math.pi, 0) * CFrame.new(0, (foot + tall / 2) * METRE, -Shapes.hull.radius * METRE), hull, Enum.Material.Metal)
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
