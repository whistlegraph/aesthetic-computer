-- 🪞 What the bank's silvered stones show (rax/glass.mjs:146-261; the room hangs the sheet: server/Glass.luau).
-- 2027-01-01, @jeffrey: "the mirror looks bad there must be a more raytraced / optical / shader based way we can
-- do it", and then "embed it into the side of the bowl like rax right? or is that not possible in roblox".
--
-- rax silvers twelve stones of the north bank. They share one upright mirror in the wall behind them: the
-- world is drawn a second time from the eye put through that plane, and each pixel of a tile reads that drawing
-- at its own place on the screen (glass.mjs:10, :208, :410). Roblox draws the world once. It has no second
-- drawing to read, no shader of one's own, and no mirror: a part's Reflectance and its Glass are the sky's picture
-- only. What it has is a picture with a camera of its own on a flat face of a part (a ViewportFrame on a
-- SurfaceGui). So:
--
--   the holes    the twelve stones' faces are left out of the drawn marble (client/Surface.luau, by
--                shared/Glass.luau silvered), and a flat sheet hangs in the wall behind them (shared/Glass.luau back)
--   the picture  on that sheet: the room put through the upright mirror (`through`), seen from the eye's own
--                place through the sheet as through a window (shared/Glass.luau view). What a hole shows is
--                then what rax's pixel reads there: a point on a mirror is where what it reflects is seen.
--
-- In the picture:
--   the marble   the room's own three meshes of stones, made again as their mirror images: every stone, its
--                colour, its joints, its mineral, its bend. (A part can be turned and not turned inside out, so a
--                turned copy would have the stones of the other side. These are made point by point.) Cut back
--                to the bank's foot, as rax cuts it (shared/Glass.luau cut). Until they are made, and where they
--                cannot be, plain rings in the stones' mean colour.
--   the room     the walk, the rail's glass, the mat and its drain and its picture, the stones' plugs, the lip's
--                lit strips by night, the wave's water, the sea: each where it is through the mirror
--   bodies       a body's copy is the whole of it cloned at once, its own Humanoid with it, so its clothes, its
--                skin, its face and what it wears are drawn; then its joints are taken out and every part is put
--                where the body's own is, a frame at a time. The eye's own body is in it in first person too.
--   things       the horde, the heads, the boards and guns on the floor, the bells, the obby's pads, the ghosts,
--                a wing bag: the nearest few, the same way
--   the light    the room's own lamp, through the mirror, and the room's ambient; the sky a band from the air's
--                colour at the eye's own height to a deeper one overhead (a picture has no sky of its own)
--   the glass    a little darker and greener than the world (glass.mjs:415)
--
-- 🧮 The cost, held down (shared/Glass.luau FAR, NEAR, MOST, pixels):
--   one picture. None when the tiles are off the screen, the eye is past the mirror or over 30 m off
--   (glass.mjs:170 bankGlassVisible). A picture is drawn again only when its camera or something in it has
--   moved, so an eye that stands still before a still room pays nothing
--   the marble is the room's own 16,900 triangles again, less the cut; with the walk and the rest, some 250 parts
--   six bodies at the most and sixteen things, the nearest within 18 m, and no more than 500 parts of them
--   moved a frame: each a dozen multiplications
--   its pixels are by how far off the eye is: 1,020 by 600 within 9 m, two thirds of that to 18 m, less past it
-- `Look` on workspace.Glass turns it down by hand:
--   "off"     no picture: the sheet is rax's plain silvered face (glass.mjs:113)
--   "plain"   the marble in it is the plain rings, and the stones are not made again
--   "square"  the camera is aimed at the sheet's middle and not slid: for a renderer that will not take a leaning camera
-- and `Gain` there is how bright its light is to the room's (1 unless set: a picture's light is not the engine's).
--
-- Not here, of rax's glass: its slow swell, its smudges that catch the sun and its streaks of sheen
-- (glass.mjs:403-423: a pixel's own work); shadows (a picture has none); the mirror moved out to the water's
-- edge as the wave fills the bowl (glass.mjs:158 bankPlane); a stone's glow and the sea's patina on the stones
-- in it (the copy is of the stones as they were cut); the weather, blood and paint; and a body's own left and
-- right: each part is where its image is, but a part that is not the same on its two sides (a hat's badge, a
-- gun) is itself there and not its image.
local Players, Run, Lighting, Assets = game:GetService("Players"), game:GetService("RunService"), game:GetService("Lighting"), game:GetService("AssetService")
local M = 1 / 0.3
local STONE = Color3.fromRGB(146, 142, 136) -- (the mean of the six stones: rax/flagstones.mjs, shared/Stones.luau PALETTE)
local TINT = Color3.new(0.88, 0.94, 0.95) -- (silvered behind the glass: glass.mjs:415)
local SEA = Color3.fromRGB(12, 60, 90)
-- What of the bowl's own parts is made for the picture and not copied: the rings, the drawn meshes, the deep.
local MADE = { Floor = true, Bank = true, Coping = true, Walk = true, Hull = true, Rail = true, Deep = true, Stones = true, Deck = true, Sea = true, TrampInk = true }
local KEPT = { SpecialMesh = true, BlockMesh = true, CylinderMesh = true, Decal = true, Texture = true, SurfaceAppearance = true }
-- Where the things that move are kept (server/Horde.luau, Scheme.luau, Works.luau; client/Bells.luau, Obby.luau,
-- Ghosts.luau, Wings.luau), and how much of them the picture takes.
local FOLDERS, LOOSE = { "Horde", "Bodies", "Heads", "Works", "Bells", "Obby" }, { Ghost = true, WingBag = true }
local THINGS, BIG, PARTS = 16, 80, 500 -- things at once, the parts of the largest taken, and parts of copies in all
-- What a copy has no use for: what runs, sounds, shines, is written over it, or holds it together.
local GONE = { Sound = true, BillboardGui = true, SurfaceGui = true, ForceField = true, ParticleEmitter = true, Trail = true, Beam = true, Fire = true, Smoke = true, Sparkles = true,
	Highlight = true, Animator = true, AnimationController = true, ProximityPrompt = true, ClickDetector = true, TouchTransmitter = true, SelectionBox = true }

return function(shared)
	local Glass, Shapes, Tide, Stones = require(shared:WaitForChild("Glass")), require(shared:WaitForChild("Shapes")), require(shared:WaitForChild("Tide")), require(shared:WaitForChild("Stones"))
	local Slim = require(script.Parent:WaitForChild("Slim"))
	local player = Players.LocalPlayer
	local model = workspace:WaitForChild("Glass")
	local pane = model:WaitForChild("Pane")
	local bowl = workspace:WaitForChild("Bowl")
	local T, S = Glass.tile, Glass.BANK_STUDS
	-- The sheet: its face's middle, the ways across it, up it and out of its face, and half its breadth and height.
	local right, up, out = pane.CFrame.XVector, pane.CFrame.YVector, pane.CFrame.ZVector
	local wide, high = pane.Size.X / 2, pane.Size.Y / 2
	local middle = pane.Position + out * (pane.Size.Z / 2)
	local function studs(x, y, z) return Vector3.new(x, y, -z) * M end -- (rax's z is Roblox's -z)
	local corners = {}
	for _, c in Glass.BOX do table.insert(corners, studs(c[1], c[2], c[3])) end
	local heart = studs(0, T.h / 2, (T.near + T.plane) / 2) -- (the tiles' middle)

	-- The picture, on the sheet: the sky behind, the room over it.
	local gui = Instance.new("SurfaceGui")
	gui.Name, gui.Adornee, gui.Face, gui.ResetOnSpawn, gui.Enabled = "RaxMirror", pane, Enum.NormalId.Back, false, false
	gui.SizingMode, gui.PixelsPerStud, gui.LightInfluence, gui.ClipsDescendants = Enum.SurfaceGuiSizingMode.PixelsPerStud, Glass.pixels(0), 0, true
	local sky = Instance.new("Frame")
	sky.Size, sky.BorderSizePixel, sky.BackgroundColor3, sky.ZIndex = UDim2.fromScale(1, 1), 0, Color3.new(1, 1, 1), 1
	local band = Instance.new("UIGradient")
	band.Rotation, band.Parent = 90, sky
	sky.Parent = gui
	local picture = Instance.new("ViewportFrame")
	picture.Size, picture.BorderSizePixel, picture.BackgroundTransparency, picture.ZIndex = UDim2.fromScale(1, 1), 0, 1, 2
	picture.ImageColor3 = TINT
	local eye = Instance.new("Camera")
	eye.Parent, picture.CurrentCamera = picture, eye
	-- (Bodies stand in a world of their own in the picture, which is where a Humanoid's clothes are drawn.)
	local world = Instance.new("WorldModel")
	world.Parent = picture
	picture.Parent = gui
	gui.Parent = player:WaitForChild("PlayerGui")

	-- A frame through the mirror (shared/Glass.luau frame: a CFrame's numbers go by rows, its ways by columns).
	local function through(cf)
		local x, y, z, r00, r01, r02, r10, r11, r12, r20, r21, r22 = cf:GetComponents()
		local px, py, pz, ax, ay, az, bx, by, bz, cx, cy, cz = Glass.frame(S, x, y, z, r00, r10, r20, r01, r11, r21, r02, r12, r22)
		return CFrame.new(px, py, pz, ax, bx, cx, ay, by, cy, az, bz, cz)
	end
	-- Whether a part is wholly south of the mirror: what is north of it is behind it, and not in it (glass.mjs:257).
	local function before(part)
		return -part.Position.Z * 0.3 + math.max(part.Size.X, part.Size.Z) * 0.15 < T.plane
	end
	local function still(p)
		p.Anchored, p.CanCollide, p.CanQuery, p.CanTouch, p.CastShadow, p.Massless = true, false, false, false, false, true
	end

	-- 🏛️ The room in the picture.
	local room = Instance.new("Model")
	local function plain(into, size, at, color, material, shape)
		local p = Instance.new("Part")
		still(p)
		p.Size, p.Color, p.Material = size * M, color, material
		if shape then p.Shape = shape end
		p.TopSurface, p.BottomSurface = Enum.SurfaceType.Smooth, Enum.SurfaceType.Smooth
		p.CFrame, p.Parent = through(at), into
		return p
	end
	-- A ring of slabs from (r0, y0) to (r1, y1), its top on that line (server/Bowl.luau ring): those south of `north`.
	local function ring(into, r0, y0, r1, y1, thickness, color, material, north)
		local sides = Glass.SIDES
		local run, rise = r1 - r0, y1 - y0
		local long, slope = math.sqrt(run * run + rise * rise), math.atan2(rise, run)
		local broad = 2 * r1 * math.tan(math.pi / sides) * 1.01
		for i = 1, sides do
			local at = CFrame.Angles(0, i / sides * 2 * math.pi, 0) * CFrame.new(0, (y0 + y1) / 2 * M, -(r0 + r1) / 2 * M)
				* CFrame.Angles(slope, 0, 0) * CFrame.new(0, -thickness / 2 * M, 0)
			if -at.Position.Z * 0.3 < north then plain(into, Vector3.new(broad, thickness, long), at, color, material) end
		end
	end
	-- The plain marble: the court and the bank's rings, cut at the bank's foot. It is what is seen until the
	-- stones are made again, and for good where they cannot be.
	local rings = Instance.new("Model")
	do
		local B = Shapes.bowl
		plain(rings, Vector3.new(0.6, 2 * B.court + 0.1, 2 * B.court + 0.1), CFrame.new(0, -0.3 * M, 0) * CFrame.Angles(0, 0, math.pi / 2), STONE, Enum.Material.Slate, Enum.PartType.Cylinder)
		for i = 3, #B.rings, 2 do ring(rings, B.rings[i - 2], B.rings[i - 1], B.rings[i], B.rings[i + 1], 0.3, STONE, Enum.Material.Slate, T.wall - 0.5) end
		ring(rings, B.lip, B.high, B.half, B.high, 0.3, STONE, Enum.Material.Slate, T.wall - 0.5)
		rings.Parent = room
		-- The walk round the lip, what of it is south of the mirror; and the sea, from the mirror out.
		local W = Shapes.walk
		ring(room, W.inner, W.y, W.outer, W.y, W.thick, Color3.fromHex("cfc9bd"), Enum.Material.Slate, T.plane - 1.3)
		plain(room, Vector3.new(600, 1, 300), CFrame.new(studs(0, -1.4 - 0.5, T.plane - 150)), SEA, Enum.Material.SmoothPlastic)
	end
	-- 🌊 The wave's water in the bowl: a disc to where its level meets the bank (shared/Tide.luau).
	local water = plain(room, Vector3.new(1, 1, 1), CFrame.new(), SEA, Enum.Material.SmoothPlastic, Enum.PartType.Cylinder)
	water.Transparency = 1
	local function flood()
		local cycle, age = Tide.now()
		local level = Tide.level(age)
		if level < 0.02 then
			if water.Transparency ~= 1 then water.Transparency = 1 end
			return
		end
		local low, far = Shapes.bowl.court, Shapes.bowl.lip
		for _ = 1, 16 do
			local r = (low + far) / 2
			if Stones.height(r) < level then low = r else far = r end
		end
		water.Size, water.Transparency = Vector3.new(level, 2 * far, 2 * far) * M, 0.35
		water.CFrame = through(CFrame.new(0, level / 2 * M, 0) * CFrame.Angles(0, 0, math.pi / 2))
		local ink = Tide.ink(cycle)
		local dye = Color3.fromRGB(bit32.rshift(ink, 16), bit32.band(bit32.rshift(ink, 8), 255), bit32.band(ink, 255))
		water.Color = SEA:Lerp(dye, Tide.dye(cycle, age, 0, T.near))
	end
	room.Parent = picture

	-- 🪨 A mesh of the room's stones as its mirror image, cut at the bank's foot: each point put through (its z
	-- turned over; the part then stands twice the mirror's z off), each face taken the other way round, with
	-- its colours, its bend and its mineral. It is built growing, handed over as plain content and the growing
	-- one let go (client/Slim.luau), so it is held as an ordinary mesh. → the part, or nil
	local function image(part)
		local source = part.MeshContent.Object
		if not source then return nil end
		local lift = part.Position.Y
		local mesh = Slim.new()
		local fine, made = pcall(function()
		local points, inks, bends, lays, past = {}, {}, {}, {}, {}
		local far = Vector3.zero
		local function point(v)
			if not points[v] then
				local p = source:GetPosition(v)
				local x, y, z, cut = Glass.cut(p.X * 0.3, (p.Y + lift) * 0.3, -p.Z * 0.3)
				local at = Vector3.new(x * M, y * M - lift, z * M)
				far = far:Max(at:Abs())
				points[v], past[v] = mesh:AddVertex(at), cut
			end
			return points[v]
		end
		local function ink(c)
			if not inks[c] then inks[c] = mesh:AddColor(source:GetColor(c), 1) end
			return inks[c]
		end
		local function bend(n)
			if not bends[n] then
				local way = source:GetNormal(n)
				bends[n] = mesh:AddNormal(Vector3.new(way.X, way.Y, -way.Z))
			end
			return bends[n]
		end
		local function lay(u)
			if not lays[u] then lays[u] = mesh:AddUV(source:GetUV(u)) end
			return lays[u]
		end
		local lit, laid, done = true, true, 0
		for _, f in source:GetFaces() do
			local v = source:GetFaceVertices(f)
			if #v == 3 then
				local a, b, c = point(v[1]), point(v[2]), point(v[3])
				if not (past[v[1]] and past[v[2]] and past[v[3]]) then
					local face = mesh:AddTriangle(a, c, b)
					local cs = source:GetFaceColors(f)
					mesh:SetFaceColors(face, { ink(cs[1]), ink(cs[3]), ink(cs[2]) })
					-- (A mesh that will not give or take a bend is left to Roblox's own smoothing, and one with no mineral is plain.)
					if lit then
						lit = pcall(function()
							local ns = source:GetFaceNormals(f)
							mesh:SetFaceNormals(face, { bend(ns[1]), bend(ns[3]), bend(ns[2]) })
						end)
					end
					if laid then
						laid = pcall(function()
							local us = source:GetFaceUVs(f)
							mesh:SetFaceUVs(face, { lay(us[1]), lay(us[3]), lay(us[2]) })
						end)
					end
				end
			end
			done += 1
			if done % 1200 == 0 then task.wait() end
		end
		-- (Two specks in its box's far corners: the box is even about the mesh's own origin, so the part stands on it.)
		for _, side in { 1, -1 } do
			local corner = far * side
			mesh:AddTriangle(mesh:AddVertex(corner), mesh:AddVertex(corner - Vector3.new(0.02 * side, 0, 0)), mesh:AddVertex(corner - Vector3.new(0, 0, 0.02 * side)))
		end
		local content = Content.fromObject(mesh)
		local handed, result, fixed = pcall(function() return Assets:CreateDataModelContentAsync(content) end)
		local kept = handed and result == Enum.CreateContentResult.Success
		local made = Assets:CreateMeshPartAsync(if kept then fixed else content)
		if kept then mesh:Destroy() end
		still(made)
		made.DoubleSided, made.Color, made.Material = true, Color3.new(1, 1, 1), Enum.Material.SmoothPlastic
		pcall(function() made.TextureContent = part.TextureContent end)
		made.CFrame = CFrame.new(0, lift, -2 * T.plane * M)
		return made
		end)
		-- (One that could not be finished is let go: a screen has few growing meshes to hold.)
		if not fine then
			pcall(mesh.Destroy, mesh)
			error(made)
		end
		return made
	end
	-- The stones are made again once, when the tiles are first looked at and the room's own are there.
	local stones = "none" -- "none", "making", "made", "never"
	local function marble()
		if stones ~= "none" or model:GetAttribute("Look") == "plain" then return end
		local own = {}
		for _, child in bowl:GetChildren() do
			if child.Name == "Stones" and child:IsA("MeshPart") then table.insert(own, child) end
		end
		if #own == 0 then return end
		stones = "making"
		task.spawn(function()
			local made = {}
			for _, part in own do
				local fine, copy = pcall(image, part)
				if not fine or not copy then break end
				table.insert(made, copy)
				task.wait(0.2)
			end
			if #made == #own then
				for _, copy in made do copy.Parent = room end
				rings:Destroy()
				stones = "made"
			else
				for _, copy in made do copy:Destroy() end
				stones = "never"
			end
		end)
	end

	-- 🪑 What stands in the room and does not walk: the bowl's own parts that are not made above (the rail's
	-- glass, the mat, its drain, a stone's plug), and the lip's lit strips. Each is copied as it is and kept to it,
	-- looked at every two seconds. (A mesh is left out: it cannot be turned inside out, and none of them is the
	-- same on its two sides.)
	local fixtures, looked = {}, -math.huge -- its part → the copy
	local function fixture(part)
		return part:IsA("BasePart") and not part:IsA("MeshPart") and not MADE[part.Name] and part.Transparency < 1 and before(part)
	end
	local function furnish(now)
		looked = now
		local seen = {}
		local function take(part)
			if not fixture(part) then return end
			seen[part] = true
			local copy = fixtures[part]
			if not copy then
				local was = part.Archivable
				part.Archivable = true
				copy = part:Clone()
				part.Archivable = was
				if not copy then return end
				for _, inner in copy:GetDescendants() do
					if not KEPT[inner.ClassName] then pcall(inner.Destroy, inner) end
				end
				still(copy)
				copy.Parent = room
				fixtures[part] = copy
			end
			if copy.Transparency ~= part.Transparency then copy.Transparency = part.Transparency end
			if copy.Color ~= part.Color then copy.Color = part.Color end
			if copy.Size ~= part.Size then copy.Size = part.Size end
			local at = through(part.CFrame)
			if copy.CFrame ~= at then copy.CFrame = at end
		end
		for _, part in bowl:GetChildren() do take(part) end
		local lights = workspace:FindFirstChild("Light")
		if lights then
			for _, part in lights:GetChildren() do
				if part.Name == "Strip" then take(part) end
			end
		end
		for part, copy in fixtures do
			if not seen[part] then
				fixtures[part] = nil
				copy:Destroy()
			end
		end
	end
	-- The mat's picture (client/Tramp.luau draws it on a cloth over the mat): the same picture, on a cloth in the glass.
	local cloth
	local function paint()
		if cloth then return end
		local sheet = bowl:FindFirstChild("TrampInk")
		if not sheet then return end
		for _, own in player.PlayerGui:GetChildren() do
			if own:IsA("SurfaceGui") and own.Adornee == sheet then
				local label = own:FindFirstChildWhichIsA("ImageLabel", true)
				if not label then return end
				cloth = plain(room, sheet.Size * 0.3, sheet.CFrame, Color3.new(1, 1, 1), Enum.Material.SmoothPlastic)
				cloth.Transparency = 1
				local decal = Instance.new("Decal")
				decal.Face = Enum.NormalId.Top
				local fine = pcall(function() decal.TextureContent = label.ImageContent end)
				if fine then decal.Parent = cloth else cloth:Destroy() end
				return
			end
		end
	end

	-- 🧍 A copy of a body or of a thing: the whole of it cloned at once, so a body's own Humanoid, its clothes,
	-- its skin's colours, its face and what it wears come with it as they are (a new Humanoid is an R6 one, and
	-- draws no clothes on these limbs). Then what runs it and holds it together is taken out, and each of its
	-- parts is put where the body's own is. → { model, pairs = { { its part, the copy's, where it was } … } } or nil
	local twins, parts = {}, 0 -- what is copied → its copy; the parts of all the copies
	local function drop(thing)
		local twin = twins[thing]
		if not twin then return end
		twins[thing] = nil
		parts -= #twin.pairs
		for _, link in twin.links do link:Disconnect() end
		twin.model:Destroy()
	end
	local function copy(thing)
		local own = thing:GetDescendants()
		local count = if thing:IsA("BasePart") then 1 else 0
		for _, inner in own do
			if inner:IsA("BasePart") then count += 1 end
		end
		if count == 0 or count > BIG or parts + count > PARTS then return nil end
		-- (A body is not to be cloned until it is said to be, and nor is what is hung on it here.)
		local shut = {}
		local function open(inner)
			if not inner.Archivable then
				table.insert(shut, inner)
				inner.Archivable = true
			end
		end
		open(thing)
		for _, inner in own do open(inner) end
		local fine, clone = pcall(thing.Clone, thing)
		for _, inner in shut do inner.Archivable = false end
		if not fine or not clone then return nil end
		local theirs = clone:GetDescendants()
		if #theirs ~= #own then
			clone:Destroy()
			return nil
		end
		local twin = { model = clone, pairs = {}, links = {}, made = os.clock() }
		local human = clone:FindFirstChildOfClass("Humanoid")
		if human then
			human.RequiresNeck, human.BreakJointsOnDeath, human.EvaluateStateMachine = false, false, false
			human.DisplayDistanceType, human.HealthDisplayType = Enum.HumanoidDisplayDistanceType.None, Enum.HumanoidHealthDisplayType.AlwaysOff
		end
		local function pair(from, to)
			still(to)
			to.LocalTransparencyModifier = 0 -- (the eye's own body is put away in first person: its copy is not)
			table.insert(twin.pairs, { from, to, nil })
		end
		if thing:IsA("BasePart") then pair(thing, clone) end
		for i, inner in theirs do
			if inner:IsA("BasePart") then
				pair(own[i], inner)
			elseif GONE[inner.ClassName] or inner:IsA("JointInstance") or inner:IsA("Constraint") or inner:IsA("WeldConstraint") or inner:IsA("LuaSourceContainer") or inner:IsA("Light") then
				pcall(inner.Destroy, inner)
			end
		end
		local function stale(inner)
			if inner:IsA("BasePart") or inner:IsA("Clothing") or inner:IsA("Accessory") or inner:IsA("BodyColors") or inner:IsA("ShirtGraphic") then twin.dirty = true end
		end
		table.insert(twin.links, thing.DescendantAdded:Connect(stale))
		table.insert(twin.links, thing.DescendantRemoving:Connect(stale))
		clone.Parent = world
		parts += #twin.pairs
		twins[thing] = twin
		return twin
	end
	-- Where a thing is, for choosing: rax's x and z, or nil.
	local function place(thing)
		local at
		if thing:IsA("BasePart") then at = thing.Position
		elseif thing:IsA("Model") then
			local fine, pivot = pcall(thing.GetPivot, thing)
			at = fine and pivot.Position or nil
		end
		return at and at.X * 0.3, at and -at.Z * 0.3
	end

	-- What is in the glass, looked at four times a second (shared/Glass.luau crowd).
	local picked = -math.huge
	local function pick(now, at)
		picked = now
		local keep = {}
		local bodies, list = {}, {}
		for _, other in Players:GetPlayers() do
			local body = other.Character
			local root, human = body and body:FindFirstChild("HumanoidRootPart"), body and body:FindFirstChildOfClass("Humanoid")
			-- (The room's drone camera is not a body: nor is one in the Gib Shop, or one that has fallen.)
			if root and human and human.Health > 0 and not other:GetAttribute("Camera") and not other:GetAttribute("Shop") then
				table.insert(bodies, body)
				table.insert(list, { x = root.Position.X * 0.3, z = -root.Position.Z * 0.3, own = other == player })
			end
		end
		for _, i in Glass.crowd(list) do keep[bodies[i]] = true end
		local things, spots = {}, {}
		local function offer(thing)
			local x, z = place(thing)
			if x then
				table.insert(things, thing)
				table.insert(spots, { x = x, z = z })
			end
		end
		for _, name in FOLDERS do
			local folder = workspace:FindFirstChild(name)
			if folder then
				for _, thing in folder:GetChildren() do offer(thing) end
			end
		end
		for _, thing in workspace:GetChildren() do
			if LOOSE[thing.Name] then offer(thing) end
		end
		for _, i in Glass.crowd(spots, THINGS) do keep[things[i]] = true end
		for thing, twin in twins do
			-- (What has put something on or let it go is copied afresh, twice a second at the most.)
			if not keep[thing] or not thing.Parent or (twin.dirty and now - twin.made > 0.5) then drop(thing) end
		end
		for thing in keep do
			local twin = twins[thing] or copy(thing)
			if twin then
				-- (What is hidden or shown on it, its colour and its size, are the copy's too.)
				for _, pair in twin.pairs do
					local from, to = pair[1], pair[2]
					if to.Transparency ~= from.Transparency then to.Transparency = from.Transparency end
					if to.Color ~= from.Color then to.Color = from.Color end
					if to.Size ~= from.Size then to.Size = from.Size end
				end
			end
		end
		-- 💡 The light in the picture is the room's lamp, through the mirror, and the room's ambient.
		local gain = model:GetAttribute("Gain")
		gain = if type(gain) == "number" then gain else 1
		local sun = Lighting:GetSunDirection()
		local lamp = if sun.Y >= 0 then sun else Lighting:GetMoonDirection()
		local sx, sy, sz = Glass.turned(S, -lamp.X, -lamp.Y, -lamp.Z)
		local power = math.clamp(Lighting.Brightness / 3, 0.05, 1) * gain
		local shade, open = Color3.new(1, 1, 1):Lerp(Lighting.ColorShift_Top, 0.5), Lighting.OutdoorAmbient
		picture.LightDirection = Vector3.new(sx, sy, sz)
		picture.LightColor = Color3.new(math.min(1, shade.R * power), math.min(1, shade.G * power), math.min(1, shade.B * power))
		picture.Ambient = Color3.new(math.min(1, open.R * gain), math.min(1, open.G * gain), math.min(1, open.B * gain))
		-- 🌤️ The sky: the air's own colour at the eye's height (client/Light.luau keeps it the horizon's), deeper
		-- overhead by day and dark by night, seen through the glass as the rest is.
		local day = math.clamp(sun.Y * 4 + 0.5, 0, 1)
		local air = Lighting:FindFirstChildOfClass("Atmosphere")
		local horizon = if air then air.Color else Color3.fromRGB(5, 6, 12):Lerp(Color3.fromRGB(141, 180, 232), day)
		local zenith = Color3.fromRGB(3, 4, 10):Lerp(Color3.fromRGB(62, 118, 214), day)
		local top, foot = middle.Y + up.Y * high, middle.Y - up.Y * high
		local level = math.clamp((top - at.Y) / (top - foot), 0.02, 0.98) -- (how far down the sheet the eye's own height is)
		local steep = math.clamp(math.atan2(top - at.Y, math.max(1, (middle - at).Magnitude)) / 1.2, 0, 1)
		local function glassed(c) return Color3.new(c.R * TINT.R, c.G * TINT.G, c.B * TINT.B) end
		band.Color = ColorSequence.new({
			ColorSequenceKeypoint.new(0, glassed(horizon:Lerp(zenith, steep))),
			ColorSequenceKeypoint.new(level, glassed(horizon)),
			ColorSequenceKeypoint.new(1, glassed(horizon)),
		})
		local pixels = Glass.pixels((at - heart).Magnitude * 0.3)
		if gui.PixelsPerStud ~= pixels then gui.PixelsPerStud = pixels end
		flood()
		if now - looked > 2 then
			furnish(now)
			paint()
			marble()
		end
	end

	-- Whether any of the tiles' box is on the screen (glass.mjs:224 glassCrop's corners).
	local function inSight(camera)
		local size = camera.ViewportSize
		local behind, left, rightward, over, under = 0, 0, 0, 0, 0
		for _, corner in corners do
			local at = camera:WorldToViewportPoint(corner)
			if at.Z <= 0 then behind += 1 else
				if at.X < 0 then left += 1 elseif at.X > size.X then rightward += 1 end
				if at.Y < 0 then over += 1 elseif at.Y > size.Y then under += 1 end
			end
		end
		local all = #corners
		if behind > 0 then return behind < all end
		return left < all and rightward < all and over < all and under < all
	end

	-- Out of sight: no picture. The copies are kept four seconds more, so a glance away does not make them again.
	local hidden = 0
	local function clear()
		if gui.Enabled then
			gui.Enabled = false
			hidden = os.clock()
		elseif parts > 0 and os.clock() - hidden > 4 then
			for thing in twins do drop(thing) end
		end
	end
	-- Whether the stones are holes at all: on a screen that draws them as parts the sheet is behind the bank's rings.
	local holed, asked = false, -math.huge
	-- After the eye has been put where it is this frame (client/Gun.luau, at the last of the frame's steps).
	Run:BindToRenderStep("RaxMirror", Enum.RenderPriority.Last.Value + 1, function()
		local camera = workspace.CurrentCamera
		local look = model:GetAttribute("Look")
		if not camera or look == "off" or not pane.Parent then return clear() end
		if not holed then
			if os.clock() - asked < 2 then return end
			asked = os.clock()
			local drawn = bowl:FindFirstChild("Stones")
			holed = drawn ~= nil and drawn:IsA("MeshPart")
			if not holed then return end
		end
		local at = camera.CFrame.Position
		-- Before the sheet, south of the mirror and inside the roof's edge (glass.mjs:170 bankGlassVisible), near, and in sight.
		local deep, north = (at - middle):Dot(out), -at.Z * 0.3
		if deep < Glass.THIN * M or north > T.plane - Glass.THIN or north > Shapes.bowl.half or (at - heart).Magnitude > Glass.FAR * M or not inSight(camera) then return clear() end
		local now = os.clock()
		if not gui.Enabled then
			gui.Enabled = true
			pick(now, at)
		elseif now - picked > 0.25 then
			pick(now, at)
		end
		-- The eye's view through the sheet (shared/Glass.luau view).
		if look == "square" then
			eye.CFrame = CFrame.lookAt(at, middle)
			eye.FieldOfView = math.clamp(math.deg(2 * math.atan(high / (at - middle).Magnitude)), 1, 120)
		else
			local fov, ax, ay, az, bx, by, bz, cx, cy, cz = Glass.view(at.X, at.Y, at.Z, middle.X, middle.Y, middle.Z, right.X, right.Y, right.Z, up.X, up.Y, up.Z, out.X, out.Y, out.Z, wide, high, 120)
			if not fov then return clear() end
			local frame = CFrame.new(at.X, at.Y, at.Z, ax, bx, cx, ay, by, cy, az, bz, cz)
			if eye.CFrame ~= frame then eye.CFrame = frame end
			if eye.FieldOfView ~= fov then eye.FieldOfView = fov end
		end
		-- Every part of every copy, where its own is now: moved only if its own has.
		for thing, twin in twins do
			if not thing.Parent then twin.dirty = true end
			for _, pair in twin.pairs do
				local from = pair[1]
				local cf = from.CFrame
				if cf ~= pair[3] and from.Parent then
					pair[3] = cf
					pair[2].CFrame = through(cf)
				end
			end
		end
	end)
end
