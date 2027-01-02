-- 🪞 What the bowl's glass shows (rax/glass.mjs; the room stands it up: server/Glass.luau).
--
-- rax draws the world a second time from the eye put through the glass's plane, into a picture the pane's
-- pixels read at their own place on the screen (glass.mjs:7-13, :206 glassCamera). Roblox draws the world once,
-- and has no mirror. What it has is a picture of its own on a face of a part (a ViewportFrame on a SurfaceGui),
-- with a camera of its own. So the glass is made the way rax's hall of mirrors was, by unfolding: copies of what
-- stands before the glass are put behind it, each through its plane, and the pane's picture looks at them from
-- the eye's own place, through the pane as through a window (shared/Glass.luau `frame`, `view`). The copies are
-- in the picture and nowhere else, so nothing of them is seen round the glass's sides.
--
--   the room    the court, the bank, the coping, the walk, the mat, the sea and the wave's water, as plain parts
--               in the stones' mean colour: made once for each side of the glass and never moved
--   bodies      every part of a body, at its own place through the glass, moved each frame. A copy is made part
--               by part from the body as it is (its clothes, its hat, the gun in its hand, the wings on its
--               back), so it is whole whenever the body is, and the eye's own body is in it in first person too
--   the eye     its camera is the eye's own, looking square at the glass's plane and slid over to the pane: the
--               pane's corners are the picture's corners from anywhere (tests/glass.luau)
--
-- Only what is on the eye's side of the glass is in it (glass.mjs:247 beyondGlass: what stands behind the glass
-- would stand between the glass's eye and the glass).
--
-- 🧮 The cost, held down (shared/Glass.luau FAR, NEAR, MOST, SIDES, PIXELS):
--   one picture, on the face the eye is before; none when the glass is off the screen, edge on, or over 30 m off
--   the room in it has 48 sides to the real one's 96: 8 rings of the bank, the coping and the walk, 480 slabs in
--   all and about half of them in the picture at once (the half on the eye's side), and six parts more
--   six bodies at the most, the nearest within 18 m of the glass, some 20 to 30 parts each: at the most about
--   180 parts moved a frame, each a dozen multiplications
--   the picture is 512 by 645 pixels, lit flat (a picture has no shadows)
-- Not measured on a console: see the report of 2027-01-01. `Look` on workspace.Glass turns it down by hand:
--   "off"     no picture: the glass is rax's plain silvered face (glass.mjs:113, its `plain` mesh)
--   "square"  the camera is aimed at the pane's middle and not slid: for a renderer that will not take a leaning camera
--
-- Not here, of rax's glass: its slow swell, its smudges that catch the sun and its two streaks of sheen
-- (glass.mjs:403-423: a pixel's own work, and a picture on a part has no shader); what is not a body or the bowl
-- (the horde, the heads, the obby's pads, boards and guns on the floor, the weather); the stones' own colours
-- and the mat's picture; the sky, which is one colour by the sun's height, the engine's sky being its own.
local Players, Run, Lighting = game:GetService("Players"), game:GetService("RunService"), game:GetService("Lighting")
local M = 1 / 0.3
local STONE = Color3.fromRGB(146, 142, 136) -- (the mean of the six stones: rax/flagstones.mjs, shared/Stones.luau PALETTE)
local KEPT = { SpecialMesh = true, BlockMesh = true, CylinderMesh = true, Decal = true, Texture = true, SurfaceAppearance = true }
local WORN = { Shirt = true, Pants = true, ShirtGraphic = true, BodyColors = true }

return function(shared)
	local Glass, Shapes, Tide = require(shared:WaitForChild("Glass")), require(shared:WaitForChild("Shapes")), require(shared:WaitForChild("Tide"))
	local player = Players.LocalPlayer
	local model = workspace:WaitForChild("Glass")
	local pane = model:WaitForChild("Pane")
	local S = Glass.STUDS
	local N, C = Vector3.new(S[1], S[2], S[3]), pane.Position -- (the way the north face looks, and the pane's middle)
	local wide, high, thick = pane.Size.X / 2, pane.Size.Y / 2, pane.Size.Z / 2
	local across = Vector3.yAxis:Cross(N)
	local corners = {}
	for _, x in { -wide, wide } do for _, y in { -high, high } do table.insert(corners, C + across * x + Vector3.yAxis * y) end end

	-- The picture, on the pane.
	local gui = Instance.new("SurfaceGui")
	gui.Name, gui.Adornee, gui.ResetOnSpawn, gui.Enabled = "RaxMirror", pane, false, false
	gui.SizingMode, gui.PixelsPerStud, gui.LightInfluence, gui.ClipsDescendants = Enum.SurfaceGuiSizingMode.PixelsPerStud, Glass.PIXELS, 0, true
	local picture = Instance.new("ViewportFrame")
	picture.Size, picture.BorderSizePixel = UDim2.fromScale(1, 1), 0
	picture.ImageColor3 = Color3.new(0.88, 0.94, 0.95) -- (silvered behind the glass: a little darker and greener than the world, glass.mjs:414)
	local eye = Instance.new("Camera")
	eye.Parent, picture.CurrentCamera = picture, eye
	-- (Its edge: a dark line where the glass goes into the rim, glass.mjs:427.)
	local edge = Instance.new("UIStroke")
	edge.Color, edge.Thickness, edge.Transparency, edge.Parent = Color3.new(0, 0, 0), 2, 0.5, picture
	picture.Parent = gui
	gui.Parent = player:WaitForChild("PlayerGui")

	-- A frame through the glass (shared/Glass.luau frame: a CFrame's numbers go by rows, its ways by columns).
	local function through(cf)
		local x, y, z, r00, r01, r02, r10, r11, r12, r20, r21, r22 = cf:GetComponents()
		local px, py, pz, ax, ay, az, bx, by, bz, cx, cy, cz = Glass.frame(S, x, y, z, r00, r10, r20, r01, r11, r21, r02, r12, r22)
		return CFrame.new(px, py, pz, ax, bx, cx, ay, by, cy, az, bz, cz)
	end
	local function north(at) return N:Dot(at) - S[4] end -- (studs north of the plane)

	-- 🏛️ The room in the glass: what of the bowl stands on one side of it (1 north, -1 south, 0 what lies under both).
	local function plain(into, size, at, color, material, shape)
		local p = Instance.new("Part")
		p.Anchored, p.CanCollide, p.CanQuery, p.CanTouch, p.CastShadow = true, false, false, false, false
		p.Size, p.Color, p.Material = size * M, color, material
		if shape then p.Shape = shape end
		p.TopSurface, p.BottomSurface = Enum.SurfaceType.Smooth, Enum.SurfaceType.Smooth
		p.CFrame, p.Parent = through(at), into
		return p
	end
	local function room(side)
		local into = Instance.new("Model")
		if side == 0 then
			local bowl, mat = Shapes.bowl, Shapes.mat
			local flat = CFrame.Angles(0, 0, math.pi / 2)
			-- (The court, the mat's drain and its cloth, and the sea: server/Bowl.luau.)
			plain(into, Vector3.new(0.6, 2 * bowl.court + 0.1, 2 * bowl.court + 0.1), CFrame.new(0, -0.3 * M, 0) * flat, STONE, Enum.Material.Slate, Enum.PartType.Cylinder)
			plain(into, Vector3.new(0.05, 2 * (mat.half + mat.ring), 2 * (mat.half + mat.ring)), CFrame.new(0, 0.025 * M, 0) * flat, Color3.fromHex("081620"), Enum.Material.Metal, Enum.PartType.Cylinder)
			plain(into, Vector3.new(0.05, 2 * (mat.half - 0.09), 2 * (mat.half - 0.09)), CFrame.new(0, 0.033 * M, 0) * flat, Color3.fromHex("559b98"), Enum.Material.Fabric, Enum.PartType.Cylinder)
			plain(into, Vector3.new(600, 1, 600), CFrame.new(0, (-1.4 - 0.5) * M, 0), Color3.fromRGB(12, 60, 90), Enum.Material.SmoothPlastic)
			return into
		end
		local sides, rings = Glass.SIDES, Shapes.bowl.rings
		-- A ring of slabs from (r0, y0) to (r1, y1), its top on that line (server/Bowl.luau ring), those on this side.
		local function ring(r0, y0, r1, y1, thickness, color, material)
			local run, rise = r1 - r0, y1 - y0
			local long, slope = math.sqrt(run * run + rise * rise), math.atan2(rise, run)
			local broad = 2 * r1 * math.tan(math.pi / sides) * 1.01
			for i = 1, sides do
				local at = CFrame.Angles(0, i / sides * 2 * math.pi, 0) * CFrame.new(0, (y0 + y1) / 2 * M, -(r0 + r1) / 2 * M)
					* CFrame.Angles(slope, 0, 0) * CFrame.new(0, -thickness / 2 * M, 0)
				if north(at.Position) * side > 0 then plain(into, Vector3.new(broad, thickness, long), at, color, material) end
			end
		end
		for i = 3, #rings, 2 do ring(rings[i - 2], rings[i - 1], rings[i], rings[i + 1], 0.3, STONE, Enum.Material.Slate) end
		ring(Shapes.bowl.lip, Shapes.bowl.high, Shapes.bowl.half, Shapes.bowl.high, 0.3, STONE, Enum.Material.Slate)
		ring(Shapes.walk.inner, Shapes.walk.y, Shapes.walk.outer, Shapes.walk.y, Shapes.walk.thick, Color3.fromHex("cfc9bd"), Enum.Material.Slate)
		-- 🌊 The wave's water on this side: a block from the plane out past the bowl's edge, which the bank hides the rest of.
		local water = plain(into, Vector3.new(34, 1, 17), CFrame.new(), Color3.fromRGB(12, 60, 90), Enum.Material.SmoothPlastic)
		water.Name, water.Transparency = "Water", 1
		return into
	end
	local rooms = { [0] = room(0), [1] = room(1), [-1] = room(-1) }
	rooms[0].Parent = picture
	-- The water's top is the pool's level (shared/Tide.luau), its colour the wave's dye in the sea's own.
	local foot = N * S[4] -- (the plane's nearest point to the middle)
	local function flood(side)
		local water = rooms[side]:FindFirstChild("Water")
		local cycle, age = Tide.now()
		local level = Tide.level(age)
		if level < 0.02 then water.Transparency = 1 return end
		local at = CFrame.fromMatrix(foot + N * (side * 8.5 * M) + Vector3.yAxis * (level / 2 * M), across, Vector3.yAxis)
		water.Size, water.CFrame, water.Transparency = Vector3.new(34, level, 17) * M, through(at), 0.35
		local ink = Tide.ink(cycle)
		local dye = Color3.fromRGB(bit32.rshift(ink, 16), bit32.band(bit32.rshift(ink, 8), 255), bit32.band(ink, 255))
		water.Color = Color3.fromRGB(12, 60, 90):Lerp(dye, Tide.dye(cycle, age, Glass.x, Glass.z))
	end

	-- 🧍 A body's copy: each of its parts as it is, with what is drawn on it, and the clothes a Humanoid wears.
	local twins = {} -- body → { model, pairs = { { its part, the copy } … }, dirty, links }
	local function drop(body)
		local twin = twins[body]
		if not twin then return end
		twins[body] = nil
		for _, link in twin.links do link:Disconnect() end
		twin.model:Destroy()
	end
	local function copy(body)
		local twin = { model = Instance.new("Model"), pairs = {}, links = {}, made = os.clock() }
		for _, thing in body:GetDescendants() do
			if thing:IsA("BasePart") then
				local was = thing.Archivable
				thing.Archivable = true
				local part = thing:Clone()
				thing.Archivable = was
				if part then
					for _, inner in part:GetDescendants() do
						if not KEPT[inner.ClassName] then pcall(inner.Destroy, inner) end
					end
					part.Anchored, part.CanCollide, part.CanQuery, part.CanTouch, part.Massless = true, false, false, false, true
					part.LocalTransparencyModifier = 0 -- (the eye's own body is put away in first person: its copy is not)
					part.CFrame, part.Parent = through(thing.CFrame), twin.model
					table.insert(twin.pairs, { thing, part })
				end
			elseif WORN[thing.ClassName] and thing.Parent == body then
				thing:Clone().Parent = twin.model
			end
		end
		-- (Clothes are drawn on parts that stand under a Humanoid. This one does nothing else.)
		local human = Instance.new("Humanoid")
		human.DisplayDistanceType, human.HealthDisplayType = Enum.HumanoidDisplayDistanceType.None, Enum.HumanoidHealthDisplayType.AlwaysOff
		human.RequiresNeck, human.BreakJointsOnDeath, human.EvaluateStateMachine = false, false, false
		human.Parent = twin.model
		local function stale(thing) if thing:IsA("BasePart") or WORN[thing.ClassName] then twin.dirty = true end end
		table.insert(twin.links, body.DescendantAdded:Connect(stale))
		table.insert(twin.links, body.DescendantRemoving:Connect(stale))
		twin.model.Parent = picture
		twins[body] = twin
		return twin
	end

	-- Who is in the glass, looked at four times a second (shared/Glass.luau pick).
	local side, picked = 0, 0
	local function pick(now)
		picked = now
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
		local keep = {}
		for _, i in Glass.pick(list, side) do keep[bodies[i]] = true end
		for body, twin in twins do
			-- (A body that has put something on or let it go is copied afresh, twice a second at the most.)
			if not keep[body] or not body.Parent or (twin.dirty and now - twin.made > 0.5) then drop(body) end
		end
		for body in keep do
			local twin = twins[body] or copy(body)
			-- (What is hidden or shown on the body, its colour and its size, are the copy's too.)
			for _, pair in twin.pairs do
				local from, to = pair[1], pair[2]
				if to.Transparency ~= from.Transparency then to.Transparency = from.Transparency end
				if to.Color ~= from.Color then to.Color = from.Color end
				if to.Size ~= from.Size then to.Size = from.Size end
			end
		end
		-- The light in the picture is the room's, through the glass; its sky is one colour, by the sun's height.
		local sun = Lighting:GetSunDirection()
		local lamp = if sun.Y >= 0 then sun else Lighting:GetMoonDirection()
		local sx, sy, sz = Glass.turned(S, -lamp.X, -lamp.Y, -lamp.Z)
		picture.LightDirection, picture.Ambient, picture.LightColor = Vector3.new(sx, sy, sz), Lighting.OutdoorAmbient, Color3.new(1, 1, 1):Lerp(Color3.new(0.25, 0.28, 0.4), math.clamp(-sun.Y * 4 + 0.5, 0, 1))
		picture.BackgroundColor3 = Color3.fromRGB(5, 6, 12):Lerp(Color3.fromRGB(141, 180, 232), math.clamp(sun.Y * 4 + 0.5, 0, 1))
		flood(side)
	end

	-- Whether any of the pane is on the screen.
	local function inSight(camera)
		local size = camera.ViewportSize
		local behind, left, right, over, under = 0, 0, 0, 0, 0
		for _, corner in corners do
			local at = camera:WorldToViewportPoint(corner)
			if at.Z <= 0 then behind += 1 else
				if at.X < 0 then left += 1 elseif at.X > size.X then right += 1 end
				if at.Y < 0 then over += 1 elseif at.Y > size.Y then under += 1 end
			end
		end
		if behind > 0 then return behind < 4 end
		return left < 4 and right < 4 and over < 4 and under < 4
	end

	local function clear()
		if not gui.Enabled then return end
		gui.Enabled = false
		for body in twins do drop(body) end
	end
	-- After the eye has been put where it is this frame (client/Gun.luau, at the last of the frame's steps).
	Run:BindToRenderStep("RaxMirror", Enum.RenderPriority.Last.Value + 1, function()
		local camera = workspace.CurrentCamera
		local look = model:GetAttribute("Look")
		if not camera or look == "off" or not pane.Parent then return clear() end
		local at = camera.CFrame.Position
		local deep = north(at)
		if math.abs(deep) < (Glass.THIN + Glass.thick / 2) * M or (at - C).Magnitude > Glass.FAR * M or not inSight(camera) then return clear() end
		local now = os.clock()
		local facing = if deep > 0 then 1 else -1
		if facing ~= side or not gui.Enabled then
			-- The face the eye is before has the picture, and that side's room is in it.
			if side ~= 0 then rooms[side].Parent = nil end
			side = facing
			rooms[side].Parent = picture
			gui.Face = if side > 0 then Enum.NormalId.Front else Enum.NormalId.Back
			for body in twins do drop(body) end
			gui.Enabled = true
			pick(now)
		elseif now - picked > 0.25 then
			pick(now)
		end
		-- The eye's view through the pane (shared/Glass.luau view).
		local n = N * side
		local middle, right = C + n * thick, Vector3.yAxis:Cross(n)
		if look == "square" then
			eye.CFrame = CFrame.lookAt(at, middle)
			eye.FieldOfView = math.clamp(math.deg(2 * math.atan(high / (at - middle).Magnitude)), 1, 120)
		else
			local fov, ax, ay, az, bx, by, bz, cx, cy, cz = Glass.view(at.X, at.Y, at.Z, middle.X, middle.Y, middle.Z, right.X, right.Y, right.Z, 0, 1, 0, n.X, n.Y, n.Z, wide, high, 120)
			if not fov then return clear() end
			eye.CFrame, eye.FieldOfView = CFrame.new(at.X, at.Y, at.Z, ax, bx, cx, ay, by, cy, az, bz, cz), fov
		end
		-- Every part of every body in it, where it is now.
		for body, twin in twins do
			if not body.Parent then twin.dirty = true end
			for _, pair in twin.pairs do
				local from = pair[1]
				if from.Parent then pair[2].CFrame = through(from.CFrame) end
			end
		end
	end)
end
