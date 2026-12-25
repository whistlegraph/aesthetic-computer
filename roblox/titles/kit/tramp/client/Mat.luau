-- Draws the cloth a rider is on, and moves along with them: fans of triangles
-- that follow it. A smooth-shaded
-- mesh where Roblox lets the game make one, else two wedges a triangle. The
-- server's flat disks stay for everybody else's courts.
local AssetService = game:GetService("AssetService")
local Court = require(game.ReplicatedStorage.MathTramp.Court)
local Pixels = require(script.Parent:WaitForChild("Pixels"))
local Mat = {}
Mat.__index = Mat

local function wedge(parent, color)
	local w = Instance.new("WedgePart")
	w.Anchored, w.CanCollide, w.CanTouch, w.CanQuery, w.CastShadow = true, false, false, false, false
	w.Material, w.Color, w.Size, w.Parent = Enum.Material.SmoothPlastic, color, Vector3.new(0.2, 1, 1), parent
	return w
end
-- A triangle is two right triangles back to back on its longest side.
local function lay(tri, a, b, c)
	local ab, ac, bc = b - a, c - a, c - b
	local AB, AC, BC = ab:Dot(ab), ac:Dot(ac), bc:Dot(bc)
	if AB > AC and AB > BC then c, a = a, c elseif AC > BC and AC > AB then a, b = b, a end
	ab, ac, bc = b - a, c - a, c - b
	local right = ac:Cross(ab).Unit
	local up = bc:Cross(right).Unit
	local back = bc.Unit
	local height = math.abs(ab:Dot(up))
	tri[1].Size = Vector3.new(0.2, height, math.abs(ab:Dot(back)))
	tri[1].CFrame = CFrame.fromMatrix((a + b) / 2, right, up, back)
	tri[2].Size = Vector3.new(0.2, height, math.abs(ac:Dot(back)))
	tri[2].CFrame = CFrame.fromMatrix((a + c) / 2, -right, up, -back)
end

-- A mesh that is redrawn in place. Two unseen slivers hold its box still, so
-- the part keeps its scale and its middle while the cloth moves inside it.
-- A mesh that can still grow books far more of a phone's small mesh budget than
-- one that cannot, so what stays is a fixed-size copy.
local DEEP = 10
local function sheet(parent, color, radius, points, tris)
	local mesh = AssetService:CreateEditableMesh()
	for _, y in { -DEEP, DEEP } do
		local a, b = mesh:AddVertex(Vector3.new(-radius, y, -radius)), mesh:AddVertex(Vector3.new(radius, y, radius))
		mesh:AddTriangle(a, b, mesh:AddVertex(Vector3.new(radius, y, radius)))
	end
	for _, p in points do p.vertex, p.normal = mesh:AddVertex(Vector3.new(p.dx, 0, p.dz)), mesh:AddNormal(Vector3.yAxis) end
	for _, t in tris do
		local a, b, c = points[t[1]], points[t[2]], points[t[3]]
		if (b.dz - a.dz) * (c.dx - a.dx) - (b.dx - a.dx) * (c.dz - a.dz) < 0 then b, c = c, b end
		mesh:SetFaceNormals(mesh:AddTriangle(a.vertex, b.vertex, c.vertex), { a.normal, b.normal, c.normal })
	end
	local fixed = AssetService:CreateEditableMeshAsync(Content.fromObject(mesh), { FixedSize = true })
	mesh:Destroy()
	assert(fixed, "no room for another mesh")
	-- The copy keeps the ids it was made from.
	for _, p in points do assert(fixed:GetPosition(p.vertex):FuzzyEq(Vector3.new(p.dx, 0, p.dz), 0.01), "the copy lost a point") end
	mesh = fixed
	local part = AssetService:CreateMeshPartAsync(Content.fromObject(mesh))
	part.Anchored, part.CanCollide, part.CanTouch, part.CanQuery, part.CastShadow = true, false, false, false, false
	part.Material, part.Color, part.Parent = Enum.Material.SmoothPlastic, color, parent
	return mesh, part
end

local function find(id) return workspace.MathTramp:WaitForChild("Court" .. id) end
function Mat.new(id, cloth)
	local court = find(id)
	local self = setmetatable({ id = id, cloth = cloth, centre = Court.centre(id), blocks = {}, points = {}, tris = {}, net = {}, sheets = {} }, Mat)
	local folder = Instance.new("Folder")
	folder.Name, folder.Parent = "Mat" .. id, workspace
	local function fan(x, z, radius, spokes, rings, lift, color, list, fine)
		if fine then spokes, rings = spokes * 2, rings * 2 end
		local points, tris = { { x = x, z = z, dx = 0, dz = 0, lift = lift } }, {}
		for ring = 1, rings do for s = 1, spokes do
			local turn, r = (s + ring / 2) / spokes * 2 * math.pi, radius * ring / rings
			local dx, dz = math.cos(turn) * r, math.sin(turn) * r
			table.insert(points, { x = x + dx, z = z + dz, dx = dx, dz = dz, lift = lift })
		end end
		local function at(ring, s) return if ring == 0 then 1 else 1 + (ring - 1) * spokes + (s - 1) % spokes + 1 end
		for ring = 1, rings do for s = 1, spokes do
			table.insert(tris, { at(ring - 1, s), at(ring, s), at(ring, s + 1) })
			if ring > 1 then table.insert(tris, { at(ring - 1, s), at(ring - 1, s + 1), at(ring, s + 1) }) end
		end end
		if fine then
			local mesh, part = sheet(folder, color, radius, points, tris)
			part.CFrame = CFrame.new(self.centre + Vector3.new(x, 0, z))
			table.insert(self.sheets, { mesh = mesh, points = points, part = part, x = x, z = z })
			if list then table.insert(list, part) end
			return
		end
		for _, t in tris do
			local one, two = wedge(folder, color), wedge(folder, color)
			table.insert(self.tris, { one, two, points[t[1]], points[t[2]], points[t[3]] })
			if list then table.insert(list, one); table.insert(list, two) end
		end
		for _, p in points do table.insert(self.points, p) end
	end
	local function fans(fine)
		fan(0, 0, Court.netRadius, 18, 4, 0, court.Net.Color, self.net, fine)
		for pad = 1, Court.pads(id) do
			local p = Court.pad(id, pad) - self.centre
			fan(p.X, p.Z, Court.padRadius(id), 14, 2, 0.45, Court.colors[pad], nil, fine)
		end
	end
	local ok, wrong = pcall(fans, true)
	if not ok then
		warn("Mat: no smooth mesh here, wedges instead: " .. tostring(wrong))
		folder:ClearAllChildren()
		for _, sheet in self.sheets do sheet.mesh:Destroy() end
		self.net, self.sheets = {}, {}
		fans(false)
	end
	-- The rim is a whole disk, and would show through a dent: draw it hollow.
	local bars, out = 36, Court.netRadius + 0.75
	for i = 1, bars do
		local block = Instance.new("Part")
		block.Anchored, block.CanCollide, block.CanTouch, block.CanQuery = true, false, false, false
		block.Material, block.Color, block.Size = Enum.Material.SmoothPlastic, court.Rim.Color, Vector3.new(1.6, 1.6, 2 * math.pi * out / bars + 0.3)
		block.Parent = folder
		self.blocks[i] = { part = block, place = CFrame.Angles(0, i / bars * 2 * math.pi, 0) * CFrame.new(out, -0.3, 0) }
	end
	self.pixels = Pixels.new(folder, id, cloth)
	self:move(id)
	return self
end
-- Stand in for the server's flat tramp here, and give the last one back.
function Mat:move(id)
	local function flat(which, seen)
		for _, part in find(which):GetChildren() do
			part.Transparency = if seen then 0 else 1
			if which == 0 then part.CanCollide = false end
		end
	end
	flat(self.id, true)
	flat(id, false)
	self.id, self.centre = id, Court.centre(id)
	local rim = find(id).Rim.Color
	for _, block in self.blocks do block.part.CFrame, block.part.Color = CFrame.new(self.centre) * block.place, rim end
	for _, sheet in self.sheets do sheet.part.CFrame = CFrame.new(self.centre + Vector3.new(sheet.x, 0, sheet.z)) end
	self.cloth:settle()
	self.pixels:move(id)
	self:draw(true)
end
function Mat:paint(color, material)
	for _, part in self.net do part.Color, part.Material = color, material end
	self.pixels.gold = true
end
function Mat:draw(all)
	self.pixels:draw()
	if self.cloth.still and self.rested and not all then return end
	self.rested = self.cloth.still
	-- The slope over a whole node each way, so the light has no creases in it.
	local cloth, reach = self.cloth, self.cloth.gap * 0.75
	for _, sheet in self.sheets do for _, p in sheet.points do
		local y = cloth:height(p.x, p.z)
		if all or self.rested or math.abs(y - (p.y or 0)) > 0.004 then
			p.y = y
			sheet.mesh:SetPosition(p.vertex, Vector3.new(p.dx, y + p.lift, p.dz))
		end
		local n = Vector3.new(cloth:height(p.x - reach, p.z) - cloth:height(p.x + reach, p.z), 2 * reach, cloth:height(p.x, p.z - reach) - cloth:height(p.x, p.z + reach)).Unit
		if all or not p.n or (n - p.n).Magnitude > 0.01 then p.n = n; sheet.mesh:SetNormal(p.normal, n) end
	end end
	for _, p in self.points do
		local y = self.cloth:height(p.x, p.z) + p.lift
		p.moved = all or not p.y or math.abs(y - p.y) > 0.03 or self.rested
		if p.moved then p.y, p.at = y, self.centre + Vector3.new(p.x, y, p.z) end
	end
	for _, t in self.tris do
		local a, b, c = t[3], t[4], t[5]
		if a.moved or b.moved or c.moved then lay(t, a.at, b.at, c.at) end
	end
end
return Mat
