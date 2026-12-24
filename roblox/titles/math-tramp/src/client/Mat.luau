-- Draws a rider's own cloth: fans of triangles that follow it, each made of two
-- wedges. The server's flat disks stay for everybody else's courts.
local Court = require(game.ReplicatedStorage.MathTramp.Court)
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

function Mat.new(court, seat, cloth)
	local self = setmetatable({ cloth = cloth, centre = Court.centre(seat), points = {}, tris = {}, net = {} }, Mat)
	local folder = Instance.new("Folder")
	folder.Name, folder.Parent = "Mat", court
	local function fan(x, z, radius, spokes, rings, lift, color, list)
		local first = #self.points
		table.insert(self.points, { x = x, z = z, lift = lift })
		for ring = 1, rings do for s = 1, spokes do
			local turn, r = (s + ring / 2) / spokes * 2 * math.pi, radius * ring / rings
			table.insert(self.points, { x = x + math.cos(turn) * r, z = z + math.sin(turn) * r, lift = lift })
		end end
		local function at(ring, s) return if ring == 0 then first + 1 else first + 1 + (ring - 1) * spokes + (s - 1) % spokes + 1 end
		local function tri(a, b, c)
			local t = { wedge(folder, color), wedge(folder, color), a, b, c }
			table.insert(self.tris, t)
			if list then table.insert(list, t) end
		end
		for ring = 1, rings do for s = 1, spokes do
			tri(at(ring - 1, s), at(ring, s), at(ring, s + 1))
			if ring > 1 then tri(at(ring - 1, s), at(ring - 1, s + 1), at(ring, s + 1)) end
		end end
	end
	fan(0, 0, Court.netRadius, 18, 4, 0, court.Net.Color, self.net)
	for pad = 1, 3 do
		local p = Court.pad(seat, pad) - self.centre
		fan(p.X, p.Z, Court.padRadius, 14, 2, 0.45, Court.colors[pad])
	end
	-- The body rides the cloth, so nothing flat may stop it first.
	for _, part in court:GetChildren() do
		if part:IsA("BasePart") then
			part.CanCollide = false
			part.Transparency = 1
		end
	end
	-- The rim is a whole disk, and would show through a dent: draw it hollow.
	local bars, out = 36, Court.netRadius + 0.75
	for i = 1, bars do
		local block = Instance.new("Part")
		block.Anchored, block.CanCollide, block.CanTouch, block.CanQuery = true, false, false, false
		block.Material, block.Color, block.Size = Enum.Material.SmoothPlastic, court.Rim.Color, Vector3.new(1.6, 1.6, 2 * math.pi * out / bars + 0.3)
		block.CFrame = CFrame.new(self.centre) * CFrame.Angles(0, i / bars * 2 * math.pi, 0) * CFrame.new(out, -0.3, 0)
		block.Parent = folder
	end
	self:draw(true)
	return self
end
function Mat:paint(color, material)
	for _, t in self.net do for i = 1, 2 do t[i].Color, t[i].Material = color, material end end
end
function Mat:draw(all)
	if self.cloth.still and self.rested and not all then return end
	self.rested = self.cloth.still
	for _, p in self.points do
		local y = self.cloth:height(p.x, p.z) + p.lift
		p.moved = all or not p.y or math.abs(y - p.y) > 0.03 or self.rested
		if p.moved then p.y, p.at = y, self.centre + Vector3.new(p.x, y, p.z) end
	end
	for _, t in self.tris do
		local a, b, c = self.points[t[3]], self.points[t[4]], self.points[t[5]]
		if a.moved or b.moved or c.moved then lay(t, a.at, b.at, c.at) end
	end
end
return Mat
