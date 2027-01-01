--!native
-- 🪶 Meshes this screen can afford. A screen may hold only about seven editable meshes that can still grow,
-- however small, and a failed eighth is simply nil: the iris, the flame and the bells went missing that way.
-- A mesh of a fixed size is counted by its points instead, and some 150,000 of them fit. So a mesh is built
-- growing, then handed over as plain content, read back fixed, and the growing copy let go.
-- (Roblox: EditableMesh, "Memory limits" and "Fixed-size meshes". The counts were measured in a Studio play test.)
-- The fixed copy numbers its points and colours anew, and splits a point shared by faces of different colours.
-- So `fix` gives back a stand-in that takes the old numbers: each is found again by where it was.
local Assets = game:GetService("AssetService")
local Slim = {}

-- A new growing mesh. One that is refused is asked for again, while the others are handed over.
function Slim.new()
	for _ = 1, 150 do
		local ok, mesh = pcall(function() return Assets:CreateEditableMesh() end)
		if ok and mesh then return mesh end
		task.wait(0.1)
	end
	error("no editable mesh to be had")
end

local function key(p) return string.format("%d,%d,%d", math.round(p.X * 1000), math.round(p.Y * 1000), math.round(p.Z * 1000)) end

-- → { mesh = the mesh to make a part of, SetPosition, SetColor }, by the growing mesh's own ids
function Slim.fix(mesh)
	local plain = { mesh = mesh }
	function plain:SetPosition(v, p) mesh:SetPosition(v, p) end
	function plain:SetColor(c, color) mesh:SetColor(c, color) end
	local ok, result, content = pcall(function() return Assets:CreateDataModelContentAsync(Content.fromObject(mesh)) end)
	if not ok or result ~= Enum.CreateContentResult.Success then return plain end
	-- (Where each old point and each old face's colours were.)
	local places, faces = {}, {}
	for _, v in mesh:GetVertices() do
		local k = key(mesh:GetPosition(v))
		places[k] = places[k] or {}
		table.insert(places[k], v)
	end
	local function corners(m, f)
		local vs, ks = m:GetFaceVertices(f), {}
		for i, v in vs do ks[i] = key(m:GetPosition(v)) end
		local sorted = table.clone(ks)
		table.sort(sorted)
		return table.concat(sorted, ";"), ks
	end
	for _, f in mesh:GetFaces() do
		local name, ks = corners(mesh, f)
		local cs = mesh:GetFaceColors(f)
		faces[name] = faces[name] or {}
		for i, k in ks do faces[name][k] = cs[i] end
	end
	-- Several meshes are made at once as the room comes up, and each holds its growing copy until its fixed one
	-- exists, so a refusal here is often only the crowd: ask again for a while before keeping the growing one.
	local made, fixed = false, nil
	for try = 1, 12 do
		made, fixed = pcall(function() return Assets:CreateEditableMeshAsync(content, { FixedSize = true }) end)
		if made and fixed then break end
		task.wait(0.5 + try * 0.15)
	end
	if not made or not fixed then return plain end
	local points, inks, seen = {}, {}, {}
	for _, v in fixed:GetVertices() do
		for _, old in places[key(fixed:GetPosition(v))] or {} do
			points[old] = points[old] or {}
			table.insert(points[old], v)
		end
	end
	for _, f in fixed:GetFaces() do
		local name, ks = corners(fixed, f)
		local was, cs = faces[name], fixed:GetFaceColors(f)
		if was then
			for i, k in ks do
				local old, new = was[k], cs[i]
				if old and not seen[new] then
					seen[new] = true
					inks[old] = inks[old] or {}
					table.insert(inks[old], new)
				end
			end
		end
	end
	mesh:Destroy()
	local slim = { mesh = fixed }
	function slim:SetPosition(v, p)
		local to = points[v]
		if to then for _, n in to do fixed:SetPosition(n, p) end end
	end
	function slim:SetColor(c, color)
		local to = inks[c]
		if to then for _, n in to do fixed:SetColor(n, color) end end
	end
	return slim
end

return Slim
