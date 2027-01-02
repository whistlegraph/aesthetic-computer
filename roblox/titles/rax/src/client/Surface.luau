-- What the bowl and the sea look like, drawn here as meshes (a server cannot make one for its clients).
--
--   stones   the marble's 550 stones (shared/Stones.luau), over the room's plain rings, which stay
--            under them as what the feet and the rounds meet
--            A stone a foot is on glows (client/Song.luau), by `Stones.light`.
--            They take rax's light: the bank is one smooth bend across its triangles, creased at the lip,
--            and the court and the coping are level (platform-material.mjs:68, skate-bowl.mjs:31).
--            rax lets a worn arris keep its own face. Here it takes the bend too and is told by its darker
--            ink alone: with a face of its own, Roblox's gloss made every joint on the bank a white hairline.
--   deck     the walk round the lip, the glass rail's polished edges and feet, and the tub down to the keel,
--            face for face as rax draws them (shared/Shapes.luau, which shapes.mjs writes from rax's own
--            drawWalk and paintShip). The room's Walk and Hull parts under them are hidden then.
--   sea      rax's swell (rax/bowl-ship.mjs): six trains of waves, each a cosine with its second
--            harmonic to sharpen the crest, on rings that widen away from the hull. Only heights
--            move. The colour is by the slope and the foam on a crest. It is stepped by the
--            server's clock, so every screen has the same sea.
--
-- A mesh made here needs the experience's "Allow Mesh / Image APIs" setting. Without it both are
-- made of parts instead: each stone's face a fan of wedges over the rings, which go dark as its
-- joints, and the sea a tile to each cell of its rings, laid to the swell's slope.
--
-- Not here yet: the hull's own heave and roll on the swell, and the breaker that floods the court.
local AssetService, Run, Players = game:GetService("AssetService"), game:GetService("RunService"), game:GetService("Players")
local METRE = 1 / 0.3
local SEA = -1.4
-- { height m, period s, bearing rad, sharp }
local SWELLS = { { 0.77, 11, 0.28, 0.08 }, { 0.46, 7.3, 1.96, 0.12 }, { 0.82, 5.2, -0.39, 0.28 }, { 0.48, 3.95, 0.81, 0.29 }, { 0.29, 3.16, -1.28, 0.31 }, { 0.18, 2.56, 0.18, 0.32 } }
local RINGS = { 0, 5, 9, 11, 12, 12.7, 13.3, 14, 14.8, 15.6, 16.5, 17.5, 18.6, 20, 21.5, 23, 24.6, 26.4, 28.4, 30.6, 33, 35.6, 38.6, 42, 46, 50.5, 55.5, 61, 67, 74, 82, 92, 104, 119, 138, 161, 190, 230, 300 }
local GLOW = Color3.fromRGB(255, 240, 170) -- a lit stone (a guess at rax's)
local SPOKES, SPEED = 56, 1.8 -- the tub's way through the water, m/s

-- → the mesh, its part, and the ids of its points and of their colours
local Slim = require(script.Parent:WaitForChild("Slim"))
-- `curve(point, middle)`: the way the ground's own bend faces at a point of a face whose middle is `middle`.
-- A face takes it at each corner, unless it leans more than a sixth of a turn off it, and then it keeps its
-- own. Without `curve` the mesh's points are smoothed as Roblox smooths them.
-- `flat`: every face keeps its own, as rax draws a model (paint.mjs `quad`).
local function make(points, colors, faces, name, uvs, curve, flat)
	local mesh = Slim.new()
	local normals, lit = {}, curve ~= nil or flat == true
	local function normal(n)
		local key = string.format("%d,%d,%d", math.round(n.X * 200), math.round(n.Y * 200), math.round(n.Z * 200))
		if not normals[key] then normals[key] = mesh:AddNormal(n) end
		return normals[key]
	end
	local vids, cids, uids = table.create(#points), table.create(#points), {}
	for i, p in points do
		vids[i] = mesh:AddVertex(p)
		cids[i] = mesh:AddColor(colors[i], 1)
		if uvs then uids[i] = mesh:AddUV(uvs[i]) end
	end
	for f = 1, #faces, 3 do
		local a, b, c = faces[f], faces[f + 1], faces[f + 2]
		local id = mesh:AddTriangle(vids[a], vids[b], vids[c])
		mesh:SetFaceColors(id, { cids[a], cids[b], cids[c] })
		if uvs then mesh:SetFaceUVs(id, { uids[a], uids[b], uids[c] }) end
		local own = (points[b] - points[a]):Cross(points[c] - points[a])
		if lit and own.Magnitude > 1e-7 then
			own = own.Unit
			-- (A mesh that will not take a normal is left to Roblox's own smoothing.)
			lit = pcall(function()
				local ids = {}
				for i, corner in { a, b, c } do
					local bend = if curve then curve(points[corner], (points[a] + points[b] + points[c]) / 3) else own
					ids[i] = normal(if own:Dot(bend) < 0.5 then own else bend)
				end
				mesh:SetFaceNormals(id, ids)
			end)
		end
	end
	mesh = Slim.fix(mesh) -- (client/Slim.luau: fixed in size, so it is counted by its points)
	local part = AssetService:CreateMeshPartAsync(Content.fromObject(mesh.mesh))
	part.Name, part.Anchored, part.CanCollide, part.CanQuery, part.CanTouch = name, true, false, false, false
	part.DoubleSided, part.Color, part.CastShadow = true, Color3.new(1, 1, 1), false
	return mesh, part, vids, cids
end

-- One triangle as two wedges.
local function triangle(a, b, c, color, parent)
	local ab, ac, bc = b - a, c - a, c - b
	local abd, acd, bcd = ab:Dot(ab), ac:Dot(ac), bc:Dot(bc)
	if abd > acd and abd > bcd then c, a = a, c elseif acd > bcd and acd > abd then a, b = b, a end
	ab, ac, bc = b - a, c - a, c - b
	local cross = ac:Cross(ab)
	if cross.Magnitude < 1e-4 then return end
	local right = cross.Unit
	local up, back = bc:Cross(right).Unit, bc.Unit
	local high = math.abs(ab:Dot(up))
	for _, half in { { (a + b) / 2, right, back, math.abs(ab:Dot(back)) }, { (a + c) / 2, -right, -back, math.abs(ac:Dot(back)) } } do
		local w = Instance.new("WedgePart")
		w.Anchored, w.CanCollide, w.CanQuery, w.CanTouch, w.CastShadow = true, false, false, false, false
		w.Material, w.Color = Enum.Material.SmoothPlastic, color
		w.Size = Vector3.new(0.1, high, half[4])
		w.CFrame = CFrame.fromMatrix(half[1], half[2], up, half[3])
		w.Parent = parent
	end
end

-- The swells, ready: each one's height, sharpness, turn rate, wave number, and how the tub's way shifts it.
local swells = {}
for i, s in SWELLS do
	local w = 2 * math.pi / s[2]
	local k = w * w / 9.81
	swells[i] = { h = s[1], sharp = s[4], w = w, k = k, kx = k * math.sin(s[3]), kz = k * math.cos(s[3]), way = k * math.cos(s[3]) * SPEED }
end
-- The sea at a point (rax's metres, off its level) → height, slope along x and z, and how much of a crest it is.
-- `spacing` is how far apart the sea is drawn there: a swell too short for it is left out.
local function sea(x, z, t, spacing)
	local y, dx, dz, crest = 0, 0, 0, 0
	for _, s in swells do
		local share = 1 - math.clamp((s.k * spacing - 0.9) / 1.6, 0, 1)
		if share > 0 then
			local phase = s.w * t + s.way * t + x * s.kx + z * s.kz
			local c, sine = math.cos(phase), math.sin(phase)
			local h = s.h * share
			y += h * (c + s.sharp * (c * c - 0.5))
			local slope = -h * sine * (1 + 2 * s.sharp * c)
			dx += s.kx * slope
			dz += s.kz * slope
			crest += h * s.k * c
		end
	end
	local foam = math.clamp((crest - 0.16) / 0.24, 0, 1)
	local light = 0.42 + 0.4 * dz + 0.3 * dx
	foam = foam * foam * (3 - 2 * foam)
	return y, dx, dz, Color3.new(math.clamp(0.04 + 0.72 * foam, 0, 1), math.clamp(0.17 + 0.46 * light + 0.53 * foam, 0, 1), math.clamp(0.29 + 0.45 * light + 0.4 * foam, 0, 1))
end

return function(shared)
	local notes = {}
	local function note(text)
		table.insert(notes, text)
		local tell = shared:FindFirstChild("Tell")
		if tell then tell:FireServer(table.concat(notes, " | ")) end
	end
	local bowl = workspace:WaitForChild("Bowl")

	-- The stones.
	local Stones, Shapes = require(shared:WaitForChild("Stones")), require(shared:WaitForChild("Shapes"))
	local HOLE = Shapes.mat.hole -- (the mat and the ring round it: rax/trampoline.mjs BOWL_TRAMPOLINE half + ring)
	-- The way the bank's own curve faces over a point of the mesh: up on the court, and leaning in by the
	-- quarter-pipe's grade from there to the lip and past it (skate-bowl.mjs:6 bowlGrade, :31 marbleNormalShader).
	local B = Shapes.bowl
	local sinLip, wide = math.sin(B.angle), B.lip - B.court
	local steep = B.high * sinLip / (wide * (1 - math.cos(B.angle)))
	local function curve(p, middle)
		-- (A face out past the lip is the coping's: level, so the lip is a crease.)
		if middle.X * middle.X + middle.Z * middle.Z > (B.lip * METRE) ^ 2 then return Vector3.yAxis end
		local r = math.sqrt(p.X * p.X + p.Z * p.Z)
		local sine = math.clamp((r / METRE - B.court) * sinLip / wide, 0, sinLip)
		local grade = steep * sine / math.sqrt(1 - sine * sine)
		if grade == 0 or r == 0 then return Vector3.yAxis end
		return Vector3.new(-grade * p.X / r, 1, -grade * p.Z / r).Unit
	end
	local ok, why = pcall(function()
		local made = Stones.build()
		local points, colors, sunk, low, high = {}, {}, {}, math.huge, -math.huge
		for i = 2, #made.points, 3 do low, high = math.min(low, made.points[i]), math.max(high, made.points[i]) end
		local middle = (low + high) / 2
		for i = 1, #made.points, 3 do
			-- (A point inside the mat's ring is drawn on the ring's own 64 sides: the stones stop there, on the
			-- line the ring is drawn to (client/Tramp.luau), and the cloth sinks in the hole.)
			local x, z, inside = Stones.rim(made.points[i], made.points[i + 2])
			table.insert(sunk, inside)
			table.insert(points, Vector3.new(x, made.points[i + 1] - middle, z) * METRE)
			table.insert(colors, Color3.new(made.colors[i], made.colors[i + 1], made.colors[i + 2]))
		end
		-- (A face wholly inside the ring is left out: drawn on the ring it would lie across the hole.)
		-- (🪞 Nor is the face of a silvered stone of the bank, where the room has hung the tiles' picture in the wall
		-- behind it: the stone is a hole the picture is seen through. shared/Glass.luau silvered; client/Mirror.luau)
		local silver = if bowl:GetAttribute("Silvered") then require(shared:WaitForChild("Glass")).silvered(made) else {}
		local faces = {}
		for i = 1, #made.faces, 3 do
			local a, b, c = made.faces[i], made.faces[i + 1], made.faces[i + 2]
			if not (sunk[a] and sunk[b] and sunk[c]) and not (silver[a] and silver[b] and silver[c]) then
				table.insert(faces, a)
				table.insert(faces, b)
				table.insert(faces, c)
			end
		end
		-- 🪨 The stones' mineral (rax/platform-material.mjs basaltPixels, the flagstone tile; flagstones.mjs
		-- flagstoneGround): one honed basalt tile of dark grains, pale flakes and a vein, 1.7 of it to the
		-- metre, turned a sixteenth of a half turn more on each stone, over the stone's own colour.
		-- (rax lays it by the bowl unrolled; here by the ground under the stone, so it is a little tight on the bank.)
		local uvs = table.create(#points, Vector2.zero)
		for n, cell in made.cells do
			local turn = (n % 16) * math.pi / 8
			local cos, sin = math.cos(turn), math.sin(turn)
			for id = cell.first, cell.first + cell.count - 1 do
				local x, z = made.points[id * 3 - 2] * 1.7, made.points[id * 3] * 1.7
				uvs[id] = Vector2.new(cos * x + sin * z, -sin * x + cos * z)
			end
		end
		-- The stones are three meshes, ring within ring, a third of the points each: one mesh of all 18,700
		-- faces was refused as a mesh of a fixed size, and kept one of the screen's few growing meshes for good
		-- (client/Slim.luau). A stone is whole in one of them, and two stones meet on the same points as before.
		-- (Each has four specks under the roof's edge, north, south, east and west, at the stones' lowest and
		-- highest: so all three have one box and lie on one middle. They are under the stones and inside the tub.)
		local PARTS = 3
		local order = table.clone(made.cells)
		table.sort(order, function(p, q) return p.x * p.x + p.z * p.z < q.x * q.x + q.z * q.z end)
		local group, taken = {}, 0
		for _, cell in order do
			local g = math.min(PARTS, taken * PARTS // #points + 1)
			for id = cell.first, cell.first + cell.count - 1 do group[id] = g end
			taken += cell.count
		end
		local parts, home, fixed = {}, {}, 0 -- `home[id]`: { its mesh, its colour there }
		for g = 1, PARTS do
			local own, ps, cs, us, fs = {}, {}, {}, {}, {}
			local function add(p, c, uv)
				table.insert(ps, p); table.insert(cs, c); table.insert(us, uv)
				return #ps
			end
			for id = 1, #points do
				if group[id] == g then own[id] = add(points[id], colors[id], uvs[id]) end
			end
			for f = 1, #faces, 3 do
				if group[faces[f]] == g then
					for k = f, f + 2 do table.insert(fs, own[faces[k]]) end
				end
			end
			local reach, dark = B.half * METRE, Color3.new(0, 0, 0)
			for _, at in { Vector3.new(reach, (high - middle) * METRE, 0), Vector3.new(-reach, (low - middle) * METRE, 0), Vector3.new(0, (low - middle) * METRE, reach), Vector3.new(0, (low - middle) * METRE, -reach) } do
				local inward, toward = at * Vector3.new(-0.001, 0, -0.001), Vector3.new(0, if at.Y > 0 then -0.02 else 0.02, 0)
				for _, p in { at, at + inward + toward, at + inward + toward + Vector3.new(0.01, 0, 0.01) } do table.insert(fs, add(p, dark, Vector2.zero)) end
			end
			local mesh, part, _, cids = make(ps, cs, fs, "Stones", us, curve)
			parts[g] = part
			if mesh.mesh.FixedSize then fixed += 1 end
			for id, mine in own do home[id] = { mesh, cids[mine] } end
		end
		pcall(function()
			local W = 256
			local tile, px = AssetService:CreateEditableImage({ Size = Vector2.new(W, W) }), buffer.create(W * W * 4)
			local function wave(x, y) return math.sin(2 * math.pi * x) * math.cos(2 * math.pi * y) end
			local function grainAt(x, y)
				local n = bit32.bxor((x + 417) * 374761393, (y + 129) * 668265263)
				n = bit32.band(n, 0xffffffff)
				n = bit32.bxor(n, bit32.rshift(n, 13))
				return ((n % 65536) * 1274126177 % 4294967296) / 4294967296
			end
			for y = 0, W - 1 do
				for x = 0, W - 1 do
					local u, v, grain = x / W, y / W, grainAt(x, y)
					local coal = wave(2 * u + wave(u, v) * 0.16, v) + 0.38 * wave(4 * u, 3 * v)
					local vein = math.max(0, 1 - math.abs(math.sin(2 * math.pi * (2 * u + v + 0.23 * wave(u, v) + 0.045 * wave(4 * u, 2 * v)))) * 18)
					local flake = if grain > 0.965 then 24 elseif grain < 0.085 then -15 else 0
					local gray = 79 + coal * 12 + grain * 14 + flake + vein * 24
					-- (rax's tile is about 212 where the stone is plain; here that is white, so a stone keeps its colour.)
					local value = (212 + (gray - 87) * 1.15) * 255 / 222
					local i = (y * W + x) * 4
					buffer.writeu8(px, i, math.clamp(math.floor(value + coal * 3), 0, 255))
					buffer.writeu8(px, i + 1, math.clamp(math.floor(value), 0, 255))
					buffer.writeu8(px, i + 2, math.clamp(math.floor(value - coal * 4), 0, 255))
					buffer.writeu8(px, i + 3, 255)
				end
			end
			tile:WritePixelsBuffer(Vector2.zero, Vector2.new(W, W), px)
			for _, part in parts do part.TextureContent = Content.fromObject(tile) end
		end)
		-- (The sea's patina, client/Sea.luau: every point's colour through `with`, from the stone as it was cut.)
		local cut = table.clone(colors)
		Stones.tint = function(with)
			for id = 1, #cut do
				colors[id] = with(made.points[id * 3 - 2], made.points[id * 3], cut[id])
				home[id][1]:SetColor(home[id][2], colors[id])
			end
		end
		Stones.light = function(cell, level)
			for id = cell.first, cell.first + cell.count - 1 do
				home[id][1]:SetColor(home[id][2], colors[id]:Lerp(GLOW, level * made.reach[id])) -- (1 its middle, 0.85 its face, 0.35 its joint)
			end
		end
		for _, part in parts do
			part.Material = Enum.Material.SmoothPlastic
			part.CFrame, part.Parent = CFrame.new(0, (middle + 0.004) * METRE, 0), bowl
		end
		-- The plain rings under them are not seen any more.
		for _, plain in bowl:GetChildren() do
			if plain.Name == "Floor" or plain.Name == "Bank" or plain.Name == "Coping" then plain.Transparency = 1 end
		end
		return `{made.stones} in {PARTS}, {fixed} of a fixed size`
	end)
	note(if ok then `stones {why}` else `stones failed: {why}`)
	if not ok then
		local fine, err = pcall(function()
			local made = Stones.build()
			local wedges = {}
			local folder = Instance.new("Folder")
			folder.Name, folder.Parent = "Stones", bowl
			for _, plain in bowl:GetChildren() do
				if plain.Name == "Floor" or plain.Name == "Bank" or plain.Name == "Coping" then plain.Color, plain.Material = Color3.fromHex("45423f"), Enum.Material.SmoothPlastic end
			end
			local lift = Vector3.new(0, 0.07, 0)
			local function at(id) return Vector3.new(made.points[id * 3 - 2], made.points[id * 3 - 1], made.points[id * 3]) * METRE + lift end
			-- (A stone's face is the triangles none of whose corners is a joint: its arris is left to the dark rings.)
			local owner = {}
			for _, cell in made.cells do
				for id = cell.first, cell.first + cell.count - 1 do owner[id] = cell.first end
			end
			local done = 0
			for f = 1, #made.faces, 3 do
				local a, b, c = made.faces[f], made.faces[f + 1], made.faces[f + 2]
				if math.min(made.reach[a], made.reach[b], made.reach[c]) < 0.85 then continue end
				local stone, ink = owner[a], if made.reach[b] < 1 then b else c
				local before = #folder:GetChildren()
				triangle(at(a), at(b), at(c), Color3.new(made.colors[ink * 3 - 2], made.colors[ink * 3 - 1], made.colors[ink * 3]), folder)
				wedges[stone] = wedges[stone] or {}
				local all = folder:GetChildren()
				for i = before + 1, #all do table.insert(wedges[stone], { all[i], all[i].Color }) end
				done += 1
				if done % 250 == 0 then task.wait() end
			end
			Stones.light = function(cell, level)
				for _, w in wedges[cell.first] or {} do w[1].Color = w[2]:Lerp(GLOW, level * 0.85) end
			end
			return done
		end)
		note(if fine then `stones as parts {err}` else `stones as parts failed: {err}`)
	end

	-- The deck, the rail's edges and the tub (shared/Shapes.luau): every face as rax draws it, flat, in its own ink
	-- (bowl-walk.mjs:160 drawWalk, :197 drawPanelEdges; bowl-ship.mjs:668 paintShip). It lies as the stones lie,
	-- and its inner edge is the 96 sides the stones stop on, so the two meet on one line.
	-- (rax lays its glowstone tile on the deck's top and its masonry tile on the outer face: here they are plain.)
	if ok then
		local fine, err = pcall(function()
			local points, colors, faces, low, high = {}, {}, {}, math.huge, -math.huge
			local sheets = { Shapes.deck, Shapes.glass, Shapes.tub }
			for _, sheet in sheets do
				for i = 2, #sheet.points, 3 do low, high = math.min(low, sheet.points[i]), math.max(high, sheet.points[i]) end
			end
			local middle = (low + high) / 2
			-- (A face has its own corners, so it has its own colours and its own light. rax's z is Roblox's -z, which
			-- turns a face over: its corners are taken the other way round, so its front is still its outside.)
			local function corner(x, y, z, ink)
				table.insert(points, Vector3.new(x, y - middle, -z) * METRE)
				table.insert(colors, ink)
				return #points
			end
			local function face(ids)
				for _, i in if ids[4] then { 1, 3, 2, 1, 4, 3 } else { 1, 3, 2 } do table.insert(faces, ids[i]) end
			end
			for _, sheet in sheets do
				for f = 1, #sheet.faces, 8 do
					local ids = {}
					for i = 0, 3 do
						local p = sheet.faces[f + i]
						if p > 0 then ids[i + 1] = corner(sheet.points[p * 3 - 2], sheet.points[p * 3 - 1], sheet.points[p * 3], Color3.fromHex(string.format("%06x", sheet.inks[sheet.faces[f + 4 + i]]))) end
					end
					face(ids)
				end
			end
			-- A shelf in the deck's own stone, 2 cm down, under the line where the stones meet the deck: the stones'
			-- last corners lie up to a millimetre short of the deck's straight edge (they are cut in the unrolled
			-- disc, flagstones.mjs:156), and what shows in so fine a joint is this and not the sea. (Not rax's.)
			local W, stone = Shapes.walk, Color3.fromHex(string.format("%06x", Shapes.deck.inks[Shapes.deck.faces[5]]))
			for k = 0, B.sides - 1 do
				local a, b = k / B.sides * 2 * math.pi, (k + 1) / B.sides * 2 * math.pi
				local function at(angle, r) return corner(math.sin(angle) * r, W.y - 0.02, math.cos(angle) * r, stone) end
				face({ at(a, W.inner - 0.06), at(a, W.inner + 0.02), at(b, W.inner + 0.02), at(b, W.inner - 0.06) })
			end
			-- The same under the stones' edge at the mat, in the ring's dark ink (rax/trampoline-props.mjs): a stone's
			-- face that turns one of the hole's 64 corners cuts it a little short.
			local dark = Color3.fromHex("081620")
			for k = 0, Shapes.mat.sides - 1 do
				local a, b = k / Shapes.mat.sides * 2 * math.pi, (k + 1) / Shapes.mat.sides * 2 * math.pi
				local function at(angle, r) return corner(math.sin(angle) * r, -0.03, math.cos(angle) * r, dark) end
				face({ at(a, HOLE - 0.04), at(a, HOLE + 0.06), at(b, HOLE + 0.06), at(b, HOLE - 0.04) })
			end
			local _, part = make(points, colors, faces, "Deck", nil, nil, true)
			part.Material = Enum.Material.SmoothPlastic
			part.CFrame, part.Parent = CFrame.new(0, (middle + 0.004) * METRE, 0), bowl
			-- The room's own deck and hull under it are not seen any more. (They are still what is met.)
			for _, plain in bowl:GetChildren() do
				if plain.Name == "Walk" or plain.Name == "Hull" then plain.Transparency = 1 end
			end
			return #faces // 3
		end)
		note(if fine then `deck {err}` else `deck failed: {err}`)
	end

	-- The sea.
	local ok2, why2 = pcall(function()
		local points, colors, faces, flat = {}, {}, {}, {}
		local function add(x, z)
			table.insert(points, Vector3.new(x, 0, z) * METRE)
			table.insert(colors, Color3.fromRGB(12, 60, 90))
			table.insert(flat, { x, z })
			return #points
		end
		local rows = { { add(0, 0) } }
		for r = 2, #RINGS do
			local row = {}
			for s = 0, SPOKES - 1 do
				local a = s / SPOKES * 2 * math.pi
				row[s + 1] = add(math.sin(a) * RINGS[r], math.cos(a) * RINGS[r])
			end
			rows[r] = row
		end
		for s = 1, SPOKES do
			local next = s % SPOKES + 1
			for _, id in { rows[1][1], rows[2][s], rows[2][next] } do table.insert(faces, id) end
			for r = 2, #RINGS - 1 do
				for _, id in { rows[r][s], rows[r + 1][s], rows[r + 1][next], rows[r][s], rows[r + 1][next], rows[r][next] } do table.insert(faces, id) end
			end
		end
		-- (Two points far over and under it keep its box tall enough for the swell.)
		local counted = #points
		for _, y in { 12, -12 } do
			table.insert(points, Vector3.new(0, y, 0) * METRE)
			table.insert(colors, Color3.new(0, 0, 0))
		end
		local mesh, part, vids, cids = make(points, colors, faces, "Sea")
		part.Material, part.Transparency = Enum.Material.SmoothPlastic, 0
		part.CFrame, part.Parent = CFrame.new(0, SEA * METRE, 0), workspace

		local since, failed = 0, false
		Run.Heartbeat:Connect(function(dt)
			since += dt
			if since < 1 / 20 or failed then return end
			since = 0
			local t = workspace:GetServerTimeNow() % 86400
			local fine, err = pcall(function()
				for i = 1, counted do
					local x, z = flat[i][1], flat[i][2]
					local r = math.sqrt(x * x + z * z)
					local y, _, _, color = sea(x, z, t, math.max(0.8, r * 2 * math.pi / SPOKES))
					-- (Inside the hull the sea stays under the court.)
					if r < 14.2 then y = math.min(y, 1.05 + math.max(0, r - 11.8) * 1.7 - 2.4) end
					mesh:SetPosition(vids[i], Vector3.new(x, y, -z) * METRE)
					mesh:SetColor(cids[i], color)
				end
			end)
			if not fine then
				failed = true
				note(`sea step failed: {err}`)
			end
		end)
		return counted
	end)
	note(if ok2 then `sea {why2}` else `sea failed: {why2}`)
	if ok2 then return end
	local fine, err = pcall(function()
		local folder = Instance.new("Folder")
		folder.Name, folder.Parent = "Sea", workspace
		local TILES = 48
		local parts, cells, frames, shades = {}, {}, {}, {}
		for r = 8, #RINGS - 1 do -- (from the hull's side out)
			local near, far = RINGS[r], RINGS[r + 1]
			local mid = (near + far) / 2
			local wide = mid * 2 * math.pi / TILES
			for s = 0, TILES - 1 do
				local a = (s + 0.5) / TILES * 2 * math.pi
				local p = Instance.new("Part")
				p.Anchored, p.CanCollide, p.CanQuery, p.CanTouch, p.CastShadow = true, false, false, false, false
				p.Material, p.Size = Enum.Material.SmoothPlastic, Vector3.new(wide * 1.12, 0.9, (far - near) * 1.12) * METRE
				p.Parent = folder
				table.insert(parts, p)
				table.insert(cells, { x = math.sin(a) * mid, z = math.cos(a) * mid, spacing = math.max(wide, far - near) })
			end
		end
		local since = 0
		Run.Heartbeat:Connect(function(dt)
			since += dt
			if since < 1 / 20 then return end
			since = 0
			local t = workspace:GetServerTimeNow() % 86400
			for i, cell in cells do
				local y, dx, dz, color = sea(cell.x, cell.z, t, cell.spacing)
				local up = Vector3.new(-dx, 1, dz).Unit
				local out = Vector3.new(cell.x, 0, -cell.z).Unit
				local across = up:Cross(out).Unit
				frames[i] = CFrame.fromMatrix(Vector3.new(cell.x, SEA + y, -cell.z) * METRE - up * 0.45, across, up)
				local shade = math.floor(color.R * 24) * 625 + math.floor(color.G * 24) * 25 + math.floor(color.B * 24)
				if shades[i] ~= shade then
					shades[i] = shade
					parts[i].Color = color
				end
			end
			workspace:BulkMoveTo(parts, frames, Enum.BulkMoveMode.FireCFrameChanged)
		end)
		return #parts
	end)
	note(if fine then `sea as parts {err}` else `sea as parts failed: {err}`)
end
