-- rax's trampoline (rax/trampoline.mjs trampolineContact): the mat in the middle of the court. A body is its own player's to throw, so the bounce is here.
--
--   a landing   gives back more the nearer the middle it lands: from a passive bounce at the rim
--               to the full return, and a run of good landings adds to it
--   a jump      from standing on the cloth goes higher than from marble
--   a duck      on the cloth winds it up, all of it in half a second, and letting go is thrown by it
--               (trampoline.mjs:299 charge, :302 pump, :248 'charged'; INPUT.md:489)
--   the count   every throw of a run is one more, said over the sight (client/Flip.luau); a run is over with
--               the feet on anything else, or the body out from over the cloth (trampoline.mjs:255, :327)
--
-- A KidLisp piece runs on the mat, and it is painted by the feet on it, as rax's KidLisp ink paints it
-- (rax/tramp-ink.mjs TRAMP_INK): a landing stamps a star, a sliding foot draws, a takeoff throws a
-- ring, and the whole picture swells outward and fades. That one program is ported by hand here:
-- no KidLisp runs in this room.
local Players, Run, Input = game:GetService("Players"), game:GetService("RunService"), game:GetService("UserInputService")
local METRE = 1 / 0.3
local SIDE, STEP = 40, 1 / 15 -- cells across the picture, and seconds between its steps
local clamp = math.clamp

return function()
	local Tide = require(game:GetService("ReplicatedStorage"):WaitForChild("Rax"):WaitForChild("Tide"))
	local me = Players.LocalPlayer
	local Gait = require(script.Parent:WaitForChild("Gait")) -- (what is said of this body to the flips: `mat`, `bounce`)
	local bowl = workspace:WaitForChild("Bowl")
	local function bed(name)
		local x, y, z, half, back, start, edge, span = string.match(bowl:GetAttribute(name) or "", "(%S+) (%S+) (%S+) (%S+) (%S+) (%S+) (%S+) (%S+)")
		return { x = tonumber(x), y = tonumber(y), z = tonumber(z), half = tonumber(half), back = tonumber(back), start = tonumber(start), edge = tonumber(edge), span = tonumber(span) }
	end
	local beds = { bed("Mat") }
	local tramp = beds[1]

	-- Which bed is under a point (metres), and how near its middle: 1 there, 0 at its rim.
	local function under(at)
		for _, b in beds do
			local r = math.sqrt((at.X - b.x) ^ 2 + (at.Z - b.z) ^ 2)
			if b.half and r < b.half and math.abs(at.Y - b.y) < 1.2 then return b, 1 - r / b.half end
		end
		return nil, 0
	end

	-- 🧵 The cloth (rax/trampoline.mjs Trampoline): seven by seven nodes, the outer ring pinned to the
	-- frame. Each inner node is sprung to rest and shares tension with its four neighbours. A disc is
	-- laid on that square by the elliptical map, so the rim is pinned at every bearing.
	local N, HALF = 7, tramp.half
	local TENSION, STIFF, DAMP, DIP, THUMP = 72, 46, 2.2, 0.42, 1.5
	local heights, speeds, forces = table.create(N * N, 0), table.create(N * N, 0), table.create(N * N, 0)
	local moving = false
	local function gridPoint(x, z)
		local dx, dz = x - tramp.x, z - tramp.z
		local far = math.max(HALF, math.sqrt(dx * dx + dz * dz))
		local u, v = dx / far, dz / far
		local function arm(p, q)
			return (math.sqrt(math.max(0, 2 + p * p - q * q + 2 * math.sqrt(2) * p)) - math.sqrt(math.max(0, 2 + p * p - q * q - 2 * math.sqrt(2) * p))) / 2
		end
		return clamp(3 + 3 * arm(u, v), 0, 6), clamp(3 + 3 * arm(v, u), 0, 6)
	end
	-- (The cloth is stepped in sixtieths and drawn by the frame: what is drawn is between its last two
	-- steps, `between` of the way, so a frame that falls between steps is not a jolt.)
	local before, between = table.create(N * N, 0), 1
	local function node(i, j)
		if i <= 0 or j <= 0 or i >= N - 1 or j >= N - 1 then return 0 end
		local k = j * N + i + 1
		return before[k] + (heights[k] - before[k]) * between
	end
	local function curve(p, q, r, s, t) -- (Catmull-Rom: through four nodes in a row, between the middle two)
		return q + 0.5 * t * (r - p + t * (2 * p - 5 * q + 4 * r - s + t * (3 * (q - r) + s - p)))
	end
	-- How far the cloth is from rest at a place, metres (down is less than 0).
	local function clothAt(x, z)
		if not moving then return 0 end
		local u, v = gridPoint(x, z)
		local i, j = math.floor(u), math.floor(v)
		local fa, fb = u - i, v - j
		local function row(n) return curve(node(i - 1, n), node(i, n), node(i + 1, n), node(i + 2, n), fa) end
		return clamp(curve(row(j - 1), row(j), row(j + 1), row(j + 2), fb), -DIP, 0.42)
	end
	-- A footprint loads several nodes; at the edge the pinned rail takes more of it.
	local function press(x, z, force)
		local u, v = gridPoint(x, z)
		for j = 1, N - 2 do
			for i = 1, N - 2 do
				local weight = math.max(0, 1 - math.sqrt((u - i) ^ 2 + (v - j) ^ 2) / 1.85)
				forces[j * N + i + 1] += weight * force
			end
		end
		moving = true
	end
	local function clothStep(dt)
		if not moving then return end
		table.move(heights, 1, N * N, 1, before)
		for j = 1, N - 2 do
			for i = 1, N - 2 do
				local k = j * N + i + 1
				local lap = heights[k - 1] + heights[k + 1] + heights[k - N] + heights[k + N] - 4 * heights[k]
				speeds[k] += dt * (TENSION * lap - STIFF * heights[k] - DAMP * speeds[k] + forces[k])
			end
		end
		local still = true
		for k = 1, N * N do
			forces[k] = 0
			heights[k] += speeds[k] * dt
			if heights[k] < -DIP or heights[k] > 0.42 then
				heights[k] = clamp(heights[k], -DIP, 0.42)
				speeds[k] *= -0.2
			end
			if math.abs(heights[k]) > 0.00045 or math.abs(speeds[k]) > 0.004 then still = false end
		end
		if still then
			moving = false
			for k = 1, N * N do heights[k], speeds[k], before[k] = 0, 0, 0 end
		end
	end

	-- The picture: SIDE by SIDE cells of colour. It is the colour of the cloth itself when the cloth
	-- can be a mesh (rax's mat: 3.51 of teal cloth, a band of springs, a dark drain ring), which then
	-- sinks and springs with the nodes. Without a mesh it lies flat, as squares on a sheet.
	local now, was = table.create(SIDE * SIDE * 3, 0), table.create(SIDE * SIDE * 3, 0)
	local TEAL = Color3.fromHex("559b98")
	local paint, shape -- paint(): the picture on to the cloth. shape(): the cloth to its nodes.
	-- The cloth's picture is a texture when the room allows one, and the cloth a mesh under it. The picture is
	-- 128 by 128 and the texture BLOCK times that, so its pixels stay square and hard under Roblox's smoothing.
	local BLOCK = 8
	local TEX = 128 * BLOCK
	local image, pixels, roz, resize = nil, nil, nil, nil
	local meshed = pcall(function()
		local Assets = game:GetService("AssetService")
		local RINGS, SPOKES, CLOTH = 16, 64, HALF - 0.09 -- (rax/trampoline-props.mjs bowlBed: 16 rings of 64, the cloth out to the springs)
		local SCREEN = 0xdb / 255 -- (under white, so the lit side of a dent has somewhere to go)
		image = Assets:CreateEditableImage({ Size = Vector2.new(TEX, TEX) })
		pixels = buffer.create(TEX * TEX * 4)
		local Slim = require(script.Parent:WaitForChild("Slim"))
		local mesh = Slim.new()
		local spots = {}
		local function add(x, z, free)
			table.insert(spots, { x = x, z = z, free = free, v = mesh:AddVertex(Vector3.new(x, 0, z) * METRE), uv = mesh:AddUV(Vector2.new(0.5 + x / (2 * CLOTH), 0.5 + z / (2 * CLOTH))), c = mesh:AddColor(Color3.new(SCREEN, SCREEN, SCREEN), 1) })
			return #spots
		end
		local rows = { { add(0, 0, true) } }
		for ring = 1, RINGS do
			local row, radius = {}, CLOTH * ring / RINGS
			for s = 0, SPOKES - 1 do
				local a = s / SPOKES * 2 * math.pi
				row[s + 1] = add(math.sin(a) * radius, math.cos(a) * radius, true)
			end
			rows[ring + 1] = row
		end
		local function face(p, q, r)
			local id = mesh:AddTriangle(spots[p].v, spots[q].v, spots[r].v)
			mesh:SetFaceUVs(id, { spots[p].uv, spots[q].uv, spots[r].uv })
			mesh:SetFaceColors(id, { spots[p].c, spots[q].c, spots[r].c })
		end
		for s = 1, SPOKES do
			local next = s % SPOKES + 1
			face(rows[1][1], rows[2][s], rows[2][next])
			for ring = 2, #rows - 1 do
				face(rows[ring][s], rows[ring + 1][s], rows[ring + 1][next])
				face(rows[ring][s], rows[ring + 1][next], rows[ring][next])
			end
		end
		-- (Two points over and under it keep its box tall enough for the cloth to move in.)
		-- (As a sliver of a face, for a point no face uses is dropped when the mesh is fixed: client/Slim.luau)
		mesh:AddTriangle(mesh:AddVertex(Vector3.new(0, 0.6, 0) * METRE), mesh:AddVertex(Vector3.new(0, -0.6, 0) * METRE), mesh:AddVertex(Vector3.new(0.001, -0.6, 0) * METRE))
		mesh = Slim.fix(mesh)
		local part = Assets:CreateMeshPartAsync(Content.fromObject(mesh.mesh))
		part.Name, part.Anchored, part.CanCollide, part.CanQuery, part.CanTouch = "Cloth", true, false, false, false
		part.DoubleSided, part.Color, part.Material = true, Color3.new(1, 1, 1), Enum.Material.SmoothPlastic
		part.TextureContent = Content.fromObject(image)
		-- (A machine that cannot carry the texture gets a smaller one: the same picture in softer pixels.)
		resize = function(block)
			BLOCK, TEX = block, 128 * block
			local old = image
			image = Assets:CreateEditableImage({ Size = Vector2.new(TEX, TEX) })
			pixels = buffer.create(TEX * TEX * 4)
			part.TextureContent = Content.fromObject(image)
			old:Destroy()
		end
		part.CFrame, part.Parent = CFrame.new(tramp.x * METRE, (tramp.y + 0.006) * METRE, tramp.z * METRE), bowl
		-- The springs and the drain ring round it, in their own colours.
		local rim = Slim.new()
		local rings = {}
		for ring, radius in { CLOTH, HALF, HALF + 0.14 } do
			rings[ring] = {}
			for s = 0, SPOKES - 1 do
				local a = s / SPOKES * 2 * math.pi
				local color = if ring < 3 then Color3.fromHex(if s % 2 == 0 then "0b0e11" else "59676d") else Color3.fromHex("081620")
				rings[ring][s + 1] = { x = math.sin(a) * radius, z = math.cos(a) * radius, v = rim:AddVertex(Vector3.new(math.sin(a) * radius, 0, math.cos(a) * radius) * METRE), c = rim:AddColor(color, 1) }
			end
		end
		for s = 1, SPOKES do
			local next = s % SPOKES + 1
			for ring = 1, 2 do
				local p, q, r, t = rings[ring][s], rings[ring + 1][s], rings[ring + 1][next], rings[ring][next]
				rim:SetFaceColors(rim:AddTriangle(p.v, q.v, r.v), { p.c, q.c, r.c })
				rim:SetFaceColors(rim:AddTriangle(p.v, r.v, t.v), { p.c, r.c, t.c })
			end
		end
		rim = Slim.fix(rim)
		local edge = Assets:CreateMeshPartAsync(Content.fromObject(rim.mesh))
		edge.Name, edge.Anchored, edge.CanCollide, edge.CanQuery, edge.CanTouch = "ClothRim", true, false, false, false
		edge.DoubleSided, edge.Color, edge.Material = true, Color3.new(1, 1, 1), Enum.Material.SmoothPlastic
		edge.CFrame, edge.Parent = part.CFrame, bowl
		for _, name in { "Mat", "Drain" } do
			local flat = bowl:FindFirstChild(name)
			if flat then flat.Transparency = 1 end
		end
		-- The picture's cells on to the texture (rax's teal where a cell is dark).
		local teal = 0x55 + 0x9b * 256 + 0x98 * 65536 + 4278190080
		paint = function()
			local wide = TEX * 4
			for y = 0, 127 do
				local row, line = math.floor(y * SIDE / 128) * SIDE, y * BLOCK * wide
				for x = 0, 127 do
					local cell = (row + math.floor(x * SIDE / 128)) * 3
					local r, g, b = now[cell + 1], now[cell + 2], now[cell + 3]
					local v = if r + g + b > 12 then math.min(255, r // 1) + math.min(255, g // 1) * 256 + math.min(255, b // 1) * 65536 + 4278190080 else teal
					for k = 0, BLOCK - 1 do buffer.writeu32(pixels, line + (x * BLOCK + k) * 4, v) end
				end
				for k = 1, BLOCK - 1 do buffer.copy(pixels, line + k * wide, pixels, line, wide) end
			end
			image:WritePixelsBuffer(Vector2.zero, Vector2.new(TEX, TEX), pixels)
		end
		-- 🫧 The cloth to its nodes, smooth shaded (rax/trampoline-props.mjs litFrom): every point takes one
		-- light, worked out from the cloth's own slope there, so a dent is a rounded bowl of light and shadow.
		local SUN, REACH = { -0.49, 0.78, 0.39 }, 0.09
		local function lit(y, east, west, south, north)
			local sx, sz = (east - west) / (2 * REACH), (south - north) / (2 * REACH)
			local facing = (SUN[2] - sx * SUN[1] - sz * SUN[3]) / math.sqrt(sx * sx + 1 + sz * sz) / SUN[2]
			return clamp((1 + 0.3 * y) * (1 + 2 * (facing - 1)), 0.42, 1.7)
		end
		local flat = true
		shape = function()
			if not moving and flat then return end
			flat = not moving
			for _, spot in spots do
				local x, z = spot.x, spot.z
				local y = clothAt(x, z)
				mesh:SetPosition(spot.v, Vector3.new(x, y, z) * METRE)
				local light = math.min(1, SCREEN * lit(y, clothAt(x + REACH, z), clothAt(x - REACH, z), clothAt(x, z + REACH), clothAt(x, z - REACH)))
				mesh:SetColor(spot.c, Color3.new(light, light, light))
			end
			-- (The spring's end on the cloth goes with it; its other end and the drain ring stay.)
			for _, end_ in rings[1] do rim:SetPosition(end_.v, Vector3.new(end_.x, clothAt(end_.x, end_.z), end_.z) * METRE) end
		end
		-- $roz is rax's own kernel when there is a texture for it (client/Roz.luau).
		roz = require(script.Parent:WaitForChild("Roz"))(game.ReplicatedStorage:WaitForChild("Rax"))
	end)
	if not meshed then
		local sheet = bowl:WaitForChild("TrampInk")
		local gui = Instance.new("SurfaceGui")
		gui.Face, gui.CanvasSize, gui.LightInfluence, gui.Brightness, gui.Adornee = Enum.NormalId.Top, Vector2.new(SIDE * 8, SIDE * 8), 0, 1.4, sheet
		gui.Parent = me:WaitForChild("PlayerGui")
		local cells, middle = {}, (SIDE - 1) / 2
		for i = 0, SIDE * SIDE - 1 do
			local f = Instance.new("Frame")
			f.BorderSizePixel, f.BackgroundColor3, f.BackgroundTransparency = 0, Color3.new(0, 0, 0), 1
			f.Position, f.Size, f.Parent = UDim2.fromOffset(i % SIDE * 8, math.floor(i / SIDE) * 8), UDim2.fromOffset(8, 8), gui
			cells[i + 1] = f
		end
		paint = function()
			for i = 0, SIDE * SIDE - 1 do
				local r, g, b = now[i * 3 + 1], now[i * 3 + 2], now[i * 3 + 3]
				local lit = r + g + b > 12 and (i % SIDE - middle) ^ 2 + (i // SIDE - middle) ^ 2 <= (SIDE / 2 - 1) ^ 2 -- (the cloth is round)
				if lit then cells[i + 1].BackgroundColor3 = Color3.fromRGB(math.min(255, r), math.min(255, g), math.min(255, b)) end
				cells[i + 1].BackgroundTransparency = if lit then 0 else 1
			end
		end
		shape = function() end
	end
	-- rax's ink is 128 across. A point or a length there is this many cells here.
	local K = SIDE / 128
	local function dot(x, y, r, g, b)
		x, y = math.floor(x), math.floor(y)
		if x < 0 or y < 0 or x >= SIDE or y >= SIDE then return end
		local i = (y * SIDE + x) * 3
		now[i + 1], now[i + 2], now[i + 3] = r, g, b
	end
	local function ring(x, y, radius, r, g, b, full)
		local n = math.max(8, math.ceil(radius * 7))
		for a = 0, n - 1 do
			local t = a / n * 2 * math.pi
			for reach = if full then 0 else radius, radius, 0.7 do dot(x + math.cos(t) * reach, y + math.sin(t) * reach, r, g, b) end
		end
	end
	local function line(x0, y0, x1, y1, r, g, b)
		local n = math.max(1, math.ceil(math.max(math.abs(x1 - x0), math.abs(y1 - y0)) * 1.5))
		for i = 0, n do dot(x0 + (x1 - x0) * i / n, y0 + (y1 - y0) * i / n, r, g, b) end
	end
	-- A tap (1) or a lift (3) at a point of the 128 picture.
	local function stamp(px, py, hit)
		local x, y = px * K, py * K
		ring(x, y, 5 * K, 255, 248, 255, true)
		ring(x, y, 7 * K, 36 + 1.7 * px, 250 - 1.4 * py, 255, false)
		ring(x, y, 12 * K, 255, 50 + 1.55 * py, 240 - 1.5 * px, false)
		if hit == 1 then line(x - 15 * K, y, x + 15 * K, y, 255, 50 + 1.55 * py, 240 - 1.5 * px) else line(x, y - 15 * K, x, y + 15 * K, 255, 50 + 1.55 * py, 240 - 1.5 * px) end
		if hit == 3 then
			for i = 0, 7 do ring(x + 16 * K * math.cos(i * 0.7854), y + 16 * K * math.sin(i * 0.7854), 2 * K, 255, 240, 119, true) end
		end
		ring(x, y, 3 * K, 255, 250, 164, true)
	end
	-- Where a body stands on the picture, in its 128.
	local function matPoint(at)
		return clamp((0.5 + (at.X - tramp.x) / (2 * tramp.half)) * 128, 0, 127), clamp((0.5 + (at.Z - tramp.z) / (2 * tramp.half)) * 128, 0, 127)
	end

	-- The pieces the cloth can run. `ink` is rax's own foot ink. The others are KidLisp pieces by
	-- their codes, each ported by hand from its source as it is stored (no KidLisp runs here), and
	-- stepped 15 times a second where the piece itself runs at 60:
	--
	--   $bop   purple, ink, line, blur 5
	--   ($roz is not one of these when the cloth has a texture: it is then rax's own kernel, client/Roz.luau.
	--   The port below is what is left for a room without one.)
	--   $roz   fade:red-blue-black-blue-red / ink (? rainbow white 0) (1s... 24 64) / line w/2 0 w/2 h /
	--          (spin (2s... -1.125 1.125)) (zoom 1.1) / (0.5s (contrast 1.05)) /
	--          (scroll (? -0.1 0 0.1) (? -0.1 0 0.1)) / ink (? cyan yellow magenta) 8 / circle w/2 h/2 (? 2 4 8)
	--
	-- The feet stamp and draw over whichever runs.
	local mid = (SIDE - 1) / 2
	-- Every cell takes the colour of the cell `from(x, y)` names in the last picture, times `keep`.
	local function resample(from, keep)
		now, was = was, now
		for y = 0, SIDE - 1 do
			for x = 0, SIDE - 1 do
				local sx, sy = from(x, y)
				sx, sy = math.floor(sx + 0.5), math.floor(sy + 0.5)
				local to = (y * SIDE + x) * 3
				if sx < 0 or sy < 0 or sx >= SIDE or sy >= SIDE then
					now[to + 1], now[to + 2], now[to + 3] = 0, 0, 0
				else
					local at = (sy * SIDE + sx) * 3
					now[to + 1], now[to + 2], now[to + 3] = was[at + 1] * keep, was[at + 2] * keep, was[at + 3] * keep
				end
			end
		end
	end
	-- A colour laid over a cell, `share` of it showing.
	local function blend(x, y, r, g, b, share)
		x, y = math.floor(x), math.floor(y)
		if x < 0 or y < 0 or x >= SIDE or y >= SIDE then return end
		local i = (y * SIDE + x) * 3
		now[i + 1] += (r - now[i + 1]) * share
		now[i + 2] += (g - now[i + 2]) * share
		now[i + 3] += (b - now[i + 3]) * share
	end
	local function stroke(x0, y0, x1, y1, r, g, b, share)
		local n = math.max(1, math.ceil(math.max(math.abs(x1 - x0), math.abs(y1 - y0)) * 1.5))
		for i = 0, n do blend(x0 + (x1 - x0) * i / n, y0 + (y1 - y0) * i / n, r, g, b, share) end
	end
	local function blur()
		now, was = was, now
		for y = 0, SIDE - 1 do
			for x = 0, SIDE - 1 do
				local r, g, b, n = 0, 0, 0, 0
				for oy = -1, 1 do
					for ox = -1, 1 do
						local sx, sy = x + ox, y + oy
						if sx >= 0 and sy >= 0 and sx < SIDE and sy < SIDE then
							local at = (sy * SIDE + sx) * 3
							r, g, b, n = r + was[at + 1], g + was[at + 2], b + was[at + 3], n + 1
						end
					end
				end
				local to = (y * SIDE + x) * 3
				now[to + 1], now[to + 2], now[to + 3] = r / n, g / n, b / n
			end
		end
	end
	local function pick(list) return list[math.random(#list)] end
	local scrolled = Vector2.zero
	local PIECES = {
		-- rax's foot ink: the picture swells from its middle by a sixteenth and fades.
		ink = function() resample(function(x, y) return mid + (x - mid) / 1.0625, mid + (y - mid) / 1.0625 end, 0.93) end,
		bop = function(tick)
			if tick == 0 then
				for i = 0, SIDE * SIDE - 1 do now[i * 3 + 1], now[i * 3 + 2], now[i * 3 + 3] = 128, 0, 128 end
			end
			local c = Color3.fromHSV(math.random(), 0.9, 1)
			stroke(math.random(0, SIDE - 1), math.random(0, SIDE - 1), math.random(0, SIDE - 1), math.random(0, SIDE - 1), c.R * 255, c.G * 255, c.B * 255, 1)
			blur()
		end,
		roz = function(tick)
			local seconds = tick * STEP
			if tick == 0 then
				-- fade:red-blue-black-blue-red, down the picture
				local stops = { { 255, 0, 0 }, { 0, 0, 255 }, { 0, 0, 0 }, { 0, 0, 255 }, { 255, 0, 0 } }
				for y = 0, SIDE - 1 do
					local t = y / (SIDE - 1) * 4
					local i = math.min(3, math.floor(t))
					local a, b, f = stops[i + 1], stops[i + 2], t - i
					for x = 0, SIDE - 1 do
						local at = (y * SIDE + x) * 3
						now[at + 1], now[at + 2], now[at + 3] = a[1] + (b[1] - a[1]) * f, a[2] + (b[2] - a[2]) * f, a[3] + (b[3] - a[3]) * f
					end
				end
			end
			local hue = Color3.fromHSV(seconds * 0.5 % 1, 1, 1)
			local ink = pick({ { hue.R * 255, hue.G * 255, hue.B * 255 }, { 255, 255, 255 }, { 0, 0, 0 } })
			local share = (if math.floor(seconds) % 2 == 0 then 24 else 64) / 255
			stroke(SIDE / 2, 0, SIDE / 2, SIDE - 1, ink[1], ink[2], ink[3], share)
			-- spin, a way for two seconds and back for two, and zoom, about the middle
			local turn = math.rad(if math.floor(seconds / 2) % 2 == 0 then -1.125 else 1.125)
			local cos, sin = math.cos(turn), math.sin(turn)
			scrolled += Vector2.new(pick({ -0.1, 0, 0.1 }), pick({ -0.1, 0, 0.1 })) * (SIDE / 128)
			local sx, sy = math.round(scrolled.X), math.round(scrolled.Y)
			scrolled -= Vector2.new(sx, sy)
			resample(function(x, y)
				local dx, dy = (x - mid) / 1.1, (y - mid) / 1.1
				return mid + dx * cos - dy * sin - sx, mid + dx * sin + dy * cos - sy
			end, 1)
			if tick % math.max(1, math.round(0.5 / STEP)) == 0 then
				for i = 1, #now do now[i] = math.clamp((now[i] - 128) * 1.05 + 128, 0, 255) end
			end
			local c = pick({ { 0, 255, 255 }, { 255, 255, 0 }, { 255, 0, 255 } })
			local radius = pick({ 2, 4, 8 }) * SIDE / 128
			for y = -math.ceil(radius), math.ceil(radius) do
				for x = -math.ceil(radius), math.ceil(radius) do
					if x * x + y * y <= radius * radius + 0.3 then blend(SIDE / 2 + x, SIDE / 2 + y, c[1], c[2], c[3], 8 / 255) end
				end
			end
		end,
	}
	local running, ticks = nil, 0
	local shown, every, pace = 0, 1, { frames = 0, spent = 0, time = 0 }
	local feet, since = setmetatable({}, { __mode = "k" }), 0
	local fell, streak, contact, rest, clock = 0, 0, nil, 0, 0
	local rebounds, launch = 0, 1 -- the throws of this run, and the speed of the last
	-- The cloth's two sounds (rax/sfx.mjs matLoad, matRebound): the nearest of three renders, bent the rest of the way.
	local heard = require(game.ReplicatedStorage:WaitForChild("Rax"):WaitForChild("Baked")).sounds or {}
	local function matSound(name, strength, made, pitch, level)
		local best = 1
		for i, at in made do
			if math.abs(at - strength) < math.abs(made[best] - strength) then best = i end
		end
		local id = heard[name .. (best - 1)]
		if not id then return end
		-- (Through rax's mixer, client/Audio.luau: with no place, as rax's is, sfx.mjs:744.)
		require(script.Parent:WaitForChild("Audio")).play(name .. (best - 1), { speed = pitch(strength) / pitch(made[best]), volume = level(strength) * 8, life = 1.5 })
	end
	Run.Heartbeat:Connect(function(dt)
		-- Every body on the cloth is a finger on the picture.
		for _, player in Players:GetPlayers() do
			local body = player.Character
			local root, human = body and body:FindFirstChild("HumanoidRootPart"), body and body:FindFirstChildOfClass("Humanoid")
			if not root or not human then continue end
			local at = (root.Position - Vector3.new(0, human.HipHeight + root.Size.Y / 2, 0)) * 0.3
			local b = under(at)
			local down = b == tramp and human.FloorMaterial ~= Enum.Material.Air
			local f = feet[body] or { down = false }
			feet[body] = f
			local px, py = matPoint(at)
			if down and not f.down then stamp(px, py, 1)
			elseif down and f.down and (math.abs(px - f.px) > 0.6 or math.abs(py - f.py) > 0.6) then
				line(f.px * K, f.py * K, px * K, py * K, 40, 249, 246)
			elseif not down and f.down and b == tramp then stamp(f.px, f.py, 3) end
			f.down = down
			if down then f.px, f.py = px, py end
		end
		local piece = bowl:GetAttribute("Ink") or "roz"
		if piece ~= running then
			running, ticks, since = piece, 0, 0
			for i = 1, #now do now[i] = 0 end
			if roz then roz.reset() end
		end
		since += dt
		if piece == "roz" and roz then
			-- $roz steps 60 times a second, as on the web: every step is taken, at most three in a frame.
			local began = os.clock()
			local steps = math.min(3, math.floor(since * 60 + 1e-6))
			since = math.min(since - steps / 60, 3 / 60)
			for _ = 1, steps do roz.step() end
			shown += 1
			if steps > 0 and shown % every == 0 then
				roz.show(pixels, BLOCK)
				image:WritePixelsBuffer(Vector2.zero, Vector2.new(TEX, TEX), pixels)
			end
			-- 🐢 What it costs here, every three seconds: under 50 frames a second the texture halves (8, 4, 2 to a
			-- pixel), then the picture is shown every other frame, for as long as each step down buys frames.
			pace.frames, pace.spent, pace.time = pace.frames + 1, pace.spent + os.clock() - began, pace.time + dt
			if pace.time >= 3 then
				local fps = pace.frames / pace.time
				local note = string.format("roz block %d every %d fps %.0f cost %.2f ms", BLOCK, every, fps, pace.spent / pace.frames * 1000)
				if fps < 50 and not pace.done and (not pace.last or fps > pace.last * 1.12) then
					pace.last = fps
					if BLOCK > 2 then resize(BLOCK / 2) elseif every == 1 then every = 2 else pace.done = true end
				elseif pace.last then pace.done = true end
				if note ~= pace.said and not pace.quiet then
					local tell = game.ReplicatedStorage.Rax:FindFirstChild("Tell")
					if tell then tell:FireServer(note) end
					pace.said, pace.quiet = note, pace.done
				end
				pace.frames, pace.spent, pace.time = 0, 0, 0
			end
		elseif since >= STEP then
			-- The other pictures step 15 times a second.
			since = 0
			PIECES[piece](ticks)
			ticks += 1
			paint()
		end

		-- 🤸 The bounce (rax/trampoline.mjs trampolineContact), for this player's own body. A body that
		-- comes down on the cloth is carried down by it for `release` ticks of a sixtieth, and let go as
		-- the bed turns back up. What it gets back is where it landed: all of it near the middle, a
		-- passive bounce at the rim, and a run of good landings adds to it. Jump held from standing
		-- winds the cloth up and goes from it.
		local body = me.Character
		local root, human = body and body:FindFirstChild("HumanoidRootPart"), body and body:FindFirstChildOfClass("Humanoid")
		local alive = root and human and human.Health > 0
		local seat = if alive then human.HipHeight + root.Size.Y / 2 else 0
		local at = if alive then (root.Position - Vector3.new(0, seat, 0)) * 0.3 else Vector3.zero
		local grounded = alive and human.FloorMaterial ~= Enum.Material.Air
		local pads = Input:GetConnectedGamepads()
		local held = Input:IsKeyDown(Enum.KeyCode.Space) or (#pads > 0 and Input:IsGamepadButtonDown(pads[1], Enum.KeyCode.ButtonA))
		if not alive or body:GetAttribute("Riding") or Tide.level(select(2, Tide.now())) > 0.05 then
			-- (Under the wave the cloth is not bouncy, and a bounce begun is let go. rax/world.mjs:1002)
			if contact and human then human.PlatformStand = false end
			contact, rebounds, streak = nil, 0, 0
		elseif not contact and os.clock() > rest then
			local v = root.AssemblyLinearVelocity * 0.3
			local r = math.sqrt((at.X - tramp.x) ^ 2 + (at.Z - tramp.z) ^ 2)
			local coming = not grounded and v.Y < -3 and at.Y <= tramp.y + 0.05 - v.Y * dt * 1.5
			local landed = grounded and fell < -3
			if r < HALF and math.abs(at.Y - tramp.y) < 1.5 and (coming or landed) then
				local impact = clamp(-(if coming then v.Y else fell), 0, 42)
				press(at.X, at.Z, -math.min(8, impact * 0.42) * THUMP * 60)
				contact = { impact = impact, bouncing = true, ticks = 0, push = 0, x = at.X, z = at.Z, v = Vector3.new(v.X, 0, v.Z) }
				matSound("matLoad", math.min(1, impact / 42), { 0, 0.45, 0.9 }, function(hit) return 138 + 68 * hit end, function(hit) return 0.04 + 0.042 * hit end)
			elseif r < HALF and grounded and held and math.abs(at.Y - tramp.y) < 0.3 then
				contact = { impact = 0, bouncing = false, ticks = 0, push = 0, x = at.X, z = at.Z, v = Vector3.new(v.X, 0, v.Z) }
				matSound("matLoad", 0, { 0, 0.45, 0.9 }, function(hit) return 138 + 68 * hit end, function(hit) return 0.04 + 0.042 * hit end)
			elseif r < HALF and grounded and Gait.look.duck and math.abs(at.Y - tramp.y) < 0.3 then
				-- 🦆 Ducked on the cloth: it is wound up for as long as the duck is held.
				contact = { impact = 0, bouncing = false, ticks = 0, push = 0, x = at.X, z = at.Z, v = Vector3.new(v.X, 0, v.Z), wound = true, charge = 0 }
			end
			fell = if grounded then 0 else math.min(fell, v.Y)
			-- (A run is the cloth's: feet on it with nothing begun, or the body out from over it, and it is over.)
			if r >= HALF or (grounded and not contact) then rebounds, streak = 0, 0 end
		end

		-- The room's ticks: the cloth, whoever stands on it, and the body it is carrying.
		clock += math.min(dt, 0.1)
		while clock >= 1 / 60 do
			clock -= 1 / 60
			for _, player in Players:GetPlayers() do
				local other = player.Character
				local foot, legs = other and other:FindFirstChild("HumanoidRootPart"), other and other:FindFirstChildOfClass("Humanoid")
				if not foot or not legs then continue end
				local p = (foot.Position - Vector3.new(0, legs.HipHeight + foot.Size.Y / 2, 0)) * 0.3
				local on = math.sqrt((p.X - tramp.x) ^ 2 + (p.Z - tramp.z) ^ 2) < HALF
				if player ~= me then
					-- Another body's bounce is its own player's, and all that comes here is where the body is: it is
					-- read off that. Coming down through the cloth's rest it lands (the same thump), carried below
					-- it, it loads the cloth, and going up through it again is the kick of its release.
					local seen = feet[other]
					if seen then
						local y, vy = p.Y - tramp.y, (p.Y - (seen.y or p.Y)) * 60
						if on and seen.y and seen.y - tramp.y > 0.02 and y <= 0.02 and vy < -3 then
							press(p.X, p.Z, -math.min(8, math.min(42, -vy) * 0.42) * THUMP * 60)
						elseif on and y < -0.02 then
							press(p.X, p.Z, -25 - 38 * clamp((1 - math.sqrt((p.X - tramp.x) ^ 2 + (p.Z - tramp.z) ^ 2) / HALF - tramp.edge) / tramp.span, 0, 1))
						elseif on and seen.y and seen.y - tramp.y <= 0.02 and y > 0.02 and vy > 3 then
							press(p.X, p.Z, -math.min(42, vy) * 0.16 * 60)
						end
						seen.y = p.Y
					end
				end
				if on and legs.FloorMaterial ~= Enum.Material.Air and math.abs(p.Y - tramp.y) < 0.4 and not (player == me and contact) then press(p.X, p.Z, -25) end
			end
			if contact then
				local c = contact
				c.ticks += 1
				c.push = if held then c.push + 1 else 0
				c.x, c.z = c.x + c.v.X / 60, c.z + c.v.Z / 60
				c.v *= 0.94
				local r = math.sqrt((c.x - tramp.x) ^ 2 + (c.z - tramp.z) ^ 2)
				local spring = clamp(1 - r / HALF, 0, 1)
				local aim = clamp((spring - tramp.edge) / tramp.span, 0, 1)
				local load = if c.bouncing then aim * aim * (3 - 2 * aim) else math.min(1, c.push / 14)
				press(c.x, c.z, -25 - 38 * load)
				-- 🦆 Wound up by a duck: two of it a second. Let go with more than 0.12 it throws at once; with jump held
				-- it goes on as a jump from standing, and keeps what was wound.
				local pump = false
				if c.wound then
					if Gait.look.duck then
						c.charge, c.ticks = math.min(1, c.charge + 2 / 60), 0
					elseif held or c.charge > 0.12 then
						c.wound, pump = nil, not held
					else
						contact, c.ticks = nil, -1
						human.PlatformStand = false
					end
				end
				if contact and (pump or c.ticks >= (if c.bouncing then 18 else 16) or r >= HALF) then
					streak = if load >= 0.85 and c.bouncing then streak + 1 else 0
					local passive = c.impact * (0.55 + 0.32 * spring)
					local full = c.impact * (0.76 + 0.17 * spring) + 3 + 2.4 * spring + math.min(streak, 6) * 0.6 + tramp.back
					local start = 9 + 5 * spring + (c.charge or 0) * (7 + 5 * spring)
					local kick = if c.bouncing then passive + (full - passive) * load else start * (if pump then 1 else 0.65 + 0.35 * load) + spring * tramp.start
					kick = clamp(kick, 1, 42)
					rebounds, launch = rebounds + 1, kick
					press(c.x, c.z, -kick * 0.16 * 60)
					contact, rest, fell = nil, os.clock() + 0.12, 0
					human.PlatformStand = false
					human:ChangeState(Enum.HumanoidStateType.Freefall)
					root.AssemblyLinearVelocity = Vector3.new(c.v.X, kick, c.v.Z) * METRE
					matSound("matRebound", math.min(1, kick / 42), { 0.25, 0.55, 0.9 }, function(s) return 98 + 78 * s end, function(s) return 0.048 + 0.047 * s end)
				end
			end
			clothStep(1 / 60)
		end
		between = clamp(clock * 60, 0, 1)
		shape()
		-- (For the flips, client/Flip.luau: on the cloth a body is down, and its count is this. rax/trick-calls.mjs:179)
		local rising = alive and root.AssemblyLinearVelocity.Y > 0 and 1 - root.AssemblyLinearVelocity.Y * 0.3 / launch < 0.25
		-- (And for the big count, client/Count.luau: how far down the cloth has carried it, or how far up its throw it is. trampoline.mjs:283, :333)
		local sunk = if contact then contact.ticks / (if contact.bouncing then 18 else 16) else nil
		local lift = if alive and not contact and root.AssemblyLinearVelocity.Y > 0 then clamp(1 - root.AssemblyLinearVelocity.Y * 0.3 / launch, 0, 1) else nil
		Gait.look.mat, Gait.look.bounce = contact ~= nil, { count = rebounds, streak = streak, rising = rising, sunk = sunk, lift = lift }
		if contact and alive then
			-- (The feet stay on the cloth through its compression.)
			local _, yaw = root.CFrame:ToOrientation()
			human.PlatformStand = true
			root.CFrame = CFrame.new(contact.x * METRE, (tramp.y + clothAt(contact.x, contact.z)) * METRE + seat, contact.z * METRE) * CFrame.Angles(0, yaw, 0)
			root.AssemblyLinearVelocity, root.AssemblyAngularVelocity = Vector3.zero, Vector3.zero
		end
	end)
end
