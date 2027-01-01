-- rax's trampoline (rax/trampoline.mjs trampolineContact): the mat in the middle of the court. A body is its own player's to throw, so the bounce is here.
--
--   a landing   gives back more the nearer the middle it lands: from a passive bounce at the rim
--               to the full return, and a run of good landings adds to it
--   a jump      from standing on the cloth goes higher than from marble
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
	local me = Players.LocalPlayer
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
	local function node(i, j)
		if i <= 0 or j <= 0 or i >= N - 1 or j >= N - 1 then return 0 end
		return heights[j * N + i + 1]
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
			for k = 1, N * N do heights[k], speeds[k] = 0, 0 end
		end
	end

	-- The picture: SIDE by SIDE cells of colour. It is the colour of the cloth itself when the cloth
	-- can be a mesh (rax's mat: 3.51 of teal cloth, a band of springs, a dark drain ring), which then
	-- sinks and springs with the nodes. Without a mesh it lies flat, as squares on a sheet.
	local now, was = table.create(SIDE * SIDE * 3, 0), table.create(SIDE * SIDE * 3, 0)
	local TEAL = Color3.fromHex("559b98")
	local paint, shape -- paint(): the picture on to the cloth. shape(): the cloth to its nodes.
	local meshed = pcall(function()
		local Assets = game:GetService("AssetService")
		local mesh = Assets:CreateEditableMesh()
		local RINGS, SPOKES, CLOTH = 18, 64, HALF - 0.09
		local spots, vids, cids = {}, {}, {}
		local function add(x, z, color, free)
			local id = #spots + 1
			vids[id] = mesh:AddVertex(Vector3.new(x, 0, z) * METRE)
			cids[id] = mesh:AddColor(color, 1)
			spots[id] = { x = x, z = z, free = free, cell = (clamp(math.floor((0.5 + z / (2 * HALF)) * SIDE), 0, SIDE - 1) * SIDE + clamp(math.floor((0.5 + x / (2 * HALF)) * SIDE), 0, SIDE - 1)) * 3 }
			return id
		end
		local rows = { { add(0, 0, TEAL, true) } }
		local radii = {}
		for ring = 1, RINGS do radii[ring] = CLOTH * ring / RINGS end
		table.insert(radii, HALF) -- (the springs)
		table.insert(radii, HALF + 0.14) -- (the drain ring)
		for ring, radius in radii do
			local row = {}
			for s = 0, SPOKES - 1 do
				local a = s / SPOKES * 2 * math.pi
				local color = if ring <= RINGS then TEAL elseif ring == RINGS + 1 then Color3.fromHex(if s % 2 == 0 then "0b0e11" else "59676d") else Color3.fromHex("081620")
				row[s + 1] = add(math.sin(a) * radius, math.cos(a) * radius, color, ring < RINGS)
			end
			rows[ring + 1] = row
		end
		local function face(p, q, r)
			local id = mesh:AddTriangle(vids[p], vids[q], vids[r])
			mesh:SetFaceColors(id, { cids[p], cids[q], cids[r] })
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
		for _, y in { 0.6, -0.6 } do mesh:AddVertex(Vector3.new(0, y, 0) * METRE) end
		local part = Assets:CreateMeshPartAsync(Content.fromObject(mesh))
		part.Name, part.Anchored, part.CanCollide, part.CanQuery, part.CanTouch = "Cloth", true, false, false, false
		part.DoubleSided, part.Color, part.Material = true, Color3.new(1, 1, 1), Enum.Material.SmoothPlastic
		part.CFrame, part.Parent = CFrame.new(tramp.x * METRE, (tramp.y + 0.006) * METRE, tramp.z * METRE), bowl
		for _, name in { "Mat", "Drain" } do
			local flat = bowl:FindFirstChild(name)
			if flat then flat.Transparency = 1 end
		end
		paint = function()
			for id, spot in spots do
				if spot.free or id == 1 then
					local r, g, b = now[spot.cell + 1], now[spot.cell + 2], now[spot.cell + 3]
					mesh:SetColor(cids[id], if r + g + b > 12 then Color3.fromRGB(math.min(255, r), math.min(255, g), math.min(255, b)) else TEAL)
				end
			end
		end
		local flat = true
		shape = function()
			if not moving and flat then return end
			flat = not moving
			for id, spot in spots do
				if spot.free then mesh:SetPosition(vids[id], Vector3.new(spot.x, clothAt(spot.x, spot.z), spot.z) * METRE) end
			end
		end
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
	local feet, since = setmetatable({}, { __mode = "k" }), 0
	local fell, streak, contact, rest, clock = 0, 0, nil, 0, 0
	-- The cloth's two sounds (rax/sfx.mjs matLoad, matRebound): the nearest of three renders, bent the rest of the way.
	local heard = require(game.ReplicatedStorage:WaitForChild("Rax"):WaitForChild("Baked")).sounds or {}
	local function matSound(name, strength, made, pitch, level)
		local best = 1
		for i, at in made do
			if math.abs(at - strength) < math.abs(made[best] - strength) then best = i end
		end
		local id = heard[name .. (best - 1)]
		if not id then return end
		local s = Instance.new("Sound")
		s.SoundId, s.PlaybackSpeed, s.Volume = id, pitch(strength) / pitch(made[best]), level(strength) * 8
		s.Parent = workspace
		s:Play()
		game:GetService("Debris"):AddItem(s, 1.5)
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
		-- The picture steps 15 times a second, by the piece that is on the cloth.
		since += dt
		if since >= STEP then
			since = 0
			local piece = bowl:GetAttribute("Ink") or "roz"
			if piece ~= running then
				running, ticks = piece, 0
				for i = 1, #now do now[i] = 0 end
			end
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
		if not alive or body:GetAttribute("Riding") then
			contact = nil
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
			end
			fell = if grounded then 0 else math.min(fell, v.Y)
			if r >= HALF and grounded then streak = 0 end
		end

		-- The room's ticks: the cloth, whoever stands on it, and the body it is carrying.
		clock += math.min(dt, 0.1)
		while clock >= 1 / 60 do
			clock -= 1 / 60
			for _, player in Players:GetPlayers() do
				local other = player.Character
				local foot, legs = other and other:FindFirstChild("HumanoidRootPart"), other and other:FindFirstChildOfClass("Humanoid")
				if foot and legs and legs.FloorMaterial ~= Enum.Material.Air and not (player == me and contact) then
					local p = (foot.Position - Vector3.new(0, legs.HipHeight + foot.Size.Y / 2, 0)) * 0.3
					if math.sqrt((p.X - tramp.x) ^ 2 + (p.Z - tramp.z) ^ 2) < HALF and math.abs(p.Y - tramp.y) < 0.4 then press(p.X, p.Z, -25) end
				end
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
				if c.ticks >= (if c.bouncing then 18 else 16) or r >= HALF then
					streak = if load >= 0.85 and c.bouncing then streak + 1 else 0
					local passive = c.impact * (0.55 + 0.32 * spring)
					local full = c.impact * (0.76 + 0.17 * spring) + 3 + 2.4 * spring + math.min(streak, 6) * 0.6 + tramp.back
					local kick = if c.bouncing then passive + (full - passive) * load else (9 + 5 * spring) * (0.65 + 0.35 * load) + spring * tramp.start
					kick = clamp(kick, 1, 42)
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
		shape()
		if contact and alive then
			-- (The feet stay on the cloth through its compression.)
			local _, yaw = root.CFrame:ToOrientation()
			human.PlatformStand = true
			root.CFrame = CFrame.new(contact.x * METRE, (tramp.y + clothAt(contact.x, contact.z)) * METRE + seat, contact.z * METRE) * CFrame.Angles(0, yaw, 0)
			root.AssemblyLinearVelocity, root.AssemblyAngularVelocity = Vector3.zero, Vector3.zero
		end
	end)
end
