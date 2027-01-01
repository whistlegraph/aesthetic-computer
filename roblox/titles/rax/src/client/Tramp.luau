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
local Players, Run = game:GetService("Players"), game:GetService("RunService")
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

	-- The picture: SIDE by SIDE cells of colour on the cloth.
	local cloth = bowl:WaitForChild("TrampInk")
	local gui = Instance.new("SurfaceGui")
	gui.Face, gui.CanvasSize, gui.LightInfluence, gui.Brightness, gui.Adornee = Enum.NormalId.Top, Vector2.new(SIDE * 8, SIDE * 8), 0, 1.4, cloth
	gui.Parent = me:WaitForChild("PlayerGui")
	local cells, now, was = {}, table.create(SIDE * SIDE * 3, 0), table.create(SIDE * SIDE * 3, 0)
	for i = 0, SIDE * SIDE - 1 do
		local f = Instance.new("Frame")
		f.BorderSizePixel, f.BackgroundColor3, f.BackgroundTransparency = 0, Color3.new(0, 0, 0), 1
		f.Position, f.Size, f.Parent = UDim2.fromOffset(i % SIDE * 8, math.floor(i / SIDE) * 8), UDim2.fromOffset(8, 8), gui
		cells[i + 1] = f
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
	local fell, streak, onCloth = 0, 0, nil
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
			for i = 0, SIDE * SIDE - 1 do
				local r, g, b = now[i * 3 + 1], now[i * 3 + 2], now[i * 3 + 3]
				local cell = cells[i + 1]
				local lit = r + g + b > 12 and (i % SIDE - mid) ^ 2 + (i // SIDE - mid) ^ 2 <= (SIDE / 2 - 1) ^ 2 -- (the cloth is round)
				if lit then cell.BackgroundColor3 = Color3.fromRGB(math.min(255, r), math.min(255, g), math.min(255, b)) end
				cell.BackgroundTransparency = if lit then 0 else 1
			end
		end

		-- The bounce, for this player's own body.
		local body = me.Character
		local root, human = body and body:FindFirstChild("HumanoidRootPart"), body and body:FindFirstChildOfClass("Humanoid")
		if not root or not human or human.Health <= 0 then return end
		local at = (root.Position - Vector3.new(0, human.HipHeight + root.Size.Y / 2, 0)) * 0.3
		local b, spring = under(at)
		local v, grounded = root.AssemblyLinearVelocity, human.FloorMaterial ~= Enum.Material.Air
		if not grounded then
			fell = math.min(fell, v.Y * 0.3) -- (the fastest it has fallen this flight, in m/s)
		elseif b and fell < -2 then
			-- Landed on cloth: what it gives back is where the landing was.
			local impact = math.min(42, -fell)
			local aim = clamp((spring - b.edge) / b.span, 0, 1)
			local load = aim * aim * (3 - 2 * aim)
			streak = if load >= 0.85 then streak + 1 else 0
			local passive = impact * (0.55 + 0.32 * spring)
			local full = impact * (0.76 + 0.17 * spring) + 3 + 2.4 * spring + math.min(streak, 6) * 0.6 + b.back
			local kick = clamp(passive + (full - passive) * load, 1, 42)
			human:ChangeState(Enum.HumanoidStateType.Freefall)
			root.AssemblyLinearVelocity = Vector3.new(v.X, kick * METRE, v.Z)
			fell, onCloth = 0, nil
			return
		else
			if not b then streak = 0 end
			fell = 0
		end
		-- A jump from standing on the cloth is the cloth's own.
		if b and grounded then onCloth = { bed = b, spring = spring, at = os.clock() } end
		if onCloth and not grounded and v.Y > 0 and os.clock() - onCloth.at < 0.15 and v.Y * 0.3 < 12 then
			local s = onCloth.spring
			root.AssemblyLinearVelocity = Vector3.new(v.X, ((9 + 5 * s) * 0.65 + s * onCloth.bed.start) * METRE, v.Z)
			onCloth = nil
		end
	end)
end
