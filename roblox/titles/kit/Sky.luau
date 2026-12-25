-- A sky that belongs to the bounce: one glow from under the feet, up through the
-- horizon and over the head. Each landing turns its colours on a little and sends
-- a ring of light out from below. It is a box round the camera, with the same
-- shade wherever two sides meet, so the corners do not show.
local Lighting, RunService = game:GetService("Lighting"), game:GetService("RunService")
local calm = game:GetService("GuiService").ReducedMotionEnabled
-- Any further off and the lowest graphics setting leaves the box out.
-- Roblox leaves a sheet blank once its middle is behind the eye, though its edge may
-- still be in view. So each side is CUT × CUT panels, each with its own middle.
local HALF, CUT, RINGS, TURN = 450, 3, 24, 0.13

-- The way up: 0 straight down, 1 where the floor ends, 2 the horizon, 3 where the
-- ceiling starts, 4 straight up. Hue is counted from the sky's own.
local shades = { { 0, 0.92, 0.62 }, { 0.14, 0.85, 0.88 }, { 0.32, 0.6, 1 }, { 0.17, 0.8, 0.95 }, { -0.04, 0.9, 0.6 } }
local Sky = {}
-- rings: { front, strength } each. A ring lightens what it passes and runs ahead in hue.
function Sky.shade(hue, up, rings)
	local i = math.clamp(math.floor(up), 0, 3)
	local a, b, t = shades[i + 1], shades[i + 2], up - i
	t = t * t * (3 - 2 * t)
	local h, s, v = a[1] + (b[1] - a[1]) * t, a[2] + (b[2] - a[2]) * t, a[3] + (b[3] - a[3]) * t
	for _, ring in rings do
		local near = ring[2] * math.exp(-((up - ring[1]) / 0.22) ^ 2)
		h += 0.12 * near
		s -= 0.25 * near
		v += 0.35 * near
	end
	return Color3.fromHSV((hue + h) % 1, math.clamp(s, 0, 1), math.clamp(v, 0, 1))
end

function Sky.new(hue)
	local box = Instance.new("Folder")
	box.Name, box.Parent = "Sky", workspace
	-- Behind the box, for a device that does not draw that far: Roblox's own sky, drowned in haze.
	local plain, haze = Instance.new("Sky"), Instance.new("Atmosphere")
	plain.CelestialBodiesShown, plain.StarCount, plain.Parent = false, 0, Lighting
	haze.Density, haze.Offset, haze.Haze, haze.Glare, haze.Parent = 0.12, 0, 10, 0, Lighting
	local panels, wide = {}, HALF * 2 / CUT
	-- → each panel's sheet, with where the side's middle lies on it, in panels
	local function side(at, up)
		local list = {}
		for row = 1, CUT do
			for column = 1, CUT do
				local x, y = column - (CUT + 1) / 2, row - (CUT + 1) / 2
				local part, gui, sheet = Instance.new("Part"), Instance.new("SurfaceGui"), Instance.new("Frame")
				-- The glow takes a few seconds to arrive: until then the side is one plain colour.
				part.Size, part.Material, part.Anchored, part.Color = Vector3.new(wide, wide, 1), Enum.Material.Neon, true, Sky.shade(hue, up, {})
				part.CanCollide, part.CanTouch, part.CanQuery, part.CastShadow, part.Parent = false, false, false, false, box
				gui.Face, gui.CanvasSize, gui.LightInfluence, gui.MaxDistance, gui.Parent = Enum.NormalId.Front, Vector2.new(192, 192), 0, 0, part
				sheet.Size, sheet.BorderSizePixel, sheet.BackgroundColor3, sheet.Parent = UDim2.fromScale(1, 1), 0, Color3.new(1, 1, 1), gui
				table.insert(panels, { part, at * CFrame.new(x * wide, y * wide, 0) })
				table.insert(list, { sheet = sheet, row = row, x = 0.5 + x, y = 0.5 + y })
			end
		end
		return list
	end
	local walls = {}
	for i = 0, 3 do
		for _, panel in side(CFrame.Angles(0, i * math.pi / 2, 0) * CFrame.new(0, 0, HALF), 1.4) do
			local gradient = Instance.new("UIGradient")
			gradient.Rotation, gradient.Parent = 90, panel.sheet
			table.insert(walls, { gradient, panel.row })
		end
	end
	local function rings(list)
		local rounds = {}
		for i = 1, RINGS do rounds[i] = {} end
		for _, panel in list do
			local dx, dy = math.abs(panel.x - 0.5), math.abs(panel.y - 0.5)
			local near, far = math.max(dx - 0.5, 0) ^ 2 + math.max(dy - 0.5, 0) ^ 2, (dx + 0.5) ^ 2 + (dy + 0.5) ^ 2
			for i = RINGS, 1, -1 do
				-- Only the rings that show here: not one it never reaches, nor one under the next.
				local reach, under = i / RINGS * CUT / 2, (i - 1) / RINGS * CUT / 2
				if reach * reach > near and under * under < far then
					local ring = Instance.new("Frame")
					ring.AnchorPoint, ring.Position, ring.Size = Vector2.new(0.5, 0.5), UDim2.fromScale(panel.x, panel.y), UDim2.fromScale(reach * 2, reach * 2)
					ring.BorderSizePixel, ring.ZIndex, ring.Parent = 0, 2 + RINGS - i, panel.sheet
					Instance.new("UICorner", ring).CornerRadius = UDim.new(0.5, 0)
					table.insert(rounds[i], ring)
				end
			end
		end
		return { list = list, rounds = rounds }
	end
	local floor = rings(side(CFrame.new(0, -HALF, 0) * CFrame.Angles(math.pi / 2, 0, 0), 1))
	local ceiling = rings(side(CFrame.new(0, HALF, 0) * CFrame.Angles(-math.pi / 2, 0, 0), 3))
	local parts, places = {}, {}
	for i, panel in panels do parts[i] = panel[1] end

	local now, want, landings, painted = hue, hue, {}, -1
	local function paint(t)
		local fronts = {}
		for i = #landings, 1, -1 do
			local age = t - landings[i][1]
			if age > 2.4 then table.remove(landings, i) else table.insert(fronts, { age * 2, landings[i][2] * math.exp(-1.2 * age) }) end
		end
		local breath = now + 0.02 * math.sin(t * 0.4)
		-- A wall is painted from its foot up, a row at a time, each from its top down.
		local rows = {}
		for row = 1, CUT do
			local keys = {}
			for i = 0, 8 do keys[i + 1] = ColorSequenceKeypoint.new(i / 8, Sky.shade(breath, 1 + 2 * (row - i / 8) / CUT, fronts)) end
			rows[row] = ColorSequence.new(keys)
		end
		for _, wall in walls do wall[1].Color = rows[wall[2]] end
		for _, flat in { { floor, 1, 1 }, { ceiling, 3, -1 } } do
			local edge = Sky.shade(breath, flat[2], fronts)
			for _, panel in flat[1].list do panel.sheet.BackgroundColor3 = edge end
			for i, round in flat[1].rounds do
				local shade = Sky.shade(breath, flat[2] - flat[3] * (1 - (i - 0.5) / RINGS), fronts)
				for _, ring in round do ring.BackgroundColor3 = shade end
			end
		end
		local light = Sky.shade(breath, 2, {}):Lerp(Color3.new(0.5, 0.5, 0.5), 0.55)
		Lighting.Ambient, Lighting.OutdoorAmbient = light, light
		haze.Color, haze.Decay = Sky.shade(breath, 2, fronts), Sky.shade(breath, 1, fronts)
	end
	RunService:BindToRenderStep("Sky", Enum.RenderPriority.Camera.Value + 2, function(dt)
		local eye = workspace.CurrentCamera.CFrame.Position
		for i, panel in panels do places[i] = panel[2] + eye end
		workspace:BulkMoveTo(parts, places, Enum.BulkMoveMode.FireCFrameChanged)
		now += (want - now) * (1 - math.exp(-3 * dt))
		local t = os.clock()
		if t - painted < (if #landings > 0 or math.abs(want - now) > 0.002 then 1 / 30 else 1 / 8) then return end
		painted = t
		paint(t)
	end)
	-- `hard` 0…1, as the gongs have it.
	return function(hard)
		want += TURN
		if not calm then table.insert(landings, { os.clock(), 0.5 + 0.5 * hard }) end
	end
end
return Sky
