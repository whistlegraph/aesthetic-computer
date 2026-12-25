-- A sky that belongs to the bounce: one glow from under the feet, up through the
-- horizon and over the head. Each landing turns its colours on a little and sends
-- a ring of light out from below. It is a box round the camera, with the same
-- shade wherever two sides meet, so the corners do not show.
local Lighting, RunService = game:GetService("Lighting"), game:GetService("RunService")
local calm = game:GetService("GuiService").ReducedMotionEnabled
-- Any further off and the lowest graphics setting leaves the box out.
-- Roblox leaves a side blank while only its edge is in view, as the walls are from above
-- on a wide screen. So the box is lower than it is wide, and the floor fills that view.
local HALF, TALL, RINGS, TURN = 450, 270, 24, 0.13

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
	local sides = {}
	local function side(at, tall)
		local part, gui, sheet = Instance.new("Part"), Instance.new("SurfaceGui"), Instance.new("Frame")
		-- The glow takes a few seconds to arrive: until then the side is one plain colour.
		part.Size, part.Material, part.Anchored, part.Color = Vector3.new(HALF * 2, tall * 2, 1), Enum.Material.Neon, true, Sky.shade(hue, 1.4, {})
		part.CanCollide, part.CanTouch, part.CanQuery, part.CastShadow, part.Parent = false, false, false, false, box
		gui.Face, gui.CanvasSize, gui.LightInfluence, gui.MaxDistance, gui.Parent = Enum.NormalId.Front, Vector2.new(512, 512), 0, 0, part
		sheet.Size, sheet.BorderSizePixel, sheet.BackgroundColor3, sheet.Parent = UDim2.fromScale(1, 1), 0, Color3.new(1, 1, 1), gui
		table.insert(sides, { part, at })
		return sheet
	end
	local walls = {}
	for i = 0, 3 do
		local out = CFrame.Angles(0, i * math.pi / 2, 0)
		local gradient = Instance.new("UIGradient")
		gradient.Rotation, gradient.Parent = 90, side(out * CFrame.new(0, 0, HALF), TALL)
		walls[i + 1] = gradient
	end
	local function rings(sheet)
		local list = {}
		for i = RINGS, 1, -1 do
			local ring = Instance.new("Frame")
			ring.AnchorPoint, ring.Position, ring.Size = Vector2.new(0.5, 0.5), UDim2.fromScale(0.5, 0.5), UDim2.fromScale(i / RINGS, i / RINGS)
			ring.BorderSizePixel, ring.ZIndex, ring.Parent = 0, 2 + RINGS - i, sheet
			Instance.new("UICorner", ring).CornerRadius = UDim.new(0.5, 0)
			list[i] = ring
		end
		return { sheet = sheet, list = list }
	end
	local floor = rings(side(CFrame.new(0, -TALL, 0) * CFrame.Angles(math.pi / 2, 0, 0), HALF))
	local ceiling = rings(side(CFrame.new(0, TALL, 0) * CFrame.Angles(-math.pi / 2, 0, 0), HALF))

	local now, want, landings, painted = hue, hue, {}, -1
	local function paint(t)
		local fronts = {}
		for i = #landings, 1, -1 do
			local age = t - landings[i][1]
			if age > 2.4 then table.remove(landings, i) else table.insert(fronts, { age * 2, landings[i][2] * math.exp(-1.2 * age) }) end
		end
		local breath = now + 0.02 * math.sin(t * 0.4)
		local keys = {}
		-- A wall is painted from its top down.
		for i = 0, 16 do keys[i + 1] = ColorSequenceKeypoint.new(i / 16, Sky.shade(breath, 3 - i / 8, fronts)) end
		local blend = ColorSequence.new(keys)
		for _, wall in walls do wall.Color = blend end
		-- Four walls, the floor, the ceiling: blank, each still meets the next one's edge.
		for i, s in sides do s[1].Color = Sky.shade(breath, if i == 6 then 3 else 1, fronts) end
		floor.sheet.BackgroundColor3, ceiling.sheet.BackgroundColor3 = Sky.shade(breath, 1, fronts), Sky.shade(breath, 3, fronts)
		for i = 1, RINGS do
			-- Most of the colour is near the middle, where a narrow screen sees it.
			local r = ((i - 0.5) / RINGS) ^ 0.65
			floor.list[i].BackgroundColor3, ceiling.list[i].BackgroundColor3 = Sky.shade(breath, r, fronts), Sky.shade(breath, 4 - r, fronts)
		end
		local light = Sky.shade(breath, 2, {}):Lerp(Color3.new(0.5, 0.5, 0.5), 0.55)
		Lighting.Ambient, Lighting.OutdoorAmbient = light, light
		haze.Color, haze.Decay = Sky.shade(breath, 2, fronts), Sky.shade(breath, 1, fronts)
	end
	RunService:BindToRenderStep("Sky", Enum.RenderPriority.Camera.Value + 2, function(dt)
		local eye = workspace.CurrentCamera.CFrame.Position
		for _, s in sides do s[1].CFrame = CFrame.new(eye) * s[2] end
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
