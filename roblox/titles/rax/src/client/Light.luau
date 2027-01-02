-- 🌞 rax's light, set on what Roblox lights by (shared/Light.luau says what it is and where rax has it).
-- Nothing is sent or asked: each screen works the light out from the clock the room shares and the weather's
-- line (client/Weather.luau), and sets a handful of things the engine already draws. The project file asks for
-- the engine's Realistic lighting, and for light before distance when a device must give one up.
--
--   the sun      Every fifteen seconds: rax's sun for the sky's hour (sky.mjs:59), as the raft's deck sees it
--                (bowl-ship.mjs:518), and the moon across from it by night. Roblox has an hour and a latitude
--                and no sun to point, so both are searched for until its own sun stands there (Light.aim, which
--                asks Lighting:GetSunDirection). "RaxSun" on Lighting says the hour is kept here, and
--                client/Weather.luau leaves it. The desk's hour (server/Works.luau `time`) is lit the same way.
--   the lamp     Brightness and ColorShift_Top: rax's lamp, orange low and nearly white well up, 2.3 strong as
--                the sun and a quarter of that as the moon (lens-host.mjs:107).
--   the sky      OutdoorAmbient and Ambient from the picture of the sky rax is on, one every three minutes
--                (sky.mjs:53; lens-host.mjs:121-126), and ExposureCompensation for rax's 0.78 (lens-host.mjs:127).
--                Under snow the picture is rax's snow sky (sky.mjs:82 overcast).
--   the air      An Atmosphere, if the room has none: the horizon's colour, warmer toward a low sun as rax's
--                glow is (sky.mjs:97-102). client/Post.luau starts it 25 m off.
--   the night    The grade's tint (bowl-light.mjs:70), and the court's own light (bowl-light.mjs:63-104): eight
--                lamps under the coping, on the axes and the diagonals, blue on an axis and violet on a diagonal,
--                each with a lit strip on the lip at 3.76 m. They come on with rax's midnight and are off by day.
--   the rim      rax's bowl shades itself by a ring of 32 plain boxes in the wall behind the lip (view.mjs:3809).
--                The same boxes stand here, inside the deck and the tub where none is seen: the stones and the
--                deck are drawn as meshes that cast nothing, and the rings under them are clear.
--   the polish   rax's stone mirrors its sky, 0.11 of it head on and 0.59 at a glance (lens-host.mjs:356-376).
--                Here: EnvironmentSpecularScale 1, so what is smooth takes the engine's sky.
--   a muzzle     rax's pistol lights 1.3 m round its muzzle, amber, 0.8 strong, while its flare lasts
--                (view.mjs:8040). client/Gun.luau's flare calls Light.flash. (rax's SMG has the flare alone.)
--   a lit stone  lights what stands on it, to 2 m up and 1.1 m out (glow-stones.mjs:251 floorBounce): a light
--                a hand over a stone while client/Song.luau has it glowing.
-- No light here casts a shadow but the sun and the moon.
--
-- The desk comes first. Its hour is lit as any other. Its `sky` (server/Works.luau, which leaves "DeskSky" on
-- Lighting) owns the Atmosphere and the outdoor light from then on, and this leaves both.
--
-- What a screen is given (Light.tier): 0 the sun, the sky, the air, the rim and the strips; 1 the court's eight
-- lamps too; 2 the short lights as well, four muzzles and six stones at once. A level a player set is kept to;
-- left to Roblox, a phone has 1 and the rest 2. A screen that runs under 40 frames a second for twenty seconds,
-- in front, gives one level up and does not take it back.
--
-- What is not rax's:
--   how bright a Roblox light is for one of rax's (LOCAL), and how thick and hazy the air is (AIR): guesses.
--   rax's moon is straight across from its sun. The engine's moon is where the engine puts it.
--   rax's shadows darken the picture by a fifth at most, a tenth under the moon (shadow.mjs:76, view.mjs:3821).
--   The engine's are as dark as the sky's light leaves them, and it has no measure for that.
--   the sky's own colours overhead, its stars and its discs are the engine's (client/Weather.luau says why).
-- Not here:
--   the raft's turning. rax's deck goes round once in ten minutes and rocks on the swell (bowl-ship.mjs:430,
--   :458), so its sun goes round the deck and its shadows sweep. This room's deck does not turn (client/Wash.luau
--   keeps a wave's bearing in the sea's frame), and the sun would be the only thing that did.
--   the goal's gold, the ball's halo, the flower's lamp and the rocket's fire on the stone (bowl-light.mjs:86,
--   :105-120): the room has none of those games. A flying head's glint (view.mjs:8478). The sky's own lamps
--   (view.mjs:6603). The walkway's keys have their lights already (client/Piano.luau), the obby's pads theirs
--   (client/Obby.luau) and the shop its own (server/Midlife.luau).
--   lightning, and a sky dimmed by cloud or rain: rax has neither.
local Lighting, Run = game:GetService("Lighting"), game:GetService("RunService")
local Input, Gui = game:GetService("UserInputService"), game:GetService("GuiService")
local METRE = 1 / 0.3
local EVERY = 15 -- seconds between looks at the sun
local LOCAL = 2.5 -- a PointLight's Brightness for 1 of rax's light: a guess
local AIR = { density = 0.2, haze = 1 } -- how thick the air is and how hazy its horizon: guesses (rax's is 0.15 of the sky's colour at 185 m)
local SLOW, PATIENCE = 40, 2 -- frames a second, and how many ten-second stretches under it before a level is given up
local MUZZLES, FEET = 4, 6 -- short lights at once, at most

local Light = {}
local flash -- (set when the room's light has started)

-- A muzzle's light at a place (studs), for `seconds`.
function Light.flash(at, seconds)
	if flash then flash(at, seconds) end
end

function Light.start(Shared)
	local Math, Weather, Wire = require(Shared:WaitForChild("Light")), require(Shared:WaitForChild("Weather")), require(Shared:WaitForChild("Wire"))
	local Stones, Shapes = require(Shared:WaitForChild("Stones")), require(Shared:WaitForChild("Shapes"))
	local function color(c) return Color3.new(c[1], c[2], c[3]) end

	local saved = 0
	pcall(function() saved = UserSettings():GetService("UserGameSettings").SavedQualityLevel.Value end)
	local tier = Math.tier(saved, Wire.device(Gui:IsTenFootInterface(), Input:GetStringForKeyCode(Enum.KeyCode.ButtonA) == "ButtonCross", Input.PreferredInput.Name))

	local folder = Instance.new("Folder")
	folder.Name = "Light"
	local function plain(name, size, at)
		local part = Instance.new("Part")
		part.Name, part.Size, part.CFrame, part.Anchored = name, size * METRE, at, true
		part.CanCollide, part.CanTouch, part.CanQuery, part.CastShadow = false, false, false, false
		part.Material, part.Parent = Enum.Material.SmoothPlastic, folder
		return part
	end
	local function lamp(parent, range, shade)
		local light = Instance.new("PointLight")
		light.Range, light.Color, light.Shadows, light.Enabled, light.Brightness, light.Parent = range * METRE, shade, false, false, 0, parent
		return light
	end

	-- 🌑 The rim: rax's ring of boxes, from the court's level to just under the walk's top (view.mjs:3810-3811).
	local RIM, walk = Math.RIM, Shapes.walk
	local top, inner = walk.y - RIM.under, walk.inner + RIM.out
	for side = 1, RIM.sides do
		local box = plain("Rim", Vector3.new(2 * (inner + RIM.deep) * math.tan(math.pi / RIM.sides) + RIM.slack, top, RIM.deep),
			CFrame.Angles(0, side / RIM.sides * 2 * math.pi, 0) * CFrame.new(0, top / 2 * METRE, -(inner + RIM.deep / 2) * METRE))
		box.Color, box.CastShadow = Color3.fromHex("595757"), true
	end

	-- 🌙 The court's lamps and their strips (bowl-light.mjs:74-99). A lamp is a hand inside the lip, so the bank
	-- under it is turned to it: rax's pool is painted on the stone whichever way it faces.
	local NIGHT = Math.NIGHT
	local lip = Shapes.bowl.lip
	local low, high = Shapes.bowl.court, lip -- (where the bank is as high as the strip)
	for _ = 1, 30 do
		local r = (low + high) / 2
		if Stones.height(r) < NIGHT.strip.y then low = r else high = r end
	end
	local lamps = {}
	for k = 0, 7 do
		local turn = CFrame.Angles(0, k * math.pi / 4, 0)
		local hue = color(if k % 2 == 0 then NIGHT.axis else NIGHT.diagonal)
		local post = plain("Lamp", Vector3.new(0.05, 0.05, 0.05), turn * CFrame.new(0, NIGHT.strip.y * METRE, -(lip - NIGHT.strip.ends[2]) * METRE))
		post.Transparency = 1
		local strip = plain("Strip", Vector3.new(NIGHT.strip.ends[1] + NIGHT.strip.ends[2], NIGHT.strip.edge[1] + NIGHT.strip.edge[2], 0.06), turn * CFrame.new(0, NIGHT.strip.y * METRE, -low * METRE))
		strip.Material, strip.Transparency = Enum.Material.Neon, 1
		strip.Color = Color3.new(math.min(1, hue.R + NIGHT.strip.lift), math.min(1, hue.G + NIGHT.strip.lift), math.min(1, hue.B + NIGHT.strip.lift))
		lamps[k + 1] = { light = lamp(post, NIGHT.pool, hue), strip = strip }
	end
	local night = 0
	local function court()
		for _, l in lamps do
			l.strip.Transparency = 1 - NIGHT.strip.gain * night
			l.light.Enabled, l.light.Brightness = tier >= 1 and night > 0.01, NIGHT.spill * night * LOCAL
		end
	end

	-- ✴️ The short lights: each a point in one clear part, handed round.
	local holder = plain("Short", Vector3.new(0.05, 0.05, 0.05), CFrame.new())
	holder.Transparency = 1
	local function points(count, range, shade)
		local list = {}
		for i = 1, count do
			local at = Instance.new("Attachment")
			at.Parent = holder
			list[i] = { at = at, light = lamp(at, range, shade), until_ = 0, long = 1 }
		end
		return list
	end
	local MUZZLE, FOOT = Math.MUZZLE, Math.FOOT
	local muzzles, feet = points(MUZZLES, MUZZLE.reach, color(MUZZLE.color)), points(FEET, FOOT.high, Color3.fromRGB(255, 240, 170)) -- (a lit stone's colour is client/Surface.luau's GLOW)
	local next, burning = 0, 0
	flash = function(at, seconds)
		if tier < 2 then return end
		next = next % MUZZLES + 1
		local m = muzzles[next]
		m.at.WorldPosition, m.until_, m.long, m.light.Enabled = at, os.clock() + seconds, seconds, true
		burning = math.max(burning, m.until_)
	end
	Run.RenderStepped:Connect(function()
		if burning == 0 then return end
		local now = os.clock()
		for _, m in muzzles do
			local left = m.until_ - now
			m.light.Enabled = left > 0
			if left > 0 then m.light.Brightness = MUZZLE.level * LOCAL * left / m.long end -- (view.mjs:8040: 0.8 * (1 - age))
		end
		if now >= burning then burning = 0 end
	end)
	-- A lit stone's light: client/Surface.luau's Stones.light colours the stone, and this stands a light over it.
	local held = {} -- cell → one of `feet`
	local function stone(cell, level)
		local f = held[cell]
		if level <= 0 or tier < 2 then
			if f then f.light.Enabled, f.cell, held[cell] = false, nil, nil end
			return
		end
		if not f then
			for _, free in feet do
				if not free.cell then f = free break end
			end
			if not f then return end
			f.cell, held[cell] = cell, f
			f.at.WorldPosition = Vector3.new(cell.x, cell.y + 0.1, cell.z) * METRE
		end
		f.light.Enabled, f.light.Brightness = true, level * LOCAL
	end
	task.spawn(function()
		local wrapped
		while true do
			local draw = Stones.light
			if draw and draw ~= wrapped then
				wrapped = function(cell, level)
					draw(cell, level)
					pcall(stone, cell, level)
				end
				Stones.light = wrapped
			end
			task.wait(2)
		end
	end)
	folder.Parent = workspace

	-- 🌫️ The air, unless the room has one or the desk has said the sky.
	local air = Lighting:FindFirstChildOfClass("Atmosphere")
	if not air and Lighting:GetAttribute("DeskSky") == nil then
		air = Instance.new("Atmosphere")
		air.Name, air.Density, air.Haze, air.Offset, air.Parent = "RaxAir", AIR.density, AIR.haze, 0, Lighting
	else
		air = nil
	end
	Lighting.EnvironmentSpecularScale = 1

	-- 🌞 The sun, the lamp and the sky.
	local built, home = Lighting.ClockTime, Lighting.GeographicLatitude
	local reading, day
	local function take()
		reading = Weather.read(Shared:GetAttribute("Weather"))
		if reading then day = reading end
	end
	Shared:GetAttributeChangedSignal("Weather"):Connect(take)
	take()
	local function probe(hour, latitude)
		Lighting.GeographicLatitude, Lighting.ClockTime = latitude, hour
		local sun = Lighting:GetSunDirection()
		return sun.X, sun.Y, sun.Z
	end
	local hour, latitude, stuck
	local function set()
		local now = Weather.now()
		local desk = Lighting:GetAttribute("DeskHour")
		local t = if type(desk) == "number" then desk % 24 / 24 elseif day then Weather.sky(Weather.clock(now, day.shift), day.rise, day.set) else built / 24
		local fresh = if reading and now - reading.at <= Weather.FRESH then reading else nil
		local snowing = fresh ~= nil and Weather.at(fresh, now).snow > 0
		local x, y, z = Math.sun(t)
		x, y, z = Math.deck(x, y, z, Math.heading(now))
		-- (rax's z is Roblox's -z.)
		local off = 180
		if not stuck then hour, latitude, off = Math.aim(x, y, -z, probe, hour, latitude) end
		if off > 2 then
			-- The engine's sun could not be put there: the sky's hour as it is, the latitude as built, and no more asking.
			stuck = true
			Lighting.GeographicLatitude, Lighting.ClockTime = home, t * 24
		else
			Lighting.GeographicLatitude, Lighting.ClockTime = latitude, hour
		end
		Lighting:SetAttribute("RaxSunOff", math.round(off * 100) / 100) -- (degrees between rax's sun and the engine's, to be read in Studio: 180 is given up)
		local look = Math.look(Weather.step(t), y, snowing)
		Lighting.Brightness, Lighting.ColorShift_Top = look.brightness, color(look.shift)
		Lighting.Ambient, Lighting.ExposureCompensation = color(look.ambient), look.exposure
		if Lighting:GetAttribute("DeskSky") == nil then
			Lighting.OutdoorAmbient = color(look.outdoor)
			if air and air.Parent then air.Color, air.Decay, air.Glare = color(look.near), color(look.far), look.glare end
		end
		local grade = Lighting:FindFirstChild("RaxGrade")
		if grade then grade.TintColor = color(look.tint) end
		if look.night ~= night then
			night = look.night
			court()
		end
	end
	Lighting:SetAttribute("RaxSun", true)
	Lighting:GetAttributeChangedSignal("DeskHour"):Connect(function() task.defer(pcall, set) end)
	Lighting:GetAttributeChangedSignal("DeskSky"):Connect(function() task.defer(pcall, set) end)

	-- A screen too slow for its level gives one up. (A stretch with the window behind says nothing: Roblox slows it.)
	local frames, focused, away, under = 0, true, false, 0
	Input.WindowFocusReleased:Connect(function() focused, away = false, true end)
	Input.WindowFocused:Connect(function() focused = true end)
	Run.RenderStepped:Connect(function() frames += 1 end)
	task.spawn(function()
		task.wait(30) -- (the room is still being made)
		while tier > 0 do
			frames, away = 0, not focused
			task.wait(10)
			under = if not away and frames < SLOW * 10 then under + 1 else 0
			if under >= PATIENCE then
				tier, under = tier - 1, 0
				pcall(court)
				if tier < 2 then
					for _, f in feet do f.light.Enabled = false end
				end
			end
		end
	end)

	while true do
		pcall(set)
		task.wait(EVERY)
	end
end

return Light
