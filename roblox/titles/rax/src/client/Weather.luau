-- 🌧️ rax's weather, drawn with what Roblox has. shared/Weather.luau says what the weather is at this second,
-- from the reading rax wrote (the shared folder's "Weather", put there by server/Weather.luau). Once a second
-- this screen works it out and sets a handful of things the engine already draws. Nothing is sent or asked.
--
--   the day     rax's sky keeps Los Angeles's hour, stretched so its 0.25 is the true sunrise there and its
--               0.75 the true sunset, and has a new picture every three minutes (sky.mjs:14, :28-41). Here that
--               hour is Lighting.ClockTime, where 6 is sunrise and 18 sunset, moved when rax's picture would be.
--               (client/Light.luau puts the engine's sun where rax's is at that hour and sets the light by it.
--               Once it has started it keeps the hour and the latitude, and this leaves them.)
--   the cloud   the share of the sky covered, 0 to 1, is Clouds.Cover (the engine's reference: "0 to 1, sparse
--               cloud cover to full cloud cover"). How thick and what colour a cloud is stays the engine's.
--   the wind    where it blows to and how fast (air.mjs:23 heading), as workspace.GlobalWind, which carries
--               the engine's clouds. A metre is 1 / 0.3 studs.
--   the rain    view.mjs:14292-14343. Drops fall at 9 to 14 m a second through a square 34 m across round the
--               eye, from 13 to 14 m over its floor, and lean with the wind: each goes sideways by its fall
--               times 0.03 for every metre a second of wind, 0.35 at most. There are 520 times (0.15 + rain)
--               of them, 520 at most. A drop is a streak as long as it falls in 0.065 s, of the colour 7088b0,
--               6 eighths solid at its head and 2 at its tail. Here: two emitters in one plate that size, kept
--               11.8 m over the eye (13.5 less the 1.7 m rax's eye stands at, world.mjs:501), tilted so its
--               drops leave along that lean.
--   the snow    holiday.mjs:118, :451-540. Three flakes in five are in a box 26 m across and 15 tall round the
--               eye, and two in five in one 10 across and 8 tall, each box four tenths under the eye and six
--               over. A flake falls at 0.8 to 1.7 m a second and drifts at 0.42 of the wind. It is 0.052 to
--               0.108 m across in the wide box and 0.024 to 0.08 in the near one, of the colour f2f7ff, 6 and 7
--               eighths solid. There are 800 times (0.3 + 0.8 of the snow) of them, 800 at most: rax's count
--               for a picture it has had to draw smaller (view.mjs:14405; its full count is 1700), since this
--               room has no frames to spare on a console. Here: an emitter in each box, turned so its flakes
--               leave along the fall and the drift.
--
-- The desk comes first. Once a desk order has set the hour (server/Works.luau `time`, which leaves "DeskHour" on
-- Lighting), the day here is left at that hour for as long as the server runs. A desk's `sky` makes an Atmosphere
-- and sets the outdoor light; the weather makes no Atmosphere and touches neither, nor the grade (client/Post.luau).
--
-- With no line, or one too old, there is no weather: no cloud, no wind, nothing falling, as a page of rax has
-- none until it has a reading (client.mjs:9765). The day keeps the last sunrise and sunset it was told, and
-- before any line the room's hour is left as it was built.
--
-- What is not rax's:
--   a drop and a flake are the engine's own particle picture (a small white star), since the room has no plain
--   one of its own. A drop is one colour, 0.41 solid (the mean of rax's streak), and how narrow Squash makes it
--   is not a published measure. A flake fades in and out over the ends of its six seconds, where rax's are
--   always there: rax wraps a fixed field of them round the eye, and an emitter's are born and die.
--   every flake of a box drifts along one line (a slow one drifts less than rax's would), and none sways.
--   an emitter gives 400 a second at most, and 100 on a phone, so a phone has fewer drops than rax.
-- Not here, because nothing in Roblox is the same thing without more than this room can pay:
--   snow lying on the ground and parting round a body (snowbed.mjs, snow-sim.mjs, holiday.mjs:519), rain that
--   stops under a roof (view.mjs:14320) and its sound on the ground (sfx.mjs:150), the motes that show the air
--   (view.mjs:14345), the air's eddies, thermals and gusts from place to place (air.mjs:66 airAt),
--   rax's own sky: its three colours, its sun's path and its stars (sky.mjs:50-77, sky-dome.mjs) and the bed of
--   cloud under its stage (stage-clouds.mjs). The sky here is the engine's, at rax's hour.
--   (rax itself draws no cover of cloud overhead from the reading: its cloud makes the showers, dims a name and
--   stills the thermals. The engine's clouds are what the room has for the same number.)
local Lighting, Run = game:GetService("Lighting"), game:GetService("RunService")
local METRE = 1 / 0.3
local EYE = 1.7 -- rax's eye over its floor, in metres (world.mjs:501)

return function(Shared)
	local Weather = require(Shared:WaitForChild("Weather"))

	-- A part nothing meets or sees, for an emitter to fill. Sizes in metres.
	local function room(name, wide, tall)
		local part = Instance.new("Part")
		part.Name, part.Size, part.Transparency = name, Vector3.new(wide, tall, wide) * METRE, 1
		part.Anchored, part.CanCollide, part.CanTouch, part.CanQuery, part.CastShadow = true, false, false, false, false
		return part
	end
	local function emitter(part, color, clear)
		local e = Instance.new("ParticleEmitter")
		e.Enabled, e.Rate, e.Color = false, 0, ColorSequence.new(Color3.fromHex(color))
		e.EmissionDirection, e.SpreadAngle, e.Rotation, e.RotSpeed = Enum.NormalId.Bottom, Vector2.zero, NumberRange.new(0), NumberRange.new(0)
		e.LightEmission, e.LightInfluence, e.Acceleration, e.Drag = 0, 0, Vector3.zero, 0
		e.Transparency, e.Parent = clear, part
		return e
	end

	-- 🌧️ The rain's plate, and its two emitters (one gives 400 a second at most; 520 drops want 444).
	local RAIN = { most = 520, wide = 34, top = 13.5, slow = 9, fast = 14, lean = 0.03, leans = 0.35, shutter = 0.065 }
	RAIN.mean = (RAIN.slow + RAIN.fast) / 2
	RAIN.life = RAIN.top / RAIN.mean -- seconds from the plate to the floor
	local rain = room("RaxRain", RAIN.wide, 1)
	local drops = {}
	for n = 1, 2 do
		local e = emitter(rain, "7088b0", NumberSequence.new(1 - (6 * 0.18 + 4 * 0.27 + 2 * 0.55) / 8))
		e.Orientation, e.Lifetime = Enum.ParticleOrientation.VelocityParallel, NumberRange.new(RAIN.life)
		e.Size, e.Squash = NumberSequence.new(RAIN.mean * RAIN.shutter * METRE), NumberSequence.new(3)
		drops[n] = e
	end

	-- ❄️ The snow's two boxes.
	local SNOW = { most = 800, slow = 0.8, fast = 1.7, drift = 0.42, life = 6 }
	SNOW.mean = (SNOW.slow + SNOW.fast) / 2
	local boxes = {}
	for n, box in { { wide = 26, tall = 15, share = 3 / 5, least = 0.052, most = 0.108, solid = 6 / 8 }, { wide = 10, tall = 8, share = 2 / 5, least = 0.024, most = 0.08, solid = 7 / 8 } } do
		local part = room("RaxSnow" .. n, box.wide, box.tall)
		local clear = 1 - box.solid
		local e = emitter(part, "f2f7ff", NumberSequence.new({ NumberSequenceKeypoint.new(0, 1), NumberSequenceKeypoint.new(0.1, clear), NumberSequenceKeypoint.new(0.9, clear), NumberSequenceKeypoint.new(1, 1) }))
		local middle, either = (box.least + box.most) / 2 * METRE, (box.most - box.least) / 2 * METRE
		e.Size = NumberSequence.new({ NumberSequenceKeypoint.new(0, middle, either), NumberSequenceKeypoint.new(1, middle, either) })
		e.Lifetime = NumberRange.new(SNOW.life)
		pcall(function() e.Shape, e.ShapeStyle = Enum.ParticleEmitterShape.Box, Enum.ParticleEmitterShapeStyle.Volume end)
		box.part, box.emitter, box.lift = part, e, box.tall * 0.1 * METRE -- (four tenths of it under the eye, six over)
		boxes[n] = box
	end

	local clouds = Instance.new("Clouds")
	clouds.Name, clouds.Enabled, clouds.Cover = "RaxClouds", false, 0

	-- A turn that sends what leaves a part's underside along `way` (studs a second, downward).
	local function along(way)
		local up = -way.Unit
		local right = Vector3.xAxis - up * up.X
		return CFrame.fromMatrix(Vector3.zero, right.Unit, up)
	end

	local reading, day -- the line as last read, and the last zone, sunrise and sunset told
	local function take()
		reading = Weather.read(Shared:GetAttribute("Weather"))
		if reading then day = reading end
	end
	Shared:GetAttributeChangedSignal("Weather"):Connect(take)
	take()
	-- The desk's hour, put back over whatever this screen had set.
	Lighting:GetAttributeChangedSignal("DeskHour"):Connect(function()
		local hour = Lighting:GetAttribute("DeskHour")
		if type(hour) == "number" and not Lighting:GetAttribute("RaxSun") then Lighting.ClockTime = hour end
	end)

	local raining, snowing, rainTurn, snowTurn, step = false, false, CFrame.identity, CFrame.identity, nil
	local function set(now)
		local base = if reading and now - reading.at <= Weather.FRESH then reading else nil
		local w = base and Weather.at(base, now)
		-- The day, at the picture rax's sky is on.
		if day and Lighting:GetAttribute("DeskHour") == nil and not Lighting:GetAttribute("RaxSun") then -- (client/Light.luau keeps the hour once it has started: "RaxSun")
			local picture = Weather.step(Weather.sky(Weather.clock(now, day.shift), day.rise, day.set))
			if picture ~= step then
				step = picture
				Lighting.ClockTime = picture / Weather.STEPS * 24
			end
		end
		clouds.Enabled, clouds.Cover = w ~= nil, if w then w.cloud else 0
		if clouds.Enabled and not clouds.Parent then clouds.Parent = workspace.Terrain end
		local x, z = 0, 0
		if w then x, z = Weather.heading(w) end
		local to = Vector3.new(x, 0, -z) -- (rax's z is Roblox's -z)
		workspace.GlobalWind = if w then to * w.wind * METRE else Vector3.zero

		-- The rain.
		local count = if w and w.rain > 0 then math.round(RAIN.most * math.min(1, 0.15 + w.rain)) else 0
		raining = count > 0
		if raining then
			local lean = math.min(RAIN.leans, w.wind * RAIN.lean)
			local way = to * lean - Vector3.yAxis -- for each metre it falls
			rainTurn = along(way)
			for _, e in drops do
				e.Speed, e.Rate = NumberRange.new(RAIN.slow * way.Magnitude * METRE, RAIN.fast * way.Magnitude * METRE), count / RAIN.life / #drops
			end
			if not rain.Parent then rain.Parent = workspace end
		end
		for _, e in drops do e.Enabled = raining end

		-- The snow.
		count = if w and w.snow > 0 then math.min(2600, math.round(SNOW.most * math.min(1, 0.3 + 0.8 * w.snow))) else 0
		snowing = count > 0
		if snowing then
			local way = to * (SNOW.drift * w.wind / SNOW.mean) - Vector3.yAxis
			snowTurn = along(way)
			for _, box in boxes do
				box.emitter.Speed = NumberRange.new(SNOW.slow * way.Magnitude * METRE, SNOW.fast * way.Magnitude * METRE)
				box.emitter.Rate = count * box.share / SNOW.life
				if not box.part.Parent then box.part.Parent = workspace end
			end
		end
		for _, box in boxes do box.emitter.Enabled = snowing end
	end

	-- What falls is kept round the eye.
	local me = game:GetService("Players").LocalPlayer
	Run.RenderStepped:Connect(function()
		if not (raining or snowing) then return end
		local camera = workspace.CurrentCamera
		if not camera then return end
		-- (Nothing falls in the Gib Shop or on the way to it: they are another room, and under a roof. rax/partitions.mjs:10;
		-- view.mjs:14320. What falls is left over the bowl where the eye last was.)
		if me:GetAttribute("Shop") or me:GetAttribute("Midlife") then return end
		local eye = camera.CFrame.Position
		if raining then rain.CFrame = rainTurn + eye + Vector3.yAxis * (RAIN.top - EYE) * METRE end
		if snowing then
			for _, box in boxes do box.part.CFrame = snowTurn + eye + Vector3.yAxis * box.lift end
		end
	end)

	local last
	while true do
		local now = Weather.now()
		if now ~= last then
			last = now
			pcall(set, now)
		end
		task.wait(0.25)
	end
end
