-- 😱 A body that falls screams, and one the sea has hums (rax/sfx.mjs:76 fallDepth, 1275 fallScream, 1050 seaHum,
-- 1238 waterCry, 1022 stopScream; view.mjs:814 drawCryPortrait, 8814 flail). Every screen works it out for every
-- body from how that body moves, as rax does from its snapshot (sfx.mjs:1248 otherFalls): nothing is sent.
--
--   the rule     fallDepth, for a ship (this room is the tub on its sea), 0 … 1 or nothing:
--                  over the tub (within the walk's outer edge, 16.4 m): only a body in the air coming down at
--                    17 m/s or more, which is a fall of just over five metres: (speed − 17) / 20. Not on a board,
--                    and not over the mat after touching its cloth: a bounce, however high, is quiet
--                  past the walk: in the air over the side. From the lip at once, going up or down; below the
--                    walk only when falling faster than 8 m/s. 0 at the walk's height (4.1), 1 at the sea (−1.4)
--                  never on the ground, swimming in the pool, climbing, leaping out of the pool, or coming in
--                    from the sky (a new body until it first stands)
--                  in the sea: how far it has sunk (world.mjs:690 sinkPhase: 0.4 s afloat, then 1.25 s down)
--   the scream   one sine a body, on G, A or B over middle C, drawn for each scream. It catches upward (300 cents
--                in 85 ms if it began at 17 m/s or more, else 180) and settles; it is loud for a tenth of a second
--                (0.037, or 0.031) and falls to a murmur of 0.009; and its pitch slides to the A under middle C
--                as the depth goes to 1. One's own is in the head; another's is at its body, full to 8 m.
--                It ends in 90 ms. Into the pool it holds 1.4 s more.
--   the hum      in the sea the scream gives way (over 180 ms) to a hum: three sines on 147 Hz falling to 110 in
--                0.55 s, over a breath of noise through a band. It goes on through the drowning and the time
--                away, and comes back down out of the sky with the new body, an octave lower by the ground and
--                the breath brighter as it rushes. It ends in 0.32 s when the body stands.
--   the face     one's own portrait, at the bottom left, is the cry while the rule says a depth: on a dark plate,
--                startled under 0.07, a gasp under 0.18, then a scream whose mouth is square and round by turns
--                every 120 ms, a tongue in it, shaking a pixel either way every 60 ms. In the sea it is blue: the
--                scream, then lips pressed shut and humming, rings of air going up from the mouth.
--   the flail    for as long as it screams and is coming down, a body's legs run on the air and its arms are
--                thrown up over the head and beat, each on its own count (view.mjs:8814, 9044, 9045, 9076).
--
-- A sample for a live voice: each voice is a loop (sounds.mjs scream) played quicker or slower for its pitch and
-- set louder or softer a frame at a time by rax's own curves. The breath's band is moved by playing its loop
-- quicker, which also makes its grain quicker. rax's glides are on the audio clock; these are a frame's step.
--
-- How this room's clock differs. The room takes a body 0.4 s after the sea has it (server/init.server.luau:79)
-- and the 1.25 s of sinking is inside its time away (server/Midlife.luau). So the sinking is counted here from
-- the moment the sea has the body, through its death: the hum deepens and the blue face hums for those 1.25 s
-- though the body is already gone.
--
-- Not here: the second, smaller bowl alongside (tramp-bowl.mjs: this room has none), boats, balloons and wings;
-- the obby's grip (a body holding a pad does not fall at 17 m/s); the note that follows a body through broken
-- glass (client.mjs:6058: no glass here); the hum's bright upper sine that travels with the returning body's tip
-- (sfx.mjs:1104: the return's folding stones are not in this room); the crosshair that becomes the face off a
-- tower's roof (view.mjs:13551: a tower's rule, in metres to the street); a face on another body's head (rax
-- draws none: others see the flail and hear the voice). The pulse racing overboard (gait.mjs:331: 150 + 34 ×
-- depth) is the HUD's: the depth is left for it as this player's attribute "Overboard".
local Players, Run, Gui = game:GetService("Players"), game:GetService("RunService"), game:GetService("GuiService")
local clamp, exp, sin, pi = math.clamp, math.exp, math.sin, math.pi
local hex = Color3.fromHex
local WALK_OUT, WALK_Y, SEA, EYE = 16.4, 4.1, -1.4, 1.7 -- (bowl-walk.mjs:19, bowl-ship.mjs:13, world.mjs:501)
local YELP = 17 -- (sfx.mjs:74)
local SWIM, SINK = 0.4, 1.25 -- seconds afloat, then sinking (world.mjs:689)
local TAKEN = -1.9 -- the root's height at which the room counts a body as in the sea (server/init.server.luau:86)
local NOTES = { 392, 440, 392 * 2 ^ (4 / 12) } -- (sfx.mjs:35 note(0 … 2))
-- A Roblox volume to one of rax's: what this room's other sounds were set by (0.9 for rax's 0.031).
local LOUD = 29
-- The most each loop reaches for a level of 1 (sounds.mjs scream; a file is as loud as it can be).
local PEAK_TONE, PEAK_AIR = 1.1757, 0.479
local THIGH, HIP = 0.37, 0.74 -- (client/Gait.luau)

-- The portrait's faces (view.mjs:804-809): eleven squares by eleven, two pixels each. The first five rows are the eyes.
local EYES = { "...........", ".###...###.", ".#.#...#.#.", ".###...###.", "..........." }
local function over(mouth)
	local rows = table.clone(EYES)
	for _, row in mouth do table.insert(rows, row) end
	return rows
end
local FACES = {
	startled = { "...........", "...........", "..#.....#..", "...........", "...........", "...........", "...........", "...#####...", "...........", "...........", "..........." },
	gasp = { "...........", "..##...##..", "..##...##..", "...........", "...........", "....###....", "...#...#...", "...#...#...", "....###....", "...........", "..........." },
	humming = { "...........", "...........", ".#..#.#..#.", "..##...##..", "...........", "...........", "...........", "...#####...", "...........", "...........", "..........." },
	open = over({ "..#######..", "..#.....#..", "..#.....#..", "..#.....#..", "..#######..", "..........." }),
	round = over({ "...#####...", "..#.....#..", "..#.....#..", "..#.....#..", "...#####...", "..........." }),
}

local function unit(x) return clamp(x, 0, 1) end
local function ease(x)
	x = clamp(x, 0, 1)
	return x * x * (3 - 2 * x)
end
local function toward(now, to, dt, tau) return to + (now - to) * exp(-dt / tau) end

return function(shared)
	local me = Players.LocalPlayer
	local Audio, Gait = require(script.Parent:WaitForChild("Audio")), require(script.Parent:WaitForChild("Gait"))
	local Tide, Stones = require(shared:WaitForChild("Tide")), require(shared:WaitForChild("Stones"))

	-- The court's mat (server/Bowl.luau: its middle, height and radius).
	local mat = { x = 0, y = 0, z = 0, half = 3.6 }
	task.spawn(function()
		local bowl = workspace:WaitForChild("Bowl", 30)
		local x, y, z, half = string.match(bowl and bowl:GetAttribute("Mat") or "", "(%S+) (%S+) (%S+) (%S+)")
		if tonumber(half) then mat = { x = tonumber(x), y = tonumber(y), z = tonumber(z), half = tonumber(half) } end
	end)

	-- 🔊 The voices: one a body at most. (`dying`: let go, fading.)
	local voices, dying = {}, {}
	local function loop(name, pin, speed)
		return Audio.loop(name, { at = pin, ref = 8, volume = 0, speed = speed }) -- (full to 8 m: sfx.mjs:1056, 1287. Nothing, where the sound has no id.)
	end
	local function pinFor(key, at)
		if key == me then return nil end -- (one's own is in the head)
		local pin = Instance.new("Attachment")
		pin.Name, pin.WorldPosition, pin.Parent = "RaxScream", at, workspace.Terrain
		return pin
	end
	local function stop(key, release)
		local v = voices[key]
		if not v then return end
		voices[key] = nil
		-- (sfx.mjs:1029: a time constant of a seventh of the fade, and cut at its end)
		v.fade = release or (if v.hum then 0.32 else 0.09)
		v.over = os.clock() + v.fade
		table.insert(dying, v)
	end
	local function cry(key, at, depth, speed)
		local v = voices[key]
		if v and v.hum then
			stop(key)
			v = nil
		end
		if not v then
			local pitch = NOTES[math.random(3)]
			v = { born = os.clock(), pitch = pitch, f = pitch, to = pitch, yelp = speed >= YELP, out = 1, pin = pinFor(key, at) }
			v.cry = loop("scream", v.pin, pitch / 441)
			voices[key] = v
		end
		v.at = at
		v.to = v.pitch + (220 - v.pitch) * ease(depth) -- (sfx.mjs:1305)
	end
	-- (`sunk`: 0 … 1 under the sea. `altitude`: metres over the court, coming back out of the sky.)
	local function hum(key, at, sunk, altitude)
		local v = voices[key]
		if not (v and v.hum) then
			stop(key, 0.18)
			v = { hum = true, born = os.clock(), band = 460, breath = 0.08, throat = 1, drop = 0, out = 1, pin = pinFor(key, at) }
			v.tone, v.air = loop("humTone", v.pin, 147 / 110), loop("humAir", v.pin, 1)
			voices[key] = v
		end
		v.at = at
		-- (sea-return.mjs:43 returnMotion; sfx.mjs:1090-1100)
		local air = altitude ~= nil
		local rush = if air then ease(altitude / 30) else ease((sunk - 0.44) / 0.56)
		local pull = if air then 0 else ease(sunk / 0.44) * (1 - rush)
		local landing = if air then 1 - rush else 0
		local sweep = if air then math.max(0, 1 - math.abs(altitude - 4) / 4) else 0
		v.bandTo = 460 - 140 * pull + 520 * rush + 420 * sweep
		v.breathTo = 0.08 + 0.05 * pull + 0.16 * rush + 0.12 * sweep
		v.throatTo = 1 - 0.25 * pull - 0.48 * rush - 0.3 * landing
		if air then v.dropTo = landing end
	end
	local function sound(v, dt, now)
		local t = now - v.born
		if v.pin and v.at then v.pin.WorldPosition = v.at end
		if v.hum then
			-- (sfx.mjs:1057: up to 0.034 in 0.28 s, then down to 0.023)
			local gain = if t < 0.28 then 0.034 * t / 0.28 elseif t < 0.34 then 0.034 else 0.023 + 0.011 * exp(-(t - 0.34) / 0.46)
			v.band, v.breath, v.throat = toward(v.band, v.bandTo or v.band, dt, 0.075), toward(v.breath, v.breathTo or v.breath, dt, 0.08), toward(v.throat, v.throatTo or v.throat, dt, 0.12)
			v.drop = toward(v.drop, v.dropTo or v.drop, dt, 0.075) -- (an octave down by the ground: sfx.mjs:1099)
			if v.tone then
				v.tone.speed((147 / 110) ^ (1 - math.min(t, 0.55) / 0.55) * 2 ^ -v.drop)
				v.tone.volume(LOUD * gain * v.throat * PEAK_TONE * v.out)
			end
			if v.air then
				v.air.speed(v.band / 460)
				v.air.volume(LOUD * gain * v.breath * PEAK_AIR * v.out)
			end
		else
			-- (sfx.mjs:1291-1296: the catch, and the level)
			local peak, top = if v.yelp then 300 else 180, if v.yelp then 0.037 else 0.031
			local cents = if t < 0.085 then peak * t / 0.085 else peak * exp(-(t - 0.085) / 0.075)
			local gain = if t < 0.055 then top * t / 0.055 elseif t < 0.11 then top else 0.009 + (top - 0.009) * exp(-(t - 0.11) / 0.34)
			v.f = toward(v.f, v.to, dt, 0.06)
			if v.cry then
				v.cry.speed(v.f * 2 ^ (cents / 1200) / 441)
				v.cry.volume(LOUD * gain * v.out)
			end
		end
	end
	local function gone(v)
		if v.cry then v.cry.stop() end
		if v.tone then v.tone.stop() end
		if v.air then v.air.stop() end
		if v.pin then v.pin:Destroy() end
	end

	-- 🖼️ The portrait (client/Hud.luau corner: the player's head shot, 24 HUD pixels square in its rim).
	local still = false -- (rax draws it without its beat for whoever asks for less motion: view.mjs:815)
	pcall(function() still = Gui.ReducedMotionEnabled end)
	local portrait, plate, layer, cells, tongue, rings, drawn = nil, nil, nil, nil, nil, nil, nil
	local function square(into, color)
		local f = Instance.new("Frame")
		f.BorderSizePixel, f.BackgroundColor3, f.Visible, f.Parent = 0, color, false, into
		return f
	end
	local function find()
		if portrait and portrait.Parent and plate and plate.Parent == portrait then return true end
		portrait, plate, drawn = nil, nil, nil
		local screen = me:FindFirstChild("PlayerGui") and me.PlayerGui:FindFirstChild("Rax")
		for _, thing in if screen then screen:GetDescendants() else {} do
			if thing:IsA("ImageLabel") and string.find(thing.Image, "AvatarHeadShot", 1, true) then
				portrait = thing
				break
			end
		end
		if not portrait then return false end
		plate = square(portrait, hex("380c28"))
		plate.Name, plate.Size, plate.ClipsDescendants, plate.ZIndex = "Cry", UDim2.fromScale(1, 1), true, portrait.ZIndex + 1
		layer = Instance.new("Frame")
		layer.BackgroundTransparency, layer.BorderSizePixel, layer.Size, layer.Parent = 1, 0, UDim2.fromScale(1, 1), plate
		cells = {}
		for r = 0, 10 do
			cells[r] = {}
			for c = 0, 10 do
				-- (view.mjs:822: px(1 + c·2, 21 − r·2, 2, 2), from the plate's bottom left)
				local f = square(layer, hex("ffe066"))
				f.Position, f.Size = UDim2.fromScale((1 + c * 2) / 24, (1 + r * 2) / 24), UDim2.fromScale(2 / 24, 2 / 24)
				cells[r][c] = f
			end
		end
		tongue = square(layer, hex("ff5378")) -- (view.mjs:837: px(9, 5, 6, 2))
		tongue.Position, tongue.Size = UDim2.fromScale(9 / 24, 17 / 24), UDim2.fromScale(6 / 24, 2 / 24)
		rings = {}
		for i = 1, 12 do rings[i] = square(plate, hex("ffffff")) end
		return true
	end
	local function face(depth, wet)
		if depth == nil then
			if plate and plate.Parent and plate.Visible then plate.Visible = false end
			drawn = nil
			return
		end
		if not find() then return end
		local beat = if still then 0 else os.clock() * 1000
		local shake = if still or wet or depth < 0.18 then 0 elseif math.floor(beat / 60) % 2 == 1 then 1 else -1
		local scream = if wet then 1 else depth
		local name = if wet and depth > 0.08 then "humming" elseif scream < 0.07 then "startled" elseif scream < 0.18 then "gasp" elseif math.floor(beat / 120) % 2 == 1 then "round" else "open"
		local said = name .. (if wet then " wet" else "")
		if said ~= drawn then
			drawn = said
			local ink = hex(if wet then "83faff" else "ffe066")
			plate.BackgroundColor3 = hex(if wet then "052344" else "380c28")
			for r, row in FACES[name] do
				for c = 1, 11 do
					local f = cells[r - 1][c - 1]
					f.Visible, f.BackgroundColor3 = string.sub(row, c, c) == "#", ink
				end
			end
		end
		layer.Position = UDim2.fromScale(shake / 24, 0)
		tongue.Visible = not wet and depth >= 0.18
		-- Air escapes the mouth in little rings, alternating sides (view.mjs:826).
		for i = 0, 2 do
			local rise = (math.floor(beat / 44) + i * 5) % 15
			local x, y = 10 + (if i % 2 == 1 then -1 else 1) * math.floor(rise * 0.62 + 0.5), 6 + rise
			for k, part in { { x + 1, y, 2, 1 }, { x + 1, y + 3, 2, 1 }, { x, y + 1, 1, 2 }, { x + 3, y + 1, 1, 2 } } do
				local f = rings[i * 4 + k]
				f.Visible = wet
				if wet then f.Position, f.Size = UDim2.fromScale(part[1] / 24, (24 - part[2] - part[4]) / 24), UDim2.fromScale(part[3] / 24, part[4] / 24) end
			end
		end
		plate.Visible = true
	end

	-- 🏃 The flail, over the pose client/Gait.luau gave the body this frame (it poses before the physics; this is after).
	local function flail(body)
		local r = Gait.rigs[body]
		local j = r and r.joints
		if not j then return end
		local now = os.clock() * 1000
		for side = 1, 2 do
			local sign = if side == 2 then 1 else -1
			-- (view.mjs:9045: the arm's pitch −2.5 ± 0.75, its elbow out to the side and near straight)
			if j.shoulder[side] then j.shoulder[side].Transform = CFrame.Angles(2.5 - sin(now / 47 + sign * 1.9) * 0.75, 0, 0) end
			if j.elbow[side] then j.elbow[side].Transform = CFrame.new() end
			-- (view.mjs:9076: the foot 0.34 m ahead of and behind its hip, 0.2 up)
			local reach, down = sin(now / 55 + (if side == 2 then pi else 0)) * 0.34, HIP - 0.2
			local d = clamp(math.sqrt(reach * reach + down * down), 0.05, 2 * THIGH - 0.004)
			local flex = pi - math.acos(clamp((2 * THIGH * THIGH - d * d) / (2 * THIGH * THIGH), -1, 1))
			local thigh = math.atan2(reach, down) + flex / 2
			if j.hip[side] then j.hip[side].Transform = CFrame.Angles(thigh + (r.lean or 0), 0, r.tilt or 0) end
			if j.knee[side] then j.knee[side].Transform = CFrame.Angles(-flex, 0, 0) end
			if j.ankle[side] then j.ankle[side].Transform = CFrame.Angles(flex / 2 - math.atan2(reach, down) - 0.64, 0, 0) end
		end
	end

	-- What is known of each body, by its player.
	--   sky      it came in from the sky and has not stood yet (world.mjs:635 skyEntry) · reborn: after drowning
	--   wet      seconds since the sea had it · drowned: its time away is the sea's
	--   beat     it has touched the mat's cloth and is still over it (trampoline.mjs:254 trampolineBeat)
	--   leapt    it left the pool's water by the air and has not come down (world.mjs:1541)
	local known = {}
	local overboard = nil
	Players.PlayerRemoving:Connect(function(player)
		stop(player)
		known[player] = nil
	end)

	Run.Heartbeat:Connect(function(dt)
		dt = clamp(dt, 0.001, 0.1)
		local now = os.clock()
		local _, age = Tide.now()
		local level = Tide.level(age)
		for _, player in Players:GetPlayers() do
			local s = known[player]
			if not s then
				s = {}
				known[player] = s
			end
			local body = player.Character
			local root, human = body and body:FindFirstChild("HumanoidRootPart"), body and body:FindFirstChildOfClass("Humanoid")
			local shop, away = player:GetAttribute("Shop"), player:GetAttribute("Midlife")
			if away == "water" or shop == "water" then
				s.drowned = true
			elseif away == "air" or shop == "air" then
				s.drowned, s.wet = false, nil
			end
			if body ~= s.body and body and root and not shop then
				-- A new body over the bowl (server/Midlife.luau sky): out of the sky, and after the sea, reborn.
				s.body, s.sky, s.reborn = body, true, s.drowned == true
				s.wet, s.beat, s.leapt, s.pool = nil, false, false, false
			end
			-- (The shop is another place, far off: server/Midlife.luau. A body there is not in this room.)
			local alive = root ~= nil and human ~= nil and human.Health > 0 and not shop and body == s.body and root.Position.Magnitude < 1000
			local depth, falling, feet, at = nil, false, 0, s.at
			local inPool = false
			if alive then
				local p, v = root.Position * 0.3, root.AssemblyLinearVelocity * 0.3
				local far = math.sqrt(p.X * p.X + p.Z * p.Z)
				feet = p.Y - (human.HipHeight + root.Size.Y / 2) * 0.3
				at = root.Position
				-- (On something, by the body's own word; or neither rising nor falling for a quarter of a second, for a
				-- body whose word does not come: the top of a jump is over sooner.)
				s.rest = if math.abs(v.Y) < 1 then (s.rest or 0) + dt else 0
				local ground = human.FloorMaterial ~= Enum.Material.Air or s.rest > 0.25
				inPool = far < 13.6 and level - Stones.height(far) >= Tide.SWIM and feet < level - 0.6 -- (client/Sea.luau:302)
				if p.Y < TAKEN then s.wet = (s.wet or 0) + dt else s.wet = nil end
				if inPool then
					s.leapt = false
				elseif s.pool and not ground then
					s.leapt = true
				elseif ground then
					s.leapt = false
				end
				s.pool = inPool
				if ground or inPool or s.wet then s.sky, s.reborn, s.drowned = false, false, false end
				-- The mat is a trampoline while the bowl is dry (client/Tramp.luau:507).
				local onMat = (p.X - mat.x) ^ 2 + (p.Z - mat.z) ^ 2 < mat.half * mat.half
				if not onMat or level > 0.05 then
					s.beat = false
				elseif feet <= mat.y + 0.05 then
					s.beat = true
				end
				-- fallDepth (sfx.mjs:76), for a ship.
				if s.wet then
					local sunk = unit((s.wet - SWIM) / SINK)
					depth = if sunk > 0 then sunk else nil
				elseif inPool or ground or s.sky or s.leapt or human:GetState() == Enum.HumanoidStateType.Climbing then
					depth = nil
				elseif far <= WALK_OUT then
					if not (s.beat or body:GetAttribute("Riding")) and v.Y <= -YELP then depth = unit((-v.Y - YELP) / 20) end
				elseif not (feet + EYE < WALK_Y and v.Y >= -8) then
					depth = unit((WALK_Y - feet) / (WALK_Y - SEA))
				end
				falling = depth ~= nil and not s.wet and v.Y < 0
				-- The voice (client.mjs:10341-10343, sfx.mjs:1268-1270).
				if depth ~= nil then
					if s.wet then hum(player, at, depth) else cry(player, at, depth, -v.Y) end
				elseif s.reborn and s.sky then
					hum(player, at, 1, feet) -- (sfx.mjs:1239: the way back down)
				elseif s.wet then
					hum(player, at, 0) -- (sfx.mjs:1241: afloat, before it sinks)
				else
					local voice = voices[player]
					if voice and not voice.hum and inPool then
						voice.wetAt = voice.wetAt or now -- (sfx.mjs:1247: into water, it holds 1.4 s)
						if now - voice.wetAt >= 1.4 then stop(player) end
					else
						stop(player)
					end
				end
			else
				-- Gone under (sfx.mjs:1243): the hum holds. The sinking is counted on here (see the head of this file).
				if s.wet then s.wet += dt end
				local voice = voices[player]
				if voice and voice.hum and (s.wet or s.drowned) then
					hum(player, at, if s.wet then unit((s.wet - SWIM) / SINK) else 1)
				else
					stop(player)
				end
			end
			s.at = at
			if falling then flail(body) end
			if player == me then
				-- The portrait (view.mjs:14147-14151): blue and sinking in the sea, else the fall's own depth.
				local sinking = s.wet ~= nil and s.wet < SWIM + SINK
				if sinking then face(unit((s.wet - SWIM) / SINK), true) elseif s.wet then face(nil) else face(depth, false) end
				-- (view.mjs:5516: overboard, for the pulse)
				local out = if s.wet then nil else depth
				if (out == nil) ~= (overboard == nil) or (out and math.abs(out - overboard) > 0.02) then
					overboard = out
					me:SetAttribute("Overboard", out)
				end
			end
		end
		for _, v in voices do sound(v, dt, now) end
		for i = #dying, 1, -1 do
			local v = dying[i]
			v.out *= exp(-dt / (v.fade / 7))
			sound(v, dt, now)
			if now >= v.over then
				gone(v)
				table.remove(dying, i)
			end
		end
	end)
end
