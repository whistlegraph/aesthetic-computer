-- 🦋 The obby on this screen (rax/obby-stones.mjs, obby-playback.mjs, scheme-line.mjs obbyCard; sfx.mjs obby):
-- the butterfly cut in its stone, and, while a run is on, the pads, their drawing, their notes and the score.
-- The run is the room's (server/Obby.luau); this reads it from workspace.Bowl, and works out where each pad
-- is from the clock (shared/ObbyRun.luau). The pads are made here, so this player's body stands on its own
-- screen's pads, and this screen tells the room where its feet came down.
--
--   the stone   a full butterfly cut in it (obby-stones.mjs:549). Pressed, it is 6.5 cm in (stone-plug.mjs:93;
--               obby.mjs:163). In a run its face is the score instead (:100 scoreMap): each pad's own outline,
--               small, round an arc, lit while someone stands on that pad; each stroke of the butterfly as
--               its pad is first landed on; and the highest pad landed on, of twenty, in type (:138)
--   a pad       its own outline (obby-shapes.mjs), 0.42 m thick, dark, with one narrow coloured edge: teal,
--               pink from the twelfth pad up, gold at the summit (:259 slab). It comes up turning in from
--               0.38 rad back and from below, growing from 0.22 of its size (:603-607), sways, and rides up
--               on a full pool
--   its lyric   its syllable in MatrixChunky8 under the drawing's feet, grey (:46 lyric). While it is sung the
--               letters are pink, and the column the pen has come to is cream (:640)
--   its cone    the speaker under it (:223 cone). Stood on it is mint, and out as far as the recording is
--               loud just then (:647; obby-speakers.mjs:187 coneLevels, :456)
--   its drawing every stroke before its own in cream, and its own as an empty groove (:76 carving), facing
--               the next landing (:172 stoneFace)
--   a landing   the pad's edge lights rose and a lamp shines down from under it (:270 keyLight, :308 padLight);
--               a pink pen draws the pad's stroke for as long as its syllable lasts, quick then slow
--               (stone-glyphs.mjs:142 strokeCut); the shoe, the plate and the rim sound, and the pad sings its
--               syllable of the hook (sfx.mjs:3063, 3078); and the pad kicks in the hand (rumble.mjs:52)
--   the voice   rax's own recording (rax/sounds/imab-pop.mp3, a second a syllable), cut by rax's own singer
--               (sounds.mjs obbyVoice; obby-speakers.mjs:383 play). A landing plays the pad's word. Stood on
--               past the word's vowel, the vowel is held, at the pad's own pitch, and the two backing parts
--               and the octave over them swell in on the next sixteenth of the room's clock (:172, :419).
--               At the lift the word goes on to its last consonant (:342). A pad found already stood on is
--               joined where its word now is, with no late consonant (:368). Under a sung word the plate is
--               struck at 0.32 of its level (sfx.mjs:3070)
--   held        without the recording, a pad stood on hums its note (sfx.mjs:3537 obbyTones), and a landing
--               strikes it (sfx.mjs:3096)
--   the summit  a gold crystal turns over the last pad until it is landed on (:341, 659). Then the pads go
--               gold from the top down, 71 ms apart, 0.78 s after the landing (:614), and fold
--   the win     as the summit goes gold its drawing slides off, stands up, flaps and flies away, growing
--               (:441 takeOff). Each pad, as it stops holding, breaks into seven pieces that are thrown out
--               and fall (:454 fragments, :471 release), and its drawing lifts off and spirals in and up (:482)
--   the teeth   ten rows on the pool's floor, up with the first pad (:160 spikeBed)
--   the card    OBBY and this climber's pad of twenty, the syllable, and the climbers in order (scheme-line.mjs:179),
--               and the seconds left to an idle course (view.mjs:12843)
--
-- What stands in for rax's own, where a Roblox screen cannot do as rax does:
--   the held vowel   rax circles one playhead inside the word, to the sample. Here the word, the held vowel and
--               the harmony are three sounds, crossed over 12 ms a frame at a time, so where they meet the two
--               are not in step as rax's one playhead is; and the held vowel is at the pad's pitch from its
--               first turn, where rax glides to it over 45 ms (:413)
--   the cone    two discs, the lip and the cap
--   the shards  a pad's own wedges and edge, in rax's seven groups, fading where rax shrinks them
--   the flights a pad's drawing as it was on the pad: the strokes up to its own, so only the summit's is the
--               whole butterfly, where rax lays the whole butterfly on every gold pad (:619). The wings turn
--               about the line rax folds them at. A pad's drawing fades out where rax shrinks it
--   the score   one mesh of every pad's outline (client/Slim.luau); discs until it is made, or if it cannot be
--
-- Not here: a pad's spring and tilt and hanging from its rim; pad 1 sounding through the water (:321 dampen: in
-- rax it goes under by its spring's dip and by the waves, and neither is here, so it never would); the hall the
-- voices ring in (:202); the faces of who stands on a pad, on the score (:123); the wings that come out of the
-- stone; the light's shafts in the air. A pad's top is one dark colour, where rax fades it to a lighter middle
-- under vinyl.
local Players, Run, Assets = game:GetService("Players"), game:GetService("RunService"), game:GetService("AssetService")
local M, HZ = 1 / 0.3, 60
local LOUD, PAD_GAIN = 29, 0.82 -- (a Roblox volume to one of rax's, as client/Song.luau; sfx.mjs:24)
local THIN = 0.012 -- a stroke's part, in studs: 3.6 mm
local hex = Color3.fromHex
local PAPER, ROSE, MINT, GOLD = hex("fff1b2"), hex("ff80c7"), hex("8bfbe2"), hex("ffcb55") -- (obby-stones.mjs:14, 184)
local SLAB, GROOVE, CUT = hex("101632"), hex("685681"), hex("060618") -- (obby-stones.mjs:203, 78, 79)
local PINK = Color3.new(1, 0.14, 0.54) -- (obby-stones.mjs:307 pinkLight)
local HATCH = 0.78 -- (obby-stones.mjs:440)
local LEFT, RIGHT = { [1] = true, [2] = true, [15] = true }, { [6] = true, [7] = true, [16] = true } -- (obby-stones.mjs:363: the wings' strokes)
local SUNG = 0.36 * PAD_GAIN -- (sfx.mjs:378: the singer's own gain. rax's master is in the samples)
local SIXTEENTH = 60 / 120 / 4 -- (obby-speakers.mjs:174; object-language.mjs:933 BPM)
local WORD, SINGING, NIB = hex("9589b4"), hex("ff9bd3"), hex("fffbbe") -- (obby-stones.mjs:65)
local GROW = true -- a pad grows as it comes up, by Model:ScaleTo. (Off, a pad comes up at its full size.)

return function(shared)
	local me = Players.LocalPlayer
	local Course, Rules = require(shared:WaitForChild("ObbyCourse")), require(shared:WaitForChild("ObbyRun"))
	local Stones, Type = require(shared:WaitForChild("Stones")), require(shared:WaitForChild("Type"))
	local Audio, Rumble = require(script.Parent:WaitForChild("Audio")), require(script.Parent:WaitForChild("Rumble"))
	local bowl = workspace:WaitForChild("Bowl")
	local plug, event = bowl:WaitForChild("ObbyStone"), shared:WaitForChild("Obby")
	local COUNT = Rules.COUNT

	-- A part that nothing touches. With `root` it is carried by it.
	local function piece(class, size, cf, color, into, root, neon)
		local p = Instance.new(class)
		p.Size, p.CFrame, p.Color = size, cf, color
		p.Material = if neon then Enum.Material.Neon else Enum.Material.SmoothPlastic
		p.TopSurface, p.BottomSurface = Enum.SurfaceType.Smooth, Enum.SurfaceType.Smooth
		p.Anchored, p.CanCollide, p.CanQuery, p.CanTouch, p.CastShadow, p.Massless = root == nil, false, false, false, false, true
		if root then
			local weld = Instance.new("WeldConstraint")
			weld.Part0, weld.Part1, weld.Parent = root, p, p
		end
		p.Parent = into
		return p
	end
	-- A stroke as flat parts: `path` is { u, v … }, `map` puts a point of it in the world, `wide` is in studs,
	-- and each span reaches half its width past its ends, as rax caps a stroke (stone-glyphs.mjs:169). → the parts
	local function lay(path, map, wide, up, color, into, root, neon)
		local made = {}
		for k = 1, #path - 3, 2 do
			local a, b = map(path[k], path[k + 1]), map(path[k + 2], path[k + 3])
			local long = (b - a).Magnitude
			if long > 1e-4 then
				table.insert(made, piece("Part", Vector3.new(wide, THIN, long + wide), CFrame.lookAt((a + b) / 2, b, up), color, into, root, neon))
			end
		end
		return made
	end
	-- A triangle as two wedges, `thick` through, about its own plane. → the wedges
	local function triangle(a, b, c, thick, color, into, root)
		local ab, ac, bc = b - a, c - a, c - b
		local abd, acd, bcd = ab:Dot(ab), ac:Dot(ac), bc:Dot(bc)
		if abd > acd and abd > bcd then
			c, a = a, c
		elseif acd > bcd and acd > abd then
			a, b = b, a
		end
		ab, ac, bc = b - a, c - a, c - b
		local out, made = ac:Cross(ab), {}
		if out.Magnitude < 1e-6 or bc.Magnitude < 1e-4 then return made end
		local right = out.Unit
		local up, back = bc:Cross(right).Unit, bc.Unit
		local high = math.abs(ab:Dot(up))
		for _, half in { { (a + b) / 2, math.abs(ab:Dot(back)), 1 }, { (a + c) / 2, math.abs(ac:Dot(back)), -1 } } do
			if high > 0.002 and half[2] > 0.002 then
				table.insert(made, piece("WedgePart", Vector3.new(thick, high, half[2]), CFrame.fromMatrix(half[1], right * half[3], up, back * half[3]), color, into, root))
			end
		end
		return made
	end

	local course = nil -- the run this screen is showing
	local mine = {} -- this player's own feet: n, the pad; air, off it but still climbing; at, the tick they came down; strength
	local fell = 0 -- how fast this body was falling a frame ago, in metres a second

	-- 🔊 A sound of sounds.mjs's obby, at one of rax's levels. One that is not in the room's sounds is silent.
	local function sound(name, level, at, ref)
		local peak = Course.peaks[name]
		if not peak or level <= 0 then return nil end
		return Audio.play(name, { at = at, volume = math.min(10, LOUD * level * peak), ref = ref, life = 2 })
	end

	-- A level eased a frame at a time over `tau` seconds, as rax's gains glide. With `stop` the sound is let go at the end.
	local fades = {}
	local function fade(handle, to, tau, stop)
		if handle then fades[handle] = { to = to, tau = tau, stop = stop } end
	end
	Run.Heartbeat:Connect(function(dt)
		for handle, f in fades do
			local v = f.to + (handle.level - f.to) * math.exp(-dt / f.tau)
			if math.abs(v - f.to) < 0.004 then v = f.to end
			handle.volume(v)
			if v == f.to then
				fades[handle] = nil
				if f.stop then handle.stop() end
			end
		end
	end)

	-- 🎤 The singer (obby-speakers.mjs:218 ObbySpeakers). A pad's voice is its word, and then its held vowel and
	-- harmony, each heard from 3 m (:394), at the singer's gain times the firmest foot on it (:365).
	local heard = require(shared:WaitForChild("Baked")).sounds or {}
	local function banked(n)
		local name = "obbySing" .. (n - 1)
		return Course.sung ~= nil and Course.sung[n] ~= nil and Course.peaks[name] ~= nil and heard[name] ~= nil
	end
	local function loud(name, strength) return math.min(10, LOUD * SUNG * strength * (Course.peaks[name] or 0)) end
	-- (obby-speakers.mjs:283 release: gone in 4 ms.)
	local function hush(pad)
		local v = pad.voice
		if not v then return end
		pad.voice = nil
		fade(v.word, 0, 0.004, true)
		fade(v.vowel, 0, 0.004, true)
		fade(v.harm, 0, 0.004, true)
		fade(v.tail, 0, 0.004, true)
	end
	-- A pad's word from `at` seconds in.
	local function word(n, pad, at, volume)
		local h = Audio.play("obbySing" .. (n - 1), { at = pad.root, ref = 3, volume = volume, life = 2, playing = at <= 0 })
		if h and at > 0 then
			h.player.TimePosition = at
			h.player:Play()
			h.playing = true
		end
		return h
	end
	-- The vowel held, and the harmony under it: at once for a voice joined late, or else from the first
	-- sixteenth of the room's clock that is 0.11 s on (obby-speakers.mjs:172 harmonyTime, :419).
	local function sustain(n, pad, v, late)
		local vowel = Audio.loop("obbyVowel" .. (n - 1), { at = pad.root, ref = 3, volume = 0, speed = v.key.speed })
		if not vowel then return end
		v.vowel = vowel
		fade(vowel, loud("obbyVowel" .. (n - 1), v.strength), 0.012)
		fade(v.word, 0, 0.012, true)
		v.harm = Audio.loop("obbyHarm" .. (n - 1), { at = pad.root, ref = 3, volume = 0, speed = v.key.harmony })
		local now = workspace:GetServerTimeNow()
		v.harmAt = os.clock() + (if late then 0 else math.ceil((now + 0.11) / SIXTEENTH) * SIXTEENTH - now)
	end
	-- Pad `n` sings (obby-speakers.mjs:383 play). `joined`: the seconds it has been stood on already. → whether it did
	local function sing(n, strength, joined)
		local pad = course and course.pads[n]
		if not pad or not banked(n) then return false end
		hush(pad)
		local key = Course.sung[n]
		local v = { key = key, strength = strength, held = true, began = os.clock() }
		if joined and joined >= key.to then
			v.from = os.clock() - joined
			sustain(n, pad, v, true)
			if not v.vowel then return false end
		else
			local at = math.min(joined or 0, key.from)
			v.word, v.from = word(n, pad, at, if joined then 0 else loud("obbySing" .. (n - 1), strength)), os.clock() - at
			if not v.word then return false end
			if joined then fade(v.word, loud("obbySing" .. (n - 1), strength), 0.012) end
		end
		pad.voice = v
		return true
	end
	-- A pad's voice, each frame. `held`: who is on it, or nil (obby-speakers.mjs:354 sync, :342 lift).
	local function voice(n, pad, held)
		local v = pad.voice
		if not v or not v.held then return end
		if not held then
			-- (The room's word of a landing can come before its word of who is on what: a voice just begun is not lifted yet.)
			if os.clock() - v.began < 0.3 then return end
			-- (Before the vowel's first turn the whole word is left as it is. After it, the word goes on from the held place.)
			v.held = false
			fade(v.harm, 0, 0.012, true)
			if v.vowel then
				fade(v.vowel, 0, 0.012, true)
				v.tail = word(n, pad, v.key.from, 0)
				fade(v.tail, loud("obbySing" .. (n - 1), v.strength), 0.012)
			end
			return
		end
		if held.level ~= v.strength then
			v.strength = held.level
			if v.vowel then fade(v.vowel, loud("obbyVowel" .. (n - 1), v.strength), 0.012) else fade(v.word, loud("obbySing" .. (n - 1), v.strength), 0.012) end
			if v.harm and not v.harmAt then fade(v.harm, loud("obbyHarm" .. (n - 1), v.strength), 0.012) end
		end
		if not v.vowel and not v.tried and os.clock() - v.from >= v.key.to then
			v.tried = true
			sustain(n, pad, v, false)
		end
		if v.harmAt and os.clock() >= v.harmAt then
			v.harmAt = nil
			fade(v.harm, loud("obbyHarm" .. (n - 1), v.strength), 0.1)
		end
	end
	-- How far out a pad's cone is, 0 to 1: as loud as its word is just then, or as its held vowel; and 0.48
	-- of the foot's own firmness with no voice (obby-speakers.mjs:456-461; obby-stones.mjs:653).
	local function blare(n, pad, held)
		local v = pad.voice
		if not v or not v.held or not Course.cone or not Course.cone[n] then return held.level * 0.48 end
		local position = math.min(0.008 + Course.durations[n] / 1000, os.clock() - v.from)
		if position >= v.key.from then return v.key.level * v.strength end
		return ((string.byte(Course.cone[n], math.floor(position * 60) + 1) or 97) - 97) / 10 * v.strength
	end

	-- What a pad says (sfx.mjs:3078 obby): "rise" as it comes up, "land" under a foot, "foot" under a second
	-- foot, which strikes the plate and sings nothing more, and "summit" under the winner's own.
	local function strike(cue, n, at, strength, impact)
		local midi = Course.melody[n]
		if cue == "rise" then return sound("obbyRise" .. midi, 0.042, at, 2) end
		-- (sfx.mjs:3063 padStrike: the middle moves more of the plate, the edge rings the rim. Under the voice the ring is kept below its consonants: sfx.mjs:3070.)
		local rim, weight = 1 - strength, (0.34 + 0.66 * impact) * (if banked(n) then 0.32 * strength else 1)
		sound("obbyTap" .. (if weight < 0.505 then 0 elseif weight < 0.835 then 1 else 2), 0.092 * weight, at, 3)
		sound("obbyBody" .. midi, 0.118 * weight * (1 - 0.67 * rim), at, 3)
		sound("obbyRing" .. midi, 0.086 * weight * (0.8 + 0.55 * rim), at, 3)
		if cue == "foot" then return end
		-- (The struck note is kept out of the sung one: sfx.mjs:3095.)
		if sing(n, strength) then
			if cue == "summit" then sound("obbyCrown", 0.064 * strength, at, 2) end -- (sfx.mjs:3089)
			return
		end
		sound(if cue == "summit" then "obbySummit" else "obbyNote" .. midi, 0.123 * PAD_GAIN * strength, at, 2)
	end

	-- The stone's face (stone-plug.mjs:26 stonePlane): u along the bank, v up it, d out of it, in metres;
	-- a drawing is 0.62 of its own size on it. The face is the plug's top, 4 cm proud.
	local b = Course.button
	local br = math.sqrt(b.x * b.x + b.z * b.z)
	local nx, nz, by = b.x / br, b.z / br, Stones.height(br)
	local slope = (Stones.height(br + 0.01) - Stones.height(br - 0.01)) / 0.02
	local s, c = 1 / math.sqrt(1 + slope * slope), slope / math.sqrt(1 + slope * slope)
	local K = 0.62
	local function face(u, v, relief)
		u, v = u * K, v * K
		local d = 0.04 + relief
		return Vector3.new(b.x + nz * u + nx * (s * v - c * d), by + c * v + s * d, -(b.z - nx * u + nz * (s * v - c * d))) * M
	end
	local faceUp = (face(0, 0, 1) - face(0, 0, 0)).Unit
	local buttonAt = face(0, 0, 0)

	-- The butterfly cut in the stone while no run is on (obby-stones.mjs:549, stone-plug.mjs:13 STONE_INK).
	local carving = Instance.new("Folder")
	carving.Name = "ObbyCarving"
	for _, path in Course.paths do
		lay(path, function(u, v) return face(-1.4 * u, 1.18 * v + 0.115, 0.005) end, 2 * 0.017 * 0.8 * 1.18 * K * M, faceUp, hex("686868"), carving)
	end
	carving.Parent = workspace

	-- 🦷 The pool's teeth, one mesh (obby-stones.mjs:160 spikeBed): made the first time a run is seen.
	local bed = nil
	local function teeth()
		if bed ~= nil then return end
		bed = false
		task.spawn(function()
			local fine, made = pcall(function()
				local Slim = require(script.Parent:WaitForChild("Slim"))
				local mesh = Slim.new()
				local inks = {}
				for k, ink in { "691332", "ba1330", "ff2e31", "fd6035", "ffc176" } do inks[k] = mesh:AddColor(hex(ink), 1) end
				local function flat(a, c, d, ink) mesh:SetFaceColors(mesh:AddTriangle(a, c, d), { ink, ink, ink }) end
				local spikes = Course.spikes
				for j = 1, #spikes, 3 do
					local x, z, h = spikes[j], spikes[j + 1], spikes[j + 2]
					local function ring(w, y)
						local out = {}
						for k, at in { { x + w, z }, { x, z + w }, { x - w, z }, { x, z - w } } do out[k] = mesh:AddVertex(Vector3.new(at[1], y, -at[2]) * M) end
						return out
					end
					local foot, rim, tip = ring(Rules.TOOTH, 0.003), ring(Rules.TOOTH * 0.33, h * 0.67), mesh:AddVertex(Vector3.new(x, h, -z) * M)
					for k = 1, 4 do
						local next = k % 4 + 1
						flat(foot[k], foot[next], rim[next], inks[k])
						flat(foot[k], rim[next], rim[k], inks[k])
						flat(rim[k], rim[next], tip, inks[5])
					end
				end
				local fixed = Slim.fix(mesh)
				local part = Assets:CreateMeshPartAsync(Content.fromObject(fixed.mesh))
				part.Name, part.Anchored, part.CanCollide, part.CanQuery, part.CanTouch, part.CastShadow = "ObbyTeeth", true, false, false, false, false
				part.DoubleSided, part.Color, part.Material = true, Color3.new(1, 1, 1), Enum.Material.SmoothPlastic
				return part
			end)
			if fine then bed = made end
		end)
	end

	-- The card, at the top of the screen where Flying Heads has its own.
	local gui = Instance.new("ScreenGui")
	gui.Name, gui.ResetOnSpawn, gui.IgnoreGuiInset, gui.DisplayOrder = "RaxObby", false, true, 6
	gui.Parent = me:WaitForChild("PlayerGui")
	local unit = 3
	local panel = Instance.new("Frame")
	panel.BackgroundColor3, panel.BorderSizePixel, panel.AnchorPoint, panel.Position, panel.Visible = hex("17142a"), 0, Vector2.new(0.5, 0), UDim2.new(0.5, 0, 0, 40), false
	panel.Parent = gui
	local shown = ""
	-- rows: each a list of { text, colour } set side by side
	local function show(rows)
		local key = {}
		for _, row in rows do
			for _, span in row do table.insert(key, span[1]) table.insert(key, span[2]:ToHex()) end
			table.insert(key, "/")
		end
		local said = table.concat(key, " ")
		if said == shown then return end
		shown = said
		panel:ClearAllChildren()
		panel.Visible = #rows > 0
		local lines, widest = {}, 0
		for i, row in rows do
			local line, x = Instance.new("Frame"), 0
			line.BackgroundTransparency, line.BorderSizePixel = 1, 0
			for _, span in row do
				local letters, wide = Type.draw(line, span[1], span[2], unit, nil, true)
				letters.Position = UDim2.fromOffset(x * unit, 0)
				x += wide
			end
			line.Parent = panel
			lines[i], widest = { line, x }, math.max(widest, x)
		end
		panel.Size = UDim2.fromOffset((widest + 12) * unit, (#rows * 12 + 6) * unit)
		for i, line in lines do line[1].Position = UDim2.fromOffset((widest + 12 - line[2]) / 2 * unit, (4 + (i - 1) * 12) * unit) end
	end

	-- Who is on what, as the room last said it.
	local stepsSaid, steps, scoresSaid, scores = nil, {}, nil, {}
	local function read()
		local text = bowl:GetAttribute("ObbySteps") or ""
		if text ~= stepsSaid then
			stepsSaid, steps = text, {}
			for entry in text:gmatch("[^;]+") do
				local user, n, at, strength = entry:match("^(%-?%d+):(%d+):([%d%.]*):([%d%.]+)$")
				if user then table.insert(steps, { user = tonumber(user), n = tonumber(n), at = tonumber(at), strength = tonumber(strength) }) end
			end
		end
		text = bowl:GetAttribute("ObbyScores") or ""
		if text ~= scoresSaid then
			scoresSaid, scores = text, {}
			for entry in text:gmatch("[^;]+") do
				local user, bits = entry:match("^(%-?%d+):(%d+)$")
				if user then table.insert(scores, { user = tonumber(user), bits = tonumber(bits) }) end
			end
		end
	end

	local plugHome = plug.CFrame
	local function quiet(pad)
		if pad.tone then
			pad.tone.stop()
			pad.tone = nil
		end
		hush(pad)
	end
	local function teardown()
		if not course then return end
		for _, pad in course.pads do quiet(pad) end
		if bed then bed.Parent = nil end
		course.folder:Destroy()
		course, mine = nil, {}
		plug.CFrame = plugHome
		carving.Parent = workspace
		show({})
	end

	local function setup(start)
		local folder = Instance.new("Folder")
		folder.Name, folder.Parent = "Obby", workspace
		local made = { start = start, delay = Rules.delay(start), folder = folder, pads = {}, risen = 0, marks = {}, dots = {}, face = {}, sunk = 0, flying = {}, counted = -1 }
		local params = RaycastParams.new()
		params.FilterType, params.FilterDescendantsInstances, params.RespectCanCollide = Enum.RaycastFilterType.Include, { folder }, true
		made.params = params
		-- The score's stones round the arc (obby-stones.mjs:107).
		for i = 1, COUNT do
			local a = ((i - 1) / (COUNT - 1) - 0.5) * 4.88
			local at = face(-0.666 * math.sin(a), 0.035 + 0.696 * math.cos(a), 0.009)
			local dot = piece("Part", Vector3.new(THIN, 1, 1), CFrame.fromMatrix(at, faceUp, faceUp:Cross(Vector3.yAxis).Unit), hex("251d31"), folder)
			dot.Shape = Enum.PartType.Cylinder
			made.dots[i] = { part = dot, state = "" }
			table.insert(made.face, dot)
		end
		-- Those stones as the pads' own outlines (obby-stones.mjs:115), all one mesh, which takes the discs' place when it is made.
		task.spawn(function()
			local fine, part, fixed, fans = pcall(function()
				local Slim = require(script.Parent:WaitForChild("Slim"))
				local mesh, fans = Slim.new(), {}
				for i = 1, COUNT do
					local stone, a = Course.stones[i], ((i - 1) / (COUNT - 1) - 0.5) * 4.88
					local x, y, r = 0.666 * math.sin(a), 0.035 + 0.696 * math.cos(a), 0.071 / Course.stones[i].radius
					-- (Each colour is its own at first, so the fixed copy keeps every one apart: client/Slim.luau.)
					local fan = { x = x, y = y, rim = {}, inks = { mesh:AddColor(Color3.fromRGB(i, 0, 0), 1), mesh:AddColor(Color3.fromRGB(i, 1, 0), 1) } }
					local centre = mesh:AddVertex(face(-x, y, 0.014))
					for j = 1, #stone.outline, 2 do
						table.insert(fan.rim, mesh:AddVertex(face(-(x + r * stone.outline[j]), y + r * stone.outline[j + 1], 0.009)))
					end
					for j = 1, #fan.rim do
						mesh:SetFaceColors(mesh:AddTriangle(centre, fan.rim[j], fan.rim[j % #fan.rim + 1]), { fan.inks[1], fan.inks[2], fan.inks[2] })
					end
					fans[i] = fan
				end
				local fixed = Slim.fix(mesh)
				local part = Assets:CreateMeshPartAsync(Content.fromObject(fixed.mesh))
				part.Name, part.Anchored, part.CanCollide, part.CanQuery, part.CanTouch, part.CastShadow = "ObbyScore", true, false, false, false, false
				part.DoubleSided, part.Color, part.Material = true, Color3.new(1, 1, 1), Enum.Material.SmoothPlastic
				return part, fixed, fans
			end)
			if not fine or not part then return end
			if course ~= made then return part:Destroy() end
			local kept = { part }
			for _, dot in made.dots do
				dot.part:Destroy()
				dot.part, dot.state = nil, ""
			end
			for _, other in made.face do
				if other.Parent then table.insert(kept, other) end
			end
			part.CFrame = CFrame.new(-faceUp * (made.sunk * M))
			part.Parent = folder
			made.face, made.fans, made.mesh = kept, fans, fixed
		end)
		-- The highest pad landed on, of twenty (obby-stones.mjs:138): MatrixChunky8, 0.03 of the face a pixel, its head up the bank.
		local wide = Type.wide(COUNT .. "/" .. COUNT, "small") + 2
		local mid = face(-0.075, -0.73, 0.01)
		local sheet = piece("Part", Vector3.new(wide * 0.03 * K * M, THIN, 8 * 0.03 * K * M), CFrame.lookAt(mid, mid + (face(-0.075, 0.27, 0.01) - mid), faceUp), SLAB, folder)
		sheet.Transparency = 1
		local count = Instance.new("SurfaceGui")
		count.Face, count.CanvasSize, count.LightInfluence, count.Parent = Enum.NormalId.Top, Vector2.new(wide * 8, 64), 0, sheet
		made.count, made.countWide = count, wide
		table.insert(made.face, sheet)
		carving.Parent = nil
		teeth()
		return made
	end

	-- Pad `i`, made where it now is.
	local function build(i, cf)
		local stone = Course.stones[i]
		local model, outline = Instance.new("Model"), stone.outline
		model.Name = "Pad" .. i
		model:SetAttribute("Pad", i)
		local root = Instance.new("Part")
		root.Name, root.Size, root.Transparency, root.CFrame = "Root", Vector3.one, 1, cf
		root.Anchored, root.CanCollide, root.CanQuery, root.CanTouch = true, false, false, false
		root.Parent = model
		model.PrimaryPart = root
		local pad = { model = model, root = root, wedges = {}, rims = {}, edges = {}, drawn = {}, solid = false, lit = false, shown = 0, size = 1, out = -1, said = -1 }
		-- (A point of the pad, in rax's metres from its middle, in the world.)
		local function world(x, y, z) return cf * (Vector3.new(x, y, -z) * M) end
		local ink = if stone.summit then GOLD elseif stone.heat > 0.54 then hex("e274ae") else hex("58baba") -- (obby-stones.mjs:260)
		pad.ink = ink
		local deep = 0.035 * stone.radius -- (the coloured edge: from 0.965 of the outline out, and 0.15 m down: obby-stones.mjs:193)
		for j = 1, #outline, 2 do
			local k = if j + 2 > #outline then 1 else j + 2
			local ax, az, bx, bz = outline[j], outline[j + 1], outline[k], outline[k + 1]
			local edge = {} -- (this side's parts, for the pieces it breaks into at a win)
			table.insert(pad.edges, edge)
			for _, wedge in triangle(world(0, -0.21, 0), world(ax, -0.21, az), world(bx, -0.21, bz), 0.42 * M, SLAB, model, root) do
				wedge.CanQuery = true
				table.insert(pad.wedges, wedge)
				table.insert(edge, wedge)
			end
			local mx, mz, ex, ez = (ax + bx) / 2, (az + bz) / 2, bx - ax, bz - az
			local long = math.sqrt(ex * ex + ez * ez)
			if long > 1e-4 then
				local ix, iz = -ez / long, ex / long
				if ix * mx + iz * mz > 0 then ix, iz = -ix, -iz end
				local at = world(mx + ix * (deep / 2 - 0.01), 0.004 - 0.077, mz + iz * (deep / 2 - 0.01))
				local rim = piece("Part", Vector3.new(deep * M, 0.154 * M, long * M + 0.02), CFrame.lookAt(at, at + (world(bx, 0, bz) - world(ax, 0, az)), cf.YVector), ink, model, root)
				table.insert(pad.rims, rim)
				table.insert(edge, rim)
			end
		end
		-- 🔈 The speaker under it (obby-stones.mjs:223 cone): its lip at 0.46 of the pad's radius, 0.44 m down, and its
		-- cap at 0.155, in the pad's colour at 0.55. (Two discs stand in for the cone between them.)
		local dim = Color3.new(ink.R * 0.55, ink.G * 0.55, ink.B * 0.55)
		local function disc(r, y, thick, color)
			local d = piece("Part", Vector3.new(thick * M, 2 * r * M, 2 * r * M), cf * CFrame.new(0, y * M, 0) * CFrame.Angles(0, 0, math.pi / 2), color, model, root)
			d.Shape = Enum.PartType.Cylinder
			return d
		end
		pad.dim, pad.cone = dim, { disc(0.46 * stone.radius, -0.45, 0.02, dim), disc(0.155 * stone.radius, -0.525, 0.05, dim:Lerp(PAPER, 0.5)) }
		-- The drawing (obby-stones.mjs:45 figure, :178 project): each stroke at its own weight and its own place under the head.
		local function spot(j, layer)
			return function(u, v)
				local fu, fv = 0.78 * u, 0.14 + 0.78 * (v - Course.offsets[j])
				return world(stone.size * (-stone.dz * fu + stone.dx * fv), 0.012 + 0.005 * layer, stone.size * (stone.dx * fu + stone.dz * fv))
			end
		end
		local scale = 0.78 * stone.size * M
		for j = 1, i - 1 do
			pad.drawn[j] = lay(Course.paths[j], spot(j, 2), 2 * 0.017 * Course.weights[j] * scale, cf.YVector, PAPER, model, root)
		end
		local weight = Course.weights[i]
		-- (Where the wings fold, and which way the drawing's head is, for its flight at a win: obby-stones.mjs:364-366.)
		local function crease(high, low) return { cf:PointToObjectSpace(spot(1, 2)(high / 340, 0.247)), cf:PointToObjectSpace(spot(1, 2)(low / 340, -0.159)) } end
		pad.hinge, pad.head = { crease(-18, -49), crease(23, 13) }, cf:VectorToObjectSpace(world(stone.dx, 0, stone.dz) - world(0, 0, 0)).Unit
		-- 🔤 Its syllable under the drawing's feet (obby-stones.mjs:58 lyric): 0.03 of the face a pixel, or as many as fit it, on one
		-- sheet whose head is the drawing's. (rax's pixel at row 0 stands on v = -0.325, and the face is eight rows.)
		local text = Course.syllables[i]
		local wide = Type.wide(text, "small") - 1
		local dot = math.min(0.03, 1 / wide)
		local function on(u, v) return world(stone.size * (-stone.dz * u + stone.dx * v), 0.014, stone.size * (stone.dx * u + stone.dz * v)) end
		local mid = on(0, -0.325 - 3 * dot)
		local sheet = piece("Part", Vector3.new(wide * dot * stone.size * M, THIN, 8 * dot * stone.size * M), CFrame.lookAt(mid, mid + (on(0, 1) - on(0, 0)), cf.YVector), SLAB, model, root)
		sheet.Transparency = 1
		local words = Instance.new("SurfaceGui")
		words.Face, words.CanvasSize, words.LightInfluence = Enum.NormalId.Top, Vector2.new(wide * 8, 64), 0
		pad.words, pad.wide, pad.letters = words, wide, {}
		for _, run in Type.draw(words, text, WORD, 8, "small", false):GetChildren() do
			table.insert(pad.letters, { run, run.Position.X.Offset / 8, (run.Position.X.Offset + run.Size.X.Offset) / 8 })
		end
		words.Parent = sheet
		pad.groove = lay(Course.paths[i], spot(i, 0), 2 * 0.033 * weight * 0.8 * scale, cf.YVector, GROOVE, model, root)
		pad.drawn[i] = lay(Course.paths[i], spot(i, 0.5), 2 * 0.017 * weight * scale, cf.YVector, CUT, model, root)
		-- The pen's own stroke, in short spans that are shown one by one, and how far along each ends.
		local path, total = Course.paths[i], 0
		for k = 1, #path - 3, 2 do total += math.sqrt((path[k + 2] - path[k]) ^ 2 + (path[k + 3] - path[k + 1]) ^ 2) end
		local along = 0
		pad.pen, pad.ends = {}, {}
		for k = 1, #path - 3, 2 do
			local u0, v0, u1, v1 = path[k], path[k + 1], path[k + 2], path[k + 3]
			local long = math.sqrt((u1 - u0) ^ 2 + (v1 - v0) ^ 2)
			local spans = math.max(1, math.ceil(12 * long / math.max(total, 1e-6)))
			for q = 1, spans do
				local from, to = (q - 1) / spans, q / spans
				local one = lay({ u0 + (u1 - u0) * from, v0 + (v1 - v0) * from, u0 + (u1 - u0) * to, v0 + (v1 - v0) * to }, spot(i, 3), 2 * 0.017 * weight * scale, cf.YVector, ROSE, model, root, true)[1]
				if one then
					one.Transparency = 1
					table.insert(pad.pen, one)
					table.insert(pad.ends, (along + long * to) / math.max(total, 1e-6))
				end
			end
			along += long
		end
		-- The lamp under it, as wide at the court as rax's beam (obby-stones.mjs:317): from 0.66 m under the pad, 0.27 of its radius, to 0.81 of it.
		local lamp, light = Instance.new("Attachment"), Instance.new("SpotLight")
		lamp.Position, lamp.Parent = Vector3.new(0, -0.66 * M, 0), root
		local reach = math.max(0.7, math.min(stone.y, 3.6) - 0.66)
		light.Face, light.Color, light.Shadows, light.Enabled = Enum.NormalId.Bottom, PINK, false, false
		light.Range, light.Angle, light.Brightness = math.min(60, (reach + 1) * M), math.clamp(2 * math.deg(math.atan(0.54 * stone.radius / reach)), 10, 170), 2
		light.Parent = lamp
		pad.light = light
		model.Parent = course.folder
		return pad
	end

	-- 💎 The crystal over the summit (obby-stones.mjs:341 crystal).
	local function gem(cf)
		local model, root = Instance.new("Model"), Instance.new("Part")
		model.Name = "Crystal"
		root.Size, root.Transparency, root.CFrame = Vector3.one, 1, cf
		root.Anchored, root.CanCollide, root.CanQuery, root.CanTouch = true, false, false, false
		root.Parent = model
		local hues = { hex("ffef9e"), hex("ffb02d"), hex("fffbd0"), GOLD, hex("ff9948"), hex("ffe887") }
		local function at(k) return cf * (Vector3.new(0.28 * math.sin(k * math.pi / 3), 0, -0.28 * math.cos(k * math.pi / 3)) * M) end
		for k = 0, 5 do
			local hue = hues[k + 1]
			triangle(at(k), at(k + 1), cf * Vector3.new(0, 0.54 * M, 0), 0.05, hue, model, root)
			triangle(at(k + 1), at(k), cf * Vector3.new(0, -0.4 * M, 0), 0.05, Color3.new(hue.R * 0.73, hue.G * 0.73, hue.B * 0.73), model, root)
		end
		model.Parent = course.folder
		return root
	end

	-- 🦋 A pad's drawing, taken off its pad to fly (obby-stones.mjs:356 wings, :409 flight). It is the strokes the pad
	-- had, in three stiff groups: the left wing (strokes 1, 2 and 15), the right (6, 7 and 16) and the rest, each carried
	-- by one of its own parts. A wing turns about the line rax folds it at (:366).
	local function launch(pad)
		local model, at = Instance.new("Model"), pad.root.CFrame
		model.Name = "Flight"
		local head = at:VectorToWorldSpace(pad.head)
		local home = CFrame.fromMatrix(at.Position + Vector3.new(0, 0.03 * M, 0), Vector3.yAxis:Cross(head), head)
		local flight = { model = model, groups = {}, parts = {}, shown = 10, scale = 1 }
		local sides = { {}, {}, {} }
		for j, parts in pad.drawn do
			for _, part in parts do table.insert(sides[if LEFT[j] then 1 elseif RIGHT[j] then 2 else 3], part) end
		end
		for side, parts in sides do
			local carrier = parts[1]
			for k, part in parts do
				local weld = part:FindFirstChildOfClass("WeldConstraint")
				if k == 1 then
					if weld then weld:Destroy() end
					part.Anchored = true
				elseif weld then
					weld.Part0 = carrier
				end
				part.Parent = model
				table.insert(flight.parts, part)
			end
			if carrier then
				local group, hinge = { carrier = carrier, rel = home:ToObjectSpace(carrier.CFrame) }, pad.hinge[side]
				if hinge then
					local high, low = home:PointToObjectSpace(at * hinge[1]), home:PointToObjectSpace(at * hinge[2])
					group.at, group.axis, group.way = low, (high - low).Unit, if side == 1 then -1 else 1
				end
				table.insert(flight.groups, group)
			end
		end
		pad.drawn = {}
		model.Parent = course.folder
		return flight
	end
	-- Where a drawing in flight is: at `at`, in studs, headed `yaw` (rax's), stood up by `lift` (0 flat, 1 upright), rolled.
	local function aloft(at, yaw, lift, roll)
		local ahead, turn = Vector3.new(math.sin(yaw), 0, -math.cos(yaw)), math.pi / 2 * lift
		local head, out = ahead * math.cos(turn) + Vector3.yAxis * math.sin(turn), Vector3.yAxis * math.cos(turn) - ahead * math.sin(turn)
		return CFrame.fromMatrix(at, out:Cross(head), head) * CFrame.Angles(0, 0, roll)
	end
	-- A flight put there: its wings `flap` of the way up (1.12 rad at the most: obby-stones.mjs:361), `shown` of it to be seen, at `scale`.
	local function fly(flight, there, flap, shown, scale)
		if math.abs(scale - flight.scale) > 0.01 and pcall(flight.model.ScaleTo, flight.model, scale) then flight.scale = scale end
		local size = flight.scale
		for _, group in flight.groups do
			local turn = if group.axis then CFrame.new(group.at * size) * CFrame.fromAxisAngle(group.axis, group.way * 1.12 * flap) * CFrame.new(-group.at * size) else CFrame.identity
			group.carrier.CFrame = there * turn * (group.rel.Rotation + group.rel.Position * size)
		end
		local tenths = math.round(10 * shown)
		if tenths ~= flight.shown then
			flight.shown = tenths
			for _, part in flight.parts do part.Transparency = 1 - tenths / 10 end
		end
	end
	-- 💥 A pad broken at a win (obby-stones.mjs:454 fragments): its sides in seven runs at the most, each carried by
	-- one of its own parts, about a point 0.56 of the way out to its middle corner and 0.19 m down.
	local function shatter(pad, i)
		local model, stone, at, n = Instance.new("Model"), Course.stones[i], pad.root.CFrame, #pad.edges
		model.Name = "Shards"
		local shards, count = { model = model, pieces = {}, parts = {}, shown = 10 }, math.min(7, n)
		for j = 0, count - 1 do
			local lo, hi = math.round(j * n / count), math.round((j + 1) * n / count)
			local middle = math.floor((lo + hi) / 2)
			local x, z = stone.outline[2 * middle + 1], stone.outline[2 * middle + 2]
			local carrier = nil
			for e = lo + 1, hi do
				for _, part in pad.edges[e] do
					local weld = part:FindFirstChildOfClass("WeldConstraint")
					if not carrier then
						carrier = part
						if weld then weld:Destroy() end
						part.Anchored = true
					elseif weld then
						weld.Part0 = carrier
					end
					part.CanCollide, part.CanQuery, part.Parent = false, false, model
					table.insert(shards.parts, part)
				end
			end
			if carrier then
				local home = at * CFrame.new(Vector3.new(0.56 * x, -0.19, -0.56 * z) * M)
				table.insert(shards.pieces, { carrier = carrier, home = home, rel = home:ToObjectSpace(carrier.CFrame), yaw = math.atan2(x, z) + 0.08 * math.sin(5 * j), spin = math.sin(17 * j + i) })
			end
		end
		model.Parent = course.folder
		return shards
	end
	-- Pad `i` stops holding at a win (obby-stones.mjs:593): its pieces and its drawing are let go, and the rest of it is gone.
	local function release(pad, i, fold)
		local _, y, _, shift = Rules.pose(i, fold, Rules.water())
		local let = { i = i, at = fold, y = y, shift = shift, yaw = math.atan2(Course.stones[i].dx, Course.stones[i].dz) }
		if i < COUNT then let.flight = launch(pad) end -- (the summit's own already leads them: obby-stones.mjs:481)
		let.shards = shatter(pad, i)
		table.insert(course.flying, let)
	end
	-- Everything in the air after a win, each frame (obby-stones.mjs:441 takeOff, :471 release).
	local function flock(tick, till, summitAt)
		local left = (till - tick) / HZ
		for k = #course.flying, 1, -1 do
			local let = course.flying[k]
			local t, shards, flight = (tick - let.at) / HZ, let.shards, let.flight
			if shards and (t >= 0.65 or left <= 0) then
				shards.model:Destroy()
				let.shards = nil
			elseif shards then
				for _, shard in shards.pieces do
					local spin, far = shard.spin, t * (2.6 + shard.spin)
					local at = shard.home.Position + Vector3.new(math.sin(shard.yaw) * far, t * (2.2 + spin - 8 * t), -math.cos(shard.yaw) * far) * M
					shard.carrier.CFrame = CFrame.new(at) * CFrame.fromEulerAnglesYXZ(t * (3.4 + spin * 2), -t * spin * 3, t * spin * 4) * shard.home.Rotation * shard.rel
				end
				local tenths = math.round(10 * Rules.ease((0.65 - t) / 0.44) * Rules.ease(left / 0.24))
				if tenths ~= shards.shown then
					shards.shown = tenths
					for _, part in shards.parts do part.Transparency = 1 - tenths / 10 end
				end
			end
			if flight and (t >= 1.58 or left <= 0) then
				flight.model:Destroy()
				let.flight = nil
			elseif flight then
				local stone, u, lift = Course.stones[let.i], Rules.ease(t / 1.58), Rules.ease(t / 0.52)
				local a, d = stone.angle - 1.22 * u, (stone.track + let.shift) * (1 - 0.64 * u)
				fly(flight, aloft(Vector3.new(math.sin(a) * d, let.y + 0.03 + 2.12 * lift + 4.2 * u, -math.cos(a) * d) * M, let.yaw - 2.6 * u, lift, 0.26 * math.sin(5 * t) * lift),
					(0.48 - 0.42 * math.cos(11 * t + let.i)) * lift, Rules.ease((1.58 - t) / 0.55) * Rules.ease(left / 0.4), 1 + 0.65 * lift)
			end
			if not let.shards and not let.flight then table.remove(course.flying, k) end
		end
		-- The summit's drawing leads them, 0.78 s after the landing.
		local leader = course.leader
		if leader and left <= 0 then
			leader.model:Destroy()
			course.leader = nil
		elseif leader then
			local t, stone = (tick - summitAt) / HZ - HATCH, Course.stones[COUNT]
			local lift, far = Rules.ease((t - 0.12) / 0.62), Rules.ease((t - 1) / 3)
			local a, d = leader.yaw - 1.35 * far, 5.3 * Rules.ease(t / 0.55) + 6 * far
			local at = Vector3.new(stone.x + d * math.sin(a), stone.y + 0.03 + (2.3 + 0.21 * math.sin(t * 5)) * lift + 6 * far, -(stone.z + d * math.cos(a))) * M
			fly(leader, aloft(at, a + 0.22 * math.sin(t * 2.4), lift, 0.14 * math.sin(t * 3)), (0.47 - 0.43 * math.cos(t * 9.5)) * lift, 1,
				math.max(0.05, (1 + (1.85 * lift + 3.4 * far) / stone.size) * Rules.ease(left / 0.48)))
		end
	end

	-- Another's landing, as the room says it (obby-playback.mjs:104 receive). This player's own is heard as it happens.
	event.OnClientEvent:Connect(function(what, who, n, strength, impact)
		if what ~= "hit" or who == me or not course or typeof(n) ~= "number" or not Course.stones[n] then return end
		local tick = (workspace:GetServerTimeNow() - course.start) * HZ
		local x, y, z = Rules.pose(n, tick, Rules.water())
		local also = mine.n == n and not mine.air
		for _, step in steps do
			if step.n == n and step.at and step.user ~= (who and who.UserId) and step.user ~= me.UserId then also = true end
		end
		-- (A voice this screen has just joined, when the room's word of who is on what came before this: it is not begun again.)
		local v = course.pads[n] and course.pads[n].voice
		if v and v.held and os.clock() - v.began < 0.3 then also = true end
		strike(if also then "foot" else "land", n, Vector3.new(x, y, -z) * M, strength or 1, impact or 0.5)
	end)

	local function frame()
		local tinted = bowl:GetAttribute("Scheme") == "practice" or bowl:GetAttribute("Scheme") == "obby"
		-- (A stone that cannot be pressed is plain stone: stone-plug.mjs:82.)
		local tint = if tinted then hex("90b0a9") else hex("888888")
		if plug.Color ~= tint then plug.Color = tint end
		if bowl:GetAttribute("Scheme") ~= "obby" then return teardown() end
		local start = bowl:GetAttribute("SchemeAt")
		if typeof(start) ~= "number" then return teardown() end
		if not course or course.start ~= start then
			teardown()
			course = setup(start)
			-- (No press that was missed is heard late: obby-playback.mjs:111.)
			if workspace:GetServerTimeNow() - start < 0.5 then
				sound("obbyPress", 1, buttonAt, 2) -- (sfx.mjs:3083: the one sound here that is whole at rax's own levels)
			end
		end
		read()
		local tick = (workspace:GetServerTimeNow() - start) * HZ
		local till = if bowl:GetAttribute("ObbyHold") then tick + Rules.LIFETIME else (bowl:GetAttribute("ObbyUntil") or Rules.LIFETIME)
		local summitAt, delay, water = bowl:GetAttribute("ObbySummit"), course.delay, Rules.water()
		local count = Rules.settled(tick, till, delay)

		-- 👟 This player's own feet (obby.mjs:208 foothold, obby-playback.mjs:43 predict).
		local body = me.Character
		local root, human = body and body:FindFirstChild("HumanoidRootPart"), body and body:FindFirstChildOfClass("Humanoid")
		if root and human and human.Health > 0 then
			local state = human:GetState()
			local aloft = state == Enum.HumanoidStateType.Freefall or state == Enum.HumanoidStateType.Jumping
			local on = nil
			if not aloft then
				local hit = workspace:Spherecast(root.Position, 0.9, Vector3.new(0, -(human.HipHeight + root.Size.Y / 2 - 0.5), 0), course.params) -- (to 0.4 of a stud under the feet)
				on = hit and hit.Instance.Parent and hit.Instance.Parent:GetAttribute("Pad")
			end
			if on and (mine.n ~= on or mine.air) then
				local px, _, pz = Rules.pose(on, tick, water)
				local ox, oz = root.Position.X * 0.3 - px, -root.Position.Z * 0.3 - pz
				local strength, impact = Rules.strength(on, ox, oz), Rules.impact(fell)
				local also = false
				for _, step in steps do
					if step.n == on and step.at and step.user ~= me.UserId then also = true end
				end
				strike(if also then "foot" elseif on == COUNT and not summitAt then "summit" else "land", on, Vector3.new(px, Course.stones[on].y, -pz) * M, strength, impact)
				-- (The middle pushes the heavy motor, the rim rattles the light one: rumble.mjs:52.)
				local weight = 0.34 + 0.66 * impact
				Rumble.play({ strong = 0.54 * strength * weight, weak = (0.66 - 0.38 * strength) * weight, ms = math.round(30 + 43 * weight) })
				mine = { n = on, at = tick, strength = strength }
				event:FireServer("land", on, ox, oz, impact)
			elseif not on and mine.n then
				if not aloft then
					mine = {}
					event:FireServer("off", false)
				elseif not mine.air then
					mine.air = true
					event:FireServer("off", true)
				end
			end
			fell = root.AssemblyLinearVelocity.Y * 0.3
		elseif mine.n then
			mine = {}
		end

		-- Which pads are stood on: since when, and how firmly (obby.mjs:465 heldPads, :478 padVolume).
		local down = {}
		local function hold(n, at, strength)
			local held = down[n]
			if not held then
				down[n] = { at = at, level = strength }
			else
				held.at, held.level = math.min(held.at, at), math.max(held.level, strength)
			end
		end
		for _, step in steps do
			if step.at and step.user ~= me.UserId and Course.stones[step.n] then hold(step.n, step.at, step.strength or 1) end
		end
		if mine.n and not mine.air then hold(mine.n, mine.at, mine.strength) end

		-- A pad's note as it comes up, on its own tick (obby-playback.mjs:141 rise, :154 schedule).
		while course.risen < COUNT and tick >= Rules.riseTick(delay, course.risen + 1) do
			course.risen += 1
			if tick - Rules.riseTick(delay, course.risen) < HZ / 2 then
				local x, y, z = Rules.pose(course.risen, tick, water)
				strike("rise", course.risen, Vector3.new(x, y, -z) * M)
			end
		end

		local builtOne = false
		for i = 1, COUNT do
			local pad, stone = course.pads[i], Course.stones[i]
			local t = Rules.rise(tick, till, delay, i)
			-- (At a win a pad is gone as it stops holding; an idle course folds the way it came: obby-stones.mjs:592.)
			if t <= 0 or (summitAt and tick > Rules.foldAt(till, i)) then
				if pad then
					quiet(pad)
					if summitAt and t > 0 and pad.solid then release(pad, i, Rules.foldAt(till, i)) end
					pad.model:Destroy()
					course.pads[i] = nil
				end
				continue
			end
			local x, y, z, shift = Rules.pose(i, tick, water)
			local yaw = 0
			if t < 1 then
				local a, r = stone.angle + 0.38 * (1 - t), (stone.track + shift) * (0.76 + 0.24 * t)
				x, y, z, yaw = r * math.sin(a), y - math.min(y - math.max(0.96, water + 0.14), 4.5) * (1 - t), r * math.cos(a), a - stone.angle
			end
			local cf = CFrame.new(x * M, y * M, -z * M) * CFrame.Angles(0, -yaw, 0)
			if not pad then
				if builtOne then continue end -- (one pad a frame, for a screen that comes to a course already up)
				builtOne = true
				pad = build(i, cf)
				course.pads[i] = pad
			end
			local solid = t >= 1 and i <= count
			if solid ~= pad.solid then
				pad.solid = solid
				for _, wedge in pad.wedges do wedge.CanCollide = solid end
			end
			-- (A body on it is carried by its sway: obby.mjs:395 carryPad. An anchored part's own velocity moves what stands on it.)
			local pace = if solid then stone.sway * stone.speed * HZ * math.cos(tick * stone.speed + i * 1.81) * M else 0
			pad.root.AssemblyLinearVelocity = Vector3.new(stone.nx * pace, 0, -stone.nz * pace)
			pad.root.CFrame = cf
			-- (It grows from 0.22 of its size as it comes up: obby-stones.mjs:607.)
			local size = if t < 1 then 0.22 + 0.78 * t else 1
			if GROW and size ~= pad.size and (size == 1 or math.abs(size - pad.size) > 0.02) then
				pad.size = size
				if not pcall(pad.model.ScaleTo, pad.model, size) then GROW = false end
			end

			local held = down[i]
			local finished = summitAt ~= nil and (tick - summitAt) / HZ > HATCH + 0.071 * (COUNT - i)
			if finished and not pad.gold then
				pad.gold = true
				for _, rim in pad.rims do rim.Color, rim.Material = GOLD, Enum.Material.SmoothPlastic end
				for _, part in pad.groove do part.Transparency = 1 end
				for j, parts in pad.drawn do
					local ink = if LEFT[j] then MINT elseif RIGHT[j] then ROSE else PAPER -- (obby-stones.mjs:379)
					for _, part in parts do part.Color = ink end
				end
				if i == COUNT then
					course.leader = launch(pad)
					course.leader.yaw = math.atan2(stone.dx, stone.dz)
				end
			end
			local lit = held ~= nil and not finished
			if lit ~= pad.lit then
				pad.lit = lit
				pad.light.Enabled = lit
				if not pad.gold then
					for _, rim in pad.rims do rim.Color, rim.Material = if lit then ROSE else pad.ink, if lit then Enum.Material.Neon else Enum.Material.SmoothPlastic end
				end
				if pad.tone then
					pad.tone.stop()
					pad.tone = nil
				end
				-- (A pad found stood on, whose voice this screen did not hear begin, is joined where its word now is: obby-speakers.mjs:368.)
				local v = pad.voice
				if lit and not (v and v.held) and not sing(i, held.level, math.max(0, (tick - held.at) / HZ)) then
					-- (Without the recording, a tone of its own, where rax has an oscillator: a sine, or a triangle from the twelfth pad up. sfx.mjs:3545)
					pad.tone = Audio.loop(if stone.heat > 0.5 then "obbyHoldTri" else "obbyHoldSine", {
						at = pad.root, ref = 2, rolloff = 1.3, far = 45, volume = 0,
						speed = 440 * 2 ^ ((Course.melody[i] - 69) / 12) / 262.5,
					})
				end
			end
			voice(i, pad, if lit then held else nil)
			-- 🔈 The cone, out with the voice (obby-stones.mjs:653-655: mint, and 0.12 m down at a level of 1, from 0.4).
			local out = if lit then math.round(math.clamp(blare(i, pad, held), 0, 1) * 10) else -1
			if out ~= pad.out then
				pad.out = out
				local drop, ink = if out < 0 then 0 else 0.12 * (0.4 + out * 0.1), if out < 0 then pad.dim else MINT
				pad.cone[1].Color, pad.cone[2].Color = ink, ink:Lerp(PAPER, 0.5)
				pad.cone[1].Position, pad.cone[2].Position = cf * Vector3.new(0, (-0.45 - drop) * M, 0), cf * Vector3.new(0, (-0.525 - drop) * M, 0)
			end
			local reveal, phase = 0, 0
			if lit then
				-- (Its level is the firmest foot on it, a quarter of it for a sine, and half again in the room's own gain, without rax's master: sfx.mjs:3546, 3553, 3638.)
				local level = LOUD * PAD_GAIN * (0.30 - 0.14 * stone.heat) * held.level * 0.25 * 0.5 / 1.8
				if pad.tone and math.abs(pad.tone.level - level) > 0.005 then pad.tone.volume(level) end
				-- ✍️ The pen: all of the stroke in the time its syllable takes, most of it early (stone-glyphs.mjs:129, 142).
				phase = math.clamp((tick - held.at) / HZ / (0.008 + Course.durations[i] / 1000), 0, 1)
				local far = 1 - (1 - phase) ^ 2
				while reveal < #pad.ends and pad.ends[reveal + 1] <= far + 1e-6 do reveal += 1 end
			end
			if reveal ~= pad.shown then
				for k = math.min(reveal, pad.shown) + 1, math.max(reveal, pad.shown) do pad.pen[k].Transparency = if k <= reveal then 0 else 1 end
				pad.shown = reveal
			end
			-- 🔤 The syllable: pink while it is sung, and cream at the column the pen has come to (obby-stones.mjs:65, 643). A gold pad has none.
			local said = if pad.gold then -2 elseif lit then math.floor(phase * pad.wide) else -1
			if said ~= pad.said then
				pad.said, pad.words.Enabled = said, said > -2
				for _, run in pad.letters do
					run[1].BackgroundColor3 = if said < 0 then WORD elseif run[2] <= said and said < run[3] then NIB else SINGING
				end
			end
		end
		if summitAt then flock(tick, till, summitAt) end

		-- 💎 The crystal, until the summit is landed on (obby-stones.mjs:659).
		local top = course.pads[COUNT]
		if top and top.solid and not summitAt and not down[COUNT] then
			local x, y, z = Rules.pose(COUNT, tick, water)
			local cf = CFrame.new(x * M, (y + 1.4 + 0.1 * math.sin(tick / 22)) * M, -z * M) * CFrame.Angles(0, -tick / 45, 0)
			course.gem = course.gem or gem(cf)
			course.gem.CFrame = cf
		elseif course.gem then
			course.gem.Parent:Destroy()
			course.gem = nil
		end

		-- 🦷 The teeth come up out of the floor (obby-stones.mjs:584).
		if bed then
			local up = Rules.teeth(tick, till, delay, summitAt, water)
			if up > 0 then
				bed.CFrame = CFrame.new(0, -0.75 * (1 - up) * M, 0)
				if bed.Parent ~= course.folder then bed.Parent = course.folder end
			elseif bed.Parent then
				bed.Parent = nil
			end
		end

		-- The stone is in while the course is up, and everything on its face with it (stone-plug.mjs:93 press; obby.mjs:163).
		local sunk = 0.065 * Rules.depth(tick, till)
		if sunk ~= course.sunk then
			local by = faceUp * ((course.sunk - sunk) * M)
			for _, part in course.face do part.CFrame += by end
			plug.CFrame, course.sunk = plugHome - faceUp * (sunk * M), sunk
		end

		-- The stone's face: the score (obby-stones.mjs:100 scoreMap).
		local visited = bowl:GetAttribute("ObbyVisited") or 0
		if mine.n then visited = bit32.bor(visited, bit32.lshift(1, mine.n - 1)) end
		for i, dot in course.dots do
			local passed = bit32.band(visited, bit32.lshift(1, i - 1)) ~= 0
			local state = if down[i] then (if down[i - 1] or down[i + 1] then "near" else "down") elseif passed then "passed" else "none"
			if state ~= dot.state then
				dot.state = state
				local r = if state == "down" then 0.098 elseif state == "near" then 0.084 else 0.071
				if course.fans then
					-- (Its own outline, larger under a foot, its middle another colour: obby-stones.mjs:115-120.)
					local fan, outline = course.fans[i], Course.stones[i].outline
					for k, point in fan.rim do
						course.mesh:SetPosition(point, face(-(fan.x + r / Course.stones[i].radius * outline[2 * k - 1]), fan.y + r / Course.stones[i].radius * outline[2 * k], 0.009))
					end
					course.mesh:SetColor(fan.inks[1], if down[i] then hex("29dabb") elseif passed then hex("281d2a") else hex("675361"))
					course.mesh:SetColor(fan.inks[2], if down[i] then hex("cffff6") elseif passed then hex("b37656") else hex("251d31"))
				elseif dot.part then
					dot.part.Size = Vector3.new(THIN, 2 * r * K * M, 2 * r * K * M)
					dot.part.Color = if down[i] then hex("cffff6") elseif passed then hex("b37656") else hex("251d31")
					dot.part.Material = if down[i] then Enum.Material.Neon else Enum.Material.SmoothPlastic
				end
				-- (Its stroke of the butterfly is on the stone from its first landing, and bright while it is drawn: obby-stones.mjs:109, 153.)
				if passed or down[i] then
					if not course.marks[i] then
						local weight = if i > COUNT - 3 then 0.65 else 0.87
						local function at(layer)
							return function(u, v) return face(-1.26 * u, 0.055 + 1.04 * (v - Course.offsets[i]), 0.013 + 0.004 * layer - course.sunk) end
						end
						local cut = lay(Course.paths[i], at(0), 2 * 0.033 * weight * 1.04 * K * M, faceUp, hex("241d30"), course.folder)
						course.marks[i] = lay(Course.paths[i], at(1), 2 * 0.017 * weight * 1.04 * K * M, faceUp, hex("d89a63"), course.folder)
						table.move(cut, 1, #cut, #course.face + 1, course.face)
						table.move(course.marks[i], 1, #course.marks[i], #course.face + 1, course.face)
					end
					for _, part in course.marks[i] do part.Color = if down[i] then hex("f4ffec") else hex("d89a63") end
				end
			end
		end

		-- (The highest landing, which outlasts a jump, a fall or a climber leaving: obby-stones.mjs:137.)
		local best = 32 - bit32.countlz(visited)
		if best ~= course.counted then
			course.counted = best
			course.count:ClearAllChildren()
			local letters, wide = Type.draw(course.count, best .. "/" .. COUNT, hex("ecc990"), 8, "small", false)
			letters.Position = UDim2.fromOffset((course.countWide - wide + 1) * 4, 0)
		end

		-- The card (scheme-line.mjs:62 obbyObjective, :179 obbyCard) and the idle clock (view.mjs:12843).
		local rows = {}
		local won = summitAt ~= nil and bowl:GetAttribute("ObbyWinner") == me.UserId
		local near = root ~= nil and (Vector3.new(root.Position.X, 0, root.Position.Z) - Vector3.new(buttonAt.X, 0, buttonAt.Z)).Magnitude < 3.2 * M
		if human and human.Health > 0 and not (summitAt and tick - summitAt >= Rules.CELEBRATION) and (mine.n or won or near) then
			local step = if summitAt then COUNT else mine.n or 0
			table.insert(rows, { { if won then "WON " else "OBBY ", hex("ffedba") }, { step .. "/" .. COUNT, GOLD } })
			if step > 0 then table.insert(rows, { { Course.syllables[step], hex("ff9bd3") } }) end
			-- (The first summit wins. Until then, the highest landing, then the number of pads: scheme-line.mjs:31 obbyLeaders.)
			local leaders = {}
			for _, score in scores do
				local high, pads = 0, 0
				for n = 1, COUNT do
					if bit32.band(score.bits, bit32.lshift(1, n - 1)) ~= 0 then high, pads = n, pads + 1 end
				end
				if high > 0 then table.insert(leaders, { user = score.user, high = high, pads = pads, won = bowl:GetAttribute("ObbyWinner") == score.user }) end
			end
			table.sort(leaders, function(p, q)
				if p.won ~= q.won then return p.won end
				if p.high ~= q.high then return p.high > q.high end
				if p.pads ~= q.pads then return p.pads > q.pads end
				return p.user < q.user
			end)
			for k = 1, math.min(3, #leaders) do
				local p, prior = leaders[k], leaders[k - 1]
				p.rank = if prior and prior.won == p.won and prior.high == p.high and prior.pads == p.pads then prior.rank else k
				local who = Players:GetPlayerByUserId(p.user)
				local name = if p.user == me.UserId then "You" elseif who then who.DisplayName else "?"
				local color = if p.rank == 1 then GOLD elseif p.user == me.UserId then hex("79f6d5") else hex("f4ead6")
				table.insert(rows, { { `{p.rank} {name}  {p.pads}  {string.format("%.1f", Course.stones[p.high].y)}m`, color } })
			end
			if #leaders == 0 then
				table.insert(rows, { { if won then "Summit" elseif summitAt then "Complete" else "Climb the spiral", hex("f4ead6") } })
			end
		end
		local standing, climbing = next(down) ~= nil, mine.n ~= nil or #steps > 0
		local left = Rules.reset(tick, till, summitAt, standing, climbing)
		if left then
			local color = if left > 10 then hex("58ffda") elseif left > 5 then hex("ffd561") else hex("ff74b6")
			table.insert(rows, { { if left > 0 then "OBBY RESET " .. left .. "s" else "OBBY RESETTING", color } })
		end
		show(rows)
	end

	-- (A run this screen could not draw is left alone until the next one.)
	local broke = nil
	Run.Heartbeat:Connect(function()
		if broke ~= nil and broke == bowl:GetAttribute("SchemeAt") then return end
		local fine, why = pcall(frame)
		if not fine then
			warn(why)
			broke = bowl:GetAttribute("SchemeAt") or 0
			pcall(teardown)
		end
	end)
end
