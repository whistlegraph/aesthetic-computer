-- rax's mixer (rax/sfx.mjs), on Roblox's audio objects: AudioPlayer, AudioEmitter, AudioListener, Wire,
-- AudioFader, AudioFilter, AudioCompressor, AudioLimiter, AudioDeviceOutput. Every sound of this screen
-- is played here, so the bowl and everything in it is mixed as rax mixes it.
--
--   Audio.play(name, { at, volume, speed, ref, rolloff, far, lane, life })   once; → a handle, or nil
--   Audio.loop(name, { at, volume, speed, ref, rolloff, far, lane, playing })   round and round; → a handle
--   Audio.water(wet)    how far under the water the ear is, 0 … 1 (sfx.mjs:1040 waterAt)
--   Audio.duck()        the room's air pulled down under a burst (sfx.mjs:758 duckEnvironment)
--
--   name      a key of Baked.sounds
--   at        a Vector3 in studs, or a part or attachment to be heard from; none: heard in the head
--   ref       the distance of full loudness, in rax's metres (sfx.mjs:632: 2 unless it is said)
--   lane      "output" (the default), "environment", "instrument" or "flat"
--   life      seconds after which a sound played once is cut, if it has not ended by itself
--   wait      seconds from now at which it begins, for a note heard in its place in time (shared/Notes.luau):
--             rax books a sound on the audio clock (sfx.mjs:3078 obby `at`, obby-playback.mjs:161), and this
--             books it on the mixer's (AudioPlayer:Play(atTime), SoundService:GetMixerTime()), not on a frame
--   a handle  volume(v), speed(s), run(on), stop(), and what was last set: level, rate, playing
--
-- The lanes, as rax wires them (sfx.mjs:404 wake):
--
--   environment  the room's air: a gain that `duck` pulls to 0.22 and lets back (sfx.mjs:751)      → output
--   instrument   what is struck by hand or foot, the stones and the bells: a compressor of its own,
--                so many notes hold together under the rest (sfx.mjs:1140)                          → output
--   output       everything else (sfx.mjs:665 voice). It splits: dry, at 1 − wet, and wet, through a
--                low-pass, at 0.7·wet                                                                → monitor
--   flat         the monitor itself: not dulled by water (sfx.mjs:1135 releaseDing)
--   monitor      → the limiter → the speakers
--
-- A sound with a place goes player → emitter, and is heard by its lane's own listener on the camera:
-- an emitter and a listener hear each other when they share an AudioInteractionGroup, so each lane is
-- panned by itself and then treated, as rax's panners feed its buses.
--
-- What Roblox cannot do as rax does, and what stands in for it:
--   HRTF       rax asks for HRTF panners (sfx.mjs:1628, spatial-audio.mjs:186). Roblox's reference for
--              AudioEmitter, AudioListener and SoundService names no HRTF or binaural setting, so the
--              panning is whatever the engine's listener does.
--   the knee   AudioCompressor has no knee (rax's is 14 dB). Threshold, ratio, attack and release are rax's.
--   makeup     a browser's compressor adds a makeup gain of its own: (1 / its curve at full scale) ^ 0.6.
--              For rax's numbers that is 6.4 dB by Chromium's curve, and it is set here as MakeupGain.
--   the limit  rax's limiter (sfx.mjs:158) is soft: above a peak of 0.6 it aims at 0.6 + 0.2·tanh((p − 0.6) / 0.2),
--              so nothing passes 0.8, and it lets go over 80 ms. AudioLimiter is one hard level: 0.8 (−1.94 dB),
--              released over 80 ms. Peaks between 0.6 and 0.8 are not eased as rax eases them.
--   the ramps  rax's gains glide on the audio clock (setTargetAtTime). Here they are stepped a frame at a
--              time with the same time constants, so the 8 ms of the duck is one frame's step.
--   distance   rax's law is the inverse one: ref / (ref + rolloff·(d − ref)), rolloff 1.4, to 60 m. It is
--              given to the emitter as a curve of 49 points from ref to 60 m; past the last the curve holds.
--   MASTER     rax's 1.8 is already in the samples (sounds.mjs:17), so it is not applied again.
local Run, SoundService = game:GetService("RunService"), game:GetService("SoundService")
local METRE = 1 / 0.3
local REF, ROLLOFF, FAR = 2, 1.4, 60 -- (sfx.mjs:632, 1639)
local DUCK, DUCK_IN, DUCK_HOLD, DUCK_OUT = 0.22, 0.008, 0.2, 0.32 -- (sfx.mjs:768)
local WET, WET_Q, WET_TOP, WET_DROP, WET_GAIN = 760, 0.55, 1500, 850, 0.7 -- (sfx.mjs:435, 1044)
local FILTER_EASE, GAIN_EASE = 0.08, 0.06 -- (sfx.mjs:1044)
local LANES = { "output", "environment", "instrument", "flat" }
-- 🛍️ The Gib Shop is another room in rax (partitions.mjs:10-12: it shares no space with the bowl), so neither
-- hears the other. Here it is one space, and the shop is deep under the sea (shared/Gib.luau). A sound from a
-- place under UNDER is the shop's; the ear is the shop's while this player is a shopper (the `Shop` attribute,
-- server/Midlife.luau); and an emitter is only heard by a listener of its own room's group.
local UNDER = -100 -- studs: well under anything of the bowl, well over the shop
local function roomOf(y) return if y < UNDER then "RaxShop" else "Rax" end

local heard = require(game.ReplicatedStorage:WaitForChild("Rax"):WaitForChild("Baked")).sounds or {}
local Audio = {}

local room = Instance.new("Folder")
room.Name, room.Parent = "RaxAudio", SoundService
local function wire(from, to, parent)
	local w = Instance.new("Wire")
	w.SourceInstance, w.TargetInstance, w.Parent = from, to, parent or room
	return w
end
local function node(class, name)
	local n = Instance.new(class)
	n.Name, n.Parent = name, room
	return n
end

-- The graph, from the speakers back.
local speakers, limiter, monitor = node("AudioDeviceOutput", "Speakers"), node("AudioLimiter", "Limiter"), node("AudioFader", "Monitor")
limiter.MaxLevel, limiter.Release = 20 * math.log10(0.8), 0.08
wire(monitor, limiter)
wire(limiter, speakers)
local output, dry, wetFilter, wetGain = node("AudioFader", "Output"), node("AudioFader", "Dry"), node("AudioFilter", "WetFilter"), node("AudioFader", "Wet")
wetFilter.FilterType, wetFilter.Frequency, wetFilter.Q = Enum.AudioFilterType.Lowpass12dB, WET, WET_Q
dry.Volume, wetGain.Volume = 1, 0
wire(output, dry)
wire(dry, monitor)
wire(output, wetFilter)
wire(wetFilter, wetGain)
wire(wetGain, monitor)
local environment = node("AudioFader", "Environment")
wire(environment, output)
local instrument, squeeze = node("AudioFader", "Instrument"), node("AudioCompressor", "Squeeze")
squeeze.Threshold, squeeze.Ratio, squeeze.Attack, squeeze.Release, squeeze.MakeupGain = -22, 3.5, 0.006, 0.28, 6.4 -- (sfx.mjs:1143)
wire(instrument, squeeze)
wire(squeeze, output)
local bus = { output = output, environment = environment, instrument = instrument, flat = monitor }

-- One listener a lane, on the camera. The camera can be changed for another: they go with it.
local listeners = {}
for _, lane in LANES do
	local ear = Instance.new("AudioListener")
	ear.Name, ear.AudioInteractionGroup = "Rax" .. lane, "Rax" .. lane
	wire(ear, bus[lane])
	table.insert(listeners, ear)
end
local function seat()
	local camera = workspace.CurrentCamera
	if camera then
		for _, ear in listeners do ear.Parent = camera end
	end
end
seat()
workspace:GetPropertyChangedSignal("CurrentCamera"):Connect(seat)
local me = game:GetService("Players").LocalPlayer
local function hear()
	local prefix = if me and me:GetAttribute("Shop") then "RaxShop" else "Rax"
	for i, ear in listeners do ear.AudioInteractionGroup = prefix .. LANES[i] end
end
if me then me:GetAttributeChangedSignal("Shop"):Connect(hear) end

-- rax's distance law as a curve of studs → loudness, one made for each set of numbers.
local curves = {}
local function curve(ref, rolloff, far)
	local key = ref .. " " .. rolloff .. " " .. far
	local made = curves[key]
	if made then return made end
	made = {}
	if far <= ref then
		made[ref * METRE] = 1
	else
		for i = 0, 48 do
			local d = ref * (far / ref) ^ (i / 48)
			made[d * METRE] = ref / (ref + rolloff * (d - ref))
		end
	end
	curves[key] = made
	return made
end

-- 🧺 A player kept ready for each sound. rax makes every sound as it is wanted and has none to load; an
-- AudioPlayer loads its sample when it is given it, so a sound first played was late by however long that
-- took. Each sound's player is made when the room is joined, eight a frame, and the one that is taken to
-- be played leaves another loading in its place. (Not known: that a sample one player holds is at once
-- another's. If it is not, a note struck twice inside its own loading is late the second time, as before.)
local spares = {}
local function spare(name, id)
	local player = Instance.new("AudioPlayer")
	player.Name, player.AutoLoad, player.Asset = name, true, id
	player.Parent = room
	spares[name] = player
	return player
end
local function ready(name, id)
	local player = spares[name] or spare(name, id)
	spares[name] = nil
	task.defer(function()
		if not spares[name] then spare(name, id) end
	end)
	return player
end
task.spawn(function()
	local made, n = {}, 0
	for name, id in heard do
		if not spares[name] then table.insert(made, spare(name, id)) end
		n += 1
		if n % 8 == 0 then task.wait() end
	end
	pcall(function() game:GetService("ContentProvider"):PreloadAsync(made) end)
end)

local function start(name, opts, loop)
	local id = heard[name]
	if not id then return nil end
	opts = opts or {}
	local lane = if bus[opts.lane] then opts.lane else "output"
	local player = ready(name, id)
	player.Looping = loop
	player.Volume, player.PlaybackSpeed = math.clamp(opts.volume or 1, 0, 10), math.clamp(opts.speed or 1, 0, 20)
	local whole, at = player, opts.at -- (`whole`: what is destroyed to be rid of all of it)
	if at then
		local emitter = Instance.new("AudioEmitter")
		local y = if typeof(at) == "Vector3" then at.Y elseif at:IsA("Attachment") then at.WorldPosition.Y elseif at:IsA("BasePart") then at.Position.Y else 0
		emitter.AudioInteractionGroup = roomOf(y) .. lane
		emitter:SetDistanceAttenuation(curve(opts.ref or REF, opts.rolloff or ROLLOFF, opts.far or FAR))
		if typeof(at) == "Vector3" then
			whole = Instance.new("Attachment")
			whole.WorldPosition, whole.Parent = at, workspace.Terrain
			emitter.Parent = whole
		else
			whole, emitter.Parent = emitter, at
		end
		player.Parent = emitter
		wire(player, emitter, emitter)
	else
		player.Parent = room
		wire(player, bus[lane], player)
	end
	local handle = { level = player.Volume, rate = player.PlaybackSpeed, playing = false, player = player }
	function handle.volume(v)
		handle.level = math.clamp(v, 0, 10)
		player.Volume = handle.level
	end
	function handle.speed(s)
		handle.rate = math.clamp(s, 0, 20)
		player.PlaybackSpeed = handle.rate
	end
	-- (On, it plays from its start, as a stopped Sound did: an AudioPlayer stops where it is.)
	function handle.run(on)
		if on == handle.playing or not whole.Parent then return end
		handle.playing = on
		if on then
			player.TimePosition = 0
			-- (⏱️ `wait`: booked on the mixer's own clock, to the sample. Where that cannot be done it plays now.)
			local wait = if handle.begun then nil else opts.wait
			handle.begun = true
			if not (wait and wait > 0 and pcall(function() player:Play(SoundService:GetMixerTime() + wait) end)) then player:Play() end
		else
			player:Stop()
		end
	end
	function handle.stop()
		handle.playing = false
		if whole.Parent then whole:Destroy() end
	end
	if not loop then
		-- (It is gone when it has ended, or when its time is up, whichever is first.)
		player.Ended:Connect(handle.stop)
		task.delay((opts.wait or 0) + (opts.life or 30), handle.stop)
	end
	if opts.playing ~= false then handle.run(true) end
	return handle
end

function Audio.play(name, opts) return start(name, opts, false) end
function Audio.loop(name, opts) return start(name, opts, true) end

-- The ear under the water, and the duck: both eased a frame at a time.
local wet, frequency, wetLevel, dryLevel = 0, WET, 0, 1
local ducked, air = nil, 1
function Audio.water(to) wet = math.clamp(to, 0, 1) end
function Audio.duck() ducked = os.clock() end
local function ease(now, to, dt, tau)
	local next = to + (now - to) * math.exp(-dt / tau)
	return if math.abs(next - to) < 1e-4 * math.max(1, math.abs(to)) then to else next
end
Run.Heartbeat:Connect(function(dt)
	local f, w, d = ease(frequency, WET_TOP - WET_DROP * wet, dt, FILTER_EASE), ease(wetLevel, WET_GAIN * wet, dt, GAIN_EASE), ease(dryLevel, 1 - wet, dt, GAIN_EASE)
	if f ~= frequency then frequency, wetFilter.Frequency = f, f end
	if w ~= wetLevel then wetLevel, wetGain.Volume = w, w end
	if d ~= dryLevel then dryLevel, dry.Volume = d, d end
	if ducked then
		local a = if os.clock() - ducked < DUCK_HOLD then ease(air, DUCK, dt, DUCK_IN) else ease(air, 1, dt, DUCK_OUT)
		if a ~= air then air, environment.Volume = a, a end
		if air == 1 and os.clock() - ducked >= DUCK_HOLD then ducked = nil end
	end
end)

return Audio
