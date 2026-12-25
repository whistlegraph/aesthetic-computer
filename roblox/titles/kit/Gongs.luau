-- The sound of the place: gongs for the landings, a drone that moves with them,
-- all in one long room. Roblox has no oscillator, so every voice is a built-in
-- tone played at the speed that puts it in tune.
local SoundService, RunService = game:GetService("SoundService"), game:GetService("RunService")
local Tones = require(script.Parent:WaitForChild("Tones"))
local Gongs = { landing = 0 }

local room = Instance.new("SoundGroup")
room.Name, room.Volume, room.Parent = "Gongs", 0.8, SoundService
local echo = Instance.new("ReverbSoundEffect")
echo.DecayTime, echo.Density, echo.Diffusion, echo.DryLevel, echo.WetLevel, echo.Parent = 7, 1, 1, -1, -7, room
local squeeze = Instance.new("CompressorSoundEffect")
squeeze.Threshold, squeeze.Ratio, squeeze.Attack, squeeze.Release, squeeze.Priority, squeeze.Parent = -14, 6, 0.01, 0.2, -1, room

local voices = {}
-- `bend` swings the pitch and settles; `swell` fades the voice in and out over its life.
local function voice(tone, midi, volume, bend, swell, slide)
	local s = Instance.new("Sound")
	s.SoundId, s.PlaybackSpeed, s.SoundGroup = tone.id, Tones.speed(tone, midi), room
	s.Volume, s.Parent = if swell then 0 else volume, room
	s:Play()
	voices[s] = { at = os.clock(), speed = s.PlaybackSpeed, volume = volume, bend = bend, swell = swell, slide = slide }
end
local next, step = 0, 0
RunService.Heartbeat:Connect(function()
	local now = os.clock()
	for s, v in voices do
		local t = now - v.at
		if t > (v.swell or 6) then
			voices[s] = nil
			s:Destroy()
		else
			if v.bend then s.PlaybackSpeed = v.speed * (1 + v.bend * math.exp(-4.5 * t) * math.sin(t * 7 * 2 * math.pi)) end
			if v.slide then s.PlaybackSpeed = v.speed * math.exp(-v.slide * t) * (1 + 0.04 * math.sin(t * 60)) end
			if v.swell then s.Volume = v.volume * math.sin(t / v.swell * math.pi) ^ 2 end
		end
	end
	-- The drone: the chord's own notes one after another, each let in and out slowly.
	if now > next then
		next, step = now + 0.9, step + 1
		local chord = Tones.chord(math.max(1, Gongs.landing))
		voice(Tones.ping, chord[({ 1, 2, 1, 4, 1, 3 })[(step - 1) % 6 + 1]] + (if step % 2 == 1 then 12 else 0), 0.11, nil, 2.6)
	end
end)

-- A body on the cloth: `hard` 0…1 is how deep it went.
function Gongs.strike(pad, hard)
	Gongs.landing += 1
	local midi, loud = Tones.strike(Gongs.landing, pad), 0.35 + 0.45 * hard
	for _, partial in Tones.gong do
		voice(Tones.ping, midi + 12 * math.log(partial[1], 2), partial[2] * loud, -0.05 * hard)
	end
	voice(Tones.bass, Tones.chord(Gongs.landing)[1], 0.3 + 0.3 * hard, -0.3)
end
-- For the voice: the chord that is sounding, and what a pad will ring if it is landed on next.
function Gongs.chord() return Tones.chord(math.max(1, Gongs.landing)) end
function Gongs.note(pad) return Tones.strike(Gongs.landing + 1, pad) end
-- The run's own tune, over the top.
function Gongs.sing(midi) voice(Tones.ping, midi + 12, 0.4, 0.03) end
-- Over the edge: a cry that slides down and away.
function Gongs.fall()
	for _, midi in { 88, 81 } do voice(Tones.ping, midi, 0.5, nil, nil, 1.1) end
end
return Gongs
