-- What the bounces are tuned to. Four chords under the run's own scale, and the
-- true pitch of Roblox's two built-in tones, measured in the engine.
local Tones = {}
Tones.ping = { id = "rbxasset://sounds/electronicpingshort.wav", midi = 69 + 12 * math.log(918 / 440, 2) } -- all but a sine
Tones.bass = { id = "rbxasset://sounds/bass.wav", midi = 69 + 12 * math.log(66.25 / 440, 2) }
Tones.hold = 2 -- landings to a chord
-- root, then one note for each pad: A, F sharp minor, D, E.
Tones.chords = { { 45, 57, 61, 64 }, { 42, 57, 61, 66 }, { 38, 57, 62, 66 }, { 40, 59, 64, 68 } }
-- A gong is its note, a near twin that beats against it, and bent upper partials.
Tones.gong = { { 1, 0.5 }, { 1.006, 0.35 }, { 0.5, 0.4 }, { 2, 0.16 }, { 2.76, 0.09 }, { 4.07, 0.04 } }

function Tones.speed(tone, midi) return 2 ^ ((midi - tone.midi) / 12) end
function Tones.chord(landing) return Tones.chords[(landing - 1) // Tones.hold % #Tones.chords + 1] end
-- The net is the deep root; a pad has its own note.
function Tones.strike(landing, pad)
	local chord = Tones.chord(landing)
	return if pad and pad > 0 then chord[(pad - 1) % 3 + 2] else chord[1]
end
return Tones
