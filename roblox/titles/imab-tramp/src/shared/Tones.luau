-- The kit's tones, with chords in the song's own key: C, A minor, F, and G with its
-- fourth, so no landing rubs against the tune.
local Tones = require(script.Parent:WaitForChild("KitTones"))
Tones.chords = { { 36, 60, 64, 67 }, { 45, 60, 64, 69 }, { 41, 60, 65, 69 }, { 43, 60, 62, 67 } }
return Tones
