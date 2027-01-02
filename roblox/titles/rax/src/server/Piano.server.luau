-- 🎛️ What the walkway's piano is voiced as, for the whole room (rax/server.mjs:4422 'piano-voice',
-- bell-grip.mjs:44 pianoProgram): a General MIDI program, 0 to 127, typed on the pad on the rail
-- (client/MidiPad.luau). The room keeps it on the shared folder, PianoVoice, where every screen reads it.
-- A player's asks are taken no nearer than 40 ms apart: two digits typed quickly are two voices.
--
-- The piano itself is not the room's: each screen sounds and lights the keys from the bodies it sees
-- (client/Piano.luau), as rax does (client.mjs:11737).
--
-- Not here: rax keeps the voice when the room is empty and gives it to the next (server.mjs:3183, its
-- store). This room begins at 0, the grand piano, each time a server starts.
local Shared = game.ReplicatedStorage:WaitForChild("Rax")
local GAP = 0.04

Shared:SetAttribute("PianoVoice", 0)
local asked = setmetatable({}, { __mode = "k" })
local event = Instance.new("RemoteEvent")
event.Name, event.Parent = "PianoVoice", Shared
event.OnServerEvent:Connect(function(player, voice)
	if player:GetAttribute("Camera") then return end -- (🎥 the room's camera presses nothing: shared/Cameras.luau)
	if typeof(voice) ~= "number" or voice ~= voice or voice % 1 ~= 0 or voice < 0 or voice > 127 then return end
	local now = os.clock()
	if now - (asked[player] or -math.huge) < GAP then return end
	asked[player] = now
	if Shared:GetAttribute("PianoVoice") ~= voice then Shared:SetAttribute("PianoVoice", voice) end
end)
