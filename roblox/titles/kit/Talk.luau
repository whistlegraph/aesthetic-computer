-- jeffrey's voice, saying the numbers. One recording holds every word, and a line
-- is the words' own stretches of it played one after another.
local SoundService, RunService = game:GetService("SoundService"), game:GetService("RunService")
local Say, Voice = require(script.Parent:WaitForChild("Say")), require(script.Parent:WaitForChild("Voice"))
local Talk = {}
Talk.id = 112435907224216 -- the uploaded voice/voice.ogg; 0 is silence

-- Two mouths, turn about: a word starts while the last is still ending.
local mouths, turn, line = {}, 0, nil
if Talk.id ~= 0 then
	for i = 1, 2 do
		local s = Instance.new("Sound")
		s.Name, s.SoundId, s.Volume, s.PlaybackRegionsEnabled, s.Parent = "Talk" .. i, "rbxassetid://" .. Talk.id, 1, true, SoundService
		mouths[i] = s
	end
	task.spawn(function() game:GetService("ContentProvider"):PreloadAsync(mouths) end)
end
RunService.Heartbeat:Connect(function()
	while line do
		local cue = line.cues[line.word]
		if not cue then line = nil break end
		if os.clock() - line.at < cue.at then break end
		turn = turn % 2 + 1
		local s = mouths[turn]
		s:Stop()
		s.PlaybackRegion = NumberRange.new(cue.from, cue.from + cue.length)
		s:Play()
		line.word += 1
	end
end)

-- A new line cuts off the one before. A word there is no take for leaves it unsaid.
local function start(groups)
	if #mouths == 0 then return end
	local cues = Say.plan(Voice, groups)
	if not cues then return end
	for _, s in mouths do s:Stop() end
	line = { cues = cues, word = 1, at = os.clock() }
end
function Talk.sum(text) start(Say.line(Voice, text)) end
function Talk.number(n) start({ Say.number(Voice, n) }) end
function Talk.call(word) start({ { word } }) end
return Talk
