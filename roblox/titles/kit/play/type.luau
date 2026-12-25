-- For the trampoline games with sums. Steers only off the start. After that every answer is typed: `-- type` presses its digits.
local pl, RS = game.Players.LocalPlayer, game:GetService("RunService")
pl.PlayerGui:WaitForChild("Scream", 20)
local M = game.ReplicatedStorage.MathTramp
local Court = require(M.Court)
shared.log, shared.asks, shared.done, shared.at, shared.t0 = {}, 0, 0, 0, os.clock()
M.Tramp.OnClientEvent:Connect(function(r)
	shared.at = r.at
	if r.ask and r.kind ~= "again" then
		shared.asks += 1
		local a, sign, b = r.ask.line:match("^(%d+)([^%d]+)(%d+)$")
		shared.n, shared.answers = ({ ["+"] = a + b, ["−"] = a - b, ["×"] = a * b, ["÷"] = a / b })[sign], r.ask.answers
	end
	table.insert(shared.log, string.format("%.1f %s %d %s", os.clock() - shared.t0, r.kind, r.at, r.ask and r.ask.line or ""))
end)
RS:BindToRenderStep("Bot", Enum.RenderPriority.Input.Value + 5, function()
	local root = pl.Character and pl.Character:FindFirstChild("HumanoidRootPart")
	if not root or shared.at ~= 0 then return end
	local d = (Court.pad(0, 1) - root.Position) * Vector3.new(1, 0, 1)
	pl:Move(if d.Magnitude < 2 then Vector3.zero else d.Unit * math.min(1, d.Magnitude / 12))
end)
for i = 1, 2 do
	local s = game.SoundService:WaitForChild("Talk" .. i)
	s:GetPropertyChangedSignal("PlaybackRegion"):Connect(function() task.defer(function()
		table.insert(shared.log, string.format("  voice %.1f+%.2f x%.2f loaded %s", s.PlaybackRegion.Min, s.PlaybackRegion.Max - s.PlaybackRegion.Min, s.PlaybackSpeed, tostring(s.IsLoaded)))
	end) end)
end
function shared.answer()
	local t = os.clock()
	repeat task.wait() until shared.asks > shared.done or os.clock() - t > 12
	shared.done = shared.asks
	task.wait(0.5)
	return tostring(shared.n)
end
return shared.answer()
-- type
task.wait(0.5)
return "typed"
-- shot
return shared.answer()
-- type
return shared.answer()
-- type
return shared.answer()
-- type
shared.answer()
for _, n in shared.answers do if n ~= shared.n then return "wrong on purpose: " .. n end end
-- type
return shared.answer()
-- type
task.wait(4)
return table.concat(shared.log, "\n")
