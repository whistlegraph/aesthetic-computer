-- Climbs a flight without steering: every answer is typed, and the last one is wrong.
local pl = game.Players.LocalPlayer
pl.PlayerGui:WaitForChild("Scream", 20)
local G = game.ReplicatedStorage.Game
local Climb, stage = require(G.Climb), pl:WaitForChild("leaderstats"):WaitForChild("Stage")
shared.log, shared.t0, shared.last = {}, os.clock(), -1
stage.Changed:Connect(function(v) table.insert(shared.log, string.format("%.1f stage %d", os.clock() - shared.t0, v)) end)
G.Jump.OnClientEvent:Connect(function(e) if e.kind == "wrong" then table.insert(shared.log, string.format("%.1f wrong", os.clock() - shared.t0)) end end)
local sums = {}
for _, q in require(G.Baked).questions do sums[q.line] = q.n end
-- → what to type for the step ahead, once the one before has been reached
function shared.answer(wrong)
	local t = os.clock()
	repeat task.wait() until (stage.Value ~= shared.last and not Climb.checkpoint(stage.Value + 1)) or os.clock() - t > 9
	shared.last = stage.Value
	task.wait(0.4)
	local step, line = stage.Value + 1, nil
	for _, w in workspace.Tower:GetChildren() do
		local label = w.Name == "Words" .. step and w:FindFirstChild("TextLabel", true)
		line = line or label and label:GetAttribute("Line")
	end
	for side = 1, 2 do
		local n = workspace.Tower:FindFirstChild(`Tile{step}-{side}`):GetAttribute("Answer")
		if (n == sums[line]) ~= (wrong == true) then
			table.insert(shared.log, `{line} typed {n}, side {side}`)
			return tostring(n)
		end
	end
	return "nothing to type"
end
task.wait(3)
return shared.answer()
-- type
task.wait(0.35)
return "typed"
-- shot
return shared.answer()
-- type
return shared.answer()
-- type
return shared.answer()
-- type
return shared.answer()
-- type
return shared.answer(true)
-- type
task.wait(4)
return table.concat(shared.log, "\n")
