-- Climbs a floor of the tower, then lands on one wrong answer and falls off once.
local pl, RS = game.Players.LocalPlayer, game:GetService("RunService")
pl.PlayerGui:WaitForChild("Scream", 20)
local M = game.ReplicatedStorage.MathTramp
local Court = require(M.Court)
shared.log, shared.at, shared.n, shared.t0, shared.wrong, shared.fall = {}, 0, 0, os.clock(), false, false
local aim, drift, flown = Court.pad(0, 1), Vector3.zero, 0
local function worth(line)
	local a, b = line:match("^(%d+)[^%d]+(%d+)$")
	return tonumber(a) * tonumber(b)
end
M.Tramp.OnClientEvent:Connect(function(r)
	shared.at, flown = r.at, os.clock()
	local root = pl.Character.HumanoidRootPart
	table.insert(shared.log, string.format("%.1f %s %d %s", os.clock() - shared.t0, r.kind, r.at, r.ask and r.ask.line or ""))
	task.delay(0.25, function() local v = root.AssemblyLinearVelocity; drift = Vector3.new(v.X, 0, v.Z) end)
	if r.at == 0 then aim = Court.pad(0, 1) return end
	if shared.fall then aim = Court.centre(r.at) * Vector3.new(3, 1, 3); shared.fall = false return end
	if not r.ask then return end
	for pad, v in r.ask.answers do if (tonumber(v) == worth(r.ask.line)) ~= shared.wrong then aim = Court.pad(r.at, pad) end end
	shared.wrong = false
end)
RS:BindToRenderStep("Bot", Enum.RenderPriority.Input.Value + 5, function()
	shared.n += 1
	local root = pl.Character and pl.Character:FindFirstChild("HumanoidRootPart")
	if not root then return end
	local p, v = root.Position, root.AssemblyLinearVelocity
	if os.clock() - flown < 0.6 then return pl:Move(Vector3.zero) end
	local left = math.max(0.15, (v.Y + math.sqrt(math.max(0, v.Y * v.Y + 180 * (p.Y - aim.Y)))) / 90)
	local need = ((aim - p) * Vector3.new(1, 0, 1) / left - drift) / 32
	if need.Magnitude > 1 then need = need.Unit end
	pl:Move(if need.Magnitude < 0.04 then Vector3.zero else need)
end)
local r = pl.Character.HumanoidRootPart
repeat task.wait() until (shared.at >= 8 and math.abs(r.AssemblyLinearVelocity.Y) < 8) or os.clock() - shared.t0 > 40
return string.format("%.0f fps", shared.n / (os.clock() - shared.t0))
-- shot
shared.wrong = true
task.wait(8)
shared.fall = true
task.wait(9)
return table.concat(shared.log, "\n")
-- shot
