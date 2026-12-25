-- Climbs the whole spiral by itself: the butterfly half drawn, then finished.
local pl, RS = game.Players.LocalPlayer, game:GetService("RunService")
pl.PlayerGui:WaitForChild("Scream", 20)
local body = pl.Character or pl.CharacterAdded:Wait()
body:WaitForChild("HumanoidRootPart", 20)
local M = game.ReplicatedStorage.MathTramp
local Court = require(M.Court)
shared.log, shared.at, shared.n, shared.t0 = {}, 0, 0, os.clock()
local aim, drift, flown = Court.pad(0, 1), Vector3.zero, 0
M.Tramp.OnClientEvent:Connect(function(r)
	shared.at, flown = r.at, os.clock()
	local root = pl.Character.HumanoidRootPart
	table.insert(shared.log, string.format("%.1f %s %d", os.clock() - shared.t0, r.kind, r.at))
	task.delay(0.25, function() local v = root.AssemblyLinearVelocity; drift = Vector3.new(v.X, 0, v.Z) end)
	aim = if r.at == 0 then Court.pad(0, 1) else Court.centre(r.at)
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
repeat task.wait() until (shared.at >= 11 and math.abs(r.AssemblyLinearVelocity.Y) < 10) or os.clock() - shared.t0 > 45
return string.format("%.0f fps", shared.n / (os.clock() - shared.t0))
-- shot
local t = os.clock()
repeat task.wait() until (shared.log[#shared.log]):find("right 20$") or os.clock() - t > 45
task.wait(4.4)
return table.concat(shared.log, ", ")
-- shot
