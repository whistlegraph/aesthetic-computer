-- Climbs a flight by itself, reading the signs: on the ground, in the air, and greeting.
local pl, RS = game.Players.LocalPlayer, game:GetService("RunService")
pl.PlayerGui:WaitForChild("Scream", 20)
local Climb = require(game.ReplicatedStorage.Game.Climb)
local stage = pl:WaitForChild("leaderstats"):WaitForChild("Stage")
local c = pl.Character or pl.CharacterAdded:Wait()
local r, h = c:WaitForChild("HumanoidRootPart"), c:WaitForChild("Humanoid")
task.wait(2.5)
shared.log, shared.go = {}, false
stage.Changed:Connect(function(v) table.insert(shared.log, "stage " .. v) end)
local clean = function(s) return (s:gsub("<[^>]+>", "")) end
local function right(step)
	local words = workspace.Tower:FindFirstChild("Words" .. step)
	if not words then return nil end
	local text = {}
	for _, l in words:GetDescendants() do if l:IsA("TextLabel") then table.insert(text, clean(l.Text)) end end
	return table.concat(text, " | ")
end
shared.right = right
RS:BindToRenderStep("Bot", Enum.RenderPriority.Input.Value + 5, function()
	if not shared.go then return end
	local side = shared.side
	local to = Vector3.new(Climb.place(stage.Value + 1, side))
	local d = (to - r.Position) * Vector3.new(1, 0, 1)
	pl:Move(if d.Magnitude < 1.5 then Vector3.zero else d.Unit)
	if h.FloorMaterial ~= Enum.Material.Air and d.Magnitude < 11.5 and d.Magnitude > 2 then h.Jump = true end
end)
local n, t = 0, os.clock() repeat RS.RenderStepped:Wait() n += 1 until os.clock() - t > 2
local o = { string.format("%.0f fps stage %d", n / 2, stage.Value) }
for s = 1, 3 do table.insert(o, tostring(right(s))) end
for _, d in workspace.Tower:GetChildren() do if d.Name:find("1$") and #o < 14 then table.insert(o, d.Name) end end
return table.concat(o, "\n")
-- shot
shared.side, shared.go = 1, true
local r = game.Players.LocalPlayer.Character.HumanoidRootPart
local t = os.clock()
repeat task.wait() until (r.AssemblyLinearVelocity.Y > 5 and r.AssemblyLinearVelocity.Y < 25) or os.clock() - t > 6
return "in the air"
-- shot
task.wait(0.35) shared.go = false task.wait(1.1)
return table.concat(shared.log, ", ")
-- shot
