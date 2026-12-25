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
	local to = Vector3.new(Climb.place(stage.Value + 1, shared.side))
	local d = (to - r.Position) * Vector3.new(1, 0, 1)
	pl:Move(if d.Magnitude < 1.5 then Vector3.zero else d.Unit)
	-- A breath after each landing: the server says a moment later which step this is.
	if h.FloorMaterial == Enum.Material.Air then shared.down = os.clock() end
	if h.FloorMaterial ~= Enum.Material.Air and os.clock() - (shared.down or 0) < 0.35 then return pl:Move(Vector3.zero) end
	if d.Magnitude < 11.5 and d.Magnitude > 2 then h.Jump = true end
end)
local n, t = 0, os.clock() repeat RS.RenderStepped:Wait() n += 1 until os.clock() - t > 2
local o = { string.format("%.0f fps stage %d", n / 2, stage.Value) }
for s = 1, 3 do table.insert(o, tostring(right(s))) end
for _, d in workspace.Tower:GetChildren() do if d.Name:find("1$") and #o < 14 then table.insert(o, d.Name) end end
return table.concat(o, "\n")
-- shot
-- The right side is the one whose platform shows the sign's own total.
local Climb = require(game.ReplicatedStorage.Game.Climb)
local pl = game.Players.LocalPlayer
local stage = pl.leaderstats.Stage
local answers = {}
for _, q in require(game.ReplicatedStorage.Game.Baked).questions do answers[q.line] = q.n end
local function text(o) return (o.Text:gsub("<[^>]+>", "")) end
local function aim()
	local step = stage.Value + 1
	if Climb.checkpoint(step) then shared.side = nil return end
	local line
	for _, w in workspace.Tower:GetChildren() do
		if w.Name == "Words" .. step then
			for _, l in w:GetDescendants() do if l:IsA("TextLabel") and l.Text:find("=") then line = text(l):gsub(" = %?", "") end end
		end
	end
	for _, w in workspace.Tower:GetChildren() do
		if w.Name == "Words" .. step then
			for _, l in w:GetDescendants() do
				if l:IsA("TextLabel") and tonumber(text(l)) == answers[line] then
					local near = {}
					for side = 1, 2 do near[side] = (Vector3.new(Climb.place(step, side)) - w:GetPivot().Position).Magnitude end
					shared.side = if near[1] < near[2] then 1 else 2
				end
			end
		end
	end
	table.insert(shared.log, `{line} side {shared.side}`)
end
aim()
stage.Changed:Connect(aim)
shared.go = true
local r = pl.Character.HumanoidRootPart
local t = os.clock()
repeat task.wait() until (stage.Value >= 1 and r.AssemblyLinearVelocity.Y > 5 and r.AssemblyLinearVelocity.Y < 25) or os.clock() - t > 10
return "in the air"
-- shot
local pl = game.Players.LocalPlayer
local t = os.clock()
repeat task.wait() until pl.leaderstats.Stage.Value >= 6 or os.clock() - t > 25
shared.go = false
task.wait(1.3)
return table.concat(shared.log, ", ")
-- shot
