-- Wide pictures of the spiral against the sky, from beside it, with no words on them.
local pl = game.Players.LocalPlayer
pl.PlayerGui:WaitForChild("Scream", 20)
local Court = require(game.ReplicatedStorage.MathTramp.Court)
task.wait(4)
for _, g in {workspace, pl.PlayerGui} do for _, d in g:GetDescendants() do if d:IsA("ScreenGui") or d:IsA("BillboardGui") then d.Enabled = false end end end
if workspace:FindFirstChild("Butterfly") then workspace.Butterfly.Parent = nil end
local low, high = Court.centre(1), Court.centre(19)
shared.mid, shared.far = (low + high) / 2, (high - low).Magnitude
function shared.see(from, at) shared.look = CFrame.lookAt(shared.mid + from * shared.far, shared.mid + at * shared.far) end
shared.see(Vector3.new(0.7, 0.1, 0.7), Vector3.zero)
game:GetService("RunService"):BindToRenderStep("Look", Enum.RenderPriority.Camera.Value + 1, function()
	workspace.CurrentCamera.CFrame, workspace.CurrentCamera.FieldOfView = shared.look, 70
end)
task.wait(3)
return tostring(shared.mid) .. " " .. shared.far
-- shot
shared.see(Vector3.new(0.35, -0.35, 0.35), Vector3.new(0, 0.1, 0))
task.wait(1.5)
-- shot
shared.see(Vector3.new(-0.6, 0.55, 0.3), Vector3.new(0, 0, 0))
task.wait(1.5)
-- shot
