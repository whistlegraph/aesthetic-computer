-- The eye: high over the drawer and a little behind, looking down the page, so
-- that up on the stick is up the drawing.
local RunService = game:GetService("RunService")
local player = game:GetService("Players").LocalPlayer

RunService:BindToRenderStep("Page", Enum.RenderPriority.Camera.Value + 1, function()
	local camera, root = workspace.CurrentCamera, player.Character and player.Character:FindFirstChild("HumanoidRootPart")
	if not camera or not root then return end
	camera.CameraType = Enum.CameraType.Scriptable
	-- A screen held upright sees less to the sides, so it stands further off.
	local high = if camera.ViewportSize.X < camera.ViewportSize.Y then 96 else 70
	camera.CFrame = CFrame.lookAt(root.Position + Vector3.new(0, high, high * 0.55), root.Position + Vector3.new(0, 0, -8))
end)
