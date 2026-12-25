-- The way up as the climber sees it: a camera that comes round the stair by itself, the
-- focus on the body in the air and on the next answers once it is down, and a shadow
-- where it will land.
local RunService = game:GetService("RunService")
local Shared = game.ReplicatedStorage:WaitForChild("Game")
local function kit(name) return require(Shared:WaitForChild(name)) end
local Climb, Look, Lens, Mark = kit("Climb"), kit("Look"), kit("Lens"), kit("Mark")
local away = Vector3.new(0, 5000, 0)

return function(player, stage, tower)
	local camera = workspace.CurrentCamera
	-- Any farther off, and the next answers are out of the reach of their signs.
	local look, mark = Look.new(math.rad(20), 12.5, 8, 16), Mark.new(3.4)
	local lens = Lens.new(70, 0.25)
	-- Wide enough to hold the body and the answers both: a pull may never blur a sum.
	lens.depth.InFocusRadius = 16
	local function fit()
		local view = camera.ViewportSize
		-- Upright, a phone would cut the outer sides off the two answers.
		lens.fov = Look.fov(view.X / math.max(view.Y, 1), 0.42)
	end
	camera:GetPropertyChangedSignal("ViewportSize"):Connect(fit)
	fit()
	-- An answer that has dropped away is not there to land on.
	local function there(step, side)
		local tile = tower:FindFirstChild(`Tile{step}-{side}`)
		return tile ~= nil and tile.CanCollide
	end
	local eye, was, down, fell = nil, nil, 0, 0 -- `down`: how long it has stood
	mark(away, 0, true)
	RunService:BindToRenderStep("MathJump", Enum.RenderPriority.Camera.Value + 1, function(dt)
		local character = player.Character
		local root = character and character:FindFirstChild("HumanoidRootPart")
		local humanoid = character and character:FindFirstChildOfClass("Humanoid")
		if not root or not humanoid then return end
		local p, v, at = root.Position, root.AssemblyLinearVelocity, stage.Value
		local head = p + Vector3.new(0, 2, 0)
		look:step(dt)
		-- Taken back to a checkpoint: be there, and face up the stair again.
		if not was or (p - was).Magnitude > 10 then
			eye, fell = head, 0
			look:clear()
		end
		was = p
		-- Close behind on the level, slower up and down: a jump does not shake the view.
		local across, rise = 1 - math.exp(-14 * dt), 1 - math.exp(-(6 + math.abs(head.Y - eye.Y)) * dt)
		eye = Vector3.new(eye.X + (head.X - eye.X) * across, eye.Y + (head.Y - eye.Y) * rise, eye.Z + (head.Z - eye.Z) * across)

		if humanoid.FloorMaterial == Enum.Material.Air then
			down, fell = 0, math.max(fell, -v.Y)
			local soles = p.Y - humanoid.HipHeight - root.Size.Y / 2
			local x, y, z, left, good = Climb.lands(p.X, soles, p.Z, v.X, v.Y, v.Z, workspace.Gravity, at, there)
			if x then mark(Vector3.new(x, y + 0.15, z), left, good) else mark(away, 0, true) end
		else
			if down == 0 then
				mark(away, 0, true)
				if fell > 20 then lens:hit(math.min(0.35, fell / 170)) end
			end
			down, fell = down + dt, 0
		end

		local frame = CFrame.new(eye) * CFrame.Angles(0, Climb.facing(eye.X, eye.Z) + look.yaw, 0) * CFrame.Angles(-look.pitch, 0, 0) * CFrame.new(0, 0, look.zoom)
		-- The server takes a moment to say which step this is; then one pull, not two.
		local ahead = down > 0.15 and at < Climb.steps
		local x, y, z = Climb.place(at + 1)
		local subject = if ahead then Vector3.new(x, y + 3, z) else head
		lens:frame(frame, dt, if ahead then "step" .. at + 1 else "body", (subject - frame.Position).Magnitude, 0, 0)
		camera.Focus = CFrame.new(p)
	end)
end
