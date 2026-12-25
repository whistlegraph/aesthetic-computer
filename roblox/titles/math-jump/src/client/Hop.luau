-- Goes to an answer by itself: a step to the edge, a jump, and on over a checkpoint, which
-- asks nothing. Any key or touch of the player's own takes the body back.
local RunService, Input = game:GetService("RunService"), game:GetService("UserInputService")
local Climb = require(game.ReplicatedStorage:WaitForChild("Game"):WaitForChild("Climb"))
local ground = Vector3.new(1, 0, 1)

return function(player, stage)
	local step, side, since, down = nil, nil, 0, 0
	RunService:BindToRenderStep("Hop", Enum.RenderPriority.Input.Value + 5, function(dt)
		if not step then return end
		if stage.Value == step and Climb.checkpoint(step + 1) and step + 1 < Climb.steps then
			step, side, since = step + 1, nil, os.clock()
		end
		local character = player.Character
		local root, humanoid = character and character:FindFirstChild("HumanoidRootPart"), character and character:FindFirstChildOfClass("Humanoid")
		-- There, sent back, or getting nowhere.
		if not root or not humanoid or stage.Value ~= step - 1 or os.clock() - since > 4 then step = nil return end
		local way = (Vector3.new(Climb.place(step, side)) - root.Position) * ground
		player:Move(if way.Magnitude < 1.5 then Vector3.zero else way.Unit)
		if humanoid.FloorMaterial == Enum.Material.Air then down = 0 return end
		-- Stand a moment first: the server says a little later which step this is.
		down += dt
		if down < 0.15 then player:Move(Vector3.zero) elseif way.Magnitude < 11.5 and way.Magnitude > 2 then humanoid.Jump = true end
	end)
	local mine = { [Enum.KeyCode.W] = true, [Enum.KeyCode.A] = true, [Enum.KeyCode.S] = true, [Enum.KeyCode.D] = true, [Enum.KeyCode.Space] = true,
		[Enum.KeyCode.Up] = true, [Enum.KeyCode.Down] = true, [Enum.KeyCode.Left] = true, [Enum.KeyCode.Right] = true }
	Input.InputBegan:Connect(function(press) if mine[press.KeyCode] or press.UserInputType == Enum.UserInputType.Touch then step = nil end end)
	-- → off to that answer of the next question; nil stays put.
	return function(to)
		if to then step, side, since = stage.Value + 1, to, os.clock() else step = nil end
	end
end
