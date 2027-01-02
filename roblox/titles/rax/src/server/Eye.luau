-- 👁️ The room's camera, seen: a yellow eye in the air where the stream's camera is, looking where it
-- looks. rax shows nobody its drone (rax/spectator-state.mjs). This is the owner's own word for this
-- room (2027-01-01): "rather than be a guy standing in middle of bowl … like a yellow eye".
-- The camera's own screen says where it is ten times a second (client/Drone.luau); only an account on
-- the room's list is believed (shared/Cameras.luau), and only a place inside the room.
local Players = game:GetService("Players")
local Eye = {}
local M = 0.3
local SIZE, PUPIL, REACH = 0.5 / M, 0.22 / M, 400 / M -- the ball and its pupil, in studs; how far out is believed

local function finite(v) return v.X == v.X and v.Y == v.Y and v.Z == v.Z and v.Magnitude < REACH end

function Eye.start(shared, Cameras)
	local event = Instance.new("UnreliableRemoteEvent")
	event.Name, event.Parent = "Eye", shared
	local eyes = {} -- player → model
	local function make(player)
		local model = Instance.new("Model")
		model.Name = "Eye"
		local ball = Instance.new("Part")
		ball.Name, ball.Shape, ball.Size = "Ball", Enum.PartType.Ball, Vector3.one * SIZE
		ball.Material, ball.Color = Enum.Material.Neon, Color3.fromHex("ffeb61")
		local pupil = Instance.new("Part")
		pupil.Name, pupil.Shape, pupil.Size = "Pupil", Enum.PartType.Ball, Vector3.one * PUPIL
		pupil.Material, pupil.Color = Enum.Material.SmoothPlastic, Color3.fromHex("210c22")
		for _, part in { ball, pupil } do
			part.Anchored, part.CanCollide, part.CanQuery, part.CanTouch, part.CastShadow = true, false, false, false, false
			part.Parent = model
		end
		model.PrimaryPart = ball
		model:SetAttribute("Of", player.UserId)
		model.Parent = workspace
		eyes[player] = model
		return model
	end
	event.OnServerEvent:Connect(function(player, at, look)
		if not Cameras.is(player) then return end
		if typeof(at) ~= "Vector3" or typeof(look) ~= "Vector3" or not finite(at) or look.Magnitude < 0.5 or look ~= look then return end
		local model = eyes[player] or make(player)
		local frame = CFrame.lookAt(at, at + look.Unit)
		model.Ball.CFrame = frame
		model.Pupil.CFrame = frame * CFrame.new(0, 0, -(SIZE - PUPIL) / 2 - 0.02)
	end)
	Players.PlayerRemoving:Connect(function(player)
		if eyes[player] then eyes[player]:Destroy() end
		eyes[player] = nil
	end)
end

return Eye
