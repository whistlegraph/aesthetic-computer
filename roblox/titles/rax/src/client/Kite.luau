-- The Pocket POVkite (rax/povkite.mjs, rax/INPUT.md): third person is a kite with a lens, flown
-- behind its body on a string from the left hip. Reeled in, the view is first person. Here the
-- other players' kites and strings are drawn. A player's own kite is its eye (Gun.luau).
local Players, Run = game:GetService("Players"), game:GetService("RunService")
local METRE = 1 / 0.3
local NEAR = 2.4 -- metres of line a kite starts with
local red = Color3.fromHex("e3344a")
local Kite = {}

-- Each sail catches a different part of the breeze, by the room's clock. → sway, lift, bank
function Kite.wind(seconds, seat)
	local a, b = seconds * 0.93 + seat * 2.4, seconds * 1.61 - seat * 1.3
	return 0.72 * math.sin(a) + 0.28 * math.sin(b + 0.6), 0.64 * math.sin(b - 0.8) + 0.36 * math.sin(0.57 * a + 0.4), 0.68 * math.cos(a - 0.4) + 0.32 * math.cos(b + 0.7)
end

-- More line gives the lens more room to wander, and zoom steadies it: none of it from 2.25, on a smooth step
-- (rax/povkite.mjs:31 kiteDrift, device.mjs:123 beat). The camera leans into a change of direction, by how far
-- aside of its body it trails (`trail`, metres to the right), and levels as it catches up.
-- → metres aside, metres up, radians of roll
function Kite.drift(seconds, seat, span, zoom, trail)
	local sway, lift, bank = Kite.wind(seconds, seat)
	local t = math.clamp((zoom - 1) / 1.25, 0, 1)
	local free = 1 - t * t * (3 - 2 * t)
	local swing = free * math.min(1.8, math.sqrt(span / NEAR))
	return 0.15 * sway * swing, 0.085 * lift * swing, (0.031 * bank + 0.016 * math.tanh(2 * (trail or 0))) * free
end

-- Where a kite flies for a body that looks along `dir` from `eye` with `span` metres of line out.
function Kite.at(eye, dir, right, span)
	local back = (-dir + Vector3.new(0, 0.22, 0)).Unit
	return eye + back * span * METRE + right * math.min(1.1, 0.26 * span) * METRE + Vector3.new(0, 0.22 * (1 - math.min(1, span / 1.2)) * METRE, 0)
end

function Kite.start()
	local me, flown = Players.LocalPlayer, {}
	local function land(player)
		local k = flown[player]
		if not k then return end
		flown[player] = nil
		k.sail:Destroy()
		if k.hip then k.hip:Destroy() end
	end
	Players.PlayerRemoving:Connect(land)
	Run.RenderStepped:Connect(function()
		for _, player in Players:GetPlayers() do
			local body = player.Character
			local head, trunk = body and body:FindFirstChild("Head"), body and body:FindFirstChild("LowerTorso")
			local span = (tonumber(player:GetAttribute("Kite")) or 0) * 0.3
			if player == me or not head or not trunk or span < 0.9 then
				land(player)
				continue
			end
			local k = flown[player]
			if not k or k.trunk ~= trunk then
				land(player)
				-- A diamond of sail with its string to the hip.
				local sail = Instance.new("Part")
				sail.Name, sail.Anchored, sail.CanCollide, sail.CanQuery, sail.CanTouch, sail.CastShadow = "Kite", true, false, false, false, false
				sail.Size, sail.Color, sail.Material = Vector3.new(0.36, 0.36, 0.02) * METRE, red, Enum.Material.Fabric
				local top, hip, line = Instance.new("Attachment"), Instance.new("Attachment"), Instance.new("Beam")
				top.Parent, hip.Parent = sail, trunk
				hip.Position = Vector3.new(-0.236, 0.05, -0.069) * METRE
				line.Attachment0, line.Attachment1, line.Width0, line.Width1, line.FaceCamera = hip, top, 0.05, 0.05, true
				line.Color, line.Segments, line.CurveSize0, line.CurveSize1 = ColorSequence.new(red), 12, -1, 1
				line.Parent, sail.Parent = sail, workspace
				k = { sail = sail, hip = hip, trunk = trunk }
				flown[player] = k
			end
			local root = body:FindFirstChild("HumanoidRootPart") or trunk
			local side, rise, roll = Kite.drift(os.clock(), player.UserId % 4, span, 1)
			local at = Kite.at(head.Position, root.CFrame.LookVector, root.CFrame.RightVector, span)
				+ root.CFrame.RightVector * side * METRE + Vector3.new(0, rise * METRE, 0)
			k.sail.CFrame = CFrame.lookAt(at, head.Position) * CFrame.Angles(0, 0, math.pi / 4 + roll)
		end
	end)
end

return Kite
