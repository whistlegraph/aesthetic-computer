-- 🤖 The body walks itself when nobody is at its controls (2027-01-01, @jeffrey: "automate our control of
-- the character"). It is for the room's own camera account, which stands in the bowl with no hands on it.
--
-- Off until the desk says "+auto" (server: the room's `Auto` attribute), and "-auto" ends it. While it is
-- on, a body whose player has touched nothing since coming in walks after IDLE seconds, and one whose
-- player has played and then put the controls down walks only after LEFT seconds. It walks a ring round the bowl's middle, out
-- at the walkway when it can get there, hops now and then, and turns back when it stops getting anywhere.
-- Any key, button, stick, click or touch gives the body straight back.
local Auto = {}

Auto.IDLE, Auto.LEFT, Auto.RING, Auto.NEAR, Auto.HOP, Auto.STUCK = 12, 120, 15.2 / 0.3, 8, { 5, 11 }, 2.5

-- Which way to walk from (x, z) going `turn` (1 or -1) round the middle. → a flat unit way.
-- Inside NEAR studs of the middle it heads out; near the ring it holds the ring; between, it circles where it is.
function Auto.way(x, z, turn)
	local r = math.sqrt(x * x + z * z)
	if r < 0.01 then return 1, 0 end
	local ox, oz = x / r, z / r -- outward
	local tx, tz = -oz * turn, ox * turn -- round
	local pull = if r < Auto.NEAR then 1 elseif math.abs(r - Auto.RING) < 6 then math.clamp((Auto.RING - r) / 6, -1, 1) * 0.6 else 0
	local wx, wz = tx + ox * pull, tz + oz * pull
	local len = math.sqrt(wx * wx + wz * wz)
	return wx / len, wz / len
end

function Auto.start(shared)
	local Players, Run, Input = game:GetService("Players"), game:GetService("RunService"), game:GetService("UserInputService")
	local player = Players.LocalPlayer
	local last, turn, hop, from, since = os.clock(), 1, os.clock() + 6, nil, os.clock()
	local ever = false
	local function touched() last, ever = os.clock(), true end
	Input.InputBegan:Connect(touched)
	Input.InputChanged:Connect(function(input)
		local kind = input.UserInputType
		if kind == Enum.UserInputType.MouseMovement or kind == Enum.UserInputType.MouseWheel or kind == Enum.UserInputType.Touch then return touched() end
		-- (a stick at rest still reports: only a push past the dead circle counts)
		if kind.Name:sub(1, 7) == "Gamepad" and input.Position.Magnitude > 0.25 then touched() end
	end)
	-- After the controls have told the body its way for this frame, so this is the way it keeps.
	Run:BindToRenderStep("RaxAuto", Enum.RenderPriority.Character.Value + 1, function()
		local now = os.clock()
		if player:GetAttribute("Camera") then return end -- (🎥 the room's camera has no body to walk: client/Drone.luau)
		local on = shared:GetAttribute("Auto") == true and now - last >= (if ever then Auto.LEFT else Auto.IDLE)
		player:SetAttribute("Auto", on or nil)
		if not on then from = nil return end
		local body = player.Character
		local human, root = body and body:FindFirstChildOfClass("Humanoid"), body and body:FindFirstChild("HumanoidRootPart")
		if not human or not root or human.Health <= 0 or body:GetAttribute("Riding") then return end
		local at = root.Position
		if not from or now - since >= Auto.STUCK then
			if from and (Vector3.new(at.X, 0, at.Z) - from).Magnitude < 2 then turn, human.Jump = -turn, true end
			from, since = Vector3.new(at.X, 0, at.Z), now
		end
		if now >= hop then human.Jump, hop = true, now + Auto.HOP[1] + math.random() * (Auto.HOP[2] - Auto.HOP[1]) end
		local x, z = Auto.way(at.X, at.Z, turn)
		human:Move(Vector3.new(x, 0, z))
	end)
end

return Auto
