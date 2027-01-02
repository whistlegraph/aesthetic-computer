-- 🫨 rax's rumbles (rax/rumble.mjs): what the room does to a body is felt in the pad's motors. A kick is
-- { strong, weak, left, right, ms }: the heavy motor in the left handle, the light one in the right, the two
-- trigger motors, each 0 to 1, and how long it lasts.
--
--   shot     the right trigger and both handles: 85 ms, or 45 ms and lighter for a round of an SMG (rumble.mjs:49)
--   zoom     the left trigger, once as the lens is taken up (rumble.mjs:50, client.mjs:1204)
--   jump     a takeoff from the ground (rumble.mjs:51, client.mjs:11373)
--   speed    9 m/s over the ground, once, and again after slowing under 6.5 (rumble.mjs:58, client.mjs:11379)
--   hit      being hurt: 160 ms in the handles (rumble.mjs:59, client.mjs:6038)
--   death    long and heavy, in everything (rumble.mjs:60, client.mjs:5964)
--
--   frag     a body this one ended with a round: a tap in the light motor (rumble.mjs:61, client.mjs:5967)
--
-- Not here: `pad` (the obby's stones), `headshot` (two taps in the handles for one made: rumble.mjs:63), and
-- `blast` (rax's own screen never asks for it). rax gives no rumble for a landing, a dash of its own, the trampoline,
-- the safety's click or an empty gun, so neither does this. A hurt here is felt in both handles alike: rax leans it
-- to the side it came from, and nothing tells this screen who did it.
--
-- Roblox's reference says HapticService "has been superseded by HapticEffect" and "For new work, use HapticEffect
-- instead" (create.roblox.com/docs/reference/engine/classes/HapticService). A HapticEffect is one waveform with a
-- Position and Radius, and the reference does not say which motor a position reaches; rax's kicks are a strength
-- for each motor. So they are given with HapticService:SetMotor, whose VibrationMotor names Large, Small,
-- LeftTrigger and RightTrigger. A pad with no trigger motors has half of each trigger's kick in the handle on its
-- side, as rax does without 'trigger-rumble' (rumble.mjs:36). Nothing here is the DualSense's own: the reference
-- shows no call for its adaptive triggers.
local Players, Run, Haptics = game:GetService("Players"), game:GetService("RunService"), game:GetService("HapticService")
local PAD, Motor = Enum.UserInputType.Gamepad1, Enum.VibrationMotor
local Rumble = {}
local quietUntil, till, going, started = 0, 0, false, false

local function set(motor, value)
	pcall(function() Haptics:SetMotor(PAD, motor, value) end)
end
local function has(motor)
	local fine, yes = pcall(function() return Haptics:IsMotorSupported(PAD, motor) end)
	return fine and yes == true
end

-- over: felt whatever else is going, and the lesser kicks are held back for six tenths of its length (rumble.mjs:20-24).
-- → whether it was given
function Rumble.play(kick, over)
	local now = os.clock()
	if not over and now < quietUntil then return false end
	if over then quietUntil = now + kick.ms * 0.0006 end
	local strong, weak, left, right = kick.strong or 0, kick.weak or 0, kick.left or 0, kick.right or 0
	if has(Motor.LeftTrigger) and has(Motor.RightTrigger) then
		set(Motor.LeftTrigger, left)
		set(Motor.RightTrigger, right)
	else
		strong, weak = math.max(strong, left * 0.5), math.max(weak, right * 0.5)
	end
	set(Motor.Large, strong)
	set(Motor.Small, weak)
	till, going = now + kick.ms / 1000, true
	return true
end

function Rumble.shot(auto)
	return Rumble.play(if auto then { right = 0.55, strong = 0.22, weak = 0.48, ms = 45 } else { right = 1, strong = 0.38, weak = 0.85, ms = 85 })
end
function Rumble.zoom() return Rumble.play({ left = 0.5, weak = 0.32, ms = 40 }) end
function Rumble.jump() return Rumble.play({ strong = 0.55, weak = 0.18, ms = 95 }) end
function Rumble.speed() return Rumble.play({ strong = 0.22, weak = 0.5, ms = 145 }) end
-- side: -1 from the left, 1 from the right, 0 from ahead or behind.
function Rumble.hit(side)
	side = side or 0
	return Rumble.play({ strong = if side > 0 then 0.35 else 0.8, weak = if side < 0 then 0.35 else 0.8, ms = 160 }, true)
end
function Rumble.frag() return Rumble.play({ weak = 0.5, ms = 70 }) end
function Rumble.death() return Rumble.play({ strong = 1, weak = 0.7, left = 0.6, right = 0.6, ms = 650 }, true) end

-- A kick ends when its time is up.
Run.Heartbeat:Connect(function()
	if going and os.clock() >= till then
		going = false
		for _, motor in { Motor.Large, Motor.Small, Motor.LeftTrigger, Motor.RightTrigger } do set(motor, 0) end
	end
end)

-- This player's own body is watched from here on: its jumps, its pace, its hurts and its death.
function Rumble.start()
	if started then return end
	started = true
	local player, fast = Players.LocalPlayer, false
	local function watch(body)
		local human = body:WaitForChild("Humanoid", 10)
		if not human then return end
		local was = human.Health
		human.HealthChanged:Connect(function(health)
			if health < was and health > 0 then Rumble.hit(0) end
			was = health
		end)
		human.Died:Connect(function() Rumble.death() end)
		human.StateChanged:Connect(function(_, new)
			if new == Enum.HumanoidStateType.Jumping and human.Health > 0 then Rumble.jump() end
		end)
	end
	player.CharacterAdded:Connect(watch)
	if player.Character then task.spawn(watch, player.Character) end
	Run.Heartbeat:Connect(function()
		local body = player.Character
		local root, human = body and body:FindFirstChild("HumanoidRootPart"), body and body:FindFirstChildOfClass("Humanoid")
		local alive = human ~= nil and human.Health > 0
		local pace = if root then (root.AssemblyLinearVelocity * Vector3.new(1, 0, 1)).Magnitude * 0.3 else 0
		if alive and pace >= 9 and not fast then
			fast = true
			Rumble.speed()
		end
		if pace < 6.5 or not alive then fast = false end
	end)
end

return Rumble
