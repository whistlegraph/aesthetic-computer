-- rax's body in motion (rax/gait.mjs, reduced as rax's own portrait body is: view.mjs 4465).
-- Roblox's own animations are put away, and every body here is posed each frame from how it
-- moves, as rax poses one:
--
--   stride   two steps to a heartbeat (one at a shuffle), so a faster pulse is a quicker step
--   legs     each foot swings 0.36 m ahead of and behind its hip and lifts 0.17 m, by a two-bone reach
--   arms     hang 0.3 rad ahead and swing 0.6 rad against the legs
--   trunk    leans into speed and gathering speed, rolls into a strafe and a turn, twists with the stride
--   bob      highest over the planted foot at a walk, between footfalls at a run, and with the breath
--   landing  the hips dip by how hard the fall was, on a spring
--
-- Lengths are rax's metres. A stud is 0.3 m.
local Players, Run = game:GetService("Players"), game:GetService("RunService")
local sin, cos, exp, min, max, pi = math.sin, math.cos, math.exp, math.min, math.max, math.pi
local clamp = math.clamp
local METRE = 1 / 0.3
local THIGH, HIP = 0.37, 0.74 -- a thigh and a shin are each 0.37, and the hip stands 0.74 over the sole

local Gait = { rigs = setmetatable({}, { __mode = "k" }), look = { pitch = 0, raise = 0 } }

local function spring(at, v, to, pull, hold, dt)
	v += ((to - at) * pull - v * hold) * dt
	return at + v * dt, v
end

local function joints(body)
	local function motor(part, name)
		local p = body:FindFirstChild(part)
		-- (A body's joints are Motor6Ds, or on a newer avatar AnimationConstraints. Both are posed by Transform.)
		for _, m in if p then p:GetChildren() else {} do
			if m.Name == name and (m:IsA("Motor6D") or m:IsA("AnimationConstraint")) then return m end
		end
		return nil
	end
	local j = {
		root = motor("LowerTorso", "Root"), waist = motor("UpperTorso", "Waist"), neck = motor("Head", "Neck"),
		shoulder = { motor("LeftUpperArm", "LeftShoulder"), motor("RightUpperArm", "RightShoulder") },
		elbow = { motor("LeftLowerArm", "LeftElbow"), motor("RightLowerArm", "RightElbow") },
		hip = { motor("LeftUpperLeg", "LeftHip"), motor("RightUpperLeg", "RightHip") },
		knee = { motor("LeftLowerLeg", "LeftKnee"), motor("RightLowerLeg", "RightKnee") },
		ankle = { motor("LeftFoot", "LeftAnkle"), motor("RightFoot", "RightAnkle") },
	}
	return if j.root and j.waist and j.hip[1] and j.hip[2] then j else nil
end

-- Roblox's own animation of a body stops. (Its holder's client does this, and so no other sees it either.)
local function still(body)
	local animate = body:FindFirstChild("Animate")
	if animate and animate:IsA("LocalScript") then animate.Disabled = true end
	local human = body:FindFirstChildOfClass("Humanoid")
	local animator = human and human:FindFirstChildOfClass("Animator")
	for _, track in if animator then animator:GetPlayingAnimationTracks() else {} do track:Stop(0) end
end

local function newRig(body, seat)
	return {
		joints = joints(body), seat = seat, phase = 0, amp = 0, vf = 0, vs = 0, yaw = nil,
		lean = 0, leanV = 0, tilt = 0, tiltV = 0, dip = 0, dipV = 0, air = false, vy = 0,
		bpm = 66 + (seat % 4) * 2, beats = 1, breath = 0,
	}
end

local function step(body, r, dt, mine)
	local root, human = body:FindFirstChild("HumanoidRootPart"), body:FindFirstChildOfClass("Humanoid")
	local j = r.joints
	if not root or not human or not j or human.Health <= 0 then return end
	local v = root.AssemblyLinearVelocity * 0.3
	local ahead, right = root.CFrame.LookVector, root.CFrame.RightVector
	local vf, vs = v:Dot(ahead), v:Dot(right)
	local k = min(1, dt * 12)
	local accF, accS = (vf - r.vf) * k / dt, (vs - r.vs) * k / dt
	r.vf += (vf - r.vf) * k
	r.vs += (vs - r.vs) * k
	local speed = math.sqrt(r.vf * r.vf + r.vs * r.vs)
	local ground = human.FloorMaterial ~= Enum.Material.Air
	r.amp += ((if body:GetAttribute("Riding") then 0 elseif ground then min(1, speed / 5.5) else 0.35) - r.amp) * min(1, dt * 10) -- (on a board the legs are still)
	local _, yaw = root.CFrame:ToOrientation()
	local turned = if r.yaw then ((yaw - r.yaw + pi) % (2 * pi) - pi) / dt else 0
	r.yaw = yaw

	-- The pulse sets the cadence (stepVitals), and the breath rides on it.
	local armed = body:FindFirstChildOfClass("Tool") ~= nil
	local rest = 66 + (r.seat % 4) * 2
	local target = rest + (if armed then 12 else 0) + 38 * min(1, speed / 7)
	r.bpm += (target - r.bpm) * (1 - exp(-dt / (if target > r.bpm then 1.15 else 5.5)))
	r.breath = (r.breath + dt * (13 + (r.bpm - rest) * 0.29) / 60) % 1
	if speed < (if r.beats == 1 then 1.55 else 1.1) then r.beats = 1 else r.beats = 2 end
	local stride = max(0.5, 120 * speed / (r.bpm * r.beats)) -- metres, two steps
	local stance = min(stride * 0.575, min(0.74, 1.15 * (0.42 + 0.18 * speed)))
	local duty = stance / stride
	if ground and speed > 0.12 then r.phase = (r.phase + speed * dt / stride * 2 * pi) % (2 * pi) end
	local back = r.vf < -0.4

	-- The trunk: lean, roll, and the dip of a landing, each on its spring.
	r.lean, r.leanV = spring(r.lean, r.leanV, clamp(r.vf * 0.024 + accF * 0.011, -0.30, 0.42), 70, 9, dt)
	r.tilt, r.tiltV = spring(r.tilt, r.tiltV, clamp(r.vs * 0.016 + accS * 0.005 + turned * 0.03 * min(1, speed / 4), -0.20, 0.20), 70, 9, dt)
	if ground and r.air then r.dipV -= min(2.4, math.abs(r.vy) * 0.13) end
	r.air, r.vy = not ground, v.Y
	r.dip, r.dipV = spring(r.dip, r.dipV, 0, 110, 12, dt)
	local run = clamp((0.5 - duty) / 0.15, 0, 1)
	local bob = r.dip + (if ground then (math.abs(cos(r.phase)) * 0.055 * (1 - run) - cos(2 * r.phase) * 0.03 * run) * r.amp else 0)
		+ sin(2 * pi * r.breath) * 0.012 * (1 - 0.7 * r.amp)
	bob = clamp(bob, -0.24, 0.1)
	j.root.Transform = CFrame.new(0, bob * METRE, 0) * CFrame.Angles(-r.lean, 0, -r.tilt)
	local twist = sin(r.phase) * 0.11 * r.amp
	j.waist.Transform = CFrame.Angles(0, -twist, 0)

	for side = 1, 2 do
		local swing = sin(r.phase + (if side == 2 then pi else 0)) * (if back then -1 else 1)
		-- A leg, against its arm: the foot ahead of or behind the hip, lifted as it comes through.
		local reach = if ground then -swing * 0.36 * r.amp else -0.08
		local lift = if ground then max(0, cos(r.phase + (if side == 2 then pi else 0) + pi / 2)) * r.amp * 0.17 else 0.2
		local down = HIP - lift + min(0, bob) -- (the hips' dip folds the knees)
		local d = clamp(math.sqrt(reach * reach + down * down), 0.05, 2 * THIGH - 0.004)
		local flex = pi - math.acos(clamp((2 * THIGH * THIGH - d * d) / (2 * THIGH * THIGH), -1, 1))
		local thigh = math.atan2(reach, down) + flex / 2
		if j.hip[side] then j.hip[side].Transform = CFrame.Angles(thigh + r.lean, 0, r.tilt) end
		if j.knee[side] then j.knee[side].Transform = CFrame.Angles(-flex, 0, 0) end
		if j.ankle[side] then j.ankle[side].Transform = CFrame.Angles(flex / 2 - math.atan2(reach, down) - min(0.9, lift * 3.2), 0, 0) end

		-- An arm. With a gun in the right hand it is held out, and the hand that holds the gun up comes across.
		local pitch = -0.3 + swing * r.amp * 0.6 - r.lean * 0.6 + sin(os.clock() / 1.1 + side) * 0.04 * (1 - r.amp)
		local raise = if mine then Gait.look.raise else 0
		local shoulder, elbow = j.shoulder[side], j.elbow[side]
		if armed and side == 2 then
			if shoulder then shoulder.Transform = CFrame.Angles(pi / 2 + (if mine then Gait.look.pitch else 0), 0, 0) end -- (the arm points where the eye looks)
			if elbow then elbow.Transform = CFrame.new() end
		else
			local across = if armed then min(1, raise / 0.75) else 0
			if shoulder then shoulder.Transform = CFrame.Angles(-pitch, 0, 0):Lerp(CFrame.Angles(1.25, 0, 0) * CFrame.Angles(0, -0.75, 0), across) end
			if elbow then elbow.Transform = CFrame.Angles(0.83 + 0.5 * across, 0, 0) end
		end
	end
	-- The head: six tenths of the look's pitch is the neck's, and it leans and rolls a little with the trunk.
	if j.neck then
		local nod = if mine then clamp(Gait.look.pitch * 0.6, -0.85, 0.45) else 0
		j.neck.Transform = CFrame.Angles(nod + r.lean * 0.45, 0, r.tilt * 0.4)
	end
end

function Gait.start()
	local seat = 0
	Run.Stepped:Connect(function(_, dt)
		dt = clamp(dt, 0.001, 0.05)
		for _, player in Players:GetPlayers() do
			local body = player.Character
			if body then
				local r = Gait.rigs[body]
				if not r then
					seat += 1
					r = newRig(body, player.UserId % 4)
					Gait.rigs[body] = r
				end
				if not r.joints then r.joints = joints(body) end
				local mine = player == Players.LocalPlayer
				if mine then
					still(body)
					Gait.own = r
				end
				local ok, why = pcall(step, body, r, dt, mine)
				-- What became of it, said once to the room for whoever is at the desk.
				if mine and not Gait.said and os.clock() - (Gait.since or os.clock()) > 4 then
					Gait.said = true
					local human = body:FindFirstChildOfClass("Humanoid")
					local shared = game.ReplicatedStorage:FindFirstChild("Rax")
					local tell = shared and shared:FindFirstChild("Tell")
					if tell then
						tell:FireServer(string.format("rig %s joints %s step %s amp %.2f phase %.2f animate %s %s", if human then human.RigType.Name else "none",
							(if r.joints then r.joints.root.ClassName else "none"), tostring(ok), r.amp, r.phase, tostring(body:FindFirstChild("Animate") ~= nil), if ok then "" else tostring(why)))
					end
				end
				if mine then Gait.since = Gait.since or os.clock() end
			end
		end
	end)
end

return Gait
