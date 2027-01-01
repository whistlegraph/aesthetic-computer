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
--   duck     the body comes down half a metre over its feet, its knees folded; in the air the feet come up: a tuck
--   flip     the whole body turns about its hip, 0.9 m over the soles, in the plane of the way it was thrown
--
-- Lengths are rax's metres. A stud is 0.3 m.
local Players, Run = game:GetService("Players"), game:GetService("RunService")
local sin, cos, exp, min, max, pi = math.sin, math.cos, math.exp, math.min, math.max, math.pi
local clamp = math.clamp
local METRE = 1 / 0.3
local THIGH, HIP = 0.37, 0.74 -- a thigh and a shin are each 0.37, and the hip stands 0.74 over the sole

local Shared = game:GetService("ReplicatedStorage"):WaitForChild("Rax")
local Tide, Stones = require(Shared:WaitForChild("Tide")), require(Shared:WaitForChild("Stones"))
-- A limb of two equal bones from its socket to a point (right, up, back of the socket): the socket's turn, and the bend.
local function reach(v, bone)
	local d = clamp(v.Magnitude, 0.05, 2 * bone - 0.004)
	local flex = pi - math.acos(clamp((2 * bone * bone - d * d) / (2 * bone * bone), -1, 1))
	local up = -v.Unit
	local back = Vector3.zAxis - up * up.Z
	back = if back.Magnitude < 0.01 then Vector3.yAxis else back.Unit
	return CFrame.fromMatrix(Vector3.zero, up:Cross(back), up), flex
end

local Gait = { rigs = setmetatable({}, { __mode = "k" }), look = { pitch = 0, raise = 0 } }

-- 🤸 A flip, as its own player's screen says it (client/Flip.luau): { dx, dz: the way it turns, flat; ticks: what a
-- turn takes; start: when it began, by the room's clock; at, t0: the tick it opened out at and how far round it
-- was, or 0; twist: -1, 0 or 1 }. → how far over it is (radians) and its twist, or nil before and after
-- (rax/trick-hud.mjs:143 flipTurn: an even turn with a hint of easing, 0.35 of a smoothstep; :159 flipTwist).
function Gait.turned(d)
	if not d or not (d.ticks and d.start and d.dx and d.dz) or d.ticks <= 0 then return nil end
	local frames = (workspace:GetServerTimeNow() - d.start) * 60
	local at, t0 = d.at or 0, d.t0 or 0
	local opened = at > 0 and d.ticks > at
	local t = if not opened then frames / d.ticks elseif frames < at then t0 * frames / at else t0 + (1 - t0) * (frames - at) / (d.ticks - at)
	if t <= 0 or t >= 1 then return nil end
	local twist = 0
	if opened and (d.twist or 0) ~= 0 then
		local u = clamp((frames - at) / (d.ticks - at), 0, 1)
		twist = 2 * pi * d.twist * u * u * (3 - 2 * u)
	end
	return 2 * pi * (t + 0.35 * (t * t * (3 - 2 * t) - t)), twist
end
-- 🛹 A board's flip, as told ("<left, right, back or fwd> <when it began>"): how the deck is turned from its rest
-- (rax/skateboard-model.mjs:157: once round its length, and for a shove-it once round its up; skateboard.mjs:77
-- TRICKS, :54 flip 0.35 s). → a turn, and how far through it is (0 to 1, or 0 when none is on)
local KICKS = { left = { 1, 0 }, right = { -1, 0 }, back = { 0, 1 }, fwd = { 1, 1 } }
function Gait.kicked(said, flip)
	local kind = KICKS.left
	if typeof(said) == "string" then
		local name, start = string.match(said, "^(%a+) (%S+)$")
		kind, flip = KICKS[name or ""] or KICKS.left, if tonumber(start) then (workspace:GetServerTimeNow() - tonumber(start)) / 0.35 else 0
	end
	flip = flip or 0
	if flip <= 0 or flip >= 1 then return CFrame.new(), 0 end
	-- (rax's roll is the other way round here, as its lean is: client/Board.luau.)
	return CFrame.Angles(0, 2 * pi * flip * kind[2], 0) * CFrame.Angles(0, 0, -2 * pi * flip * kind[1]), flip
end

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
		lean = 0, leanV = 0, tilt = 0, tiltV = 0, dip = 0, dipV = 0, air = false, vy = 0, low = 0,
		bpm = 66 + (seat % 4) * 2, beats = 1, breath = 0,
	}
end

-- A rider at rest on a level deck (rax: the hips 82° round from the roll at a stand, the shoulders 26°; the deck's top 0.189 up, the body 0.08 down in its knees).
local REST = { hip = math.rad(56), lean = 0, ankles = {
	Vector3.new(-sin(math.rad(26)) * 0.19, 0.155, cos(math.rad(26)) * 0.19),
	Vector3.new(sin(math.rad(26)) * 0.19, 0.155, -cos(math.rad(26)) * 0.19),
} }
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
	-- 🦆 Ducked (lib/pmove.mjs:22, 23: the eye from 1.7 m to 1.2, a quarter of the way each tick; rax/view.mjs:8794: the
	-- feet stay on the floor under it). Another body's duck is what the room says of it.
	local ducked = if mine then Gait.look.duck == true else body:GetAttribute("Duck") == true
	r.low += ((if ducked then 1 else 0) - r.low) * (1 - 0.75 ^ (dt * 60))
	local fold = 0.5 * r.low
	if body:GetAttribute("Riding") then
		-- 🛹 On a board, as rax draws its rider (rax/view.mjs, skateboard-model.mjs skateFoot): the
		-- shoulders 26° off the way it rolls and the hips further round, the right foot ahead; each
		-- ankle over the deck's middle line, 0.19 either side of its middle, the knees solved to them;
		-- the hands out at the sides, the one on the side of the carve higher; the head to the nose.
		-- The body's own screen says where the deck is (client/Board.luau, `Gait.look.ride`: the ankles
		-- in the body's own frame over its soles, metres). Another rider is drawn at rest on a level deck.
		local ride = (if mine then Gait.look.ride else nil) or REST
		local c, s = cos(ride.hip), sin(ride.hip)
		j.root.Transform = CFrame.Angles(0, ride.hip, 0)
		j.waist.Transform = CFrame.Angles(0, -ride.hip, 0)
		-- A limb of two equal bones from its socket to a point: the socket's turn, and the bend.
		local function reach(v, bone)
			local d = clamp(v.Magnitude, 0.05, 2 * bone - 0.004)
			local flex = pi - math.acos(clamp((2 * bone * bone - d * d) / (2 * bone * bone), -1, 1))
			local up = -v.Unit
			local back = Vector3.zAxis - up * up.Z
			back = if back.Magnitude < 0.01 then Vector3.yAxis else back.Unit
			return CFrame.fromMatrix(Vector3.zero, up:Cross(back), up), flex
		end
		for side = 1, 2 do
			local sign = if side == 2 then 1 else -1
			local a = ride.ankles[side]
			-- (Into the hips' own frame, which is turned from the shoulders'.)
			local turn, flex = reach(Vector3.new(a.X * c - a.Z * s - sign * 0.125, a.Y - HIP, a.X * s + a.Z * c), THIGH)
			if j.hip[side] then j.hip[side].Transform = turn * CFrame.Angles(flex / 2, 0, 0) end
			if j.knee[side] then j.knee[side].Transform = CFrame.Angles(-flex, 0, 0) end
			if j.ankle[side] then j.ankle[side].Transform = CFrame.Angles(flex / 2, 0, 0) * turn:Inverse() end
			local shoulder, elbow = j.shoulder[side], j.elbow[side]
			if armed and side == 2 then
				if shoulder then shoulder.Transform = CFrame.Angles(pi / 2 + (if mine then Gait.look.pitch else 0), 0, 0) end
				if elbow then elbow.Transform = CFrame.new() end
			else
				local arm, bend = reach(Vector3.new(sign * 0.34, -0.28 + 0.08 * sign * ride.lean, -0.13), 0.29)
				if shoulder then shoulder.Transform = arm * CFrame.Angles(-bend / 2, 0, 0) end
				if elbow then elbow.Transform = CFrame.Angles(bend, 0, 0) end
			end
		end
		if j.neck then j.neck.Transform = CFrame.Angles(0, -math.rad(26), 0) end
		return
	end
	j.root.Transform = CFrame.new(0, (bob - (if ground then fold else 0)) * METRE, 0) * CFrame.Angles(-r.lean, 0, -r.tilt)
	local twist = sin(r.phase) * 0.11 * r.amp
	j.waist.Transform = CFrame.Angles(0, -twist, 0)

	for side = 1, 2 do
		local swing = sin(r.phase + (if side == 2 then pi else 0)) * (if back then -1 else 1)
		-- A leg, against its arm: the foot ahead of or behind the hip, lifted as it comes through.
		local reach = if ground then -swing * 0.36 * r.amp else -0.08
		local lift = if ground then max(0, cos(r.phase + (if side == 2 then pi else 0) + pi / 2)) * r.amp * 0.17 else 0.2
		local down = HIP - lift + min(0, bob) - fold -- (the hips' dip folds the knees, and a duck)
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
	-- 🏊 In the pool (rax/gait.mjs treadOf, view.mjs:9045, 9134): near still at the surface a body treads, the
	-- hands sculling together out and in ahead of the shoulders, the feet kicking against each other under
	-- the hips, on a cycle of 3.2 s; with the eye under the water the arms go up over the head and flutter.
	-- Moving, it is the body of a jump, as it is in rax (there is no stroke there).
	do
		local _, age = Tide.now()
		local level = Tide.level(age)
		local p, head = root.Position * 0.3, body:FindFirstChild("Head")
		local far = math.sqrt(p.X * p.X + p.Z * p.Z)
		if head and not ground and far < 13.6 and level - Stones.height(far) >= Tide.SWIM then
			local height = head.Position.Y * 0.3 - level
			if height < 0 and height > -3 then
				for side = 1, 2 do
					local sign = if side == 2 then 1 else -1
					if j.shoulder[side] and not (armed and side == 2) then j.shoulder[side].Transform = CFrame.Angles(2.65 - 0.35 * sin(os.clock() / 0.23 + sign), 0, 0) end
					if j.elbow[side] and not (armed and side == 2) then j.elbow[side].Transform = CFrame.new() end
				end
			else
				local mix = min(1, (height - 0.06) / 0.28, (0.93 - height) / 0.27, (1.65 - speed) / 1.25)
				if mix > 0 then
					local weight = mix * mix * (3 - 2 * mix)
					local phase = 2 * pi * os.clock() / 3.2 + r.seat * 2.4
					local sweep, press = sin(2 * phase), cos(2 * phase)
					j.root.Transform *= CFrame.new(0, weight * (0.085 * sin(phase) + 0.012 * sweep) * METRE, 0)
					for side = 1, 2 do
						local sign = if side == 2 then 1 else -1
						local turn, flex = reach(Vector3.new(sign * 0.085, -0.51 + sign * 0.095 * press, 0.095 - sign * 0.14 * sweep), THIGH)
						if j.hip[side] then j.hip[side].Transform = j.hip[side].Transform:Lerp(turn * CFrame.Angles(flex / 2, 0, 0), weight) end
						if j.knee[side] then j.knee[side].Transform = j.knee[side].Transform:Lerp(CFrame.Angles(-flex, 0, 0), weight) end
						if j.ankle[side] then j.ankle[side].Transform = j.ankle[side].Transform:Lerp(CFrame.Angles(flex / 2, 0, 0) * turn:Inverse(), weight) end
						if not (armed and side == 2) then
							local arm, bend = reach(Vector3.new(sign * (0.14 + 0.14 * sweep), -(0.16 + 0.075 * press), -(0.39 - 0.09 * sweep)), 0.29)
							if j.shoulder[side] then j.shoulder[side].Transform = j.shoulder[side].Transform:Lerp(arm * CFrame.Angles(-bend / 2, 0, 0), weight) end
							if j.elbow[side] then j.elbow[side].Transform = j.elbow[side].Transform:Lerp(CFrame.Angles(bend, 0, 0), weight) end
						end
					end
				end
			end
		end
	end
	-- The head: six tenths of the look's pitch is the neck's, and it leans and rolls a little with the trunk.
	if j.neck then
		local nod = if mine then clamp(Gait.look.pitch * 0.6, -0.85, 0.45) else 0
		j.neck.Transform = CFrame.Angles(nod + r.lean * 0.45, 0, r.tilt * 0.4)
	end
	-- 🤸 A flip (rax/trick-hud.mjs:204 bodyRotation, :242 backflipPose): the posed body, whole, turned about its hip
	-- (0.9 m over the soles) in the plane of up and the way it was thrown, its head going that way first; opened
	-- out with a twist, turned round its own length before that. The body that stands in the room stays upright.
	local told = body:GetAttribute("Flip")
	if not mine and told ~= r.flipSaid then
		r.flipSaid, r.flip = told, nil
		if typeof(told) == "string" then
			local dx, dz, ticks, start, at, t0, twist = string.match(told, "^(%S+) (%S+) (%S+) (%S+) (%S+) (%S+) (%S+)$")
			r.flip = { dx = tonumber(dx), dz = tonumber(dz), ticks = tonumber(ticks), start = tonumber(start), at = tonumber(at), t0 = tonumber(t0), twist = tonumber(twist) }
		end
	end
	local flip = if mine then Gait.look.turn else r.flip
	local angle, twist = Gait.turned(flip)
	local way = if angle then root.CFrame:VectorToObjectSpace(Vector3.new(flip.dx, 0, flip.dz)) else nil
	local about = if way then Vector3.yAxis:Cross(way) else nil
	if about and about.Magnitude > 0.01 then
		local hip = 0.9 * METRE - (human.HipHeight + root.Size.Y / 2)
		local spin = CFrame.fromAxisAngle(about.Unit, angle) * CFrame.Angles(0, twist, 0)
		-- (The joint's own place in the root: a turn about the hip is that place turned.)
		local fine, socket = pcall(function() return if j.root:IsA("Motor6D") then j.root.C0 else j.root.Attachment0.CFrame end)
		if fine and typeof(socket) == "CFrame" then
			j.root.Transform = socket:Inverse() * CFrame.new(0, hip, 0) * spin * CFrame.new(0, -hip, 0) * socket * j.root.Transform
		end
		if mine then Gait.look.flip = root.CFrame.Rotation * spin * root.CFrame.Rotation:Inverse() end
	elseif mine then
		Gait.look.flip = nil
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
