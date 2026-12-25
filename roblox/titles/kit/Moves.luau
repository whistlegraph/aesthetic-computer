-- What a character does at the top of a bounce: turns its face up to whoever is
-- watching and says hello, another way each time. The poses are worked out here, joint
-- by joint, so there is no animation to upload, and everybody's friends wave at them.
local sin, pi = math.sin, math.pi
local function turn(x, y, z) return CFrame.Angles(math.rad(x), math.rad(y or 0), math.rad(z or 0)) end
-- An arm hangs down. +x lifts it forward; z lifts it sideways, the right one with +, the left
-- with −; y then brings it in front, clear of a big head.
local Moves = { speed = 42 }
-- Each: seconds since it began → a turn for every joint it uses.
Moves.all = {
	wave = function(t)
		local s = sin(t * 15)
		return { RightShoulder = turn(0, 32, 98), RightElbow = turn(0, 0, 42 + 38 * s), LeftShoulder = turn(0, 0, -24), Neck = turn(0, 0, -12), Root = turn(0, 0, 7 * s) }
	end,
	bigwave = function(t)
		local s = 28 * sin(t * 12)
		return { RightShoulder = turn(0, 30, 112 + s), LeftShoulder = turn(0, -30, -112 + s), Root = turn(0, 0, s / 2) }
	end,
	hooray = function(t)
		local up = 120 + 18 * sin(t * 18)
		return { RightShoulder = turn(0, 32, up), LeftShoulder = turn(0, -32, -up), RightHip = turn(0, 0, 26), LeftHip = turn(0, 0, -26), Root = turn(0, 0, 8 * sin(t * 9)) }
	end,
	star = function(t)
		local s = 8 * sin(t * 9)
		return { RightShoulder = turn(0, 0, 105 + s), LeftShoulder = turn(0, 0, -105 - s), RightHip = turn(0, 0, 38 + s), LeftHip = turn(0, 0, -38 - s) }
	end,
	clap = function(t)
		local apart = 22 + 22 * sin(t * 22)
		return { RightShoulder = turn(85, apart - 20, 0), LeftShoulder = turn(85, 20 - apart, 0), RightElbow = turn(20), LeftElbow = turn(20), Neck = turn(0, 0, 8 * sin(t * 11)) }
	end,
	kiss = function(t)
		local out = math.clamp((t - 0.35) * 5, 0, 1)
		return { RightShoulder = turn(70 + 25 * out, 0, -22 + 50 * out), RightElbow = turn(105 - 95 * out), Neck = turn(8 * (1 - out)) }
	end,
	salute = function(t) return { RightShoulder = turn(0, 35, 92), RightElbow = turn(0, 0, 128 - 50 * math.clamp((t - 0.5) * 8, 0, 1)), LeftShoulder = turn(0, 0, -6) } end,
	dance = function(t)
		local s = sin(t * 13)
		return { RightShoulder = turn(60 + 55 * s, 0, 25), LeftShoulder = turn(60 - 55 * s, 0, -25), RightElbow = turn(80), LeftElbow = turn(80), Waist = turn(0, 16 * s, 0), Neck = turn(0, 0, 10 * s) }
	end,
	swim = function(t)
		local a = 105 + 55 * sin(t * 8)
		return { RightShoulder = turn(0, 0, a), LeftShoulder = turn(0, 0, -a), RightHip = turn(22 * sin(t * 16)), LeftHip = turn(-22 * sin(t * 16)) }
	end,
	-- For a wrong answer: never mind.
	shrug = function(t)
		local s = 6 * sin(t * 7)
		return { RightShoulder = turn(25, 0, 42 + s), LeftShoulder = turn(25, 0, -42 - s), RightElbow = turn(0, 0, 70), LeftElbow = turn(0, 0, -70), Neck = turn(0, 0, 16) }
	end,
	oops = function(t) return { RightShoulder = turn(75, 0, -25), RightElbow = turn(112), Neck = turn(-14, 9 * sin(t * 9), 0) } end,
}
Moves.pools = { hello = { "wave", "hooray", "kiss", "bigwave", "dance", "salute", "star", "clap", "swim" }, oops = { "shrug", "oops" } }
-- The ones that suit feet on the ground.
Moves.pools.cheer = { "wave", "hooray", "clap", "bigwave", "salute", "dance", "kiss" }
-- Round a pool in its own order, starting anywhere: never the same one twice running.
function Moves.pick(pool, n)
	local names = Moves.pools[pool]
	return names[(n - 1) % #names + 1]
end
local function ease(w)
	w = math.clamp(w, 0, 1)
	return w * w * (3 - 2 * w)
end
-- How much of the top this is: 1 as it hangs, 0 while it still flies fast.
function Moves.hang(up)
	return ease(1.35 * (1 - math.abs(up) / Moves.speed))
end
-- How much of a greeting that was asked for, `t` seconds in: up, held, and down; and gone
-- at once if the player set off at `off`. nil when it is over.
function Moves.show(t, seconds, off)
	if t >= seconds or (off and t >= off + 0.12) then return nil end
	return ease(math.min(t / 0.2, (seconds - t) / 0.25, if off then 1 - (t - off) / 0.12 else 1))
end

local function joints(character)
	local list = {}
	for _, d in character:GetDescendants() do
		if d:IsA("Motor6D") or d:IsA("AnimationConstraint") then list[d.Name] = d end
	end
	return list
end
local function strike(s, pose, w)
	for name, to in pose do
		local joint = s.joints[name]
		if joint then joint.Transform = joint.Transform:Lerp(to, w) end
	end
end
-- Start it once. → set(player, "oops") chooses the pool for that player's next bounce, and
-- cheer(player, "cheer", seconds) asks for one on the ground, as soon as they stand still.
-- It only turns the joints: a player who sets off is never held, and it is dropped.
function Moves.new()
	local Players, RunService = game:GetService("Players"), game:GetService("RunService")
	local seen = {}
	local function choose(s, character, pool)
		s.n += 1
		if s.of ~= character or not s.joints.Root then s.of, s.joints = character, joints(character) end
		return Moves.all[Moves.pick(pool, s.n)]
	end
	Players.PlayerRemoving:Connect(function(who) seen[who] = nil end)
	-- After Roblox's own animation has been worked out, and before it is drawn.
	RunService.PreSimulation:Connect(function()
		local camera = workspace.CurrentCamera.CFrame
		for _, who in Players:GetPlayers() do
			local character = who.Character
			local root = character and character:FindFirstChild("HumanoidRootPart")
			local s = seen[who]
			if not s then s = { n = who.UserId % 9, pool = "hello" }; seen[who] = s end
			if not root or (root.Position - camera.Position).Magnitude > 250 then continue end
			local up = root.AssemblyLinearVelocity.Y
			-- A real launch, not a step off a kerb.
			if up > Moves.speed and not s.move then
				s.move, s.pool, s.at = choose(s, character, s.pool), "hello", nil
			end
			local c, now = s.cheer, os.clock()
			if c and not s.move then
				local still = root.AssemblyLinearVelocity.Magnitude < 2
				if not still then c.moved = now end
				-- A body at the top of a jump is still as well, but not for long.
				if not c.at and now - c.moved > 0.1 then c.at, c.move = now, choose(s, character, c.pool) end
				if c.at and not still then c.off = c.off or now - c.at end
				local w = if c.at then Moves.show(now - c.at, c.seconds, c.off) elseif now < c.by then 0 else nil
				if not w then s.cheer = nil end
				if w and w > 0 then
					local pose, to = c.move(now - c.at), camera.Position - root.Position
					-- The feet stay flat: the body turns, and only the head tips up to the lens.
					pose.Root = root.CFrame.Rotation:Inverse() * CFrame.lookAt(Vector3.zero, Vector3.new(to.X, 0, to.Z)) * (pose.Root or CFrame.identity)
					pose.Neck = turn(20) * (pose.Neck or CFrame.identity)
					strike(s, pose, w)
				end
				continue
			end
			local w = if s.move then Moves.hang(up) else 0
			if w <= 0 then
				if s.move and up < 0 then s.move = nil end
				continue
			end
			s.at = s.at or os.clock()
			local pose = s.move(os.clock() - s.at)
			-- The face to the lens, and the head toward the top of the screen.
			local facing = CFrame.lookAt(Vector3.zero, camera.Position - root.Position, camera.UpVector)
			pose.Root = root.CFrame.Rotation:Inverse() * facing * (pose.Root or CFrame.identity)
			strike(s, pose, w)
		end
	end)
	return function(who, pool) if seen[who] then seen[who].pool = pool end end, function(who, pool, seconds)
		if seen[who] then seen[who].cheer = { pool = pool, seconds = seconds, moved = os.clock(), by = os.clock() + 2 } end
	end
end
return Moves
