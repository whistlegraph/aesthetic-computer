-- rax's skateboard (rax/skateboard.mjs), its rolling part. The board is run here as numbers on the
-- bowl's own shape, and the body is put where they say: a Roblox body cannot roll up a bank.
--
--   D-pad down, or B on the keys   on the board, and off it
--   left stick ahead               the throttle: it closes on 21 m/s on the flat
--   left stick back                against the roll: a powerslide to a stop
--   left stick across              carve, sharper the slower it goes
--   jump                           an ollie
--
-- `speed` is along the surface. On the bank it is traded for height exactly (v² − 2·g·rise), the
-- slope turns a board's line downhill, and a rider pumps every transition until the board has what
-- takes it a metre and a half over the lip. Off the lip it flies, held over the bowl, and comes
-- back down the bank.
--
-- Not here: the foot pushes and their strokes, flip tricks, the crouch, bails and slams, speed
-- wobble, fakie steering, grinding the coping, and the board left behind when its rider steps off.
local Players, Run, Input = game:GetService("Players"), game:GetService("RunService"), game:GetService("UserInputService")
local METRE = 1 / 0.3
local TOP, RATE, ACCEL = 21, 3, 33 -- the throttle: m/s it closes on, how fast, m/s² at most
local ROLL, DRAG, BRAKE = 0.1, 0.06, 5
local GRAVITY, STALL, PIVOT = 28, 1.5, 1.5
local CARVE, KICKTURN, AIR_TURN = 50, math.rad(265), math.rad(175)
local PUMP, LEGS, AUTO_AIR = 0.3, 20, 1.5
local LIP, LIP_HIGH, RAIL, LIFT, MOST_AIR, OLLIE = 13.6, 4.1, 16, 2, 20, 7

return function(shared)
	local me = Players.LocalPlayer
	local Stones = require(shared:WaitForChild("Stones"))
	local ride = shared:WaitForChild("Ride")
	local controls = require(me:WaitForChild("PlayerScripts"):WaitForChild("PlayerModule")):GetControls()
	local height = function(r) return Stones.height(math.min(r, 14)) end
	local slope = function(r) return (height(r + 0.01) - height(r - 0.01)) / 0.02 end

	-- The board: where it is (metres), the way its nose points (flat), its speed along the surface,
	-- and in the air its velocity.
	local b = nil
	local function off()
		if not b then return end
		local body = me.Character
		local human, root = body and body:FindFirstChildOfClass("Humanoid"), body and body:FindFirstChild("HumanoidRootPart")
		if human and root then
			human.PlatformStand = false
			root.CFrame = CFrame.new(root.Position + Vector3.new(0, 1, 0), root.Position + Vector3.new(b.nose.X, 1, b.nose.Z))
			root.AssemblyLinearVelocity = (if b.air then b.v else b.nose * b.speed) * METRE
		end
		b = nil
		ride:FireServer(false)
	end
	local function on()
		local body = me.Character
		local human, root = body and body:FindFirstChildOfClass("Humanoid"), body and body:FindFirstChild("HumanoidRootPart")
		if not human or not root or human.Health <= 0 then return end
		local seat = human.HipHeight + root.Size.Y / 2
		local at = (root.Position - Vector3.new(0, seat, 0)) * 0.3
		local look = root.CFrame.LookVector * Vector3.new(1, 0, 1)
		if look.Magnitude < 0.1 or math.sqrt(at.X ^ 2 + at.Z ^ 2) > RAIL then return end
		local v = root.AssemblyLinearVelocity * 0.3
		b = { x = at.X, y = at.Y, z = at.Z, nose = look.Unit, speed = v:Dot(look.Unit), air = true, v = v, seat = seat + 0.1 * METRE, up = Vector3.yAxis, was = 0 }
		human.PlatformStand = true
		ride:FireServer(true)
	end
	local function toggle() if b then off() else on() end end
	local wasDown = false
	Input.InputBegan:Connect(function(input, taken)
		if input.KeyCode == Enum.KeyCode.B and not taken then toggle() end
	end)
	local jump = false
	Input.JumpRequest:Connect(function() jump = true end)
	me.CharacterAdded:Connect(function() b = nil end)

	local function turn(v, angle) -- (a flat vector turned to its right by an angle)
		local c, s = math.cos(angle), math.sin(angle)
		return Vector3.new(v.X * c - v.Z * s, 0, v.X * s + v.Z * c)
	end

	Run.Heartbeat:Connect(function(dt)
		local pads = Input:GetConnectedGamepads()
		local down = #pads > 0 and Input:IsGamepadButtonDown(pads[1], Enum.KeyCode.DPadDown)
		if down and not wasDown then toggle() end
		wasDown = down
		if not b then jump = false return end
		local body = me.Character
		local human, root = body and body:FindFirstChildOfClass("Humanoid"), body and body:FindFirstChild("HumanoidRootPart")
		if not human or not root or human.Health <= 0 then b = nil return end
		dt = math.clamp(dt, 0.001, 0.05)
		local move = controls:GetMoveVector()
		local fwd, right = -move.Z, move.X
		local r = math.sqrt(b.x * b.x + b.z * b.z)
		local out = if r > 0.001 then Vector3.new(b.x / r, 0, b.z / r) else Vector3.xAxis
		local g = slope(r)
		local tangent

		if b.air then
			b.nose = turn(b.nose, right * AIR_TURN * dt)
			b.v -= Vector3.new(0, GRAVITY * dt, 0)
			b.x, b.y, b.z = b.x + b.v.X * dt, b.y + b.v.Y * dt, b.z + b.v.Z * dt
			r = math.sqrt(b.x * b.x + b.z * b.z)
			if r > RAIL then
				b.x, b.z, r = b.x / r * RAIL, b.z / r * RAIL, RAIL
				b.v *= Vector3.new(0, 1, 0)
			end
			if b.y <= height(r) then
				-- Down: the wheels keep what is along the deck.
				out = if r > 0.001 then Vector3.new(b.x / r, 0, b.z / r) else Vector3.xAxis
				g = slope(r)
				local grade = g * b.nose:Dot(out)
				tangent = Vector3.new(b.nose.X, grade, b.nose.Z).Unit
				b.y, b.air, b.speed, b.high, b.was = height(r), false, b.v:Dot(tangent), height(r), math.atan(grade)
			end
			b.up = b.up:Lerp(Vector3.yAxis, math.min(1, dt * 4)).Unit
		else
			local grade = g * b.nose:Dot(out) -- (the rise along the nose)
			local level = 1 / math.sqrt(1 + grade * grade)
			local v = math.abs(b.speed)
			local drive = if math.abs(fwd) > 0.48 then math.sign(fwd) else 0
			local against = drive * b.speed < 0
			-- The throttle, on ground near level.
			if drive ~= 0 and not against and math.abs(grade) <= 0.18 then
				local gap = TOP * math.abs(fwd) - v
				if gap > 0 then b.speed += drive * math.min(gap, math.min(gap * RATE, ACCEL) * dt) end
			end
			b.speed -= math.sign(b.speed) * math.min(math.abs(b.speed), (ROLL + DRAG * v) * dt)
			if against then
				b.speed -= math.sign(b.speed) * math.min(math.abs(b.speed), BRAKE * dt)
			elseif v > 0.5 and r > 10.3 and r < LIP and fwd > -0.3 and v * v / 2 + GRAVITY * b.y < GRAVITY * (LIP_HIGH + AUTO_AIR) then
				-- The pump: each radian the surface turns under the wheels adds to the roll.
				b.speed += math.sign(b.speed) * math.min(PUMP * v, LEGS / v) * math.abs(math.atan(grade) - b.was)
			end
			b.was = math.atan(grade)
			-- The stick carves, and a slope turns the line downhill.
			v = math.abs(b.speed)
			b.nose = turn(b.nose, right * math.min(KICKTURN, CARVE / math.max(v, 0.1)) * dt)
			if g ~= 0 then
				local way = b.nose * (if b.speed < 0 then -1 else 1)
				local downhill = -out * math.sign(g)
				local pull = GRAVITY * math.abs(g) / math.sqrt(1 + g * g) * downhill:Dot(Vector3.new(-way.Z, 0, way.X))
				b.nose = turn(b.nose, pull / math.max(v, PIVOT) * dt)
			end
			-- Roll.
			grade = g * b.nose:Dot(out)
			level = 1 / math.sqrt(1 + grade * grade)
			local step = b.nose * (b.speed * level * dt)
			local nx, nz = b.x + step.X, b.z + step.Z
			local nr = math.sqrt(nx * nx + nz * nz)
			tangent = Vector3.new(b.nose.X, grade, b.nose.Z).Unit
			local rising = b.speed * grade * level
			if (r <= LIP and nr > LIP and rising > LIFT) or (jump and true) then
				-- Off the lip, or an ollie: into the air with what it has. Over the lip it is held to the bowl.
				b.air = true
				b.v = tangent * b.speed
				if jump then
					b.v += Vector3.new(0, OLLIE, 0)
				else
					local across = b.v - out * b.v:Dot(out) - Vector3.new(0, b.v.Y, 0)
					b.v = across - out * 0.6 + Vector3.new(0, math.min(b.v.Y, MOST_AIR), 0)
				end
			else
				if nr > RAIL then
					nx, nz, nr = nx / nr * RAIL, nz / nr * RAIL, RAIL
					b.speed = 0
				end
				local rise = height(nr) - b.y
				b.x, b.z, b.y = nx, nz, height(nr)
				if math.abs(b.speed) > STALL then
					b.speed = math.sign(b.speed) * math.sqrt(math.max(0, b.speed * b.speed - 2 * GRAVITY * rise))
				else
					b.speed -= GRAVITY * grade * level * dt
				end
			end
			local want = Vector3.new(-g * out.X, 1, -g * out.Z).Unit
			b.up = b.up:Lerp(want, math.min(1, dt * 18)).Unit
		end
		jump = false

		-- The body is put on the board.
		local ahead = b.nose - b.up * b.nose:Dot(b.up)
		if ahead.Magnitude < 0.01 then ahead = b.nose end
		ahead = ahead.Unit
		local at = Vector3.new(b.x, b.y, b.z) * METRE + b.up * b.seat
		root.CFrame = CFrame.fromMatrix(at, ahead:Cross(b.up).Unit, b.up)
		root.AssemblyLinearVelocity, root.AssemblyAngularVelocity = Vector3.zero, Vector3.zero
		human.PlatformStand = true
	end)
end
