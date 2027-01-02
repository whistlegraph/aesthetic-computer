-- rax's skateboard (rax/skateboard.mjs), its rolling part. The board is run here as numbers on the
-- bowl's own shape, and the body is put where they say: a Roblox body cannot roll up a bank.
--
--   walk on to a board             on it (it lies in the room: server/Things.luau)
--   X with empty hands             off it, and it lies where you were
--   Y tapped, D-pad left, or B     a step off it (INPUT.md:97, 403, 635)
--   L3, Space, or Jump on glass    a jump off it, with what it was going at (INPUT.md:96; rax/bike.mjs:39)
--   left stick ahead               the throttle: it closes on 21 m/s on the flat
--   left stick back                against the roll: a powerslide to a stop
--   left stick across              carve, sharper the slower it goes
--   A or R3, S twice, or Ollie     an ollie (INPUT.md:95; skateboard.mjs:86 the pair of taps in a quarter second)
--   B, Shift or Duck held          a crouch: 0.4 s of it is 1.6 m/s more to the ollie (INPUT.md:111; skateboard.mjs:55, 175, 395)
--   the stick flicked out, in air  a trick: out past 0.8 from under 0.3. Left a kickflip, right a heelflip, back a
--                                  360 shove-it, ahead a 360 flip. C is a kickflip. It takes 0.35 s, the deck turned
--                                  over under feet that are lifted 0.16 m off it, and the same again adds to it
--                                  (INPUT.md:1003; skateboard.mjs:76, 242; skateboard-model.mjs:157; view.mjs:3926)
--   a landing                      with the deck 0.8 round or more it counts and is named ("kickflip",
--                                  "2x heelflip": client/Flip.luau shows it). Caught short of that it is a bail:
--                                  0.3 of the speed kept, and no push for 0.6 s (skateboard.mjs:407, 383)
--
-- `speed` is along the surface. On the bank it is traded for height exactly (v² − 2·g·rise), the
-- slope turns a board's line downhill, and a rider pumps every transition until the board has what
-- takes it a metre and a half over the lip. Off the lip it flies, held over the bowl, and comes
-- back down the bank.
--
-- The deck's lie, the rider's stance and the push are rax's (skateboard-model.mjs, view.mjs), and
-- so are its sounds (skate-sfx.mjs).
--
-- Not here: kicks that add speed, the crouch drawn on the body, the bail of a landing across the wheels or
-- too hard and its harm (skateboard.mjs:41, 43; landing.mjs), slams, speed wobble, fakie steering, grinding
-- the coping, jump pressed in the air to leave the bowl's hold, the chase camera, the mph readout, and the
-- board rolling on when its rider leaves it. Another player's board is seen held to its rider's body, not to
-- the ground: its flip is turned there (client/Flip.luau).
-- (sound: rax skate-sfx.mjs:169 the flip's chirp, a 210 Hz triangle, not played here)
-- (sound: rax skate-sfx.mjs:170 the bail's scrape, not played here)
local Players, Run, Input = game:GetService("Players"), game:GetService("RunService"), game:GetService("UserInputService")
local METRE = 1 / 0.3
local TOP, RATE, ACCEL = 21, 3, 33 -- the throttle: m/s it closes on, how fast, m/s² at most
local ROLL, DRAG, BRAKE = 0.1, 0.06, 5
local GRAVITY, STALL, PIVOT = 28, 1.5, 1.5
local CARVE, KICKTURN, AIR_TURN = 50, math.rad(265), math.rad(175)
local PUMP, LEGS, AUTO_AIR = 0.3, 20, 1.5
local LIP, LIP_HIGH, RAIL, LIFT, MOST_AIR, OLLIE = 13.6, 4.1, 16, 2, 20, 7
local POP, WIND, FLIP, FLICK, CLEAN, BAIL = 1.6, 0.4, 0.35, 0.8, 0.8, 0.6 -- (skateboard.mjs:54-62 SKATE)
local TRICKS = { left = "kickflip", right = "heelflip", back = "360 shove-it", fwd = "360 flip" } -- (skateboard.mjs:77)
-- Each wheel's band and bearing, as a share of the pitch: front left, front right, back left, back right. And how loud rax's gains are here.
local WHEELS, LOUD = { { 1, 1 }, { 1.13, 1.045 }, { 0.9, 0.96 }, { 1.21, 1.09 } }, 8

return function(shared)
	local me = Players.LocalPlayer
	local Stones = require(shared:WaitForChild("Stones"))
	local Gait = require(script.Parent:WaitForChild("Gait"))
	local Io, Flip, Feel = require(script.Parent:WaitForChild("Io")), require(script.Parent:WaitForChild("Flip")), require(shared:WaitForChild("Feel"))
	local heard = require(shared:WaitForChild("Baked")).sounds or {}
	local rolling = nil
	local function sound(name, loud, loop)
		local body = me.Character
		local root = body and body:FindFirstChild("HumanoidRootPart")
		if not root or not heard[name] then return nil end
		-- (Through rax's mixer, client/Audio.luau. A board is in the room's air, full to 1.5 m, rolloff 1.3, to 50 m: skate-sfx.mjs:54, 61.)
		local Audio = require(script.Parent:WaitForChild("Audio"))
		local how = { at = root, volume = loud, ref = 1.5, rolloff = 1.3, far = 50, lane = "environment", life = 1 }
		return if loop then Audio.loop(name, how) else Audio.play(name, how)
	end
	local ride = shared:WaitForChild("Ride")
	local said = {}
	local function say(text) -- (a note for the desk: what the board did, in the order it did it)
		table.insert(said, text)
		if #said > 12 then table.remove(said, 1) end
		shared:WaitForChild("Tell"):FireServer("board " .. table.concat(said, " > "))
	end
	local controls = require(me:WaitForChild("PlayerScripts"):WaitForChild("PlayerModule")):GetControls()
	local height = function(r) return Stones.height(math.min(r, 14)) end
	local slope = function(r) return (height(r + 0.01) - height(r - 0.01)) / 0.02 end

	-- The board: where it is (metres), the way its nose points (flat), its speed along the surface,
	-- and in the air its velocity.
	local b = nil
	local letAt, pinned = -10, nil -- (⏩ when the last board was let go or asked for; where the body was last put)
	local function off(jumping)
		if not b then return end
		letAt, pinned = os.clock(), nil
		local body = me.Character
		local human, root = body and body:FindFirstChildOfClass("Humanoid"), body and body:FindFirstChild("HumanoidRootPart")
		if human and root then
			human.PlatformStand = false
			root.CFrame = CFrame.new(root.Position + Vector3.new(0, 1, 0), root.Position + Vector3.new(b.nose.X, 1, b.nose.Z))
			root.AssemblyLinearVelocity = (if b.air then b.v else b.nose * b.speed) * METRE
			-- (A jump off: the step off and a fresh jump together, from a board on the ground. rax/bike.mjs:39)
			if jumping and not b.air then
				human:ChangeState(Enum.HumanoidStateType.Freefall)
				root.AssemblyLinearVelocity = Vector3.new(root.AssemblyLinearVelocity.X, Feel.JUMP, root.AssemblyLinearVelocity.Z)
			end
		end
		if b.flip and Flip.tell then Flip.tell("Kick", nil) end
		if body then body:SetAttribute("Riding", nil) end -- (⏩ on this screen at once: the room's own word of it follows)
		b = nil
		Gait.look.ride = nil
		if rolling then
			for _, s in rolling.all do s.stop() end
		end
		rolling = nil
		ride:FireServer(false)
		say("off")
	end
	local function on()
		local body = me.Character
		local human, root = body and body:FindFirstChildOfClass("Humanoid"), body and body:FindFirstChild("HumanoidRootPart")
		if not human or not root or human.Health <= 0 then
			say("no body")
			ride:FireServer(false)
			return
		end
		local seat = human.HipHeight + root.Size.Y / 2
		local at = (root.Position - Vector3.new(0, seat, 0)) * 0.3
		local look = root.CFrame.LookVector * Vector3.new(1, 0, 1)
		if look.Magnitude < 0.1 or math.sqrt(at.X ^ 2 + at.Z ^ 2) > RAIL then
			say("not on the bowl")
			ride:FireServer(false)
			return
		end
		local v = root.AssemblyLinearVelocity * 0.3
		b = { x = at.X, y = at.Y, z = at.Z, nose = look.Unit, speed = v:Dot(look.Unit), air = true, v = v, seat = seat, up = Vector3.yAxis, was = 0 }
		human.PlatformStand = true
		pinned = nil
		-- (⏩ Riding, on this screen at once: every module here reads it off the body, and the room's own word of it
		-- comes a round trip later. client/Gun.luau leaves a rider's body and walk to the board by it.)
		body:SetAttribute("Riding", true)
		-- Its voices (rax/skate-sfx.mjs): a band of grain and a bearing for each wheel, the deck, and the park's wheel loop.
		rolling = { wheels = {}, all = {} }
		for k = 1, 4 do
			local band, ring = sound("wheel", 0, true), sound("bearing", 0, true)
			if band then band.player.TimePosition = (k - 1) * 0.53 % 2 end
			rolling.wheels[k] = { band = band, ring = ring }
			table.insert(rolling.all, band)
			table.insert(rolling.all, ring)
		end
		rolling.deck, rolling.park = sound("deck", 0, true), sound("park", 0, true)
		table.insert(rolling.all, rolling.deck)
		table.insert(rolling.all, rolling.park)
		ride:FireServer(true)
		say("on")
	end
	-- 🛹 The board is a thing in the room (server/Things.luau): walked on to, it is ridden, and X with
	-- empty hands steps off it. The room says which.
	ride.OnClientEvent:Connect(function(mount)
		if mount and not b then on() elseif not mount and b then off() end
	end)
	-- ⏩ Stepped on to, a board is ridden at once, and the room is asked for it (server/Things.luau claim): the
	-- room's own look for feet on a board is by where it sees the body, which is a little behind. The rule is the
	-- room's (Things:step, shared/Ahead.luau board): feet on the ground, going, within 0.55 m of a board that has
	-- lain a second, and a second after the last was let go. A board the room does not give is stepped off again,
	-- by the room's word. (rax's page mounts ahead of its server the same way: rax/client.mjs:11307 nearbyBike.)
	local Ahead = require(shared:WaitForChild("Ahead"))
	local lying = {}
	local function lies(item, since)
		if item.Name == "Skateboard" and item:IsA("Model") then lying[item] = since end
	end
	workspace.ChildAdded:Connect(function(item) lies(item, os.clock()) end)
	workspace.ChildRemoved:Connect(function(item) lying[item] = nil end)
	for _, item in workspace:GetChildren() do lies(item, -10) end
	local function stepOn()
		local body, now = me.Character, os.clock()
		local human, root = body and body:FindFirstChildOfClass("Humanoid"), body and body:FindFirstChild("HumanoidRootPart")
		if not human or not root or human.Health <= 0 or me:GetAttribute("Shop") or now - letAt < 1.25 then return end
		if human.FloorMaterial == Enum.Material.Air or (root.AssemblyLinearVelocity * Vector3.new(1, 0, 1)).Magnitude <= 1 then return end
		local feet = root.Position - Vector3.new(0, human.HipHeight + root.Size.Y / 2, 0)
		for item, since in lying do
			local deck = item.PrimaryPart
			if deck and now - since > 1 then
				local at = deck.Position - Vector3.new(0, 0.175 * METRE, 0) -- (its middle is 0.175 m over its place)
				if Ahead.board(feet.X, feet.Y, feet.Z, at.X, at.Y, at.Z) then
					letAt = now -- (and not again at once, should the room say no)
					return on()
				end
			end
		end
	end
	local jump, leap, backAt = false, false, -1
	-- (Jump on the glass is Roblox's own button: on a board it is the jump off. INPUT.md:692)
	Input.JumpRequest:Connect(function() if Input.PreferredInput == Enum.PreferredInput.Touch then leap = true end end)
	me.CharacterAdded:Connect(function() b, pinned = nil, nil end)

	local function turn(v, angle) -- (a flat vector turned to its right by an angle)
		local c, s = math.cos(angle), math.sin(angle)
		return Vector3.new(v.X * c - v.Z * s, 0, v.X * s + v.Z * c)
	end

	say("ready")
	local broke = false
	-- ⏩ The board is stepped before the frame is drawn, and not after it (Heartbeat): what the stick and the
	-- buttons say in a frame is seen in that frame, and the eye (client/Gun.luau, after this) is over where the
	-- body now is. After the frame's physics the body is put there again, still, so the room and the others get
	-- it as they did.
	Run.Heartbeat:Connect(function()
		local body = me.Character
		local root = body and body:FindFirstChild("HumanoidRootPart")
		if b and pinned and root then
			root.CFrame = pinned
			root.AssemblyLinearVelocity, root.AssemblyAngularVelocity = Vector3.zero, Vector3.zero
		end
	end)
	Run:BindToRenderStep("RaxBoard", Enum.RenderPriority.Input.Value + 1, function(dt)
		local fine, err = pcall(function()
		-- The board's own controls (client/Io.luau). Both sticks in is the debug layer, and neither acts alone.
		local chord = Io.pad("ButtonL3") and Io.pad("ButtonR3")
		if Io.pressed.ollie and not chord then jump = true end
		if Io.pressed.back then
			if os.clock() - backAt <= 0.25 then jump, backAt = true, -1 else backAt = os.clock() end
		end
		if Io.pressed.leap and not chord then leap = true end
		local step = Io.pressed.off or Io.take("off")
		if not b then
			jump, leap = false, false
			return stepOn()
		end
		if leap or step then
			off(leap)
			jump, leap = false, false
			return
		end
		local body = me.Character
		local human, root = body and body:FindFirstChildOfClass("Humanoid"), body and body:FindFirstChild("HumanoidRootPart")
		if not human or not root or human.Health <= 0 then b, pinned = nil, nil return end
		dt = math.clamp(dt, 0.001, 0.05)
		local move = controls:GetMoveVector()
		local fwd, right = -move.Z, move.X
		local r = math.sqrt(b.x * b.x + b.z * b.z)
		local out = if r > 0.001 then Vector3.new(b.x / r, 0, b.z / r) else Vector3.xAxis
		local g = slope(r)
		local tangent
		-- 🦆 The crouch winds while duck is held on the ground, and is kept through the air (skateboard.mjs:175).
		-- (On a board C is the kickflip and not a duck: INPUT.md:111, 1003.)
		b.crouch = if not Io.down.duck or Io.down.kick then 0 elseif b.air then b.crouch or 0 else math.min(WIND, (b.crouch or 0) + dt)
		-- 🔁 A trick: the stick flicked out from the middle in the air, or C (skateboard.mjs:242).
		local reach, wasOut = math.sqrt(fwd * fwd + right * right), b.out
		b.out = if reach >= FLICK then true elseif reach < 0.3 then false else wasOut
		b.bail = math.max(0, (b.bail or 0) - dt)
		local flick = if b.air and b.out and not wasOut then (if math.abs(right) >= math.abs(fwd) then (if right < 0 then "left" else "right") else (if fwd < 0 then "back" else "fwd"))
			elseif b.air and Io.pressed.kick then "left" else nil
		if flick and b.bail == 0 and (not b.flip or b.flip >= 1) then
			b.flips = if b.flip and flick == b.trick then (b.flips or 0) + 1 else 0
			b.flip, b.trick = 0.001, flick
			if Flip.tell then Flip.tell("Kick", flick .. " " .. string.format("%.3f", workspace:GetServerTimeNow())) end
		end
		local turning = b.flip ~= nil and b.flip < 1
		if turning then b.flip = math.min(1, b.flip + dt / FLIP) end

		if b.air then
			if not turning then b.nose = turn(b.nose, right * AIR_TURN * dt) end -- (in a trick the deck turns under the feet, and nothing steers: skateboard.mjs:214)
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
				sound("clack", 0.8)
				-- 🛬 A trick at touchdown (skateboard.mjs:428 skateLand): all but round it is landed and named, with how
				-- many of it were linked. Caught short it is a bail.
				if b.flip then
					if b.flip >= CLEAN then
						local done, name = (b.flips or 0) + 1, TRICKS[b.trick] or TRICKS.left
						if b.bail == 0 then Flip.award(if done > 1 then done .. "x " .. name else name) end
					elseif b.bail == 0 then
						b.speed *= 0.3
						b.bail = BAIL
					end
					b.flip, b.flips, b.trick = nil, nil, nil
					if Flip.tell then Flip.tell("Kick", nil) end
				end
			end
			b.up = b.up:Lerp(Vector3.yAxis, math.min(1, dt * 4)).Unit
		else
			local grade = g * b.nose:Dot(out) -- (the rise along the nose)
			local level = 1 / math.sqrt(1 + grade * grade)
			local v = math.abs(b.speed)
			local drive = if math.abs(fwd) > 0.48 then math.sign(fwd) else 0
			local against = drive * b.speed < 0
			-- The throttle, on ground near level.
			if drive ~= 0 and not against and math.abs(grade) <= 0.18 and b.bail == 0 then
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
				sound("pop", 0.8)
				if jump then
					b.v += Vector3.new(0, OLLIE + POP * math.min(1, (b.crouch or 0) / WIND), 0)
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

		-- Its wheels are heard (rax/skate-sfx.mjs skateRoll): each wheel's band rises with how fast it turns,
		-- the outside wheels of a carve turn faster and carry more, and nothing sounds in the air.
		b.lean = (b.lean or 0) + (right - (b.lean or 0)) * math.min(1, dt * 8)
		if rolling then
			local v, contact = math.abs(b.speed), if b.air then 0 else 1
			local ease = math.min(1, dt * (if b.air then 60 else 18))
			local function set(s, speed, loud)
				if not s then return end
				s.speed(math.clamp(speed, 0.05, 12))
				s.volume(s.level + (loud * LOUD - s.level) * ease)
			end
			for k, w in rolling.wheels do
				local side = if k % 2 == 0 then 1 else -1
				local spin, load = v * (1 + side * b.lean * 0.18), 1 + side * b.lean * 0.35
				local tone, sing = WHEELS[k][1], WHEELS[k][2]
				set(w.band, (160 + 75 * math.min(spin, 30)) * tone / 300, contact * math.min(1, spin / 5) ^ 0.8 * 0.07 * math.max(0, load))
				set(w.ring, math.min(2400, 55 + spin / (2 * math.pi * 0.07) * 7 * sing) / 220, math.min(1, spin / 12) * 0.006)
			end
			set(rolling.deck, (105 + 3 * math.min(v, 30)) / 115, contact * math.min(1, v / 8) * 0.06 * (1 + math.abs(b.lean) * 0.5))
			local amount = math.min(1, v / 32)
			set(rolling.park, 0.55 + 1.35 * (0.03 + 0.17 * amount), contact * (0.006 + math.sqrt(amount) * 0.055) * math.clamp((v - 0.3) / 1.5, 0, 1))
		end
		-- 🦶 The foot pushes while the stick is held ahead (rax: a stroke of 0.26 s every 0.56; these are drawn, and give nothing).
		r = math.sqrt(b.x * b.x + b.z * b.z)
		out = if r > 0.001 then Vector3.new(b.x / r, 0, b.z / r) else Vector3.xAxis
		g = if b.air then 0 else slope(r)
		local left = turn(b.nose, -math.pi / 2)
		local along, across = g * b.nose:Dot(out), g * left:Dot(out)
		local braking = not b.air and math.abs(fwd) > 0.48 and math.sign(fwd) * b.speed < 0
		b.cadence = math.max(0, (b.cadence or 0) - dt)
		if not b.air and b.bail == 0 and (b.stroke or 0) == 0 and b.cadence == 0 and fwd > 0.48 and b.speed >= 0 and math.abs(b.speed) < TOP and math.abs(along) <= 0.18 then
			b.stroke, b.cadence = 0.001, 0.56
		end
		if (b.stroke or 0) > 0 then
			local before = b.stroke
			b.stroke += dt / 0.26
			if before < 0.25 and b.stroke >= 0.25 and not b.air then sound("scuff", 0.32) end
			if b.stroke >= 1 or b.air then b.stroke = 0 end
		end

		-- 🛹 How the deck lies (rax/skateboard-model.mjs poseSkateboard): on the ground's own slope, its
		-- leading end lifted in a brake, and rolled over by 0.23 of the lean. Its middle is 0.175 up.
		local ease = 1 - math.exp(-dt * 14)
		b.tip = (b.tip or 0) + ((if braking then math.sign(b.speed) * 0.2 else 0) - (b.tip or 0)) * ease
		b.rideLean = (b.rideLean or 0) + ((if b.air then 0 else right * math.max(0.45, math.min(1, math.abs(b.speed) / 4))) - (b.rideLean or 0)) * math.min(1, dt * 10)
		local ground = Vector3.new(b.x, b.y, b.z) * METRE
		local ahead = b.nose - b.up * b.nose:Dot(b.up)
		ahead = if ahead.Magnitude < 0.01 then b.nose else ahead.Unit
		local lie = CFrame.fromMatrix(ground, ahead:Cross(b.up).Unit, b.up) * CFrame.Angles(b.tip, 0, 0) * CFrame.Angles(0, 0, -0.23 * b.rideLean)
			* CFrame.new(0, (0.175 + math.abs(0.27 * math.sin(b.tip))) * METRE, 0)
		-- (A trick turns the deck over about its middle, and lifts the rider off it: skateboard-model.mjs:157, view.mjs:3926.)
		local kick, through = Gait.kicked(nil, b.flip)
		local deck, hop = lie * kick, 0.16 * math.sin(math.pi * through)

		-- 🧍 The body (rax/view.mjs): upright over the deck, its soles at the deck's top less the crouch,
		-- its shoulders 26° round from the roll. It leans with its speed, away from the carve's lean,
		-- 45% of the way out of a bank, and back over the tail in a brake.
		local crouch = 0.08 + (if b.air then 0 else 0.1 * math.abs(math.sin(math.atan(along))))
		local yaw = math.atan2(-b.nose.X, -b.nose.Z) + math.rad(26)
		local facing = CFrame.Angles(0, yaw, 0)
		local normal = -b.nose * (along * 0.45 + b.tip * 1.6) - left * (across * 0.45)
		local lean = math.clamp(b.speed * 0.9 * 0.024, -0.30, 0.42) - 0.13 * b.rideLean + math.atan(normal:Dot(facing.LookVector))
		local tilt = math.atan(normal:Dot(facing.RightVector))
		b.bodyLean = (b.bodyLean or lean) + (lean - (b.bodyLean or lean)) * math.min(1, dt * 9)
		b.bodyTilt = (b.bodyTilt or tilt) + (tilt - (b.bodyTilt or tilt)) * math.min(1, dt * 9)
		local sole = CFrame.new(ground + Vector3.new(0, (0.189 - crouch + hop) * METRE, 0)) * facing * CFrame.Angles(-b.bodyLean, 0, -b.bodyTilt)
		root.CFrame = sole * CFrame.new(0, b.seat, 0)
		pinned = root.CFrame
		root.AssemblyLinearVelocity, root.AssemblyAngularVelocity = Vector3.zero, Vector3.zero
		human.PlatformStand = true
		local joint = body:FindFirstChild("Ride", true)
		if joint and joint:IsA("Weld") then joint.C0 = root.CFrame:ToObjectSpace(deck) end

		-- The feet (skateFoot): each ankle 0.089 over the deck's middle, 0.19 along it, the right one ahead.
		-- The back foot's push (view.mjs): ahead, off to the toes' side, down to the ground, back past the tail, and up.
		local hip = math.rad(82) - math.rad(26) * math.min(1, math.abs(b.speed) / 2)
		local toes = turn(b.nose, -hip)
		local ankles = {}
		for side = 1, 2 do
			local sign = if side == 2 then 1 else -1
			local at = lie * Vector3.new(0, (0.089 + hop) * METRE, -0.19 * sign * METRE)
			local s = b.stroke or 0
			if side == 1 and s > 0 then
				local sweep = math.clamp((s - 0.1) / 0.7, 0, 1)
				local down = math.min(1, 1.6 * math.sin(math.pi * math.min(1, s / 0.9)))
				at += (turn(toes, math.pi / 2) * (0.275 - 0.65 * sweep) + toes * 0.17 * down - Vector3.new(0, 0.169 * down, 0)) * METRE
			end
			ankles[side] = sole:PointToObjectSpace(at) * 0.3
		end
		Gait.look.ride = { speed = b.speed, air = b.air, lean = b.rideLean, hip = hip - math.rad(26), ankles = ankles, flip = turning, bail = b.bail > 0 }
		end)
		if not fine and not broke then
			broke = true
			say("failed: " .. tostring(err))
		end
	end)
end
