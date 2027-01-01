-- 🎯 rax's lock (rax/INPUT.md section 4: "A lock tracks a combat target"; rax/client.mjs:3282-3566, 3726-3764,
-- 3857-3927, 10225-10281, 10582-10609, 11579-11606). rax has no aim assist (INPUT.md:775): nothing here bends a
-- free aim. A lock is a target chosen by a control, which the eye then follows.
--
--   the pad    RB tapped turns auto-lock on and off, with its two notes: on, the nearest target is taken and kept
--              (client.mjs:10241). A second tap begun inside 150 ms gives back the aim the first tap found (:3728).
--              RB held 180 ms takes the nearest enemy in reach and faces it at once (:10227), and that lock turns
--              quicker. D-pad left and right step to the target on that side (:10273). B lets a lock go (:10277).
--   the keys   Caps Lock is auto-lock, on and off (:3292). Tab lets a lock go; with a gun in hand and no lock it
--              hunts, as the middle button does (:7884, :8113). [ and ], and the left and right arrows, step (:8049).
--   the glass  a tap on a target takes it, and with a gun in hand the eye turns to it at 150 degrees a second
--              and fires once within a degree of it (:6718, :11047). A tap off every target lets the lock go (:6736).
--              There is no auto-lock under a finger (:3290).
--
-- What can be locked (client.mjs:3512 canHunt, :3516 canTarget): with a gun in hand the flying heads, the zombies
-- and, with no zombie in the room, the other bodies (:3379). In a round of Flying Heads with empty hands, only a
-- gun that lies loose (:3518). Enemies come before bodies (:3757, :3895).
--
-- Which is taken:
--   auto-lock   the nearest, whatever stands between (:3860 autoLockDistance; a body only in reach). Another takes
--               it only when 0.75 m nearer, or when it is an enemy and the lock is not; a step by hand holds 4 s
--               (:3858, :11599). With the last enemy gone a mode that was on one turns itself off (:11590).
--   RB held     the lowest score of those in reach: metres, and 0.04 for each degree the eye would turn, less 3
--               within 6 m of where the last locked enemy fell in the last 5 s (:3870 lockScore). In reach is
--               18 m and no more than 4 m over or under, 30 m for a body, with nothing solid between (:3730).
--               Such a lock is lost out of reach, and goes on to the next enemy (:10582-10589).
--
-- The eye (client.mjs:10590-10609): each frame it closes 1 - e^(-8·dt) of the way to the target's middle, and
-- 1 - e^(-32·dt) for a lock RB was held for; the turn across is less within 3 m and none within 0.6 m. The right
-- stick does not turn a locked eye (:10478); the mouse still does, and the lock brings it back. An auto-lock does
-- not turn a rider (:10596).
--
-- The round (rax/match.mjs:1864 lockAim, rax/hitboxes.mjs:102 lockDirection): a shot with a lock goes from the
-- barrel to the target. At a flying head within 18 m and 4 m of height it leads it, to where a round at its
-- speed meets it, 0.65 s ahead at most. At a zombie it goes to its middle, and only within 23 degrees of the
-- look (a cosine of 0.92). At a body the shot is the eye's own. rax's room resolves this from the lock's name;
-- here the screen says the point and the room flies the round from the barrel to it, as it does every shot
-- (server/Arms.luau): the room is still the judge of what the round meets.
--
-- The marks (rax/view.mjs:13559-13700, 13731-13845, 13860): the crosshair's corners go out round the target's box
-- on the screen, 3 clear of it, each arm a quarter of the box's shorter side, 4 to 12; yellow ffe066, and for
-- an enemy or in auto-lock amber ffd74d and red ff493e in turn, 480 ms each, with a line of the same ink round
-- the screen's edge. With a gun the point is on the target; with empty hands it is an open diamond.
-- "Searching..." stands under the crosshair while auto-lock has nothing.
--
-- The sounds (rax/sfx.mjs): lockOn and lockOff (:2798 capsLock), ringOpen (:3405) as an auto-lock takes its
-- first, the ring's note (:3479 ringMove) as it moves on or is stepped, ringBack (:3492) as B or Tab lets go.
--
--   Lock.start(shared)                once
--   Lock.target                       the model locked on to, or nil
--   Lock.step(dt, yaw, pitch)         each frame, after the stick and the mouse: → yaw, pitch, and true when a tap's shot is due
--   Lock.aim(muzzle, speed, thrown)   → the point a locked round is sent to, or nil for the eye's own
--   Lock.tap()                        a tap on the glass: → true when it took a target (the tap itself does not fire)
--   Lock.mark(camera, unit, mid, armed)   draws the marks: → true when the corners are the lock's
--   Lock.rest()                       the body is gone: no lock, no marks
--
-- Not here: the drone's locks, its flight up to a thing and its orbit (client.mjs:3773, 2822); screens, panels
-- and things far off (:3553); the empty-handed lock behind the body that keeps the camera's orbit (:10445
-- meleeLock); the cursor the right stick moves in the box (:3799, which rax does not draw over a gun); the
-- glass's own slow turn in its tap scheme and its rail (:10606, :6684); the two dotted rows inside the edge's
-- line (view.mjs:13574); the target's name and its keys under the box (view.mjs:10144), the step hints
-- (view.mjs:14964) and the caps chip at the top (view.mjs:14066); the servos heard as a lock swings (client.mjs:3854);
-- the mode kept from one visit to the next (:3287, :3291: it starts off here). Caps Lock is read as a press, each
-- one the other state: Roblox does not say whether the key's light is on.
local Players, Input = game:GetService("Players"), game:GetService("UserInputService")
local METRE = 1 / 0.3
local rad = math.rad
local hex = Color3.fromHex
local INK, YELLOW, AMBER, RED, WHITE, SEEK = hex("181818"), hex("ffe066"), hex("ffd74d"), hex("ff493e"), Color3.new(1, 1, 1), hex("ffc777")
local SCALE = { 0, 2, 4, 7, 9 } -- (rax/sfx.mjs:34: the ring's notes)
-- (Each sample is stored at one loudness: its level in rax over the shot's, as client/Gun.luau's QUIET. Not heard yet beside rax.)
local LEVEL = { lockOn = 0.36, lockOff = 0.36, ringOpen = 0.31, ringBack = 0.26, eyeClick = 0.12 }
-- Half of each box, in studs. A zombie's is its own blocks (server/Horde.luau:29-38); a loose gun's is rax's
-- (client.mjs:3364); a body's is a body's width (rax/world.mjs:1813 bodyBox) and this room's height.
local ZOMBIE, BODY, LOOSE = Vector3.new(1, 2.65, 1), Vector3.new(0.4 * METRE, 2.7, 0.4 * METRE), Vector3.new(0.45, 0.25, 0.45) * METRE

local Lock = { target = nil }
local player = Players.LocalPlayer
local Feel, Io, Audio, Type, heard
local lock = nil -- { c, keyboard, pad, spot }: c is { inst, part, kind, enemy, human }
local keyMode, clickMode, padMode, fought = false, false, false, false
local holdAt, held, holdScan, back = nil, false, 0, nil
local heldUntil, fell, autoAt, reachAt = 0, nil, 0, 0
local tapShot, touched, wasMiddle = nil, nil, false
local lastYaw, lastPitch = 0, 0
local seenAt, seenT, going = nil, 0, Vector3.zero
local gui, edge, arms, plate, point, diamond, seek, seekUnit, edgeKey = nil, {}, {}, nil, nil, {}, nil, nil, nil
local drawn = false -- the lock's corners are on the screen

local function wrap(a) return (a + math.pi) % (2 * math.pi) - math.pi end
local function sound(name, rate)
	if heard and heard[name] then Audio.play(name, { volume = LEVEL[name], speed = rate or 1, life = 1 }) end
end
-- (The ring's note at a step of its scale: the first is the sample, the others are it played higher.)
local function ring(slot) sound("eyeClick", 2 ^ ((SCALE[slot % 5 + 1] + 12 * math.floor(slot / 5)) / 12)) end

local function scheme()
	local bowl = workspace:FindFirstChild("Bowl")
	return bowl and bowl:GetAttribute("Scheme")
end
-- → this body, its eye and whether the gun is in its hand; nothing when it is not alive
local function own()
	local body = player.Character
	local human, head = body and body:FindFirstChildOfClass("Humanoid"), body and body:FindFirstChild("Head")
	if not human or not head or human.Health <= 0 then return nil end
	return body, head.Position + Vector3.new(0, 0.2, 0), body:FindFirstChild(Feel.GUN) ~= nil
end
-- (client.mjs:3512. Nothing is hunted in the Gib Shop: INPUT.md:43.)
local function canHunt()
	local body, _, armed = own()
	if not body or player:GetAttribute("Shop") then return false end
	return armed or scheme() == "flying-heads"
end
local function live(c)
	if not c.inst.Parent or not c.part.Parent then return false end
	if c.kind == "zombie" then return not c.inst:GetAttribute("Dead") and c.human.Health > 0 end
	if c.kind == "body" then return c.human.Health > 0 end
	return true
end
local function canTarget(c)
	if not c or not live(c) or not canHunt() then return false end
	local _, _, armed = own()
	local hatch = scheme() == "flying-heads" and not armed
	if c.kind == "gun" then return hatch end
	if hatch then return false end
	return c.enemy == true or (c.kind == "body" and armed)
end
-- → its middle and half its box, in studs
local function place(c)
	local at = c.part.Position
	if c.kind == "zombie" then return at - Vector3.new(0, 0.35, 0), ZOMBIE end
	if c.kind == "head" then return at, Vector3.one * c.part.Size.X / 2 end
	if c.kind == "gun" then return at + Vector3.new(0, 0.07 * METRE, 0), LOOSE end
	return at, BODY
end
-- Everything that can be locked now (client.mjs:3531 selectables). Asked for on a press and a few times a second, not each frame.
local function scan()
	local list = {}
	if not canHunt() then return list end
	local _, _, armed = own()
	if scheme() == "flying-heads" and not armed then
		for _, item in workspace:GetChildren() do
			if item.Name == Feel.GUN and item:IsA("Model") and item.PrimaryPart and item:FindFirstChild("Label") then
				table.insert(list, { inst = item, part = item.PrimaryPart, kind = "gun" })
			end
		end
		return list
	end
	local heads, horde, crowd = workspace:FindFirstChild("Heads"), workspace:FindFirstChild("Horde"), false
	for _, head in if heads then heads:GetChildren() else {} do
		if head:IsA("Model") and head.PrimaryPart then table.insert(list, { inst = head, part = head.PrimaryPart, kind = "head", enemy = true }) end
	end
	for _, zombie in if horde then horde:GetChildren() else {} do
		local human = zombie:FindFirstChildOfClass("Humanoid")
		if zombie:IsA("Model") and zombie.PrimaryPart and human and human.Health > 0 and not zombie:GetAttribute("Dead") then
			crowd = true
			table.insert(list, { inst = zombie, part = zombie.PrimaryPart, kind = "zombie", enemy = true, human = human })
		end
	end
	if armed and not crowd then
		for _, other in Players:GetPlayers() do
			local body = other ~= player and other.Character
			local root, human = body and body:FindFirstChild("HumanoidRootPart"), body and body:FindFirstChildOfClass("Humanoid")
			if root and human and human.Health > 0 then table.insert(list, { inst = body, part = root, kind = "body", human = human }) end
		end
	end
	return list
end
local function clear(eye, at, c)
	local skip = { c.inst }
	if player.Character then table.insert(skip, player.Character) end
	for _, name in { "Heads", "Horde", "Bodies" } do
		local folder = workspace:FindFirstChild(name)
		if folder then table.insert(skip, folder) end
	end
	local params = RaycastParams.new()
	params.FilterDescendantsInstances, params.IgnoreWater, params.RespectCanCollide = skip, true, true
	return workspace:Raycast(eye, at - eye, params) == nil
end
-- → metres to it, or nil out of reach (client.mjs:3730 reachableActorDistance)
local function reach(c, eye)
	local at = place(c)
	local way = at - eye
	local far, body = way.Magnitude / METRE, c.kind == "body"
	if far <= 0 or far > (if body then Feel.LOCK_REACH_BODY else Feel.LOCK_REACH) then return nil end
	if not body and math.abs(way.Y) / METRE > Feel.LOCK_RISE then return nil end
	return if clear(eye, at, c) then far else nil
end
local function autoDistance(c, eye)
	if c.kind == "body" then return reach(c, eye) end
	return (place(c) - eye).Magnitude / METRE
end
local function bearing(c, eye, yaw)
	local way = place(c) - eye
	return wrap(math.atan2(-way.X, -way.Z) - yaw)
end
local function score(c, far, eye, yaw, now)
	if not far or not c.enemy then return far end
	local at = place(c)
	local near = fell ~= nil and now - fell.t < Feel.LOCK_FELL[1] and (Vector3.new(at.X - fell.at.X, 0, at.Z - fell.at.Z)).Magnitude / METRE < Feel.LOCK_FELL[2]
	return far + math.abs(math.deg(bearing(c, eye, yaw))) * Feel.LOCK_TURN_COST - (if near then Feel.LOCK_FELL[3] else 0)
end
-- (client.mjs:3750)
local function nearestEnemy(bodies, eye, yaw, now)
	local best, least, peer, peerFar = nil, math.huge, nil, math.huge
	for _, c in scan() do
		if canTarget(c) then
			local far = score(c, reach(c, eye), eye, yaw, now)
			if far then
				if c.enemy then
					if far < least then best, least = c, far end
				elseif bodies and c.kind == "body" and far < peerFar then peer, peerFar = c, far end
			end
		end
	end
	return best or peer
end
-- (client.mjs:3893) → it and its metres
local function nearestSelectable(eye)
	local enemy, enemyFar, other, otherFar = nil, math.huge, nil, math.huge
	for _, c in scan() do
		if canTarget(c) then
			local far = autoDistance(c, eye)
			if far then
				if c.enemy then
					if far < enemyFar then enemy, enemyFar = c, far end
				elseif far < otherFar then other, otherFar = c, far end
			end
		end
	end
	if enemy then return enemy, enemyFar end
	return other, otherFar
end
local function select(c, keyboard, pad)
	if c and not canTarget(c) then return end
	lock = if c then { c = c, keyboard = keyboard == true, pad = pad == true } else nil
	Lock.target = if c then c.inst else nil
	seenAt, going = nil, Vector3.zero
	if not c then tapShot = nil end
	if player:GetAttribute("Locked") ~= (if c then true else nil) then player:SetAttribute("Locked", if c then true else nil) end
end
local function autoLocking()
	if not canHunt() then return false end
	local kind = Input.PreferredInput.Name
	return ((keyMode or clickMode) and kind == "KeyboardAndMouse") or (padMode and kind == "Gamepad")
end
-- (client.mjs:3886: a round of heads still has heads in the air.)
local function pending()
	local heads = workspace:FindFirstChild("Heads")
	local _, _, armed = own()
	return scheme() == "flying-heads" and armed == true and heads ~= nil and #heads:GetChildren() > 0
end
-- Auto-lock's first: the nearest, with its note (client.mjs:3308-3313).
local function snap(eye)
	heldUntil = 0
	local nearest = nearestSelectable(eye)
	if not nearest and lock then select(nil) end
	if nearest then
		local was = lock ~= nil
		select(nearest, true, Input.PreferredInput.Name == "Gamepad")
		if was then ring(0) else sound("ringOpen") end
	end
end
-- (client.mjs:3330 stopTracking, :3317 clickTrack)
local function stopTracking()
	local mode = keyMode or clickMode
	keyMode, clickMode, heldUntil = false, false, 0
	sound(if mode then "lockOff" else "ringBack")
	if lock then select(nil) end
end
local function clickTrack(eye)
	if not canHunt() and not (keyMode or clickMode) then return end
	if keyMode or clickMode then
		stopTracking()
		return
	end
	clickMode = true
	sound("lockOn")
	snap(eye)
end
-- A step to the target on that side (client.mjs:3909 cycleLock): `dir` 1 is to the right.
local function cycle(dir, keyboard, eye, yaw, now)
	if not lock then return end
	local fromPad, automatic, list = not keyboard, autoLocking(), {}
	for _, c in scan() do
		if canTarget(c) and (not (c.kind == "body" or (fromPad and not automatic)) or reach(c, eye)) then
			table.insert(list, { c = c, b = bearing(c, eye, yaw) })
		end
	end
	table.sort(list, function(a, b) return a.b < b.b end)
	local at
	for i, entry in list do
		if entry.c.inst == lock.c.inst then at = i end
	end
	if #list < 2 or not at then return end
	if automatic then heldUntil = now + Feel.LOCK_STEP_HOLD end
	select(list[(at - 1 - dir) % #list + 1].c, automatic or keyboard, fromPad)
	ring(at - 1)
end

function Lock.start(shared)
	if gui then return end
	Feel, Type = require(shared:WaitForChild("Feel")), require(shared:WaitForChild("Type"))
	Io, Audio = require(script.Parent:WaitForChild("Io")), require(script.Parent:WaitForChild("Audio"))
	heard = require(shared:WaitForChild("Baked")).sounds or {}
	gui = Instance.new("ScreenGui")
	gui.Name, gui.ResetOnSpawn, gui.IgnoreGuiInset = "Lock", false, true
	local function square(color, over)
		local frame = Instance.new("Frame")
		frame.BackgroundColor3, frame.BorderSizePixel, frame.ZIndex, frame.Visible, frame.Parent = color, 0, over, false, gui
		return frame
	end
	for n = 1, 4 do edge[n] = square(RED, 1) end
	for n = 1, 8 do arms[n] = { shade = square(INK, 1), face = square(YELLOW, 2) } end
	for n = 1, 6 do diamond[n] = { shade = square(INK, 1), face = square(YELLOW, 2) } end
	plate, point = square(INK, 1), square(WHITE, 2)
	gui.Parent = player:WaitForChild("PlayerGui")
	-- 📱 Where the last finger came down, for the tap (rax/touch.mjs:54 TAP_PX: one that goes 12 pixels is no tap).
	Input.TouchStarted:Connect(function(touch, taken)
		if not taken then touched = Vector2.new(touch.Position.X, touch.Position.Y) end
	end)
	Input.TouchMoved:Connect(function(touch)
		if tapShot and touched and (Vector2.new(touch.Position.X, touch.Position.Y) - touched).Magnitude > 12 then tapShot = nil end
	end)
end

function Lock.rest()
	if lock then select(nil) end
	holdAt, tapShot = nil, nil
	if Io then Io.muted.off = nil end
	for _, frame in edge do frame.Visible = false end
	for _, arm in arms do arm.shade.Visible, arm.face.Visible = false, false end
	for _, dot in diamond do dot.shade.Visible, dot.face.Visible = false, false end
	if plate then plate.Visible, point.Visible = false, false end
	if seek then seek.Visible = false end
	drawn = false
end

function Lock.step(dt, yaw, pitch)
	local body, eye, armed = own()
	lastYaw, lastPitch = yaw, pitch
	if not body or not Io then return yaw, pitch, false end
	local now, kind = os.clock(), Input.PreferredInput.Name
	local limit = rad(85)

	-- 🎮 RB: a tap is auto-lock, a hold is the nearest enemy (client.mjs:10225-10262).
	if Io.pressed.lock then holdAt, held, holdScan = now, false, 0 end
	if Io.down.lock and holdAt and now - holdAt >= Feel.LOCK_HOLD and now >= holdScan then
		holdScan = now + Feel.LOCK_SCAN -- (rax asks each frame while it is held; here a few times a second)
		local nearest = nearestEnemy(true, eye, yaw, now)
		if nearest and not (lock and lock.c.inst == nearest.inst) then
			select(nearest, false, true)
			if lock then
				local way = place(nearest) - eye
				yaw = math.atan2(-way.X, -way.Z)
				pitch = math.clamp(math.atan2(way.Y, math.sqrt(way.X * way.X + way.Z * way.Z)), -limit, limit)
			end
		end
		if nearest then held = true end
	end
	if holdAt and not Io.down.lock then
		if not held and (canHunt() or padMode) then
			padMode = not padMode
			sound(if padMode then "lockOn" else "lockOff")
			if padMode then
				back = { yaw = yaw, pitch = pitch, body = body, expires = now + Feel.LOCK_BACK }
				heldUntil = 0
				local nearest = nearestSelectable(eye)
				if nearest or lock then select(nearest, true, true) end
			else
				if lock then select(nil) end
				if back and holdAt <= back.expires and now - holdAt < Feel.LOCK_HOLD and back.body == body then yaw, pitch = back.yaw, back.pitch end
				back = nil
			end
		end
		holdAt = nil
	end
	-- ⌨️ Caps Lock, Tab and the middle button (client.mjs:3292, 7884, 8113). None of them fires (INPUT.md:657).
	if Io.pressed.caps then
		keyMode = not keyMode
		sound(if keyMode then "lockOn" else "lockOff")
		if keyMode then snap(eye) else
			clickMode = false
			if lock and lock.keyboard then select(nil) end
		end
	end
	local middle = Input:IsMouseButtonPressed(Enum.UserInputType.MouseButton3)
	if Io.pressed.hunt then
		if lock or clickMode then stopTracking() elseif armed then clickTrack(eye) end
	elseif middle and not wasMiddle and armed and not Input:GetFocusedTextBox() then clickTrack(eye) end
	wasMiddle = middle
	-- The steps, and B (client.mjs:10273-10281, 8049).
	if lock and (Io.pressed.next or Io.pressed.prev) then cycle(if Io.pressed.next then 1 else -1, kind ~= "Gamepad", eye, yaw, now) end
	if lock and Io.pressed.free then
		select(nil)
		sound("ringBack")
		player:SetAttribute("LockLet", now) -- (that B is spent: it does not duck. client/Flip.luau)
	end

	-- A lock on what can no longer be locked is let go; one RB was held for, out of reach too. It goes on to the
	-- next enemy, nearest where the last one fell (client.mjs:10582-10589).
	if lock then
		local lost = not canTarget(lock.c)
		if not lost and lock.pad and not lock.keyboard and now >= reachAt then
			reachAt = now + Feel.LOCK_SCAN
			lost = reach(lock.c, eye) == nil
		end
		if lost then
			local spot = lock.spot
			if spot and not live(lock.c) then fell, heldUntil = { at = spot, t = now }, 0 end
			select(if spot and not autoLocking() then nearestEnemy(false, eye, yaw, now) else nil, false, true)
		end
	end
	-- Auto-lock keeps the nearest (client.mjs:11584-11606). rax asks each frame; here a few times a second.
	if now >= autoAt and autoLocking() and (not lock or lock.keyboard or pending()) then
		autoAt = now + Feel.LOCK_SCAN
		local nearest, far = nearestSelectable(eye)
		local current = if lock then autoDistance(lock.c, eye) else nil
		if lock and lock.c.enemy then fought = true end
		if fought and not pending() and not (nearest and nearest.enemy) and not (lock and lock.c.enemy and live(lock.c)) then
			fought = false
			if padMode and kind == "Gamepad" then padMode = false else keyMode, clickMode = false, false end
			sound("lockOff")
			select(nil)
		else
			local hostile = nearest ~= nil and nearest.enemy == true and not (lock and lock.c.enemy)
			if not nearest and lock then select(nil) end
			if nearest and not (lock and lock.c.inst == nearest.inst) and (current == nil or (now >= heldUntil and (hostile or far < current - Feel.LOCK_SWITCH))) then
				local was = lock ~= nil
				select(nearest, true, kind == "Gamepad")
				if was then ring(0) else sound("ringOpen") end
			end
		end
	end

	-- 📱 A tap's shot (client.mjs:11046-11061): the eye goes to the target at 150 degrees a second, and within a
	-- degree of it the gun fires once. A walk, a swipe or 2.3 s ends it.
	local fire = false
	if tapShot then
		local human = body:FindFirstChildOfClass("Humanoid")
		if not armed or not lock or lock.c.inst ~= tapShot.inst or now > tapShot.til or (human and human.MoveDirection.Magnitude > 0.01) then
			tapShot = nil
		else
			local way = place(lock.c) - eye
			local offYaw = wrap(math.atan2(-way.X, -way.Z) - yaw)
			local offPitch = math.atan2(way.Y, math.sqrt(way.X * way.X + way.Z * way.Z)) - pitch
			local most = rad(Feel.TAP_AIM) * math.min(dt, 0.1)
			yaw += math.sign(offYaw) * math.min(math.abs(offYaw), most)
			pitch = math.clamp(pitch + math.sign(offPitch) * math.min(math.abs(offPitch), most), -limit, limit)
			if math.max(math.abs(offYaw), math.abs(offPitch)) < rad(1) then fire, tapShot = true, nil end
		end
	end
	-- 👁️ The eye follows (client.mjs:10590-10609).
	if lock then
		local at = place(lock.c)
		if lock.c.enemy then lock.spot = at end
		-- (How fast it goes, for the round's lead: rax's heads say theirs; here it is measured.)
		if seenAt and now > seenT then going = going:Lerp((at - seenAt) / (now - seenT), 0.35) end
		seenAt, seenT = at, now
		if not tapShot and not fire and not (lock.keyboard and body:GetAttribute("Riding")) then
			local way = at - eye
			local flat = math.sqrt(way.X * way.X + way.Z * way.Z)
			local level = math.clamp((flat / METRE - Feel.LOCK_NEAR[1]) / Feel.LOCK_NEAR[2], 0, 1)
			local k = 1 - math.exp(-dt * (if held and lock.c.kind ~= "gun" then Feel.LOCK_TURN_HELD else Feel.LOCK_TURN))
			yaw += wrap(math.atan2(-way.X, -way.Z) - yaw) * k * level
			pitch = math.clamp(pitch + (math.atan2(way.Y, flat) - pitch) * k, -limit, limit)
		end
	end
	-- (With a lock D-pad left is the step, and not the board's: client.mjs:10048.)
	Io.muted.off = if lock and kind == "Gamepad" then true else nil
	lastYaw, lastPitch = yaw, pitch
	return yaw, pitch, fire
end

-- Where a locked round goes (rax/match.mjs:1864 lockAim, rax/hitboxes.mjs:102 lockDirection). `speed` in studs a
-- second. A thrown gun is aimed by a lock only at a head (match.mjs:1061).
function Lock.aim(muzzle, speed, thrown)
	if not lock or not live(lock.c) then return nil end
	local c = lock.c
	if c.kind ~= "head" and (thrown or c.kind ~= "zombie") then return nil end
	local _, eye = own()
	if not eye then return nil end
	local at, lead = place(c), c.kind == "head"
	local way = at - eye
	local far = way.Magnitude
	local near = lead and far <= Feel.LOCK_REACH * METRE and math.abs(way.Y) <= Feel.LOCK_RISE * METRE
	local look = (CFrame.Angles(0, lastYaw, 0) * CFrame.Angles(lastPitch, 0, 0)).LookVector
	if not near and way:Dot(look) < far * Feel.LOCK_CONE then return nil end
	if not lead then return at end
	local v, from = going, muzzle or eye
	local a = speed * speed - v:Dot(v)
	if a <= 0 or v.Magnitude < 1e-3 then return at end
	local d = at - from
	local dot = d:Dot(v)
	local flight = math.min(Feel.LEAD_MOST, (dot + math.sqrt(dot * dot + a * d:Dot(d))) / a)
	return at + v * flight
end

-- 📱 A tap on the glass (client.mjs:6710 tapOrder, :3441 aimedActor): the target the tap's line meets, else the
-- one nearest that line inside a cosine of 0.992, within 60 m and with clear air to it.
function Lock.tap()
	local camera = workspace.CurrentCamera
	local body, _, armed = own()
	if not body or not touched or not camera then return false end
	local ray = camera:ScreenPointToRay(touched.X, touched.Y)
	local from, dir = ray.Origin, ray.Direction.Unit
	local best, bestFar, direct, cosine = nil, Feel.TAP_REACH * METRE, false, Feel.TAP_CONE
	for _, c in scan() do
		local at, half = place(c)
		-- (The line through its box: the slabs.)
		local near, out = 0, bestFar
		for _, axis in { "X", "Y", "Z" } do
			local o, d, lo, hi = from[axis], dir[axis], at[axis] - half[axis], at[axis] + half[axis]
			if math.abs(d) < 1e-6 then
				if o < lo or o > hi then near, out = 1, 0 end
			else
				local t0, t1 = (lo - o) / d, (hi - o) / d
				near, out = math.max(near, math.min(t0, t1)), math.min(out, math.max(t0, t1))
			end
		end
		if near <= out and clear(from, from + dir * near, c) then
			best, bestFar, direct = c, near, true
		elseif not direct then
			local way = at - from
			local far = way.Magnitude
			if far > 0 and far < bestFar and way:Dot(dir) / far > cosine and clear(from, at, c) then best, cosine = c, way:Dot(dir) / far end
		end
	end
	if best and canTarget(best) then
		if not (lock and lock.c.inst == best.inst) then select(best) end
		if lock and armed then tapShot = { inst = best.inst, til = os.clock() + Feel.TAP_LAST } end
		return lock ~= nil
	end
	if lock then select(nil) end
	return false
end

local function lay(frame, unit, mid, left, bottom, wide, tall)
	frame.Position = UDim2.fromOffset(mid.X + left * unit, mid.Y - (bottom + tall) * unit)
	frame.Size = UDim2.fromOffset(wide * unit, tall * unit)
	frame.Visible = true
end
-- The marks. `unit` is a HUD pixel in screen pixels and `mid` the screen's middle, as client/Gun.luau has them.
function Lock.mark(camera, unit, mid, armed)
	if not gui then return false end
	local now, view = os.clock(), camera.ViewportSize
	local body = own()
	local auto = body ~= nil and autoLocking()
	local mode = auto or (lock ~= nil and lock.c.enemy == true)
	local tint = if math.floor(now / 0.48) % 2 == 1 then AMBER else RED
	-- The edge's line (view.mjs:13565-13586: its outer row; the two dotted rows inside it are not drawn).
	for _, frame in edge do
		frame.Visible = mode
		if mode then frame.BackgroundColor3 = tint end
	end
	local key = view.X .. "x" .. view.Y .. "x" .. unit
	if mode and edgeKey ~= key then
		edgeKey = key
		edge[1].Position, edge[1].Size = UDim2.fromOffset(0, 0), UDim2.fromOffset(view.X, unit)
		edge[2].Position, edge[2].Size = UDim2.fromOffset(0, view.Y - unit), UDim2.fromOffset(view.X, unit)
		edge[3].Position, edge[3].Size = UDim2.fromOffset(0, 3 * unit), UDim2.fromOffset(unit, view.Y - 6 * unit)
		edge[4].Position, edge[4].Size = UDim2.fromOffset(view.X - unit, 3 * unit), UDim2.fromOffset(unit, view.Y - 6 * unit)
	end
	-- "Searching..." (view.mjs:13860): under the crosshair, 7 under its foot.
	local seeking = auto and not lock
	if seeking and (not seek or seekUnit ~= unit) then
		if seek then seek:Destroy() end
		local wide
		seek, wide = Type.draw(gui, "Searching...", SEEK, unit, "small", true)
		seek.Position, seekUnit = UDim2.fromOffset(mid.X - math.floor(wide * unit / 2), mid.Y + 19 * unit), unit
	end
	if seek then seek.Visible = seeking end
	if not lock then
		if drawn then
			drawn = false
			for _, arm in arms do arm.shade.Visible, arm.face.Visible = false, false end
			for _, dot in diamond do dot.shade.Visible, dot.face.Visible = false, false end
			plate.Visible, point.Visible = false, false
		end
		return false
	end
	drawn = true
	-- The target's box on the screen (view.mjs:13629-13673), in HUD pixels from the middle, y up.
	local at, half = place(lock.c)
	local left, right, bottom, top = math.huge, -math.huge, math.huge, -math.huge
	for _, sx in { -1, 1 } do
		for _, sy in { -1, 1 } do
			for _, sz in { -1, 1 } do
				local p = camera:WorldToViewportPoint(at + Vector3.new(half.X * sx, half.Y * sy, half.Z * sz))
				if p.Z > 0 then
					local x, y = (p.X - mid.X) / unit, (mid.Y - p.Y) / unit
					left, right, bottom, top = math.min(left, x), math.max(right, x), math.min(bottom, y), math.max(top, y)
				end
			end
		end
	end
	local boxed, arm = left <= right, 4
	if boxed then
		local limX, limY = view.X / 2 / unit - 2, view.Y / 2 / unit - (if lock.c.kind == "head" then 24 else 2)
		left, right = math.clamp(math.round(left), -limX, limX), math.clamp(math.round(right), -limX, limX)
		bottom, top = math.clamp(math.round(bottom), -limY, limY), math.clamp(math.round(top), -limY, limY)
		left, right = math.clamp(left - 3, -limX, limX), math.clamp(right + 3, -limX, limX)
		bottom, top = math.clamp(bottom - 3, -limY, limY), math.clamp(top + 3, -limY, limY)
		arm = math.max(4, math.min(12, math.floor(math.min(right - left, top - bottom) / 4)))
	else
		left, right, bottom, top = -4, 4, -4, 4 -- (behind the eye: the corners at rest, 4 out. view.mjs:13614)
	end
	local color, n = if mode then tint else YELLOW, 0
	for _, sx in { -1, 1 } do
		for _, sy in { -1, 1 } do
			local x, y = if sx < 0 then left - 1 else right, if sy < 0 then bottom - 1 else top
			for _, bar in { { if sx < 0 then x else x - arm + 1, y, arm, 1 }, { x, if sy < 0 then y else y - arm + 1, 1, arm } } do
				n += 1
				arms[n].face.BackgroundColor3 = color
				lay(arms[n].shade, unit, mid, bar[1] + 1, bar[2] - 1, bar[3], bar[4])
				lay(arms[n].face, unit, mid, bar[1], bar[2], bar[3], bar[4])
			end
		end
	end
	-- The point: with a gun, where the round goes (view.mjs:13818); with empty hands, an open diamond in the box (view.mjs:13807).
	local spot = camera:WorldToViewportPoint(at)
	local px, py = math.round((spot.X - mid.X) / unit), math.round((mid.Y - spot.Y) / unit)
	local dotted = armed and spot.Z > 0
	plate.Visible, point.Visible = dotted, dotted
	if dotted then
		lay(plate, unit, mid, px - 2, py - 2, 4, 4)
		lay(point, unit, mid, px - 1, py - 1, 2, 2)
		point.BackgroundColor3 = if mode then tint else WHITE
	end
	local open = not armed and boxed
	local cx, cy, i = math.round((left + right) / 2), math.round((top + bottom) / 2), 0
	for _, side in { -1, 1 } do
		for _, bit in { { 3, 0 }, { 2, 1 }, { 2, -1 } } do
			i += 1
			local dot = diamond[i]
			dot.shade.Visible, dot.face.Visible = open, open
			if open then
				dot.face.BackgroundColor3 = color
				lay(dot.shade, unit, mid, cx + side * bit[1] + 1, cy + bit[2] - 1, 1, 1)
				lay(dot.face, unit, mid, cx + side * bit[1], cy + bit[2], 1, 1)
			end
		end
	end
	return true
end

return Lock
