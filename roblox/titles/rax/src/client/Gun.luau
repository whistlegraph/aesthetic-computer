-- The gun in the hand, with rax's controls (rax/INPUT.md, sections 5 and 8).
-- While it is held the eye is ours, not Roblox's: the right stick turns it at
-- rax's rates, with no aim assist.
--
--   RT            fire, for as long as it is held. Empty, a new pull throws the gun. With the room's safety on, it clicks
--   LT            the lens: the zoom follows the pressure, and slows the turn and, with a gun, the walk
--   Y             tap for first or third person, or off a board. Held, the left stick reels the kite's line in and
--                 out; reeled right in it is the body's own eye, and there, with a gun, it closes the lens
--   left stick    three paces: a walk, a jog, and the run at its rim (INPUT.md 8.3)
--   A or R3       jump, and again: the second jump (INPUT.md:400, "R3 is a second A")
--   RB            the lock (client/Lock.luau; INPUT.md:394): a tap is auto-lock, held it takes the nearest enemy.
--                 D-pad left and right step it and B lets it go. On the keys: Caps Lock, Tab, the middle button,
--                 [ and ]. On the glass: a tap on the target. Locked, the right stick does not turn the eye
--   L3            dash the way the left stick is tilted, from the ground
--   mouse         button fires, the other button or Z zooms, the wheel reels (the only key or mouse control of
--                 the camera: INPUT.md:172. V is no control of a body: INPUT.md:633)
--   keys          W, A, S or D twice is the dash. F or E fires as the button does (INPUT.md:622)
--   duck          the pace is 5 m/s (client/Flip.luau has the duck and the flips)
--
--   wheel         in the eye a notch closes the lens by 0.45, and back from an open lens launches the kite; behind
--                 the body a notch is the line shorter or longer, and in from the launch length is the eye
--   glass         a finger off the caps turns the eye, 0.45 degrees a pixel. Two pinch the line and the lens as
--                 the wheel does. A tap fires, and so does the Fire cap, for as long as it is held
--                 (client/Io.luau; INPUT.md:719)
--
-- The eye is ours on every screen and in every state of a living body: the camera is Scriptable, which the
-- engine's reference gives as "No default behavior" (create.roblox.com/docs/reference/engine/enums/CameraType),
-- so Roblox's own camera, its zoom and its mouse lock move nothing. (The Gib Shop's eye is client/Midlife.luau's,
-- which draws after this.)
local Players, Input, Run = game:GetService("Players"), game:GetService("UserInputService"), game:GetService("RunService")
local rad = math.rad
local SHOULDER = Vector3.new(1.6, 0.6, 0) -- in third person the eye is right of the head and above it
local SIGHT = Vector3.new(1.2, -0.3, 0) -- in first person a closed lens brings the eye to the gun
local cyan, white, ink = Color3.fromHex("00ffff"), Color3.new(1, 1, 1), Color3.fromHex("181818")
local red, hit = Color3.fromHex("ff2020"), Color3.fromHex("ff3b3b")
local pink = Color3.fromRGB(255, 138, 216)
local kept = { RightUpperArm = true, RightLowerArm = true, RightHand = true }

return function(shared)
	local player, shot, Feel = Players.LocalPlayer, shared:WaitForChild("Shot"), require(shared:WaitForChild("Feel"))
	local yaw, pitch, kick, boom, lens = 0, 0, 0, Feel.BOOM, 1
	local owned, rim, broke, spare, last, flash = false, 0, false, true, 0, 0
	local kicked, gripBase = 0, setmetatable({}, { __mode = "k" })
	-- 📳 The pad's motors (client/Rumble.luau, rax/rumble.mjs). It watches this body's jumps, pace, hurts and death itself.
	local Rumble = require(script.Parent:WaitForChild("Rumble"))
	Rumble.start()
	local clickAt, safeHeld, zoomed = -10, false, false
	local yDown, yFrom, was = nil, 0, {}
	local trail, meet, out = nil, nil, nil -- third person: where the eye trails, how far the sightline meets, the boom as it eases
	local Gait, Kite, Io = require(script.Parent.Gait), require(script.Parent.Kite), require(script.Parent:WaitForChild("Io"))
	local Lock = require(script.Parent:WaitForChild("Lock")) -- 🎯 rax's lock: the target, the eye's turn to it, its marks
	Lock.start(shared)
	local lineSaid, lineAt = nil, 0
	local METRE = 1 / 0.3
	local dashWay, dashFrom, tapped, tappedAt = nil, 0, nil, 0
	-- 🖱️ The lens held closed by the wheel, the stick or two fingers (rax/client.mjs:1156 wheelZoom); the wheel's own
	-- count; and, for the glass, each camera finger and the spread of two.
	local wheelZoom, wheelLast, wheelSpeed, latched, eyeUntil = 0, -10, 0, false, 0
	local padRun = false -- the wheel turns now coming are a pad's, not a wheel's
	local fingers, spread, caught = {}, nil, false
	local heart, heights, trailBody = 0, setmetatable({}, { __mode = "k" }), nil
	local launch, peerAt = nil, 0 -- the pace the feet left the ground with; when the lens may next be heard
	local aloftAt, fallen, strode, ducked, leapt = nil, 0, nil, false, false
	local taps = { W = { 0, 1 }, S = { 0, -1 }, A = { -1, 0 }, D = { 1, 0 } } -- right and ahead
	local bases = setmetatable({}, { __mode = "k" }) -- each shoulder's own C0

	-- The sights are rax's crosshair (rax/SCREEN.md, section 5.5): four cyan corners round a point,
	-- each square with its ink one pixel right and down. Lengths are HUD pixels, y up from the middle.
	local gui = Instance.new("ScreenGui")
	gui.Name, gui.ResetOnSpawn, gui.IgnoreGuiInset, gui.Enabled = "Sights", false, true, false
	local function square(color, over)
		local frame = Instance.new("Frame")
		frame.BackgroundColor3, frame.BorderSizePixel, frame.ZIndex, frame.Parent = color, 0, over, gui
		return frame
	end
	local arms = {}
	for n = 1, 8 do arms[n] = { shade = square(ink, 1), face = square(cyan, 2) } end
	local plate, point = square(ink, 1), square(white, 2)
	local function lay(frame, unit, mid, left, bottom, wide, tall)
		frame.Position = UDim2.fromOffset(mid.X + left * unit, mid.Y - (bottom + tall) * unit)
		frame.Size = UDim2.fromOffset(wide * unit, tall * unit)
	end
	gui.Parent = player:WaitForChild("PlayerGui")

	local function cast(from, way, solid)
		local params = RaycastParams.new()
		params.FilterDescendantsInstances, params.IgnoreWater, params.RespectCanCollide = { player.Character }, true, solid
		return workspace:Raycast(from, way, params)
	end

	-- A shot is seen as a line of light that is gone at once.
	local function trace(from, to)
		local long = (to - from).Magnitude
		if long < 0.1 then return end
		local line = Instance.new("Part")
		line.Anchored, line.CanCollide, line.CanQuery, line.CanTouch, line.CastShadow = true, false, false, false, false
		line.Material, line.Color, line.Size = Enum.Material.Neon, pink, Vector3.new(0.15, 0.15, long)
		line.CFrame = CFrame.lookAt(from, to) * CFrame.new(0, 0, -long / 2)
		line.Parent = workspace
		task.delay(0.07, line.Destroy, line)
	end
	-- rax's sounds (sounds.mjs). One in the world is heard from where it happened. The holder's own
	-- round is heard at once, and not again when the room says it.
	local heard = require(shared:WaitForChild("Baked")).sounds
	local LOUD, STEPS = { shot = 0.7, ricochet = 1.2, pickup = 0.5 }, { 0, 2, 4, 7, 9, 7, 4, 2 }
	local Audio = require(script.Parent:WaitForChild("Audio"))
	local function sound(kind, at, step, wait) -- (`wait`: seconds from now it begins at, for another's round)
		-- (Through rax's mixer, client/Audio.luau. A round's sound is full to 2 m, sfx.mjs:671; gore's to 4 m, and falls off slower, sfx.mjs:3152.)
		local gore = kind == "headpop"
		local loud = LOUD[kind] or 1
		-- (A round off a surface rings at 1550 Hz and up to 400 more, a new draw each time: rax/sfx.mjs:3049. Five renders of it.)
		if kind == "ricochet" then
			local n = math.random(0, 4)
			if n < 4 and heard["ricochet" .. n] then kind = "ricochet" .. n end
		end
		Audio.play(kind, { at = at, volume = loud, speed = if step then 2 ^ (STEPS[step % #STEPS + 1] / 12) else 1,
			ref = if gore then 4 else 2, rolloff = if gore then 1 else 1.4, life = 1, wait = wait })
	end
	-- 🔈 A sound of this body's own, heard in the head. One with no sample yet is silent.
	-- (A sample is stored at one loudness, so each is played at its own level beside the shot's: its peak as
	-- sounds.mjs renders it over the shot's 0.122, times the shot's 0.7 here. Not heard yet beside rax.)
	local QUIET = { jump = 0.81, doubleJump = 0.53, land0 = 0.18, land1 = 0.26, land2 = 0.34, crouchDown = 0.18, crouchUp = 0.21,
		footLeft = 0.21, footRight = 0.21, eyeClick = 0.12, focusTone = 0.14 }
	local function cue(kind, volume, speed)
		if heard[kind] then Audio.play(kind, { volume = (volume or 1) * (QUIET[kind] or 1), speed = speed or 1, life = 1 }) end
	end
	local run, ranAt = 0, 0
	local Gore = require(script.Parent:WaitForChild("Gore"))
	-- ✴️ The muzzle's flare (rax/view.mjs:4798, 8031): a star of eight points across the barrel, 0.36 m wide, and a
	-- point ahead to 0.15 m, white going amber. The SMG's is three quarters of the size and lasts 85 ms.
	local function flare(at, way)
		local star = Instance.new("Model")
		local born, bars = os.clock(), {}
		for i = 0, 4 do
			local p = Instance.new("Part")
			p.Material, p.Color = Enum.Material.Neon, Color3.fromHex("ffffec")
			p.Anchored, p.CanCollide, p.CanQuery, p.CanTouch, p.CastShadow = true, false, false, false, false
			p.Parent = star
			bars[i + 1] = p
		end
		star.Parent = workspace
		pcall(function() require(script.Parent.Light).flash(at, 0.085) end) -- (the light a muzzle throws: client/Light.luau)
		local face = CFrame.lookAlong(at, way)
		local conn
		conn = game:GetService("RunService").RenderStepped:Connect(function()
			local age = (os.clock() - born) / 0.085
			if age >= 1 then
				conn:Disconnect()
				star:Destroy()
				return
			end
			local size, color = 0.75 * (1 - age * age) * (1 / 0.3), Color3.fromHex("ffffec"):Lerp(Color3.fromHex("ffaa36"), age)
			for i = 1, 4 do
				bars[i].Size, bars[i].Color = Vector3.new(0.36 * size * (if i % 2 == 1 then 1 else 0.62), 0.03 * size, 0.02 * size), color
				bars[i].CFrame = face * CFrame.new(0, 0, -0.025 * size) * CFrame.Angles(0, 0, (i - 1) * math.pi / 4)
			end
			bars[5].Size, bars[5].Color = Vector3.new(0.03 * size, 0.03 * size, 0.15 * size), color
			bars[5].CFrame = face * CFrame.new(0, 0, -0.075 * size)
		end)
	end
	-- 🟡 Rounds, as this screen sees them (rax/match.mjs stepBullets, the same rule the room flies them by):
	-- straight at 32 m/s, off every surface, ended by a body. The room says when one is truly gone.
	-- (`mine`: this screen's own rounds the room has not answered yet, oldest first. shared/Ahead.luau)
	local rounds, mine = {}, require(shared:WaitForChild("Ahead")).queue()
	local function fly(from, way, id, by)
		local part = Instance.new("Part")
		part.Name, part.Shape, part.Size = "Round", Enum.PartType.Ball, Vector3.new(0.45, 0.45, 0.45)
		part.Material, part.Color = Enum.Material.Neon, Color3.fromHex("ffe066")
		part.Anchored, part.CanCollide, part.CanQuery, part.CanTouch, part.CastShadow = true, false, false, false, false
		part.Position, part.Parent = from, workspace
		local r = { part = part, at = from, v = way * Feel.ROUND, bounces = 0, born = os.clock(), by = by, id = id }
		table.insert(rounds, r)
		return r
	end
	local function gone(r)
		local at = table.find(rounds, r)
		if at then table.remove(rounds, at) end
		r.part:Destroy()
	end
	game:GetService("RunService").RenderStepped:Connect(function(dt)
		local now, heads = os.clock(), workspace:FindFirstChild("Heads")
		-- (A round of this screen's own that the room has left unanswered two seconds is taken back.)
		for _, r in mine.stale(now) do
			if r then gone(r) end
		end
		for i = #rounds, 1, -1 do
			local r, left = rounds[i], Feel.ROUND * dt
			local params = RaycastParams.new()
			params.IgnoreWater = true
			params.FilterDescendantsInstances = if now - r.born < 0.25 and r.by then { r.by } else {}
			local dead = now - r.born > 20
			while left > 0.01 and not dead do
				local way = r.v.Unit
				local hit = workspace:Raycast(r.at, way * left, params)
				if not hit then
					r.at += way * left
					break
				end
				local model = hit.Instance:FindFirstAncestorOfClass("Model")
				local horde, bodies = workspace:FindFirstChild("Horde"), workspace:FindFirstChild("Bodies")
				if (heads and hit.Instance:IsDescendantOf(heads)) or (horde and hit.Instance:IsDescendantOf(horde)) or (bodies and hit.Instance:IsDescendantOf(bodies)) then
					-- (A head: the room says whether the round stays in it.)
					left -= (hit.Position - r.at).Magnitude + 0.5
					r.at = hit.Position + way * 0.5
				elseif model and model:FindFirstChildOfClass("Humanoid") then
					dead = true
				else
					left -= (hit.Position - r.at).Magnitude
					r.at = hit.Position + hit.Normal * 0.05
					r.v -= 2 * r.v:Dot(hit.Normal) * hit.Normal
					r.bounces += 1
					dead = r.bounces > 16
				end
			end
			if dead or r.at.Y < -200 or r.at.Magnitude > 4000 then gone(r) else r.part.Position = r.at end
		end
	end)
	-- 🔒 The safety's click (rax/client.mjs:8516): no oftener than every 140 ms. The card flashes from it (Card.luau).
	local function click(now)
		if now - clickAt < Feel.CLICK_EVERY then return end
		clickAt = now
		player:SetAttribute("Safety", now)
		if heard.safetyClick then sound("safetyClick") end -- (rax/sfx.mjs:2804)
	end
	-- 💥 A thrown gun gone off (rax/view.mjs:2554, 9920): a yellow cube, from 0.2 m across to 1.7 m in 180 ms.
	-- Not here: the bits of the gun and the flame chips thrown from it (view.mjs:3789).
	local function blast(at)
		local cube, born = Instance.new("Part"), os.clock()
		cube.Material, cube.Color = Enum.Material.Neon, Color3.fromHex("ffff00")
		cube.Anchored, cube.CanCollide, cube.CanQuery, cube.CanTouch, cube.CastShadow = true, false, false, false, false
		cube.Size, cube.Position, cube.Parent = Vector3.one * 0.2 * METRE, at, workspace
		local conn
		conn = Run.RenderStepped:Connect(function()
			local age = (os.clock() - born) / 0.18
			if age > 1 then
				conn:Disconnect()
				cube:Destroy()
				return
			end
			cube.Size = Vector3.one * (0.2 + age * 1.5) * METRE
		end)
	end
	shot.OnClientEvent:Connect(function(kind, at, who, step, way, id, stamp)
		if kind == "gone" then
			for _, r in rounds do
				if r.id == at then gone(r) break end
			end
			return
		end
		-- ⏩ The room answers every round asked of it, in the order asked (server/Arms.luau): "shot" with its number,
		-- or to its asker alone "safety" or "no". One the room did not fire is taken back from this screen.
		if kind == "safety" or kind == "no" then
			local r = mine.pop()
			if r then gone(r) end
			if kind == "safety" then click(os.clock()) end
			return
		end
		if kind == "throw" then
			if heard.toss then sound("toss", if typeof(at) == "Vector3" then at else nil) end -- (rax/sfx.mjs:2898)
			return
		end
		if kind == "blast" then
			if typeof(at) == "Vector3" then blast(at) end
			-- (The room's air dips under it, and it is heard across the room: rax/sfx.mjs:2514)
			if heard.blast then sound("blast", if typeof(at) == "Vector3" then at else nil) end
			Audio.duck()
			return
		end
		if kind == "gib" then
			-- (A zombie shot dead: its blood and meat, and its stump's, and the soft pop. rax/client.mjs:9067 gibBurst 0.8)
			-- (at: its middle. who: the round's way. step: the part torn off, if one was. way: its trunk.)
			-- (And a body a round ended, server/Arms.luau ended: the same burst and pop, rax/client.mjs:9070, with nothing
			-- torn off it by the room. Its own screen is on its way to the ring by then: client/Midlife.luau.)
			Gore.zombie(at, who)
			if typeof(step) == "Instance" then Gore.bleed(step, 3.2) end
			if typeof(step) == "Instance" and typeof(way) == "Instance" then Gore.bleed(way, 3.2) end
			sound("headpop", at)
			Audio.duck() -- (the room's air dips under a gib burst: rax/sfx.mjs:3201)
			-- (The shooter hears the kill: 330 Hz, then 247. rax/sfx.mjs hitDing)
			if id == player and heard.killDing then sound("killDing") end
			return
		end
		-- 🩸 A body ended by a body (server/Arms.luau ended). rax's whole room hears the frag, a low note falling, and a
		-- round to the head, two notes (rax/sfx.mjs:2791, 3056): neither is placed. One with no sample yet is silent.
		-- (who: the body ended. id: the one who did it, when that is another.) Its pad taps (rax/rumble.mjs:61).
		if kind == "frag" or kind == "headshot" then
			if heard[kind] then sound(kind) end
			if kind == "frag" and id == player then Rumble.frag() end
			return
		end
		if kind == "shot" and typeof(way) == "Vector3" then
			-- (This screen's own round is already flying, and its flare was seen as it left: it takes the room's number
			-- for it, and is not flared a second time a round trip late.)
			if who == player then
				local r = mine.pop()
				-- (One this screen had nothing to show for, or gave up on, is shown from the room's word as another's is.)
				if r then
					r.id = id
				else
					flare(at, way)
					fly(at, way, id, who.Character)
				end
			else
				flare(at, way)
				fly(at, way, id, who and who.Character)
			end
		end
		if kind == "shot" and who == player then return end
		if kind == "shot" and heard.shot then
			-- 🎼 Another's report is heard in its place in time, by the stamp its own trigger gave it (shared/Notes.luau):
			-- a run of rounds climbs its arpeggio as evenly as it was fired. The flash and the round are seen as they come.
			local from = if typeof(at) == "Vector3" then at else nil
			require(script.Parent:WaitForChild("Notes")).book(who, stamp, function(wait) sound("shot", from, step, wait) end, true)
			return
		end
		if heard[kind] then sound(kind, if typeof(at) == "Vector3" then at else nil, if kind == "shot" then step else nil) end
	end)

	-- The shooter sees the shot at once. The server does the harm, and shows it to the others.
	-- fresh: the trigger was pulled for this, and is not held from the round before.
	local function shoot(fresh)
		local body, now = player.Character, os.clock()
		-- 🚀 A Rox in the hand (client/Rox.luau): each fresh pull asks the room for one rocket, and a held trigger for
		-- none (rax/raxette.mjs:205). A rox has no safety (match.mjs:1803).
		local rox = body and body:FindFirstChild("Rox")
		if rox then
			if fresh then require(script.Parent:WaitForChild("Rox")).pull(rox, cast) end
			return
		end
		local tool = body and body:FindFirstChild(Feel.GUN)
		if not tool then return end
		-- 🤾 An empty gun is thrown by a fresh pull, and not by a trigger still held (rax/match.mjs:1797). The room throws it.
		-- (What is left is the room's count less the rounds it has not answered yet: the last of a magazine is not
		-- fired twice over on this screen while word of it is on the wire.)
		local empty = (player:GetAttribute("Rounds") or Feel.CLIP) - mine.count() <= 0
		if empty and not fresh then return end
		-- 🔒 The safety is the room's (server/Arms.luau safe; rax/client.mjs:10366, 10420): with it on a fresh pull only
		-- clicks, and a trigger held through it fires nothing until it has been let go. An empty gun has no safety.
		if not empty and shared:GetAttribute("Safe") then
			safeHeld = true
			if fresh then click(now) end
			return
		end
		if not empty and (safeHeld or now - last < Feel.EVERY) then return end
		if not empty then last = now end
		local camera = workspace.CurrentCamera
		local from, way = camera.CFrame.Position, camera.CFrame.LookVector * Feel.FAR
		local hit = cast(from, way, false)
		local to, barrel, horde = if hit then hit.Position else from + way, tool:FindFirstChild("Barrel"), workspace:FindFirstChild("Horde")
		-- 🔫 The round leaves the barrel's end, where the gun is in this player's own hands (rax/world.mjs
		-- muzzleOf: the face that reaches furthest forward). The server has the body but not its pose, so it is told.
		local muzzle = if barrel then (barrel.CFrame * CFrame.new(0, 0, -barrel.Size.Z / 2)).Position else nil
		-- 🎯 A lock's round goes to its target, and leads a head (client/Lock.luau; rax/match.mjs:1864 lockAim, :1061 for a throw).
		local locked = Lock.aim(muzzle, if empty then Feel.THROW else Feel.ROUND, empty)
		if locked then to = locked end
		if empty then
			shot:FireServer(to, muzzle, true, hit ~= nil or locked ~= nil) -- (and whether the eye's line met anything: the throw's lift)
			return
		end
		shot:FireServer(to, muzzle, nil, nil, workspace:GetServerTimeNow()) -- (and when: server/Arms.luau spaces rounds by it)
		if muzzle and (to - muzzle).Magnitude > 0.1 then
			mine.push(fly(muzzle, (to - muzzle).Unit, nil, body), now)
			flare(muzzle, (to - muzzle).Unit)
		else
			mine.push(false, now) -- (nothing to show, but the room's answer to it is still counted)
		end
		kicked = now
		-- 📳 The pad (rax/rumble.mjs:49, client.mjs:5982): every round of an SMG is rax's `auto` kick, 45 ms, 0.55 in the
		-- right trigger, 0.22 in the heavy motor and 0.48 in the light one.
		Rumble.shot(true)
		run = if now - ranAt < 0.4 then run + 1 else 0
		ranAt = now
		sound("shot", nil, run)
		player:SetAttribute("Shot", now) -- (for the pulse: Hud.luau)
		if hit and horde and hit.Instance:IsDescendantOf(horde) then flash = now end
	end

	-- A touch screen fires with the tool's own tap.
	local armed = setmetatable({}, { __mode = "k" })
	local function arm(tool)
		if armed[tool] or not tool:IsA("Tool") or (tool.Name ~= Feel.GUN and tool.Name ~= "Rox") then return end
		armed[tool] = true
		tool.Activated:Connect(function()
			if Input.PreferredInput.Name == "Touch" then
				if Lock.tap() then return end -- (a tap on a target takes it: the eye turns to it, and then the round. rax/client.mjs:6729)
				safeHeld = false -- (each tap is its own pull)
				shoot(true)
			end
		end)
	end
	local function watch(body)
		body.ChildAdded:Connect(arm)
		for _, child in body:GetChildren() do arm(child) end
	end
	player.CharacterAdded:Connect(watch)
	if player.Character then watch(player.Character) end

	-- The pad as it is now: both sticks, both triggers, and which of Y, L3 and A are down.
	-- The buttons are read here and not from events, which a console can keep for itself.
	local function pad()
		local look, move, lt, rt, down = Vector3.zero, Vector3.zero, 0, 0, {}
		local pads = Input:GetConnectedGamepads()
		if #pads > 0 then
			for _, input in Input:GetGamepadState(pads[1]) do
				local key = input.KeyCode
				if key == Enum.KeyCode.Thumbstick2 then look = input.Position
				elseif key == Enum.KeyCode.Thumbstick1 then move = input.Position
				elseif key == Enum.KeyCode.ButtonL2 then lt = input.Position.Z
				elseif key == Enum.KeyCode.ButtonR2 then rt = input.Position.Z
				elseif input.UserInputState == Enum.UserInputState.Begin then down[key.Name] = true end
			end
		end
		return look, move, lt, rt, down
	end
	-- 🎮 The sticks are read as rax reads them (shared/Pad.luau; rax/controller.mjs:181, 244): a round dead zone,
	-- 0.10 on the left and 0.08 on the right until a stick's own rest is learned, and full at 0.97.
	local Pad = require(shared:WaitForChild("Pad"))
	local rests, turnHeld = { Pad.rest(), Pad.rest() }, 0

	-- 👁️ Into the body's own eye, with its click (rax/client.mjs:8305 eyeClick: sfx.ringMove(0)); and out behind
	-- it, the kite at its launch length (client.mjs:9456).
	local function toEye()
		boom, wheelZoom = 0, 0
		cue("eyeClick")
	end
	local function toKite() boom, wheelZoom = Feel.BOOM, 0 end
	local function flip()
		if boom < Feel.BOOM_NEAR then toKite() else boom, wheelZoom = 0, 0 end
	end
	-- 🚶 How much of the run a reach of the stick is (rax/controller.mjs:173 gait): within a reach the pace holds,
	-- and from rest it comes up to the walk at once.
	local function ease(from, to, t)
		t = math.clamp(t, 0, 1)
		return from + (to - from) * t * t * (3 - 2 * t)
	end
	local function gait(reach)
		local walk, jog, join = Feel.WALK, Feel.JOG, Feel.GAIT_JOIN
		return if reach < walk[1] then ease(0, walk[2], reach / join)
			elseif reach < jog[1] then ease(walk[2], jog[2], (reach - walk[1]) / join)
			else ease(jog[2], 1, (reach - jog[1]) / join)
	end
	-- 🤏 Two camera fingers (rax/client.mjs:8349 pinchBoom). `amount`: the log of how much further apart they went.
	-- One that crosses between the eye and behind is caught there until the fingers lift.
	local function pinched(amount)
		if caught then return end
		if boom < Feel.BOOM_NEAR then
			if amount < 0 and wheelZoom <= 0 then
				toKite()
				cue("eyeClick")
				caught = true
			else
				wheelZoom = math.clamp(wheelZoom + amount * Feel.PINCH_LENS, 0, 1) -- (a closed lens opens first)
			end
			return
		end
		boom = math.clamp(boom * math.exp(-amount * Feel.PINCH_LINE), Feel.BOOM, Feel.BOOM_FAR)
		if amount > 0 and boom <= Feel.BOOM + 0.003 then
			toEye()
			caught = true
		end
	end

	-- The dash: a low hop at one speed, the way the stick is tilted. Only from the ground.
	local function dash(right, ahead)
		local body = player.Character
		local human, root = body and body:FindFirstChildOfClass("Humanoid"), body and body:FindFirstChild("HumanoidRootPart")
		if not owned or not human or not root or human.FloorMaterial == Enum.Material.Air or body:GetAttribute("Riding") then return end
		local way = Vector3.new(math.cos(yaw) * right - math.sin(yaw) * ahead, 0, -math.sin(yaw) * right - math.cos(yaw) * ahead)
		if way.Magnitude < 0.01 then return end
		dashWay, dashFrom = way.Unit, os.clock()
		human:ChangeState(Enum.HumanoidStateType.Freefall)
		root.AssemblyLinearVelocity = dashWay * Feel.DASH + Vector3.new(0, Feel.DASH_LIFT, 0)
	end

	-- The second jump, anytime before landing.
	local function again()
		local body = player.Character
		local human, root = body and body:FindFirstChildOfClass("Humanoid"), body and body:FindFirstChild("HumanoidRootPart")
		if not human or not root or not spare or human.FloorMaterial ~= Enum.Material.Air then return end
		if body:GetAttribute("Riding") then return end -- (on a board jump is the board's: client/Board.luau)
		if human:GetState() == Enum.HumanoidStateType.Swimming then return end
		if (body:GetAttribute("Wings") or 0) > 0 then return end -- (🦋 with whole wings on, jump in the air is a flap: rax/footwork.mjs:170, client/Wings.luau)
		spare = false
		local v = root.AssemblyLinearVelocity
		root.AssemblyLinearVelocity = Vector3.new(v.X, Feel.LIFT, v.Z)
		cue("doubleJump") -- (a puff and two rising notes: rax/sfx.mjs:2455, client.mjs:11375)
	end

	Input.InputBegan:Connect(function(input, taken)
		if not owned then return end
		local key = input.KeyCode
		if (input.UserInputType == Enum.UserInputType.MouseButton1 or key == Enum.KeyCode.F or key == Enum.KeyCode.E) and not taken then
			shoot(true)
		elseif taps[key.Name] and not taken then
			-- The same key twice in a quarter second.
			local now = os.clock()
			if tapped == key and now - tappedAt < Feel.TAP then
				tapped = nil
				dash(taps[key.Name][1], taps[key.Name][2])
			else
				tapped, tappedAt = key, now
			end
		elseif key == Enum.KeyCode.Space and not taken then
			again()
		end
	end)
	-- 🖱️ The wheel (rax/client.mjs:9419-9476, a body with a kite). Up is toward what is looked at.
	--   in the eye    a notch closes the lens by 0.45, and opens it. The lens come open clicks into the eye. From an
	--                 open lens a notch back launches the kite, with 2.4 m of line
	--   behind        a notch is the line shorter or longer by e^(74 / 250), between 2.4 m and 14 m. In from the launch
	--                 length folds the kite: the eye, with its click. A notch from further out stops at the launch length
	--   the latch     clicked into the eye by a quick wheel, the same way on does nothing until the wheel has rested
	--                 180 ms; the other way lets go at once (client.mjs:9422, 9438)
	-- (A wheel here gives whole notches, so every turn of it is rax's quick one: a notch is 100 of rax's pixels.)
	Input.InputChanged:Connect(function(input)
		if not owned or input.UserInputType ~= Enum.UserInputType.MouseWheel or input.Position.Z == 0 then return end
		local now, turn = os.clock(), input.Position.Z
		local rested = now - wheelLast > Feel.WHEEL_GAP
		-- 🖐️ A pad under two fingers is not a wheel (rax/client.mjs:7684-7699 notePointerKind, :9410-9412). A wheel
		-- turns in whole notches, and up is in. A pad sends a run of small parts of one, and rax leaves its
		-- way alone: the fingers push the picture, so fingers up is in, which arrives here with the other
		-- sign. It also moves the camera by as much as the fingers moved, with no notch and no latch.
		-- A run keeps the kind it began with (rax's `continuing`), so a pad's one whole-number step is still a pad.
		local fine = math.abs(turn - math.round(turn)) > 0.001
		if rested then padRun = fine elseif fine then padRun = true end
		local clicks, push
		if padRun then
			clicks = math.clamp(-turn, -4, 4)
			push = math.clamp(-turn * 100, -120, 120)
		else
			clicks, push = math.sign(turn) * math.clamp(math.round(math.abs(turn)), 1, 4), math.clamp(turn * 100, -120, 120)
		end
		if rested then latched = false end
		wheelSpeed = if rested then math.abs(push) else wheelSpeed * 0.6 + math.abs(push) * 0.4
		local flick = not padRun and wheelSpeed >= 24
		wheelLast = now
		if latched and push < 0 then latched = false end
		if latched then return end
		if boom < Feel.BOOM_NEAR then
			local had = wheelZoom
			wheelZoom = math.clamp(had + clicks * Feel.WHEEL_LENS, 0, 1)
			if had > 0 and wheelZoom == 0 then
				toEye()
				latched = flick
			elseif push < 0 and had < 0.001 then
				toKite()
			end
			return
		end
		local hung = boom
		boom = math.clamp(hung * math.exp(-clicks * Feel.WHEEL_LINE), Feel.BOOM, Feel.BOOM_FAR)
		if push > 0 and boom <= Feel.BOOM + 0.003 and hung <= Feel.BOOM + 0.003 then
			toEye()
			latched = flick
		end
	end)
	-- 📱 The glass (rax/INPUT.md 8.2, controller.mjs:166): a finger that did not begin on a cap, the stick or a
	-- button turns the eye, 0.45 degrees a pixel, divided by the lens as every turn is. Two such fingers pinch.
	Input.TouchStarted:Connect(function(touch, taken)
		if owned and not taken then fingers[touch] = touch.Position end
	end)
	Input.TouchMoved:Connect(function(touch)
		local from = fingers[touch]
		if not from then return end
		local at = touch.Position
		fingers[touch] = at
		local other
		for finger, place in fingers do
			if finger ~= touch then other = place end
		end
		if other then
			local wide = (Vector2.new(at.X, at.Y) - Vector2.new(other.X, other.Y)).Magnitude
			if spread and spread > 1 and wide > 1 then pinched(math.log(wide / spread)) end
			spread = wide
			return
		end
		if not owned then return end
		yaw -= rad((at.X - from.X) * Feel.FINGER / lens)
		pitch = math.clamp(pitch - rad((at.Y - from.Y) * Feel.FINGER / lens), rad(-85), rad(85))
	end)
	Input.TouchEnded:Connect(function(touch)
		fingers[touch], spread = nil, nil
		if next(fingers) == nil then caught = false end
	end)

	-- The eye becomes ours, and goes back to Roblox.
	local function take(camera, human)
		local x, y = camera.CFrame:ToOrientation()
		yaw, pitch, kick, lens, broke = y, x, 0, 1, true
		Input.MouseIconEnabled, human.AutoRotate = false, false
		pcall(function() game:GetService("StarterGui"):SetCoreGuiEnabled(Enum.CoreGuiType.Backpack, false) end)
	end
	local function give(camera)
		-- (Given back, the view is still rax's 85 degrees on the screen's shorter side: rax/project.mjs:43, 281.)
		local size = camera.ViewportSize
		camera.CameraType = Enum.CameraType.Custom
		camera.FieldOfView = math.min(120, math.deg(2 * math.atan(math.tan(rad(Feel.FOV) / 2) / math.min(1, size.X / math.max(1, size.Y)))))
		Gait.look.lens, Gait.look.first = 1, false
		table.clear(fingers)
		Input.MouseIconEnabled, Input.MouseBehavior = true, Enum.MouseBehavior.Default
		for shoulder, base in bases do shoulder.C0 = base end
		local body = player.Character
		local human = body and body:FindFirstChildOfClass("Humanoid")
		if human then human.AutoRotate = true end
		if not body then return end
		for _, part in body:GetDescendants() do
			if part:IsA("BasePart") or part:IsA("Decal") then part.LocalTransparencyModifier = 0 end
		end
	end

	Run:BindToRenderStep("RaxGun", Enum.RenderPriority.Last.Value, function(dt)
		local camera, body = workspace.CurrentCamera, player.Character
		local human = body and body:FindFirstChildOfClass("Humanoid")
		local root, head = body and body:FindFirstChild("HumanoidRootPart"), body and body:FindFirstChild("Head")
		local tool = body and body:FindFirstChild(Feel.GUN)
		gui.Enabled = tool ~= nil or (body ~= nil and body:FindFirstChild("Rox") ~= nil) -- (🚀 a Rox is aimed by the same mark)
		local own = human ~= nil and root ~= nil and head ~= nil and human.Health > 0
		if own ~= owned then
			owned = own
			if own then take(camera, human) else give(camera) Lock.rest() end
		end
		if not own then return end

		local look, move, lt, rt, down = pad()
		-- (Each stick past its own dead zone, its reach 0 to 1: the left is the walk's, the right the eye's.)
		local restX, restY, dead = Pad.settle(rests[1], move.X, move.Y, 1, dt * 60)
		local moveX, moveY = Pad.stick(restX, restY, dead, Pad.OUTER)
		restX, restY, dead = Pad.settle(rests[2], look.X, look.Y, 2, dt * 60)
		local lookX, lookY = Pad.stick(restX, restY, dead, Pad.OUTER)
		-- Y: a tap changes the view, whatever the left stick is doing. Held longer, the stick reels the camera.
		local now = os.clock()
		if down.ButtonY and not was.ButtonY then
			yDown, yFrom = now, boom
		elseif was.ButtonY and not down.ButtonY and yDown then
			if now - yDown < 0.35 then
				boom = yFrom
				-- (A tap uses a vehicle first: INPUT.md:174. On a board it steps off: INPUT.md:97, client/Board.luau.)
				if body:GetAttribute("Riding") then Io.ask("off") else flip() end
			end
			yDown = nil
		end
		if down.ButtonL3 and not was.ButtonL3 and not down.ButtonR3 then dash(moveX, moveY) end -- (both sticks in is the debug layer)
		if down.ButtonA and not was.ButtonA then again() end
		-- (R3 is a second A, INPUT.md:400: the jump Roblox gives A, and the second jump. Not with L3 in: that is the debug layer.)
		if down.ButtonR3 and not was.ButtonR3 and not down.ButtonL3 and not body:GetAttribute("Riding") then
			if human.FloorMaterial ~= Enum.Material.Air then human.Jump = true else again() end
		end
		was = down
		-- 🔫 The gun's kick (rax/view.mjs:7736, armory.mjs smg): back 0.02 m by |sin(14·t)|, t a half sine of 0.12 over
		-- 170 ms, and no turn. The hand holds the grip, so the arm goes with it.
		local grip = tool and body:FindFirstChild("RightGrip", true)
		if grip and grip:IsA("Weld") and grip.Part0 then
			gripBase[grip] = gripBase[grip] or grip.C0
			local f, muzzleEnd = (now - kicked) / 0.17, tool:FindFirstChild("Barrel")
			local back = if f < 1 then 0.02 * math.abs(math.sin(14 * 0.12 * math.sin(math.pi * f))) * METRE else 0
			grip.C0 = if back > 0 and muzzleEnd then CFrame.new(grip.Part0.CFrame:VectorToObjectSpace(-muzzleEnd.CFrame.LookVector * back)) * gripBase[grip] else gripBase[grip]
		end
		-- The lens. LT is analog, and the other mouse button or Z gives the full pressure.
		-- (The pressure is the trigger's own from 0.06 up, rax/client.mjs:1176, 1200. LT takes a lens the wheel left
		-- closed, and its release opens it, :1179; otherwise the lens is as far closed as the further of the two, :1197.)
		local squeeze = if lt > Feel.LENS_START then lt else 0
		if squeeze > 0 then wheelZoom = 0 end
		if Input:IsMouseButtonPressed(Enum.UserInputType.MouseButton2) or Input:IsKeyDown(Enum.KeyCode.Z) then squeeze = 1 end
		squeeze = math.max(squeeze, wheelZoom)
		-- 📳 The lens taken up is felt once, in the left trigger: past 0.16 of its pressure, and again after it has been under 0.06 (rax/client.mjs:1204).
		local pressure = math.max(lt, squeeze)
		if pressure > 0.16 and not zoomed then
			zoomed = true
			Rumble.zoom()
		elseif pressure < 0.06 then zoomed = false end
		local open = lens
		lens += (1 + (Feel.LENS - 1) * squeeze - lens) * (1 - math.exp(-math.min(0.1, dt) * 9))
		-- 🔎 The lens closing is heard: a rising sine at each twelfth of a zoom, 410 Hz to 870, no oftener than every
		-- 65 ms (rax/client.mjs:1208, sfx.mjs:1782 focusPeering).
		if lens > open and math.floor((lens - 1) * 12) > math.floor((open - 1) * 12) and now >= peerAt then
			peerAt = now + 0.065
			cue("focusTone", 1, 1 + 460 / 410 * (lens - 1) / (Feel.LENS - 1))
		end
		local raise = math.clamp((lens - 1) / (Feel.AIM_FULL - 1), 0, 1)

		-- The right stick turns the eye, and the lens divides the turn (rax/client.mjs:10482-10494). Nothing of it is
		-- smoothed: the stick's place is the turn's speed, at once.
		--   the curve   the stick's reach is raised to 1.6, so a small tilt is a slow turn (controller.mjs:189)
		--   the rim     hard across, past 0.92 of its travel before the curve, the turn across grows over a quarter
		--               of a second to twice, as a smooth step, and is back the moment the stick comes in. Up and
		--               down are never more
		--   a long frame counts as a tenth of a second at the most
		local x, y = Pad.curve(lookX, lookY)
		local turned = math.min(0.1, dt)
		turnHeld = Pad.held(turnHeld, lookX, dt)
		local free = if Lock.target then 0 else 1 -- (locked, the right stick does not turn the eye: rax/client.mjs:10478)
		yaw -= rad(x * Feel.YAW * Pad.boost(turnHeld) * turned / lens) * free
		pitch += rad(y * Feel.PITCH * turned / lens) * free
		if Input.PreferredInput.Name == "KeyboardAndMouse" then
			Input.MouseBehavior = Enum.MouseBehavior.LockCenter
			local moved = Input:GetMouseDelta()
			yaw -= rad(moved.X * Feel.MOUSE / lens)
			pitch -= rad(moved.Y * Feel.MOUSE / lens)
		end
		pitch = math.clamp(pitch, rad(-85), rad(85))
		-- 🎯 The lock reads its controls and turns the eye to its target (client/Lock.luau; rax/client.mjs:10590).
		-- `due`: a tap on the glass has brought the eye on to its target, and its one round is due.
		local due
		yaw, pitch, due = Lock.step(dt, yaw, pitch)
		if due then
			safeHeld = false
			shoot(true)
		end

		-- Y held: the left stick reels the kite, and the body waits (rax/client.mjs:10065, 8310 stickCameraZoom).
		-- Ahead is in: the line shorter by e^2.6 a second, and at the launch length the kite folds into the eye,
		-- with its click, where the stick waits 140 ms. In the eye, back launches the kite; with a gun in hand
		-- ahead closes the lens, by 1.55 a second, and back opens it again.
		local push = moveY
		if yDown and now - yDown >= 0.35 and math.abs(push) > 0.15 and now >= eyeUntil then
			local step = math.min(0.1, dt)
			if boom >= Feel.BOOM_NEAR then
				boom = math.clamp(boom * math.exp(-push * Feel.REEL * step), Feel.BOOM, Feel.BOOM_FAR)
				if push > 0 and boom <= Feel.BOOM + 0.003 then
					toEye()
					eyeUntil = now + Feel.REEL_EYE
				end
			elseif push < 0 and wheelZoom == 0 then
				toKite()
			elseif tool or (push < 0 and wheelZoom > 0) then
				local had = wheelZoom
				wheelZoom = math.clamp(had + push * Feel.REEL_LENS * step, 0, 1)
				if had > 0 and wheelZoom == 0 then
					toEye()
					eyeUntil = now + Feel.REEL_EYE
				end
			end
		end
		local first = boom < Feel.BOOM_NEAR

		-- RT fires from the break for as long as it is held, until it comes back under the reset.
		local pulled = false
		if not broke and rt > Feel.BREAK then
			broke, pulled = true, true
		elseif broke and rt < Feel.RESET then
			broke = false
		end
		local button = Input:IsMouseButtonPressed(Enum.UserInputType.MouseButton1) or Io.down.use == true -- (F and E are the button: INPUT.md:622)
		if rt <= Feel.RESET and not button then safeHeld = false end -- (rax/client.mjs:10367)
		-- (📱 The Fire cap: a press is a pull, and held it goes on as a held trigger does.)
		if Input.PreferredInput.Name == "Touch" and Io.pressed.use then shoot(true) elseif broke or button then shoot(pulled) end

		-- 🚶 The pace (rax/INPUT.md 8.3). The run is 10 m/s, and ducked on the ground it is 5 (lib/pmove.mjs:17, 113).
		--   the stick   its reach is rax's circle (dead to 0.10, full at 0.97: controller.mjs:163, 201), and the reach
		--               is one of three paces (`gait`, above). Roblox's own controls walk by the stick's raw length, so
		--               past the dead circle the body is told its way here, whole, and the pace is all in WalkSpeed
		--               (Humanoid:Move each frame from a render step, as its reference says to)
		--   the keys    run; Alt walks, at the ducked pace (client.mjs:11100)
		--   the gun up  0.45 of the pace with the lens at 2.2, eased from none: only with a gun in hand, not a lens
		--               closed over empty hands (client.mjs:11069)
		--   the air     rax's air keeps the speed it left the ground with and takes almost none from the stick
		--               (lib/pmove.mjs:141 promode). A Humanoid's air goes to WalkSpeed, so in the air the pace
		--               stays the one the feet left with.
		local ground, riding = human.FloorMaterial ~= Enum.Material.Air, body:GetAttribute("Riding") == true
		local tilt = math.sqrt(moveX * moveX + moveY * moveY)
		local reeling = yDown ~= nil and now - yDown >= 0.35
		local share = if tilt > 0 then gait(tilt) elseif Input:IsKeyDown(Enum.KeyCode.LeftAlt) or Input:IsKeyDown(Enum.KeyCode.RightAlt) then Feel.DUCK_PACE / Feel.PACE else 1
		local pace = (if Gait.look.duck and ground then Feel.DUCK_PACE else Feel.PACE) * share * (if tool then 1 - (1 - Feel.AIM_PACE) * raise else 1)
		if player:GetAttribute("Shop") then pace *= 0.5 end -- (🛍️ the Gib Shop's aisle is walked at half the pace, 5 m/s and 2.5 ducked: rax/world.mjs:1191)
		if ground then launch = if human.MoveDirection.Magnitude > 0.01 then pace else nil end
		human.WalkSpeed = if reeling then 0 elseif ground then pace else launch or pace
		if tilt > 0 and not reeling and not riding and not player:GetAttribute("Swimming") then
			local right, ahead = moveX / tilt, moveY / tilt
			human:Move(Vector3.new(math.cos(yaw) * right - math.sin(yaw) * ahead, 0, -math.sin(yaw) * right - math.cos(yaw) * ahead))
		end
		if ground then spare = true end
		-- 🔈 The body's own sounds (rax/sfx.mjs, as client.mjs asks for them).
		--   jump      at the takeoff from the ground: a sine from 190 Hz up to 2.7 times that, and a puff (sfx.mjs:2440, client.mjs:1111)
		--   land      after more than 180 ms in the air, coming down faster than 1.5 m/s: harder by the fall, all of
		--             it at 14 m/s (sfx.mjs:2493, client.mjs:11700)
		--   crouch    knees down, knees up, on foot (sfx.mjs:2428, client.mjs:11378)
		--   footfall  each step on the ground, the left foot's note under the right's, louder by the pace
		--             (sfx.mjs:1959, gait.mjs:413). Not here: the wet accent on the off beat, and a step in the water or the snow.
		local state = human:GetState()
		if state == Enum.HumanoidStateType.Jumping and not leapt and not riding then cue("jump") end
		leapt = state == Enum.HumanoidStateType.Jumping
		if not ground then
			aloftAt, fallen = aloftAt or now, root.AssemblyLinearVelocity.Y * 0.3
		elseif aloftAt then
			if now - aloftAt > 0.18 and fallen < -1.5 and not riding and not player:GetAttribute("Swimming") then
				local hard = math.clamp(-fallen / 14, 0, 1)
				cue(if hard < 0.25 then "land0" elseif hard < 0.75 then "land1" else "land2")
			end
			aloftAt = nil
		end
		local low = Gait.look.duck == true
		if low ~= ducked and not riding then cue(if low then "crouchDown" else "crouchUp") end
		ducked = low
		local rig = Gait.own
		local going = if rig then math.sqrt(rig.vf * rig.vf + rig.vs * rig.vs) else 0
		local walking = rig ~= nil and ground and not riding and going > 0.12
		local foot = if rig then math.floor(rig.phase / math.pi) else nil
		if walking and strode ~= nil and foot ~= strode then
			local travel = math.min(1, going / 10)
			cue(if foot % 2 == 0 then "footLeft" else "footRight", (0.018 + 0.011 * travel) / 0.0235)
		end
		strode = foot
		if not root.Parent:GetAttribute("Riding") then root.CFrame = CFrame.new(root.Position) * CFrame.Angles(0, yaw, 0) end -- (a board turns its rider)
		-- A dash keeps its speed for as long as rax's hop lasts, or until it lands.
		if dashWay then
			local gone = os.clock() - dashFrom
			if gone > Feel.DASH_TIME or (gone > 0.12 and human.FloorMaterial ~= Enum.Material.Air) then
				dashWay = nil
			else
				root.AssemblyLinearVelocity = Vector3.new(dashWay.X * Feel.DASH, root.AssemblyLinearVelocity.Y, dashWay.Z * Feel.DASH)
			end
		end
		local turn = CFrame.Angles(0, yaw, 0) * CFrame.Angles(pitch, 0, 0)
		-- 👁️ Where the eye is. rax's is a point the step itself moves (rax/world.mjs:501 eyeHeight), and the drawn body
		-- bobs, leans and dips under it (view.mjs:8794). Here the head is a drawn part, so the eye's height is the
		-- head's with the joints at rest, over the root, and not where the pose has it: it does not dip on a
		-- landing or ride the hips' own bob. Ducked, on the ground, it is 0.5 m lower (lib/pmove.mjs:22, 23).
		-- Across the ground it is still the drawn head's, which keeps the chest under the chin. In a flip, on a
		-- board and in the pool it is the drawn head's altogether (trick-hud.mjs:227; view.mjs:5545).
		local eye = head.Position + Vector3.new(0, 0.2, 0)
		local j = if rig then rig.joints else nil
		if j and j.neck and not Gait.look.flip and not riding and not player:GetAttribute("Swimming") then
			local high = heights[j]
			if high == nil then
				local fine, y = pcall(function()
					return (j.root.C0 * j.root.C1:Inverse() * j.waist.C0 * j.waist.C1:Inverse() * j.neck.C0 * j.neck.C1:Inverse()).Position.Y
				end)
				high = if fine and typeof(y) == "number" and y == y and y > 0.5 and y < 8 then y else false
				heights[j] = high
			end
			if high then eye = Vector3.new(eye.X, root.Position.Y + high + 0.2 - (if ground then rig.low * 0.5 * METRE else 0), eye.Z) end
		end
		local dir, flat = turn.LookVector, CFrame.Angles(0, yaw, 0)
		Gait.look.pitch, Gait.look.raise = pitch, raise
		Gait.look.lens, Gait.look.first = lens, first -- (for the lens's squint: client/Post.luau)
		local at
		if first then
			-- 🚶 Through the body's own eye a walk is felt (rax/view.mjs:5524, 5560-5562): the eye rises and falls
			-- 0.03 m twice a stride and sways 0.022 m once, by how much of a stride there is (all of one from
			-- 5.5 m/s), on the legs' own clock an eighth of a stride on. Not at all in the air, at a stand or on
			-- a board, and less as the lens closes: none from 2.2.
			local amp, phase = if walking then rig.amp * (1 - raise) else 0, (if rig then rig.phase else 0) + math.pi / 4
			local bob = flat.RightVector * math.cos(phase) * Feel.BOB_SIDE * amp * METRE + Vector3.new(0, math.sin(2 * phase) * Feel.BOB_UP * amp * METRE, 0)
			-- 🫁 And the breath and the pulse (rax/gait.mjs:354 vitalLift): 2 mm with the breath at rest and 5 at
			-- full effort, and a beat of the heart under a millimetre to near three.
			if rig then
				heart = (heart + dt * rig.bpm / 60) % 1
				local effort = math.clamp((rig.bpm - 66) / 65, 0, 1)
				local lift = math.sin(2 * math.pi * rig.breath) * (0.002 + 0.003 * effort) + (1 - math.cos(2 * math.pi * heart)) ^ 4 / 16 * (0.0008 + 0.002 * effort)
				bob += Vector3.new(0, lift * METRE, 0)
			end
			-- 🎯 The head on to the sights (rax/view.mjs:5530, 5570-5576, sights.mjs:19): only with a gun in hand,
			-- eased as a smooth step of the gun's raise. It rolls 0.065 rad and goes 0.022 m along the look and
			-- 0.014 m aside.
			local sights = if tool then raise * raise * (3 - 2 * raise) else 0
			bob += dir * 0.22 * Feel.HEAD_LEAN * sights * METRE + flat.RightVector * 0.22 * Feel.HEAD_TILT * sights * METRE
			-- 👁️ Through its own eye the body is drawn, all but its head (rax/view.mjs:8795): the eye is 20 cm ahead
			-- of the neck, so looking down the chest is under the chin, the hands are in view and the legs stride
			-- out in front; and further ahead still the more it looks down, 12 cm more at straight down, so the
			-- eye is never inside the top of its own chest.
			local down = math.clamp(-pitch / rad(80), 0, 1)
			local ahead = flat.LookVector * (0.20 + 0.12 * down * down) * METRE
			at = CFrame.new(eye + ahead + bob) * turn * CFrame.new(SIGHT * (if tool then raise else 0)) * CFrame.Angles(0, 0, -Feel.HEAD_TILT * sights)
			-- 🤸 In a flip the view turns over with the body until it lands (rax/trick-hud.mjs:227 flipEye).
			if Gait.look.flip then at = CFrame.new(at.Position) * Gait.look.flip * at.Rotation end
			trail, trailBody, meet, out = nil, nil, nil, nil -- (out of the eye the line starts where it is asked to be: view.mjs:5611)
		else
			-- rax's third person (view.mjs 5579) is the POVkite's lens: the eye trails the head, and sits back along the look and a
			-- little over it, off the right shoulder. It looks at what the body's own sightline meets.
			-- 🎥 The spot the line hangs from follows the body a moment late (rax/view.mjs:5580-5592): by the body's
			-- speed over eleven whatever the frame took, along the step the body made in the frame; never more
			-- than 3 m behind. A body that went more than 8 m in a frame is in a new place.
			if not trail or not trailBody or (trailBody - eye).Magnitude > 8 * METRE then
				trail = eye
			else
				local fade = math.exp(-dt * 11)
				local led = if dt > 1e-6 then (1 - fade) / (dt * 11) else 1
				trail = eye - (eye - trailBody) * led + (trail - trailBody) * fade
				if (trail - eye).Magnitude > 3 * METRE then trail = eye + (trail - eye).Unit * 3 * METRE end
			end
			trailBody = eye
			out = if out then out + (boom - out) * (1 - math.exp(-dt * 16)) else boom
			local metres = out / METRE
			local back = (-dir + Vector3.new(0, 0.22, 0)).Unit
			local want = trail + back * out + flat.RightVector * math.min(1.1, 0.26 * metres) * METRE
				+ Vector3.new(0, 0.22 * (1 - math.min(1, metres / 1.2)) * METRE, 0)
			local feet = root.Position.Y - human.HipHeight - root.Size.Y / 2
			want = Vector3.new(want.X, math.max(want.Y, feet + 0.3 * METRE), want.Z)
			-- (No further back than what is in the way: Roblox cannot cut a wall open as rax does.)
			local wall = cast(eye, want - eye, true)
			if wall then want = wall.Position + (eye - want).Unit * 0.16 * METRE end
			local seen = cast(eye, dir * 160 * METRE, false)
			local far = math.max(3 * METRE, if seen then (seen.Position - eye).Magnitude else 160 * METRE)
			meet = if meet then meet + (far - meet) * (1 - math.exp(-dt * 21)) else far
			-- The kite drifts and tilts in its breeze, more with more line, and zoom steadies it.
			-- (And it leans into a change of direction, by how far aside of the body it trails: rax/povkite.mjs:31.)
			local side, rise, roll = Kite.drift(now, player.UserId % 4, metres, lens, (trail - eye):Dot(flat.RightVector) / METRE)
			want += flat.RightVector * side * METRE + Vector3.new(0, rise * METRE, 0)
			at = CFrame.lookAt(want, eye + dir * meet) * CFrame.Angles(0, 0, roll)
		end
		camera.CameraType, camera.CFrame, camera.Focus = Enum.CameraType.Scriptable, at, CFrame.new(eye)
		-- The others are told how much line is out, so they see this body's kite.
		local line = if first then 0 else math.round(boom)
		if line ~= lineSaid and now - lineAt > 0.4 then
			lineSaid, lineAt = line, now
			shared:WaitForChild("Line"):FireServer(line)
		end
		-- rax's view is 85 degrees on the shorter side of the screen, and the lens divides its tangent.
		local size = camera.ViewportSize
		local half = math.tan(rad(Feel.FOV) / 2) / math.min(1, size.X / size.Y) / lens
		camera.FieldOfView = math.min(120, math.deg(2 * math.atan(half)))

		-- In first person the head is not drawn, nor what is worn on it: the rest of the body is. (Posed in Gait.luau.)
		for _, part in body:GetDescendants() do
			if part:IsA("BasePart") or part:IsA("Decal") then
				local worn = part:FindFirstAncestorOfClass("Accessory")
				local onHead = part.Name == "Head" or (part.Parent and part.Parent.Name == "Head") or (worn ~= nil and not (tool and part:IsDescendantOf(tool)))
				part.LocalTransparencyModifier = if first and onHead then 1 else 0
			end
		end

		-- The corners stand 7 out, and further with the walk while the lens is open. A shot throws
		-- them 3 further, white, for a tenth of a second. Down the sights there is one red point.
		local view, now = camera.ViewportSize, os.clock()
		local unit = math.max(2, math.floor(view.Y / 360))
		local mid = Vector2.new(math.floor(view.X / 2), math.floor(view.Y / 2))
		local zoom = math.clamp((lens - 1) / 1.2, 0, 1)
		local pace = if root then (root.AssemblyLinearVelocity * Vector3.new(1, 0, 1)).Magnitude * 0.3 else 0
		local fired, struck = now - last < 0.1, now - flash < 0.1
		local half = 7 + math.round(pace * 5 * (1 - zoom)) + (if fired then 3 else 0)
		local sight, n = first and zoom > 0.12, 0
		local taken = Lock.mark(camera, unit, mid, tool ~= nil) -- (locked, the corners and the point are the lock's, round its target)
		for _, sx in { -1, 1 } do
			for _, sy in { -1, 1 } do
				local x, y = if sx < 0 then -half - 1 else half, if sy < 0 then -half - 1 else half
				for _, at in { { if sx < 0 then x else x - 3, y, 4, 1 }, { x, if sy < 0 then y else y - 3, 1, 4 } } do
					n += 1
					local arm = arms[n]
					arm.face.Visible, arm.shade.Visible = not sight and not taken, not sight and not taken
					arm.face.BackgroundColor3 = if fired then white else cyan
					lay(arm.shade, unit, mid, at[1] + 1, at[2] - 1, at[3], at[4])
					lay(arm.face, unit, mid, at[1], at[2], at[3], at[4])
				end
			end
		end
		lay(plate, unit, mid, -2, -2, 4, 4)
		lay(point, unit, mid, -1, -1, 2, 2)
		plate.Visible, point.Visible = not taken, not taken
		point.BackgroundColor3 = if sight then red elseif struck then hit else white
	end)
end
