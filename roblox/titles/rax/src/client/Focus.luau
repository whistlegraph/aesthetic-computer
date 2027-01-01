-- 🖥️ Going in to a screen (rax/dock.mjs dockPose, peek, glide, cursorStep; panel.mjs:197 panelAxes, :204
-- panelHit; client.mjs:3614 goIn, :3672 comeOut, :3788 moveTargetCursor, :3806 carry; INPUT.md:81, :524).
-- A screen in the world is a `face`: a flat thing with a piece on it, its middle at { x, y, z } in rax's
-- metres, turned by `yaw` degrees (facing rax's south, -z, until turned), `w` by `h` metres and `cols` by
-- `rows` pixels. Whatever has one mounts it here (client/MidiPad.luau is the first), and this is the eye,
-- the mouse and the hands on all of them.
--
--   Focus.mount(face)   face.reach: metres an aim meets it from (panel.mjs:311)
--                       face.act(name, x, y, pointer): "move", "touch", "draw", "lift", in its own pixels,
--                       (-1, -1) off its edge, as a piece's `act` hears them (panel.mjs:10)
--                       face.show(x, y, down, kind): where the mouse is drawn on it ("mouse" a cross, "pad"
--                       a point), or nothing to be rid of it
--
--   aimed     the middle of the picture on a face within its reach: the face hears the mouse there, and a
--             press (RT, a click) presses it, from where the body stands
--   going in  RB, F or E, or the glass's Focus: the eye leaves the head and glides to stand square before
--             the face, back by 1.2 of its longer side and 0.6 m, and the lens closes until the face's
--             tighter side fills all but 8% of the picture. The glide takes 0.6 s and 0.06 s a metre, from
--             0.8 to 2.2 s, eased, the lens by ratio so it reads as steady. The body stands where it is
--   inside    the mouse or the right stick moves the pointer over the face's pixels (one of the mouse's
--             counts is one pixel of the picture; the stick crosses the face's longer side in 1.1 s) and
--             it starts at the middle. RT or a click presses, and a finger on the face presses where it
--             is. The left stick or WASD leans the eye towards an edge, by half the face at most, and
--             letting go brings it back square
--   coming out   RB, F or E again, or the glass's Back: the eye glides back to the head in 0.8 of the time
--             it took to go in. A body that dies, takes a thing in hand, gets on a board or is carried to
--             the shop is out at once
--   heard     two rising notes going in, one falling coming out (sfx.mjs:3405 ringOpen, :3492 ringBack)
--
-- The eye is taken as the Gib Shop's is (client/Midlife.luau): client/Gun.luau sets the camera every frame,
-- and this sets it again after, two places later. What Gun set is where the glide starts from and ends, so
-- coming out always lands on Gun's own eye.
--
-- Not as rax, and why:
--   hands     only with empty hands, as the bells are taken: with a gun in hand F, E, RT and a click fire
--             it (client/Gun.luau), and nothing here can stop that
--   the look  rax holds the head still while the mouse moves the pointer (client.mjs:3791). Gun goes on
--             turning the body to the mouse and the right stick while the eye is away: `Io.docked` is true
--             then, for Gun to heed
--   A and B   rax presses with A as well as RT, and leaves with B as well as RB. Here A is Roblox's jump
--             and B the duck, so they are left to those
--   L3, 2x    the doubled lens inside a screen (client.mjs:1176), and the glass's zoom cap
--   the air   rax stands the eye no further back than the open air before the face (client.mjs airBefore)
--   servos    the eye's three motors heard as it is carried (sfx.mjs:2310 servo)
--   others    rax tells the room which public screen a player is in, for those watching them (server.mjs:
--             4041 'screen-focus'). The voice pad is not one of those (client.mjs:11025), and this room has no spectators
local Players, Run, Input = game:GetService("Players"), game:GetService("RunService"), game:GetService("UserInputService")
local METRE = 1 / 0.3
local LOUD = 29 -- a Roblox volume to one of rax's (client/Song.luau)
local MARGIN = 0.08

local Focus = { faces = {} }
function Focus.mount(face)
	table.insert(Focus.faces, face)
	return face
end

-- rax's places are Vector3s here too: (x, y, z) as rax has them. Roblox's are (x, y, -z), a stud 0.3 m.
local function rax(v) return Vector3.new(v.X, v.Y, -v.Z) * 0.3 end
local function turned(v) return Vector3.new(v.X, v.Y, -v.Z) end
local function world(v) return Vector3.new(v.X, v.Y, -v.Z) * METRE end
local function smooth(t)
	t = math.clamp(t, 0, 1)
	return t * t * (3 - 2 * t)
end

-- A face's across, up and through (panel.mjs:197 panelAxes).
local function axes(face)
	local a, p = math.rad(face.yaw or 0), math.rad(face.pitch or 0)
	local c, s, cp, sp = math.cos(a), math.sin(a), math.cos(p), math.sin(p)
	return Vector3.new(c, 0, -s), Vector3.new(s * sp, cp, c * sp), Vector3.new(s * cp, -sp, c * cp)
end
-- Where a ray meets a face, from its front (panel.mjs:204 panelHit). → how far, and the pixel; `kept`: a
-- press that began on it is followed past its edge, at the nearest pixel.
local function hit(face, origin, dir, reach, kept)
	local across, up, through = axes(face)
	local r = origin - Vector3.new(face.x, face.y, face.z)
	local oz, dz = through:Dot(r), through:Dot(dir)
	if not (dz > 1e-6) or oz >= 0 then return nil end
	local t = -oz / dz
	if t > reach then return nil end
	local x = ((face.w / 2 - (across:Dot(r) + across:Dot(dir) * t)) / face.w) * face.cols
	local y = ((face.h / 2 - (up:Dot(r) + up:Dot(dir) * t)) / face.h) * face.rows
	if kept then return t, math.clamp(x, 0, face.cols - 1), math.clamp(y, 0, face.rows - 1) end
	if x >= 0 and y >= 0 and x < face.cols and y < face.rows then return t, x, y end
	return nil
end
Focus.hit = hit

local started = false
function Focus.start(shared)
	if started then return end
	started = true
	local me = Players.LocalPlayer
	local Io, Audio = require(script.Parent:WaitForChild("Io")), require(script.Parent:WaitForChild("Audio"))
	local Feel = require(shared:WaitForChild("Feel"))
	local peaks = require(shared:WaitForChild("PianoPlan")).peaks
	local function cue(name) Audio.play(name, { volume = LOUD * (peaks[name] or 0), life = 1 }) end

	local dock, stood = nil, nil
	local able = false
	local over, pressed, wasRaw, seen = nil, nil, false, nil
	local fingers, serial = {}, 1

	local function free()
		if stood and stood.Parent then stood.Anchored = false end
		stood = nil
	end
	-- The mouse leaves a face: a press held there is let go out in the open, so the key it began on is not pressed (panel.mjs:356).
	local function leave()
		if not over then return end
		if pressed == over then over.act("lift", -1, -1, 1) end
		over.act("move", -1, -1, 1)
		over.show(nil)
		over, pressed, seen = nil, nil, nil
	end
	local function lift()
		for input, finger in fingers do
			finger.face.act("lift", -1, -1, finger.id)
			fingers[input] = nil
		end
	end
	local function goIn(face, eye, human, root)
		local _, _, through = axes(face)
		local back = math.max(face.w, face.h) * 1.2 + 0.6 -- (dock.mjs:43)
		local at = Vector3.new(face.x, face.y, face.z) - through * back
		local far = (at - rax(eye.Position)).Magnitude
		leave()
		dock = { face = face, back = back, at = at, t = 0, way = 1, seconds = math.clamp(0.6 + far * 0.06, 0.8, 2.2),
			peekX = 0, peekY = 0, x = face.cols / 2, y = face.rows / 2 }
		-- The body stands where it is. (One in the air is left to come down.)
		if human.FloorMaterial ~= Enum.Material.Air and not root.Anchored then stood, root.Anchored = root, true end
		cue("ringOpen")
	end
	local function comeOut()
		if not dock or dock.way < 0 then return end
		dock.way = -1
		leave()
		lift()
		free()
		cue("ringBack")
	end
	local function drop()
		if not dock then return end
		leave()
		lift()
		free()
		dock = nil
	end

	Run:BindToRenderStep("RaxFocus", Enum.RenderPriority.Last.Value + 2, function(dt)
		dt = math.min(dt, 0.1)
		local camera, body = workspace.CurrentCamera, me.Character
		local human, root = body and body:FindFirstChildOfClass("Humanoid"), body and body:FindFirstChild("HumanoidRootPart")
		able = human ~= nil and root ~= nil and human.Health > 0 and not body:FindFirstChildOfClass("Tool") and not body:GetAttribute("Riding")
			and not me:GetAttribute("Shop") and not me:GetAttribute("Midlife") and me:GetAttribute("Bell") == nil
		if dock and not able then drop() end
		local eye, lens = camera.CFrame, camera.FieldOfView -- (as Gun has just set them)
		local ahead, aside = Io.move()
		local touch = Input.PreferredInput == Enum.PreferredInput.Touch

		-- What the middle of the picture is on.
		local hot = nil
		if able and not dock then
			local origin, dir, near = rax(eye.Position), turned(eye.LookVector), math.huge
			for _, face in Focus.faces do
				local t, x, y = hit(face, origin, dir, math.min(near, face.reach or 3))
				if t then hot, near = { face = face, x = x, y = y }, t end
			end
		end
		Io.glass.focus, Io.glass.back = hot ~= nil, dock ~= nil and dock.way > 0
		if Io.pressed.focus or Io.pressed.leave then
			if dock then comeOut() elseif hot then goIn(hot.face, eye, human, root) end
		end
		Io.docked = dock ~= nil
		-- (RB is the screen's while one is aimed at or gone in to, and the lock's otherwise: INPUT.md:394.)
		Io.muted.lock = if hot ~= nil or dock ~= nil then true else nil

		local point = hot
		if dock then
			local face = dock.face
			dock.t = math.clamp(dock.t + dock.way * dt / (if dock.way > 0 then dock.seconds else dock.seconds * 0.8), 0, 1)
			local e, inside = smooth(dock.t), dock.way > 0
			-- Lean towards an edge; letting go restores the square-on view (client.mjs:3830, dock.mjs:52 peek).
			local spring = 1 - math.exp(-dt * 12)
			dock.peekX += ((if inside then aside else 0) - dock.peekX) * spring
			dock.peekY += ((if inside then ahead else 0) - dock.peekY) * spring
			-- Where the eye stands and how far the lens closes (dock.mjs:41 dockPose). The open view is Gun's.
			local view = camera.ViewportSize
			local aspect = view.X / math.max(1, view.Y)
			local open = math.tan(math.rad(Feel.FOV) / 2) / math.min(1, aspect)
			local fit = math.max(face.h / 2 / ((1 - MARGIN) * dock.back), face.w / 2 / ((1 - MARGIN) * dock.back * aspect))
			local close = open / math.clamp(open / fit, 0.5, 16)
			local to = CFrame.lookAt(world(dock.at), world(Vector3.new(face.x, face.y, face.z)))
				* CFrame.Angles(0, -e * dock.peekX * math.atan2(face.w / 2, dock.back), 0)
				* CFrame.Angles(e * dock.peekY * math.atan2(face.h / 2, dock.back), 0, 0)
			local from = math.tan(math.rad(lens) / 2)
			local at = eye:Lerp(to, e)
			camera.CFrame, camera.Focus = at, at
			camera.FieldOfView = math.clamp(math.deg(2 * math.atan(from * (close / from) ^ e)), 1, 120)
			point = nil
			if inside then
				-- The pointer (dock.mjs:84 cursorStep; client.mjs:3624: one of the mouse's pixels is one of the picture's).
				local dx, dy = 0, 0
				if Input.PreferredInput == Enum.PreferredInput.KeyboardAndMouse then
					local moved = Input:GetMouseDelta()
					local each = 2 * dock.back * close / (math.max(1, view.Y) * face.h / face.rows)
					dx, dy = moved.X * each, moved.Y * each
				end
				local pads = Input:GetConnectedGamepads()
				if #pads > 0 then
					for _, state in Input:GetGamepadState(pads[1]) do
						if state.KeyCode == Enum.KeyCode.Thumbstick2 and state.Position.Magnitude > Feel.DEAD then
							local rate = math.max(face.cols, face.rows) / 1.1
							dx += state.Position.X * rate * dt
							dy -= state.Position.Y * rate * dt
						end
					end
				end
				dock.x, dock.y = math.clamp(dock.x + dx, 0, face.cols - 0.01), math.clamp(dock.y + dy, 0, face.rows - 0.01)
				point = { face = face, x = dock.x, y = dock.y }
			elseif dock.t <= 0 then
				dock = nil
			end
		end

		-- 🖱️ The one mouse on the faces (panel.mjs:330 createPanels): where it is, and its press.
		local raw = not touch and (Input:IsMouseButtonPressed(Enum.UserInputType.MouseButton1) or Io.down.press == true)
		if touch or not able then point = nil end
		if over and (not point or point.face ~= over) then leave() end
		if point then
			local face, x, y = point.face, math.floor(point.x), math.floor(point.y)
			over = face
			local where = x .. " " .. y
			if raw and not wasRaw then
				pressed = face
				face.act("touch", x, y, 1)
			elseif pressed == face and not raw then
				pressed = nil
				face.act("lift", x, y, 1)
			elseif where ~= seen then
				face.act(if pressed == face then "draw" else "move", x, y, 1)
			end
			seen = where
			face.show(point.x, point.y, pressed == face, if Input.PreferredInput == Enum.PreferredInput.Gamepad then "pad" else "mouse")
		end
		wasRaw = raw
	end)

	-- 📱 A finger on a face presses it where it is (client.mjs:7098 beginScreenFinger): any face in reach, or
	-- the one the eye is in, however far.
	local function under(input, only)
		local camera = workspace.CurrentCamera
		local ray = camera:ScreenPointToRay(input.Position.X, input.Position.Y)
		local origin, dir = rax(ray.Origin), turned(ray.Direction)
		if only then
			local t, x, y = hit(only, origin, dir, math.huge, true)
			return if t then only else nil, x, y
		end
		local best, bx, by, near = nil, nil, nil, math.huge
		for _, face in Focus.faces do
			local inside = dock ~= nil and dock.way > 0 and dock.face == face
			local t, x, y = hit(face, origin, dir, math.min(near, if inside then math.huge else face.reach or 3))
			if t then best, bx, by, near = face, x, y, t end
		end
		return best, bx, by
	end
	Input.TouchStarted:Connect(function(input, taken)
		if taken or not able then return end
		local face, x, y = under(input)
		if not face then return end
		serial += 1
		fingers[input] = { face = face, id = serial }
		face.act("touch", math.floor(x), math.floor(y), serial)
	end)
	Input.TouchMoved:Connect(function(input)
		local finger = fingers[input]
		if not finger then return end
		local face, x, y = under(input, finger.face)
		if face then face.act("draw", math.floor(x), math.floor(y), finger.id) end
	end)
	Input.TouchEnded:Connect(function(input)
		local finger = fingers[input]
		if not finger then return end
		fingers[input] = nil
		local face, x, y = under(input, finger.face)
		if face then finger.face.act("lift", math.floor(x), math.floor(y), finger.id) else finger.face.act("lift", -1, -1, finger.id) end
	end)
end

return Focus
