-- Midlife on the dead one's own screen (rax/midlife.mjs swim and fall, gib-showroom.mjs:371 drawMidlife):
-- the approach to the Gib Shop. A wall of rings is 11 m ahead, and its hole is the "o" of "gib shop". From
-- the sea it is blue and swum: 5 m/s the way the eye looks, Jump up and Duck down, and a slow sinking when
-- nothing is held. From anything else it is red and fallen through: 12.5 m/s over a floor, under a gravity
-- of 18. The steps are rax's own, a sixtieth at a time (shared/Gib.luau swim, held to rax's answers by
-- tests/gib.luau). Through the hole in time, the room puts the body in the shop (server/Midlife.luau).
--
-- WHERE IT IS. The approach is the same place as the shop, as it is in rax (gib-place.mjs:1-2, :37-43): the
-- ring is in the shop's front wall, and what shows through it is the shop itself, its tables and whoever is
-- in it. So the eye that goes through the ring is already where its body will stand, looking the way it
-- looked: nothing is cut to. This screen holds the eye there until the body has come, and only then lets
-- client/Gun.luau have it, which takes its turn from the camera as it finds it. A body that missed the ring
-- is held the same way until its new one is over the bowl.
--
-- All round the swimmer is the wall's own outer colour, `deep`, closed on every side: the shop is far under
-- the sea (shared/Gib.luau), and nothing of the sea or the sky shows. rax draws nothing there at all.
--
--   the eye       69 degrees on the screen's shorter side, 8 more and 7 degrees lower as it comes in through
--                 the ring (gib-showroom.mjs:383-386); in the shop, 12 degrees lower than it looked (gib-place.mjs:39)
--   the controls  INPUT.md:548-555: WASD, the arrows or the left stick; the mouse or the right stick;
--                 Space or A up; C, Shift, Left Ctrl or B down. On the glass a finger turns the eye, and
--                 while it is down the body goes ahead (client.mjs:7367, :10172), since a dead body has no stick
--   the sounds    the flatline as the sea takes it; two bubbles 1.15 s before a swim's time is up (client.mjs:10349)
--   the motes     76 specks of the glow's colour, rising 0.24 m/s (gib-showroom.mjs:396-398)
--   the palette   each screen sees the shop in its own, by what it died of (gib-showroom.mjs:345, :379)
--   unseen        the shop and its shoppers are drawn only for somebody in it or on the way to it
--
-- Not here: the sea's picture dissolving into the approach and the approach into the sky (view.mjs:5952-5975,
-- lens-host.mjs crossSea), the lens's wider view and dip near the exit, and the "rax bowl" letters on the floor.
local Players, Run, Input = game:GetService("Players"), game:GetService("RunService"), game:GetService("UserInputService")
local hex = Color3.fromHex
local STEP = 1 / 60

return function(shared)
	local me = Players.LocalPlayer
	local Type, Feel, Gib = require(shared:WaitForChild("Type")), require(shared:WaitForChild("Feel")), require(shared:WaitForChild("Gib"))
	local Io = require(script.Parent:WaitForChild("Io"))
	local Shop, M = Gib.Shop, Gib.METRE
	local A = Shop.approach
	local heard = require(shared:WaitForChild("Baked")).sounds or {}
	local event = shared:WaitForChild("Midlife")
	local function sound(name, loud, lane)
		if not heard[name] then return end
		require(script.Parent:WaitForChild("Audio")).play(name, { volume = loud, life = 3, lane = lane }) -- (rax's mixer: client/Audio.luau)
	end
	-- A place on the approach → where it is in this room.
	local function place(x, y, z) return Vector3.new(Gib.studs(Gib.room(x, y, z))) end
	local scene, motes, run = nil, {}, nil
	local fingers = {} -- touches that began on no button
	local aim -- (set by a running approach: how it takes a finger's move)

	-- The shop is drawn only on the screen of somebody in it or on the way to it: in rax it is another room
	-- (partitions.mjs:10-12), and from the bowl there is nothing of it to see. Its painted faces are in this
	-- screen's own palette (server/Midlife.luau makes both). Its front wall is not there from outside, where
	-- the ring is in it (`ajar`), and is shut behind a body that is in.
	local palette, ajar = "water", false
	local dress
	function dress()
		local shop = workspace:FindFirstChild("GibShop")
		if not shop then return end
		local kind = me:GetAttribute("Shop") or me:GetAttribute("Midlife")
		if kind == "water" or kind == "air" then palette = kind end
		local on = kind ~= nil or run ~= nil
		-- (It is not taken from under an eye that is still in it: a body gone down the well is a moment in coming over the bowl.)
		local camera = workspace.CurrentCamera
		if not on and camera and (camera.CFrame.Position - Vector3.new(Gib.studs(0, 0, 0))).Magnitude < 60 * M then
			task.delay(0.1, dress)
			return
		end
		for _, thing in shop:GetDescendants() do
			if thing:IsA("BasePart") then thing.LocalTransparencyModifier = if on and not (ajar and thing.Name == "Front") then 0 else 1
			elseif thing:IsA("SurfaceGui") then thing.Enabled = on and (thing.Name == "both" or thing.Name == palette)
			elseif thing:IsA("BillboardGui") or thing:IsA("Light") then thing.Enabled = on end
		end
	end
	local function door(open)
		ajar = open
		local shop = workspace:FindFirstChild("GibShop")
		local front = shop and shop:FindFirstChild("Front")
		if front then front.LocalTransparencyModifier = if open then 1 else 0 end
	end
	-- Nor are its shoppers seen from the bowl, by an eye that has gone under the sea.
	task.spawn(function()
		local hidden = setmetatable({}, { __mode = "k" })
		while task.wait(0.25) do
			local here = me:GetAttribute("Shop") ~= nil or me:GetAttribute("Midlife") ~= nil or run ~= nil
			for _, player in Players:GetPlayers() do
				local model = player ~= me and player.Character
				if model then
					local hide = player:GetAttribute("Shop") ~= nil and not here
					if hide or hidden[model] then
						hidden[model] = hide or nil
						for _, part in model:GetDescendants() do
							if part:IsA("BasePart") or part:IsA("Decal") then part.LocalTransparencyModifier = if hide then 1 else 0 end
						end
					end
				end
			end
		end
	end)

	local function build(kind)
		local ink = Shop[kind]
		scene = Instance.new("Folder")
		scene.Name = "Approach"
		local function slab(size, x, y, z, color)
			local p = Instance.new("Part")
			p.Size, p.Position, p.Color, p.Material = size * M, place(x, y, z), hex(color), Enum.Material.Neon
			p.Anchored, p.CanCollide, p.CanQuery, p.CanTouch, p.CastShadow = true, false, false, false, false
			p.Parent = scene
			return p
		end
		-- All round, the deep colour: a body goes 14 m aside, 6 up and down and 12 back (midlife.mjs:74-76).
		local gate, far, high, back = A.gate, A.reach.x + 3, A.reach.y + 3, A.reach.back + 3
		for _, s in { -1, 1 } do
			slab(Vector3.new(1, high * 2 + 2, back + gate.z + 4), s * (far + 0.5), 0, (gate.z - back) / 2 + 1, ink.deep)
			slab(Vector3.new(far * 2 + 2, 1, back + gate.z + 4), 0, s * (high + 0.5), (gate.z - back) / 2 + 1, ink.deep)
		end
		slab(Vector3.new(far * 2 + 2, high * 2 + 2, 1), 0, 0, -back - 0.5, ink.deep)
		-- The wall (gib-showroom.mjs:225 entry): deep from 2.1 m out of the ring. Sixteen slabs lie round the
		-- circle there, each along it, so that between them they are everything outside it.
		local rim = gate.radius + 2.1 + 0.05
		local middle = place(gate.x, 0, gate.z - 0.06)
		for k = 0, 15 do
			local p = slab(Vector3.new(22, 44, 0.1), 0, 0, 0, ink.deep)
			p.CFrame = CFrame.new(middle) * CFrame.Angles(0, 0, k * math.pi / 8) * CFrame.new((rim + 11) * M, 0, 0)
		end
		-- The rings, each band's colour eased into the next (:228-231), on a sheet of nothing: the hole is a hole.
		local span, ppm = 8.2, 80
		local sheet = slab(Vector3.new(span, span, 0.02), gate.x, 0, gate.z - 0.16, "ffffff")
		sheet.Transparency = 1
		local face = Instance.new("SurfaceGui")
		face.Face, face.LightInfluence, face.SizingMode, face.CanvasSize = Enum.NormalId.Back, 0, Enum.SurfaceGuiSizingMode.FixedSize, Vector2.new(span * ppm, span * ppm)
		face.Parent = sheet
		local r, bands = gate.radius, { { 0, "ffffff", 1 }, { 0.05, ink.glow, 1 }, { 0.12, ink.accent, 1 }, { 0.19, ink.shade, 1 }, { 0.25, ink.glow, 1 }, { 0.27, ink.accent, 4 }, { 0.6, ink.shade, 10 }, { 2.1, ink.deep, 1 }, { 2.32, ink.deep, 0 } }
		for i = 1, #bands - 1 do
			local from, to, steps = bands[i], bands[i + 1], bands[i][3]
			for n = 1, steps do
				local a, b = r + from[1] + (to[1] - from[1]) * (n - 1) / steps, r + from[1] + (to[1] - from[1]) * n / steps
				local f, round, line = Instance.new("Frame"), Instance.new("UICorner"), Instance.new("UIStroke")
				f.BackgroundTransparency, f.BorderSizePixel, f.AnchorPoint = 1, 0, Vector2.new(0.5, 0.5)
				f.Position, f.Size = UDim2.fromOffset(span / 2 * ppm, span / 2 * ppm), UDim2.fromOffset(a * 2 * ppm, a * 2 * ppm)
				round.CornerRadius, round.Parent = UDim.new(0.5, 0), f
				line.Thickness, line.Color, line.Parent = (b - a) * ppm + 0.75, hex(from[2]):Lerp(hex(to[2]), (n - 0.5) / steps), f
				f.Parent = face
			end
		end
		-- "gib" over the hole, "sh" and "p" either side of it (:207 letters, drawn 1.65 times its own size):
		-- white, on the accent a little aside and down.
		local wide, tall = 11.6, 9
		local px = 15 / (0.184 * gate.radius) -- pixels a metre: a pixel of "sh" is fifteen of these
		local words = slab(Vector3.new(wide, tall, 0.02), gate.x, 0, gate.z - 0.22, "ffffff")
		words.Transparency = 1
		local page = Instance.new("SurfaceGui")
		page.Face, page.LightInfluence, page.SizingMode, page.CanvasSize = Enum.NormalId.Back, 0, Enum.SurfaceGuiSizingMode.FixedSize, Vector2.new(wide * px, tall * px)
		page.Parent = words
		local function word(text, unit, left, top)
			for _, copy in { { ink.accent, 0.02 * gate.radius, 0.04 * gate.radius }, { "ffffff", 0, 0 } } do
				local letters = Type.draw(page, text, hex(copy[1]), unit)
				letters.Position = UDim2.fromOffset((wide / 2 + left + copy[2]) * px, (tall / 2 - top + copy[3]) * px)
			end
		end
		local big, small = 0.184 * gate.radius, 0.125 * gate.radius -- metres to a pixel of the type
		word("sh", 15, -1.25 * gate.radius - 11 * big, 3.5 * big)
		word("p", 15, 1.25 * gate.radius, 3.5 * big)
		word("gib", math.round(small * px), -17 * small / 2, 2.2 * gate.radius)
		motes = {}
		for i = 0, 75 do
			motes[i + 1] = slab(Vector3.new(0.033, 0.037, 0.033), 0, 0, 0, ink.glow)
		end
		scene.Parent = workspace
		door(true)
	end

	local function clear()
		if scene then scene:Destroy() end
		scene, motes = nil, {}
		door(false)
	end
	local function stop()
		if run then Run:UnbindFromRenderStep("RaxMidlife") end
		run, aim = nil, nil
		clear()
		dress()
	end

	local function smooth(t)
		t = math.clamp(t, 0, 1)
		return t * t * (3 - 2 * t)
	end
	-- (A living body of this player's: the one the room has just made.)
	local function body()
		local model = me.Character
		local root, human = model and model:FindFirstChild("HumanoidRootPart"), model and model:FindFirstChildOfClass("Humanoid")
		return if root and human and human.Health > 0 and model:FindFirstChild("Head") then root else nil
	end

	local function start(kind)
		stop()
		build(kind)
		table.clear(fingers)
		local began, long = me:GetAttribute("MidlifeAt") or workspace:GetServerTimeNow(), me:GetAttribute("MidlifeFor") or 1
		local s = if kind == "water" then Gib.descent(0) else Gib.falling()
		local yaw, pitch = 0, 0 -- rax's degrees: the eye faces the ring on arrival (client.mjs:9577)
		local owed, warned, asked = 0, false, false
		local crossed, left, met = nil, nil, nil -- when it went through the ring, when the approach ended, when its body was first seen
		local vy = 0
		if kind == "water" then sound("flatline", 0.5) end
		run = true
		dress()
		aim = function(dx, dy)
			yaw += dx * Feel.FINGER
			pitch = math.clamp(pitch - dy * Feel.FINGER, -80, 80)
		end
		Run:BindToRenderStep("RaxMidlife", Enum.RenderPriority.Last.Value + 2, function(dt)
			dt = math.min(dt, 0.1)
			local now = os.clock()
			local t = workspace:GetServerTimeNow() - began
			local away = me:GetAttribute("Midlife") == nil
			if away and not left then left = now end
			-- The eye is held until the body has come: in the shop, where it crossed; or over the bowl.
			if away then
				local root = body()
				if root and not met then met = now end
				local near = root and (not crossed or ((root.Position - place(s.x, s.y, s.z)) * Vector3.new(1, 0, 1)).Magnitude < 1.2 * M)
				if (root and (near or now - met > 0.4)) or now - left > 3 then
					stop()
					return
				end
			end

			if not crossed and not away then
				-- The sticks and keys, the eye, up and down.
				local fwd, side, turn, tip = 0, 0, 0, 0
				if not Input:GetFocusedTextBox() then
					if Input:IsKeyDown(Enum.KeyCode.W) or Input:IsKeyDown(Enum.KeyCode.Up) then fwd += 1 end
					if Input:IsKeyDown(Enum.KeyCode.S) or Input:IsKeyDown(Enum.KeyCode.Down) then fwd -= 1 end
					if Input:IsKeyDown(Enum.KeyCode.D) or Input:IsKeyDown(Enum.KeyCode.Right) then side += 1 end
					if Input:IsKeyDown(Enum.KeyCode.A) or Input:IsKeyDown(Enum.KeyCode.Left) then side -= 1 end
				end
				local pads = Input:GetConnectedGamepads()
				if #pads > 0 then
					for _, state in Input:GetGamepadState(pads[1]) do
						local key, at = state.KeyCode, state.Position
						if key == Enum.KeyCode.Thumbstick1 and at.Magnitude > Feel.DEAD then fwd, side = fwd + at.Y, side + at.X
						elseif key == Enum.KeyCode.Thumbstick2 and at.Magnitude > Feel.DEAD then turn, tip = at.X, at.Y end
					end
				end
				if next(fingers) ~= nil then fwd = 1 end
				if Input.PreferredInput.Name == "KeyboardAndMouse" then
					Input.MouseBehavior = Enum.MouseBehavior.LockCenter
					local mouse = Input:GetMouseDelta()
					yaw += mouse.X * Feel.MOUSE
					pitch -= mouse.Y * Feel.MOUSE
				end
				yaw += turn * Feel.YAW * dt
				pitch = math.clamp(pitch + tip * Feel.PITCH * dt, -80, 80)
				-- (The approach's own x is this room's turned about, so its right is the left here: shared/Gib.luau.)
				local command = { fwd = math.clamp(fwd, -1, 1), right = -math.clamp(side, -1, 1), yaw = yaw, pitch = pitch,
					buttons = (if Io.held("jump") then 1 else 0) + (if Io.held("duck") then 2 else 0) }
				owed = math.min(owed + dt, 6 * STEP)
				while owed >= STEP and s.phase ~= "hall" do
					owed -= STEP
					-- (The room keeps the time: a swim is over when the room says so, and this only counts toward it.)
					s.elapsed = math.min(t - (long - Shop.times.swim), Shop.times.swim - 2 * STEP)
					Gib.swim(s, command, STEP)
				end
				if s.phase == "hall" then
					crossed, vy = now, 0
					event:FireServer("ring", s.x, s.y, s.yaw, s.pitch)
					-- In: the wall is shut behind, and the approach is gone.
					if scene then scene:Destroy() end
					scene, motes = nil, {}
					door(false)
					s.z = math.max(s.z, A.gate.z + 0.2)
				end
				-- (The room waits 0.96 s more for a body that is making for the ring: match.mjs:3404.)
				if kind == "air" and not asked and t > long - 0.25 and Gib.approaching(s) then
					asked = true
					event:FireServer("hold")
				end
				if kind == "water" and not warned and s.elapsed >= Shop.times.warning then
					warned = true
					sound("ringWarn", 0.6, "environment")
				end
			elseif crossed then
				aim = nil
				-- Through: on to where the body will stand, 0.65 m in, up from the bottom of the ring at 7 m/s or down
				-- to the floor (midlife.mjs:116, gib-place.mjs:38), the eye coming to where the shop will have it (:39).
				s.z = math.min(A.gate.z + 0.65, s.z + (if kind == "water" then Shop.pace.swim else Shop.pace.fall) * dt)
				if s.y < 0 then
					s.y = math.min(0, s.y + 7 * dt)
				elseif s.y > 0 then
					vy = math.max(-16, vy - 18 * dt)
					s.y = math.max(0, s.y + vy * dt)
				end
				local to = math.clamp(s.pitch - 12, -50, 15)
				pitch = to + (pitch - to) * math.exp(-12 * dt)
			end

			local camera = workspace.CurrentCamera
			local inside = smooth((s.z - A.gate.z) / 2)
			local size = camera.ViewportSize
			local fov = math.rad(69 + inside * 8)
			camera.CameraType = Enum.CameraType.Scriptable
			camera.FieldOfView = math.min(120, math.deg(2 * math.atan(math.tan(fov / 2) / math.min(1, size.X / math.max(1, size.Y)))))
			camera.CFrame = CFrame.new(place(s.x, s.y, s.z)) * CFrame.Angles(0, Gib.turn(yaw), 0) * CFrame.Angles(math.rad(math.max(-89, pitch - (if crossed then 0 else inside * 7))), 0, 0)
			camera.Focus = camera.CFrame
			local rise = os.clock() * 0.24
			for i, mote in motes do
				local n = i - 1
				mote.Position = place(12 * math.sin(n * 17), (n * 3.73 + rise) % 18 - 9, n * 7.13 % 22 - 11)
			end
		end)
	end

	-- 📱 A finger on the glass turns the eye, 0.45 degrees a pixel, and is a stroke ahead for as long as it is down.
	Input.TouchStarted:Connect(function(touch, taken)
		if run and not taken then fingers[touch] = touch.Position end
	end)
	Input.TouchMoved:Connect(function(touch)
		local from = fingers[touch]
		if not from then return end
		fingers[touch] = touch.Position
		if aim then aim(touch.Position.X - from.X, touch.Position.Y - from.Y) end
	end)
	Input.TouchEnded:Connect(function(touch) fingers[touch] = nil end)

	local function change()
		local kind = me:GetAttribute("Midlife")
		if kind then start(kind) end -- (when it ends, the approach lets go by itself, once the body has come)
	end
	me:GetAttributeChangedSignal("Midlife"):Connect(change)
	me:GetAttributeChangedSignal("Shop"):Connect(dress)
	task.spawn(function()
		workspace:WaitForChild("GibShop")
		dress()
	end)
	change()
end
