-- Midlife on the dead one's own screen (rax/midlife.mjs swim and fall, gib-showroom.mjs approach): a
-- place of its own, with a wall of rings 11 m ahead whose hole is the "o" of "gib shop". From the
-- sea it is blue and swum: 5 m/s the way the eye looks, the jump button up and the other down, and
-- a slow sinking when nothing is held. From anything else it is red and fallen through: 12.5 m/s
-- over a floor, under a gravity of 18. Through the hole in time, the room puts the body in the shop
-- (server/Midlife.luau). A chime warns 1.15 s before the time is up.
--
-- The bands' widths are a guess at rax's, which are not written as numbers there.
local Players, Run, Input = game:GetService("Players"), game:GetService("RunService"), game:GetService("UserInputService")
local hex = Color3.fromHex
local M = 1 / 0.3
local AT = Vector3.new(-2400, 1500, 0) -- where this screen builds its approach: nobody else's business
local RING, GATE = 1.65, 11
local LOOK = { water = { deep = "041937", shade = "09537e", accent = "16a9e7", glow = "81f7ff", sky = "b8efff" }, air = { deep = "320e2b", shade = "98123f", accent = "f6374b", glow = "ffb46a", sky = "ffe6d3" } }

return function(shared)
	local me = Players.LocalPlayer
	local Type, Feel = require(shared:WaitForChild("Type")), require(shared:WaitForChild("Feel"))
	local heard = require(shared:WaitForChild("Baked")).sounds or {}
	local event = shared:WaitForChild("Midlife")
	local function sound(name, loud)
		if not heard[name] then return end
		local s = Instance.new("Sound")
		s.SoundId, s.Volume, s.Parent = heard[name], loud, game:GetService("SoundService")
		s:Play()
		game:GetService("Debris"):AddItem(s, 3)
	end
	local scene, motes, run = nil, {}, nil

	local function build(kind)
		local look = LOOK[kind]
		scene = Instance.new("Folder")
		scene.Name, scene.Parent = "Approach", workspace
		local function disc(r, z, color)
			local p = Instance.new("Part")
			p.Shape, p.Size, p.Color, p.Material = Enum.PartType.Cylinder, Vector3.new(0.05, r * 2, r * 2) * M, hex(color), Enum.Material.Neon
			p.Anchored, p.CanCollide, p.CastShadow = true, false, false
			p.CFrame = CFrame.new(AT + Vector3.new(0, 0, -z) * M) * CFrame.Angles(0, math.pi / 2, 0)
			p.Parent = scene
			return p
		end
		-- The wall, from its hole outward: each band a disc a little behind the last.
		for i, band in { { RING, look.sky }, { 1.78, "ffffff" }, { 2.4, look.glow }, { 3.2, look.accent }, { 4.2, look.shade }, { 5.4, look.glow }, { 6.8, look.accent }, { 8.6, look.shade }, { 38, look.deep } } do
			disc(band[1], GATE + i * 0.03, band[2])
		end
		-- All round, the deep colour.
		for _, side in { Vector3.xAxis, -Vector3.xAxis, Vector3.yAxis, -Vector3.yAxis, Vector3.zAxis } do
			local p = Instance.new("Part")
			p.Size = (Vector3.one * 90 - Vector3.new(math.abs(side.X), math.abs(side.Y), math.abs(side.Z)) * 89) * M
			p.Color, p.Material, p.Anchored, p.CanCollide, p.CastShadow = hex(look.deep), Enum.Material.Neon, true, false, false
			p.Position, p.Parent = AT + (side * 40 + Vector3.new(0, 0, -5)) * M, scene
		end
		-- "gib" over the hole, "sh" and "p" either side of it.
		for _, word in { { "gib", 0, 2.75 }, { "sh", -2.9, 0 }, { "p", 2.5, 0 } } do
			local p = Instance.new("Part")
			p.Size, p.Transparency, p.Anchored, p.CanCollide = Vector3.new(6, 2.4, 0.05) * M, 1, true, false
			p.CFrame = CFrame.new(AT + Vector3.new(word[2], word[3], -(GATE - 0.05)) * M)
			p.Parent = scene
			local face = Instance.new("SurfaceGui")
			face.Face, face.LightInfluence, face.CanvasSize, face.Parent = Enum.NormalId.Back, 0, Vector2.new(600, 240), p
			local letters, wide = Type.draw(face, word[1], hex("ffffff"), 14, nil, true)
			letters.Position = UDim2.fromOffset(300 - wide * 7, 50)
		end
		motes = {}
		for i = 1, 76 do
			local p = Instance.new("Part")
			p.Size, p.Color, p.Material, p.Anchored, p.CanCollide, p.CastShadow = Vector3.one * 0.033 * M, hex(look.glow), Enum.Material.Neon, true, false, false
			p.Parent = scene
			motes[i] = { part = p, x = (math.random() - 0.5) * 16, y = (math.random() - 0.5) * 12, z = math.random() * 12 }
		end
	end

	local function stop()
		if run then Run:UnbindFromRenderStep("RaxMidlife") end
		run = nil
		if scene then scene:Destroy() end
		scene = nil
	end

	local function start(kind)
		stop()
		build(kind)
		local began, long = me:GetAttribute("MidlifeAt") or workspace:GetServerTimeNow(), me:GetAttribute("MidlifeFor") or 1
		local p = { x = 0, y = if kind == "air" then 2.75 else 0, z = 0, vy = -2, yaw = 0, pitch = 0, idle = 0, warned = false, held = false, sent = false }
		if kind == "water" then sound("flatline", 0.5) end
		run = true
		Run:BindToRenderStep("RaxMidlife", Enum.RenderPriority.Last.Value + 2, function(dt)
			dt = math.min(dt, 0.1)
			local t = workspace:GetServerTimeNow() - began
			-- The sticks and keys (rax/client.mjs): ahead and aside, the eye, up and down.
			local fwd, side, turn, tip, up, down = 0, 0, 0, 0, Input:IsKeyDown(Enum.KeyCode.Space), Input:IsKeyDown(Enum.KeyCode.LeftShift) or Input:IsKeyDown(Enum.KeyCode.C)
			if Input:IsKeyDown(Enum.KeyCode.W) or Input:IsKeyDown(Enum.KeyCode.Up) then fwd += 1 end
			if Input:IsKeyDown(Enum.KeyCode.S) or Input:IsKeyDown(Enum.KeyCode.Down) then fwd -= 1 end
			if Input:IsKeyDown(Enum.KeyCode.D) or Input:IsKeyDown(Enum.KeyCode.Right) then side += 1 end
			if Input:IsKeyDown(Enum.KeyCode.A) or Input:IsKeyDown(Enum.KeyCode.Left) then side -= 1 end
			local pads = Input:GetConnectedGamepads()
			if #pads > 0 then
				for _, state in Input:GetGamepadState(pads[1]) do
					local key, at = state.KeyCode, state.Position
					if key == Enum.KeyCode.Thumbstick1 and at.Magnitude > 0.18 then fwd, side = fwd + at.Y, side + at.X
					elseif key == Enum.KeyCode.Thumbstick2 and at.Magnitude > Feel.DEAD then turn, tip = at.X, at.Y end
				end
				up = up or Input:IsGamepadButtonDown(pads[1], Enum.KeyCode.ButtonA)
				down = down or Input:IsGamepadButtonDown(pads[1], Enum.KeyCode.ButtonB)
			end
			Input.MouseBehavior = Enum.MouseBehavior.LockCenter
			local mouse = Input:GetMouseDelta()
			p.yaw += math.rad(turn * Feel.YAW * dt + mouse.X * Feel.MOUSE)
			p.pitch = math.clamp(p.pitch + math.rad(tip * Feel.PITCH * dt - mouse.Y * Feel.MOUSE), -1.4, 1.4)
			local sy, cy = math.sin(p.yaw), math.cos(p.yaw)
			local before = p.z
			if kind == "water" then
				local cp, sp = math.cos(p.pitch), math.sin(p.pitch)
				local v = Vector3.new(sy * cp * fwd + cy * side, sp * fwd + (if up then 1 else 0) - (if down then 1 else 0), cy * cp * fwd - sy * side)
				if v.Magnitude > 0.18 then
					p.idle = 0
					v = v.Unit * math.min(1, v.Magnitude) * 5 * dt
					p.x += v.X p.y += v.Y p.z += v.Z
				else
					p.idle += dt
					if p.idle > 0.35 then p.y = math.max(-6, p.y - dt) end
				end
				p.x, p.y, p.z = math.clamp(p.x, -14, 14), math.clamp(p.y, -6, 6), math.max(-12, p.z)
			else
				local v = Vector3.new(sy * fwd + cy * side, 0, cy * fwd - sy * side)
				if v.Magnitude > 0.18 then
					v = v.Unit * math.min(1, v.Magnitude) * 12.5 * dt
					p.x += v.X p.z += v.Z
				end
				if p.y <= 0 and up then p.vy = 5 end
				p.vy = math.max(-16, p.vy - (if down then 34 else 18) * dt)
				p.y = math.max(0, p.y + p.vy * dt)
				if p.y == 0 and p.vy < 0 then p.vy = 0 end
				p.x = math.clamp(p.x, -14, 14)
				p.z = math.max(-12, p.z)
				-- (The room waits 0.96 s more for a body that is making for the ring.)
				if not p.held and t > long - 0.25 and fwd > 0.18 and cy > 0.5 then p.held = true event:FireServer("hold") end
			end
			-- The wall lets nothing by but through its hole, going ahead.
			local inside = math.sqrt(p.x * p.x + p.y * p.y) < RING
			if p.z > GATE - 0.4 and not (inside and p.z > before) then p.z = math.min(p.z, GATE - 0.4) end
			if p.z >= GATE and inside and not p.sent then p.sent = true event:FireServer("ring") end
			if not p.warned and t >= long - 1.15 then p.warned = true sound("ringWarn", 0.6) end

			local camera = workspace.CurrentCamera
			local eye = AT + Vector3.new(p.x, p.y, -p.z) * M
			camera.CameraType, camera.FieldOfView = Enum.CameraType.Scriptable, 69
			camera.CFrame = CFrame.new(eye) * CFrame.Angles(0, -p.yaw, 0) * CFrame.Angles(p.pitch, 0, 0)
			camera.Focus = camera.CFrame
			for _, mote in motes do
				mote.y += 0.24 * dt
				if mote.y > 6 then mote.y = -6 end
				mote.part.Position = AT + Vector3.new(mote.x, mote.y, -mote.z) * M
			end
		end)
	end

	local function change()
		local kind = me:GetAttribute("Midlife")
		if kind then start(kind) else stop() end
	end
	me:GetAttributeChangedSignal("Midlife"):Connect(change)
	change()
end
