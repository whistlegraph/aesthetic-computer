-- 🎨 The spray can in the hand, and the bowl's paint on this screen (rax/client.mjs canMarkBowl,
-- bowl-paint.mjs, sfx.mjs spray). The paint is the room's: this screen only says where its own spray
-- meets the marble, and lays every stroke the room gives back (shared/Paint.luau).
--
--   the trigger   RT, by how far it is pulled (past 0.03), the mouse's button, or F or E held
--   the aim       the eye's own line to marble that faces up, within 10 m of the eye
--   the picture   one texture over the unrolled bowl, on a skin a little over the stones
--   the ring      at the crosshair in the ink's colour, wider the harder the trigger is pulled
--   the sounds    a hiss while it sprays, and the pea's rattle on a step with a can in the hand
local Players, Run, Input = game:GetService("Players"), game:GetService("RunService"), game:GetService("UserInputService")
local METRE = 1 / 0.3

return function(shared)
	local me = Players.LocalPlayer
	local Paint, Stones = require(shared:WaitForChild("Paint")), require(shared:WaitForChild("Stones"))
	local event = shared:WaitForChild("Spray")
	local heard = require(shared:WaitForChild("Baked")).sounds or {}
	local bowl = workspace:WaitForChild("Bowl")
	local SIZE = Paint.SIZE

	-- The picture, and its skin: rings of the bowl from the mat's edge to the walk's, each point wearing
	-- its own place on the map.
	local pixels = buffer.create(SIZE * SIZE * 4)
	local image
	local skinPart = nil
	local function skinned()
		local Assets = game:GetService("AssetService")
		image = image or Assets:CreateEditableImage({ Size = Vector2.new(SIZE, SIZE) })
		-- The skin is the stones' own faces (shared/Stones.luau), a centimetre over them, and a ring for the
		-- walk: paint lies on a stone as the stone lies. Each point wears its own place on the map.
		local made = Stones.build()
		local LIFT, top = 0.02, Stones.height(14) -- (the stones are drawn 4 mm up, client/Surface.luau: the skin is 16 mm over them)
		local middle = (top + LIFT) / 2 -- (a mesh part's points are about its own middle)
		local mesh = require(script.Parent:WaitForChild("Slim")).new()
		local function add(x, y, z)
			local u, v = Paint.at(x, z)
			return { v = mesh:AddVertex(Vector3.new(x, y + LIFT - middle, z) * METRE), uv = mesh:AddUV(Vector2.new(u / SIZE, v / SIZE)) }
		end
		local function face(p, q, r)
			mesh:SetFaceUVs(mesh:AddTriangle(p.v, q.v, r.v), { p.uv, q.uv, r.uv })
		end
		local points = {}
		local sunk = {}
		for i = 1, #made.points, 3 do
			-- (As the stones are drawn, client/Surface.luau: they stop on the 64 sides of the mat's ring.)
			local x, z, within = Stones.rim(made.points[i], made.points[i + 2])
			table.insert(sunk, within)
			table.insert(points, add(x, math.clamp(made.points[i + 1], -LIFT, top), z))
		end
		local function inside(id) return sunk[id] end
		for i = 1, #made.faces, 3 do
			local a, b, c = made.faces[i], made.faces[i + 1], made.faces[i + 2]
			if not (inside(a) and inside(b) and inside(c)) then face(points[a], points[b], points[c]) end
		end
		local SPOKES, rows = 96, { {}, {} }
		for ring, r in { 14, Paint.OUTER } do
			for s = 0, SPOKES - 1 do
				local a = s / SPOKES * 2 * math.pi
				rows[ring][s + 1] = add(math.sin(a) * r, top + 0.012, math.cos(a) * r) -- (28 mm over the deck as it is drawn)
			end
		end
		for s = 1, SPOKES do
			local next = s % SPOKES + 1
			face(rows[1][s], rows[2][s], rows[2][next])
			face(rows[1][s], rows[2][next], rows[1][next])
		end
		-- (The skin's shape never changes: it is handed over as plain content and the editable copy let go, client/Slim.luau.)
		local content = Content.fromObject(mesh)
		local okay, result, plain = pcall(function() return Assets:CreateDataModelContentAsync(content) end)
		local kept = okay and result == Enum.CreateContentResult.Success
		if kept then content = plain end
		local part = Assets:CreateMeshPartAsync(content)
		if kept then mesh:Destroy() end
		part.Name, part.Anchored, part.CanCollide, part.CanQuery, part.CanTouch, part.CastShadow = "Paint", true, false, false, false, false
		part.DoubleSided, part.Color, part.Material = true, Color3.new(1, 1, 1), Enum.Material.SmoothPlastic
		-- (Clear where there is no paint. A script may not set a surface's maps: the room makes it with them.)
		local skin = Assets:CreateSurfaceAppearanceAsync({ ColorMap = Content.fromObject(image) })
		skin.AlphaMode = Enum.AlphaMode.Transparency
		skin.Parent = part
		-- (It is put in the world with the first paint: a clear skin a centimetre over every stone shimmered
		-- against them from far off, on a bowl nobody had painted.)
		part.CFrame = CFrame.new(0, middle * METRE, 0)
		skinPart = part
	end
	-- (Tried a few times: a room just begun can refuse a mesh.)
	local made, why
	for _ = 1, 4 do
		made, why = pcall(skinned)
		if made then break end
		warn("rax paint skin: " .. tostring(why))
		task.wait(2)
	end
	local tell = shared:FindFirstChild("Tell")
	if tell then tell:FireServer("paint " .. (if made then "skin ok" else "no skin: " .. tostring(why):sub(1, 160))) end

	-- Strokes from the room wait their turn: a few thousand pixels a frame, so a late comer's first
	-- seconds are not spent on everybody's old paint.
	-- (What a frame's strokes touched goes to the picture once, as one box, and not once a stroke: each
	-- write costs the card the picture again.)
	local waiting, scrap = {}, nil
	local dl, dt_, dr, db = nil, 0, 0, 0
	local function lay(s)
		if skinPart and not skinPart.Parent then skinPart.Parent = bowl end
		local left, top, wide, high = Paint.stroke(pixels, s[1], s[2], s[3], s[4], s[5], s[6], s[7], s[8])
		if not left then return 0 end
		if dl then
			dl, dt_, dr, db = math.min(dl, left), math.min(dt_, top), math.max(dr, left + wide), math.max(db, top + high)
		else
			dl, dt_, dr, db = left, top, left + wide, top + high
		end
		return wide * high
	end
	local function show()
		if not dl or not image then return end
		local wide, high = dr - dl, db - dt_
		if not scrap or buffer.len(scrap) ~= wide * high * 4 then scrap = buffer.create(wide * high * 4) end
		for row = 0, high - 1 do buffer.copy(scrap, row * wide * 4, pixels, ((dt_ + row) * SIZE + dl) * 4, wide * 4) end
		image:WritePixelsBuffer(Vector2.new(dl, dt_), Vector2.new(wide, high), scrap)
		dl = nil
	end
	local function sound(name, volume, at)
		local id = heard[name]
		if not id then return end
		-- (Through rax's mixer, client/Audio.luau: one with a place is full to 2 m, sfx.mjs:632.)
		require(script.Parent:WaitForChild("Audio")).play(name, { at = at, volume = volume, ref = 2, life = 0.5 })
	end
	local hissed = setmetatable({}, { __mode = "k" })
	event.OnClientEvent:Connect(function(strokes, by)
		if by == me then return end -- (⏩ this screen's own stroke was laid as it was sprayed, below)
		for _, s in strokes do table.insert(waiting, s) end
		-- (Another's can is heard from where its paint lands: at most one hiss in 55 ms.)
		if by and by ~= me and os.clock() - (hissed[by] or 0) > 0.055 then
			hissed[by] = os.clock()
			local s = strokes[1]
			sound("spray", 0.5 * s[8], Vector3.new(s[3], Stones.height(math.min(math.sqrt(s[3] ^ 2 + s[4] ^ 2), 14)), s[4]) * METRE)
		end
	end)

	-- The ring at the crosshair.
	local gui = Instance.new("ScreenGui")
	gui.Name, gui.ResetOnSpawn, gui.IgnoreGuiInset, gui.DisplayOrder = "Spray", false, true, 6
	local ring = Instance.new("Frame")
	ring.AnchorPoint, ring.Position, ring.BackgroundTransparency, ring.Visible = Vector2.new(0.5, 0.5), UDim2.fromScale(0.5, 0.5), 1, false
	local round = Instance.new("UICorner")
	round.CornerRadius, round.Parent = UDim.new(1, 0), ring
	local line = Instance.new("UIStroke")
	line.Thickness, line.Parent = 2, ring
	local dot = Instance.new("Frame")
	dot.AnchorPoint, dot.Position, dot.Size, dot.BorderSizePixel = Vector2.new(0.5, 0.5), UDim2.fromScale(0.5, 0.5), UDim2.fromOffset(3, 3), 0
	dot.Parent = ring
	ring.Parent = gui
	gui.Parent = me:WaitForChild("PlayerGui")

	local rt, lastHiss, lastRattle, stride = 0, 0, 0, 0
	local shownAt, sentAt, cost, costs, told = 0, 0, 0, 0, 0
	local Ahead, tip = require(shared:WaitForChild("Ahead")), nil -- (⏩ where this screen's own last stroke ended)
	Input.InputChanged:Connect(function(input)
		if input.KeyCode == Enum.KeyCode.ButtonR2 then rt = input.Position.Z end
	end)
	Run.Heartbeat:Connect(function(dt)
		-- The room's strokes, a share a frame.
		local spent = 0
		local began = os.clock()
		while #waiting > 0 and spent < 6000 do spent += lay(table.remove(waiting, 1)) + 40 end
		-- (The picture is sent to the card thirty times a second at most.)
		if dl and began - shownAt >= 1 / 30 then
			shownAt = began
			show()
		end
		if spent > 0 then
			cost, costs = cost + (os.clock() - began) * 1000, costs + 1
			if tell and began - told > 10 then
				told = began
				tell:FireServer(string.format("spray cost %.2f ms over %d frames", cost / costs, costs))
				cost, costs = 0, 0
			end
		end

		local body = me.Character
		local tool = body and body:FindFirstChild("Spray paint")
		local head, root, human = body and body:FindFirstChild("Head"), body and body:FindFirstChild("HumanoidRootPart"), body and body:FindFirstChildOfClass("Humanoid")
		if not tool or not head or not root or not human or human.Health <= 0 then
			ring.Visible = false
			return
		end
		local color = tool:GetAttribute("Ink") or 0xff167d
		local ink = Paint.ink(color, math.floor(os.clock() * 60))
		local pressure = if rt > 0.03 then rt else 0
		if Input:IsMouseButtonPressed(Enum.UserInputType.MouseButton1) or Input:IsKeyDown(Enum.KeyCode.F) or Input:IsKeyDown(Enum.KeyCode.E) then pressure = 1 end
		local now = os.clock()
		ring.Visible = true
		local size = 2 * math.round(8 + math.round(pressure * (3 + math.sin(now * 4 * math.pi))))
		ring.Size = UDim2.fromOffset(size * 2, size * 2)
		line.Color = Color3.fromRGB(bit32.band(bit32.rshift(ink, 16), 255), bit32.band(bit32.rshift(ink, 8), 255), bit32.band(ink, 255))
		dot.BackgroundColor3 = if ink == 0 then Color3.new(0, 0, 0) else Color3.new(1, 1, 1)
		-- The pea rattles on a step (at most once in 150 ms).
		local speed = (root.AssemblyLinearVelocity * Vector3.new(1, 0, 1)).Magnitude * 0.3
		stride += speed * dt
		if stride > 0.9 and human.FloorMaterial ~= Enum.Material.Air and now - lastRattle > 0.15 then
			stride, lastRattle = 0, now
			sound("canRattle", 0.25 + 0.4 * math.min(1, speed / 10))
		end
		if pressure == 0 then return end
		local camera = workspace.CurrentCamera
		local params = RaycastParams.new()
		params.FilterDescendantsInstances, params.IgnoreWater = { body }, true
		local hit = workspace:Raycast(camera.CFrame.Position, camera.CFrame.LookVector * 400, params)
		if not hit or hit.Normal.Y <= 0 then return end
		local at = hit.Position * 0.3
		local r = math.sqrt(at.X ^ 2 + at.Z ^ 2)
		if r > Paint.OUTER or r < 3.74 or (head.Position * 0.3 - at).Magnitude > Paint.REACH or math.abs(at.Y - Stones.height(math.min(r, 14))) > 0.4 then return end
		-- (The room is told thirty times a second: it joins each place to the last, so the line is whole.)
		if now - sentAt < 1 / 30 then return end
		sentAt = now
		event:FireServer(at, pressure)
		-- ⏩ The painter's own stroke is laid now, by the room's own rule for it (shared/Ahead.luau join;
		-- server/Things.luau spray), and not when the room's word of it has come back: only the painter's
		-- screen ever shows it. On the picture in this frame, if the card has not had one in a thirtieth of a second.
		local stroke
		stroke, tip = Ahead.join(tip, at.X, at.Z, now)
		if stroke then
			local tick = math.floor(now * 60)
			local y = Stones.height(math.min(math.sqrt(stroke[3] ^ 2 + stroke[4] ^ 2), 14))
			local range = (head.Position * 0.3 - Vector3.new(stroke[3], y, stroke[4])).Magnitude
			lay({ stroke[1], stroke[2], stroke[3], stroke[4], Paint.ink(color, tick), tick % 1000000 + me.UserId % 64, math.round(range * 100) / 100, math.round(math.clamp(pressure, 0, 1) * 100) / 100 })
			if dl and now - shownAt >= 1 / 30 then
				shownAt = now
				show()
			end
		end
		if now - lastHiss > 0.055 then
			lastHiss = now
			sound("spray", 0.5 * pressure)
		end
	end)
end
