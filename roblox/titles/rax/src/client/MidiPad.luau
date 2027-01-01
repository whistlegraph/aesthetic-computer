-- 🎛️ The pad that voices the walkway's piano (rax/pieces/midi-pad.mjs; bell-grip.mjs:41 VOICE_PANEL;
-- client.mjs:957; AC's lib/notepat-programs.mjs gmDigitSelection): a small screen on the rail, on the side
-- of the bowl away from the piano, 0.5 by 0.75 m and 64 by 96 pixels, on a dark slab. Its keys are a
-- laptop's black caps. Every number, colour and name is shared/PianoPlan.luau (../../piano.mjs).
--
--   what it shows   the MIDI mark (a DIN socket), the voice's number in red, 001 to 128, and under it the
--                   voice's name, which slides past if it is long, with a rest at each end
--   its keys        1 to 9, then - 0 +. A digit types a number as Notepat's own digit keys take it: digits
--                   within 0.8 s of each other are one number, of three at most, and each digit as it lands
--                   picks that voice (a lone 0 waits for the digit after it). What is being typed is shown
--                   in yellow. - and + step to the voice before and after, round the 128, and held they
--                   keep stepping: after 0.4 s, every 0.14 s
--   a key pressed   sinks a pixel and turns red. Each press ticks: the ring's note for its digit, 35 ms
--                   (sfx.mjs:3479 ringMove)
--   for the room    a pick is sent to the room (server/Piano.server.luau), and every screen shows what the
--                   room has. The pad that asked shows its own pick until the room says the same, or 1.5 s
--
-- It is worked as any screen is (client/Focus.luau): aimed at from within 7 m and pressed, or gone in to.
--
-- Not here: the voices themselves (client/Piano.luau: the piano has only its plain tone, so the number
-- changes no sound yet); the reminder rax gives a guest who picks (client.mjs:960 remindGuest); the pad
-- hidden during a court game or a focused bowl (client.mjs:11900), which this room does not have.
local Run = game:GetService("RunService")
local METRE = 1 / 0.3
local LOUD = 29 -- a Roblox volume to one of rax's (client/Song.luau)
local UNIT = 8 -- the screen's own pixels to one of the pad's
local REPEAT_AFTER, REPEAT = 0.4, 0.14 -- (midi-pad.mjs:104, :92)

local function hex(n) return Color3.fromRGB(bit32.rshift(n, 16), bit32.band(bit32.rshift(n, 8), 255), bit32.band(n, 255)) end

return function(shared)
	local Plan = require(shared:WaitForChild("PianoPlan"))
	local Type = require(shared:WaitForChild("Type"))
	local Focus, Audio = require(script.Parent:WaitForChild("Focus")), require(script.Parent:WaitForChild("Audio"))
	local F, INK = Plan.panel, {}
	for name, color in Plan.inks do INK[name] = hex(color) end
	local event = nil -- (the room's side may come late, or not at all: the pad is drawn meanwhile)
	task.spawn(function() event = shared:WaitForChild("PianoVoice", 120) end)

	-- 🧱 The slab and the screen (view.mjs:14764: the slab 0.06 larger than the face, 0.004 behind it).
	local yaw = math.rad(F.yaw)
	local through = Vector3.new(math.sin(yaw), 0, -math.cos(yaw)) -- (Roblox's: the way the pad's back faces)
	local middle = Vector3.new(F.x, F.y, -F.z) * METRE
	local folder = Instance.new("Folder")
	folder.Name, folder.Parent = "MidiPad", workspace
	local function slab(name, size, behind, color)
		local p = Instance.new("Part")
		p.Name, p.Size, p.Color, p.Material = name, size * METRE, color, Enum.Material.SmoothPlastic
		p.Anchored, p.CanCollide, p.CanTouch, p.CastShadow = true, false, false, false
		local at = middle + through * (behind * METRE)
		p.CFrame, p.Parent = CFrame.lookAt(at, at - through), folder
		return p
	end
	slab("Slab", Vector3.new(F.w + 0.06, F.h + 0.06, F.deep), 0.004 + F.deep / 2, hex(0x2a2d3a))
	local glass = slab("Screen", Vector3.new(F.w, F.h, 0.004), 0.002, INK.BLACK)
	local gui = Instance.new("SurfaceGui")
	gui.Name, gui.Face, gui.LightInfluence, gui.CanvasSize = "Pad", Enum.NormalId.Front, 0, Vector2.new(F.cols, F.rows) * UNIT
	gui.Parent = glass
	local function box(x, y, w, h, color, parent)
		local f = Instance.new("Frame")
		f.BorderSizePixel, f.BackgroundColor3 = 0, color
		f.Position, f.Size, f.Parent = UDim2.fromOffset(x * UNIT, y * UNIT), UDim2.fromOffset(w * UNIT, h * UNIT), parent or gui
		return f
	end
	-- (midi-pad.mjs:77 paint, in its order.)
	box(0, 0, F.cols, F.rows, INK.BLACK)
	box(2, 2, F.cols - 4, 34, INK.CAP)
	box(2, 2, F.cols - 4, 1, INK.CAP_EDGE)
	for i = 1, #Plan.mark, 3 do box(Plan.mark[i], Plan.mark[i + 1], Plan.mark[i + 2], 1, INK.LEGEND) end
	-- (The name is cut off 2 pixels in from each side: midi-pad.mjs:90.)
	local strip = box(2, 24, F.cols - 4, 12, INK.CAP)
	strip.BackgroundTransparency, strip.ClipsDescendants = 1, true
	-- rax's line of text is as wide as its letters' steps, less the last one's gap (panel.mjs:45 textWidth).
	local function wide(text) return math.max(0, Type.wide(text, "small") - 1) end
	local keys = {}
	for i, k in Plan.padKeys do
		local cap, edge = box(k.x, k.y, k.w, k.h - 1, INK.CAP), box(k.x, k.y, k.w, 1, INK.CAP_EDGE)
		local label = Type.draw(gui, k.label, INK.LEGEND, UNIT, "small")
		keys[i] = { k = k, cap = cap, edge = edge, label = label, lx = k.x + math.floor((k.w - wide(k.label)) / 2), digit = tonumber(k.label), state = "" }
	end
	local function keyAt(x, y)
		for _, key in keys do
			local k = key.k
			if x >= k.x and x < k.x + k.w and y >= k.y and y < k.y + k.h then return key end
		end
		return nil
	end

	-- 🖱️ The mouse on the screen (view.mjs:14773; AC's lib/cursor-shape.mjs): a dab of light and a cross, closed
	-- up and yellow while pressed; a pad's is a white point on its shadow.
	local function mark(cells)
		local holder = Instance.new("Frame")
		holder.BackgroundTransparency, holder.Size, holder.ZIndex, holder.Visible = 1, UDim2.fromOffset(0, 0), 10, false
		for _, cell in cells do
			local f = box(cell[1], cell[2], 1, 1, hex(cell[3]), holder)
			f.BackgroundTransparency = 1 - cell[4]
		end
		holder.Parent = gui
		return holder
	end
	local cursors = {
		mouse = { [false] = mark(Plan.cursor.up), [true] = mark(Plan.cursor.down) },
		pad = { [false] = mark({ { 1, 1, 0x000000, 0.85 }, { 0, 0, 0xffffff, 1 } }), [true] = mark({ { 1, 1, 0x000000, 0.85 }, { 0, 0, 0xffe066, 1 } }) }, -- (cursor-shape.mjs:40, inkDown)
	}
	local shownCursor = nil

	-- 🎹 The piece (midi-pad.mjs:39 midiPadPiece).
	local over, buffer, typedAt, asked, askedAt, presses = nil, "", -math.huge, nil, -math.huge, {}
	local function voice(now)
		local real = shared:GetAttribute("PianoVoice") or 0
		if asked ~= nil and (real == asked or now - askedAt > Plan.asked) then asked = nil end
		return asked or real
	end
	local function pick(program, now)
		asked, askedAt = program, now
		if event then event:FireServer(program) end
	end
	local function tick(n)
		local name = if n == 0 then "eyeClick" else "padTick" .. n
		Audio.play(name, { volume = LOUD * (Plan.peaks[name] or 0), life = 1 })
	end
	local function press(key, now)
		if key.digit then
			-- (lib/notepat-programs.mjs:22 gmDigitSelection.)
			buffer = if now - typedAt > Plan.typing or #buffer >= 3 then key.k.label else buffer .. key.k.label
			typedAt = now
			tick(key.digit)
			local value = tonumber(buffer) :: number
			if value ~= 0 then pick(math.min(127, value - 1), now) end
			return
		end
		buffer = ""
		local plus = key.k.label == "+"
		pick((voice(now) + (if plus then 1 else 127)) % 128, now)
		tick(if plus then 1 else 0)
	end

	Focus.mount({
		id = "voice-panel", x = F.x, y = F.y, z = F.z, yaw = F.yaw, pitch = 0, w = F.w, h = F.h, cols = F.cols, rows = F.rows, reach = F.reach,
		act = function(name, x, y, pointer)
			over = keyAt(x, y)
			local now, p = os.clock(), presses[pointer]
			if name == "touch" then
				presses[pointer] = { key = over, over = over, repeatAt = now + REPEAT_AFTER }
				if over then press(over, now) end
			elseif p and name == "draw" then
				p.over = over
			elseif p and name == "lift" then
				presses[pointer] = nil
			end
		end,
		show = function(x, y, down, kind)
			local want = if x then cursors[kind][down == true] else nil
			if shownCursor and shownCursor ~= want then shownCursor.Visible = false end
			shownCursor = want
			if want then
				want.Position, want.Visible = UDim2.fromOffset(math.floor(x) * UNIT, math.floor(y) * UNIT), true
			end
		end,
	})

	local number, numberIs, title, titleIs, spare, slid = nil, nil, nil, nil, 0, nil
	Run.Heartbeat:Connect(function()
		local now = os.clock()
		-- (midi-pad.mjs:96 sim: a held - or + keeps stepping.)
		for _, p in presses do
			if p.key and p.over == p.key and not p.key.digit and now >= p.repeatAt then
				press(p.key, now)
				p.repeatAt = now + REPEAT
			end
		end
		local typing = buffer ~= "" and now - typedAt < Plan.typing
		local program = voice(now)
		local text = if typing then buffer else string.format("%03d", program + 1)
		local is = text .. (if typing then "t" else "r")
		if is ~= numberIs then
			numberIs = is
			if number then number:Destroy() end
			number = Type.draw(gui, text, if typing then INK.TYPED else INK.RED, UNIT * 2, "small")
			number.Position = UDim2.fromOffset((F.cols - 5 - wide(text) * 2) * UNIT, 6 * UNIT)
		end
		if program ~= titleIs then
			titleIs, slid = program, nil
			if title then title:Destroy() end
			local name = Plan.programs[program + 1]
			title = Type.draw(strip, name, INK.LEGEND, UNIT, "small")
			spare = math.max(0, wide(name) - (F.cols - 8))
		end
		-- A long name slides past, with a rest at each end (midi-pad.mjs:86). rax counts its pictures: sixty a second here.
		local lap = spare + 60
		local at = math.floor(now * 60) % (lap * 2)
		local slide = math.clamp((if at < lap then at else lap * 2 - at) - 30, 0, spare)
		if slide ~= slid then
			slid = slide
			title.Position = UDim2.fromOffset((4 - slide - 2) * UNIT, 2 * UNIT)
		end
		for _, key in keys do
			local down = false
			for _, p in presses do
				if p.key == key and p.over == key then down = true end
			end
			local state = if down then "down" elseif key == over then "over" else "up"
			if state ~= key.state then
				key.state = state
				local k, sink = key.k, if down then 1 else 0
				key.cap.BackgroundColor3 = if down then INK.RED elseif state == "over" then INK.CAP_OVER else INK.CAP
				key.cap.Position = UDim2.fromOffset(k.x * UNIT, (k.y + sink) * UNIT)
				key.edge.Visible = not down
				key.label.Position = UDim2.fromOffset(key.lx * UNIT, (k.y + 2 + sink) * UNIT)
				Type.tint(key.label, if down then INK.BLACK else INK.LEGEND)
			end
		end
	end)
end
