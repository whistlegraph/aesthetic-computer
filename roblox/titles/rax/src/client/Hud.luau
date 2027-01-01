-- rax's screen over the room, in rax's type (rax/SCREEN.md). What stands where:
--
--   top left      the place in metres, and under it what the last update changed
--   top right     one line: the version, the frame chart and fps, the link and ping, the clock
--   bottom left   the name, four hearts over it, the face over them, and beside the face the pulse
--   bottom right  the keys. A cap takes the colour of what it does, and is lit while it is down
--
-- Lengths are HUD pixels, `unit` screen pixels each, measured from the screen's
-- safe margins. Names, the place and the keys are in font_1. Every reading is
-- in the small face. All type has rax's ink one pixel right and down.
local Players, Input, Gui, Run = game:GetService("Players"), game:GetService("UserInputService"), game:GetService("GuiService"), game:GetService("RunService")
local hex = Color3.fromHex
local dim, pale, white, ink = hex("8b90a0"), hex("d0d4e0"), hex("ffffff"), hex("181818")
local ACTION = { move = hex("6bb6ff"), look = hex("8fd3ff"), jump = hex("3fb950"), camera = hex("b46bff"), zoom = hex("8fd3ff"), fire = hex("ff9f43"), dash = hex("ffe066"), drop = hex("ff6b6b") }
local AXES = { hex("ff6b6b"), hex("3fb950"), hex("6bb6ff") }
local GOOD, FAIR, POOR = hex("3fb950"), hex("ffe066"), hex("ff6b6b")
local METRES = 0.3 -- to a stud
local INTRO, STILL = 14, 2.5 -- seconds the keys stay after the gun is taken, and of standing still before they come back
local NEWS = 7 -- seconds the update line stays
local LEGEND = {
	pad = { "[LS] move / [RS] look", "[A] jump" },
	padGun = { "[LS] move / [RS] look", "[RT] fire / [LT] zoom", "[A] jump / [L3] dash", "[Y] camera / [X] drop" },
	keys = { "[w][a][s][d] move", "[space] jump" },
	keysGun = { "[w][a][s][d] move / [mouse] look", "[click] fire / [z] zoom", "[space] jump / [v] camera / [x] drop" },
}
-- What a PlayStation pad calls them.
local SHAPES = { A = "✕", B = "○", X = "□", Y = "△", RT = "R2", LT = "L2" }
local BUTTONS = { A = "ButtonA", Y = "ButtonY", L3 = "ButtonL3", X = "ButtonX" }
local KEYS = { w = "W", a = "A", s = "S", d = "D", z = "Z", v = "V", x = "X", space = "Space" }
local HEART = { ".#.#.", "#####", "#####", ".###.", "..#.." }

-- (value - floor) / span, kept in 0 to 1: how far a reading is into its bad range.
local function into(value, floor, span) return math.clamp((value - floor) / span, 0, 1) end

return function(shared)
	local player = Players.LocalPlayer
	local Type, Feel, Wire = require(shared:WaitForChild("Type")), require(shared:WaitForChild("Feel")), require(shared:WaitForChild("Wire"))
	local gui = Instance.new("ScreenGui")
	gui.Name, gui.ResetOnSpawn, gui.IgnoreGuiInset, gui.DisplayOrder = "Rax", false, true, 5
	gui.Parent = player:WaitForChild("PlayerGui")

	local unit, safeX, safeY, view = 2, 16, 12, Vector2.new(1280, 720)
	local function holder(name, parent)
		local frame = Instance.new("Frame")
		frame.Name, frame.BackgroundTransparency, frame.BorderSizePixel, frame.Parent = name, 1, 0, parent or gui
		return frame
	end
	-- A block of HUD pixels, x and y from its parent's top left.
	local function px(parent, x, y, wide, tall, color)
		local dot = Instance.new("Frame")
		dot.BorderSizePixel, dot.BackgroundColor3 = 0, color
		dot.Position, dot.Size, dot.Parent = UDim2.fromOffset(x * unit, y * unit), UDim2.fromOffset(wide * unit, tall * unit), parent
		return dot
	end
	local place, news, top, card, readings, foot, arrival = holder("Place"), holder("News"), holder("Top"), holder("Card"), holder("Readings"), holder("Foot"), holder("Arrival")

	-- Spans on one row, left to right. A span is { text, color, gap, face } or a cap, { cap, color }. → its width in HUD pixels
	local function row(parent, spans, caps)
		local x = 0
		for _, span in spans do
			if span.cap then
				local wide = Type.wide(span.cap) + 3
				local box = px(parent, x, 0, wide, 10, span.color)
				local letters = Type.draw(box, span.cap, span.color, unit)
				letters.Position = UDim2.fromOffset(2 * unit, 0)
				table.insert(caps, { name = span.name, box = box, letters = letters, color = span.color, lit = nil })
				x += wide + 2
			else
				local letters, wide = Type.draw(parent, span.text, span.color, unit, span.face, true)
				letters.Position = UDim2.fromOffset(x * unit, 0)
				x += wide + (span.gap or 0)
			end
		end
		return x
	end
	-- A place on a line whose words change: cleared and written again.
	local function write(slot, spans)
		slot:ClearAllChildren()
		return row(slot, spans, {})
	end

	-- "[LS] move / [RS] look" → spans. Each clause takes the colour of its verb.
	local function spansOf(line, names)
		local spans = {}
		for clause in (line .. " / "):gmatch("(.-) / ") do
			if #spans > 0 then table.insert(spans, { text = "/ ", color = dim }) end
			local verb = clause:gsub("%b[]", ""):match("^%s*(.-)%s*$")
			local color, at = ACTION[verb] or pale, 1
			while at <= #clause do
				local from, to, name = clause:find("%[(.-)%]", at)
				local words = clause:sub(at, (from or #clause + 1) - 1):match("^%s*(.-)%s*$")
				if words ~= "" then table.insert(spans, { text = words .. " ", color = color }) end
				if not from then break end
				table.insert(spans, { cap = names[name] or name, name = name, color = color })
				at = to + 1
			end
		end
		return spans
	end

	-- The foot: the rows stand in the bottom right, each centred across the widest, the last lowest.
	local caps, shown = {}, nil
	local function legend(which, names)
		foot:ClearAllChildren()
		caps = {}
		local lines = LEGEND[which]
		if not lines then return end
		local step, rows, widest = if view.Y < 240 * unit then 11 else 14, {}, 0
		for i, line in lines do
			local wide = row(holder("Row", foot), spansOf(line, names), caps)
			rows[i], widest = { frame = foot:GetChildren()[i], wide = wide }, math.max(widest, wide)
		end
		local left, above = view.X - safeX - widest * unit, view.Y - safeY - (step * #lines + 6) * unit
		for i, r in rows do
			r.frame.Position = UDim2.fromOffset(left + math.floor((widest - r.wide) / 2) * unit, above + (i - 1) * step * unit)
		end
	end

	-- The bottom left. From the margin up: the name, four hearts, then the face in its rim.
	local face, rim, hearts, pulse, number, rounds, beats
	local function corner()
		card:ClearAllChildren()
		readings:ClearAllChildren()
		card.Position = UDim2.fromOffset(safeX, view.Y - safeY - 48 * unit) -- (its top is 48 over the margin)
		Type.draw(card, player.DisplayName, white, unit, nil, true).Position = UDim2.fromOffset(0, 38 * unit)
		px(card, 1, 27, 26, 1, ink) -- the rim's shadow, under it and to its right
		px(card, 26, 2, 1, 25, ink)
		rim = px(card, 0, 1, 26, 26, hex("5a5f70"))
		face = Instance.new("ImageLabel")
		face.BorderSizePixel, face.BackgroundColor3 = 0, hex("0a0a14")
		face.Position, face.Size = UDim2.fromOffset(unit, unit), UDim2.fromOffset(24 * unit, 24 * unit)
		face.Image, face.Parent = `rbxthumb://type=AvatarHeadShot&id={player.UserId}&w=150&h=150`, rim
		-- Four hearts of 25 health each. A heart's five columns are 5 health each.
		hearts = {}
		for heart = 0, 3 do
			for r, line in HEART do
				for c = 1, 5 do
					if line:sub(c, c) == "#" then
						px(card, 1 + heart * 6 + c, 28 + r, 1, 1, ink)
						table.insert(hearts, { dot = px(card, heart * 6 + c, 27 + r, 1, 1, ink), need = heart * 25 + (c - 1) * 5, high = r == 2 })
					end
				end
			end
		end
		-- Beside the face: a small heart that lights on each beat, and the beats a minute.
		readings.Position = UDim2.fromOffset(safeX + 33 * unit, view.Y - safeY - 25 * unit)
		-- The rounds left in the gun, before it: a small round and the count, red when nearly out.
		rounds, beats = holder("Rounds", readings), holder("Beats", readings)
		pulse = holder("Pulse", beats)
		number = holder("Number", beats)
		number.Position = UDim2.fromOffset(8 * unit, -unit)
	end
	local function beatShape(flat, color)
		pulse:ClearAllChildren()
		for r, line in (if flat then { "", "", "#####" } else HEART) do
			for c = 1, #line do
				if line:sub(c, c) == "#" then
					px(pulse, c, r, 1, 1, ink)
					px(pulse, c - 1, r - 1, 1, 1, color).Name = "Ink"
				end
			end
		end
	end

	-- The top right, one line. From the left: the version, the frames and fps, the link and ping, the clock.
	local badge, chart, columns, fps, link, tracks, ping, clock
	local function line()
		top:ClearAllChildren()
		local parts = {
			{ name = "badge", wide = Type.wide("v888", "small"), gap = 6 },
			{ name = "chart", wide = 16, gap = 2 }, { name = "fps", wide = Type.wide("888fps", "small"), gap = 5 },
			{ name = "link", wide = 12, gap = 2 }, { name = "ping", wide = Type.wide("888 ms", "small"), gap = 6 },
			{ name = "clock", wide = Type.wide("88:88:88", "small") + 7 + Type.wide("pm", "small"), gap = 0 },
		}
		local wide, slots = 0, {}
		for _, part in parts do wide += part.wide + part.gap end
		top.Position = UDim2.fromOffset(view.X - safeX - wide * unit, safeY)
		local x = 0
		for _, part in parts do
			slots[part.name] = holder(part.name, top)
			slots[part.name].Position = UDim2.fromOffset(x * unit, 0)
			x += part.wide + part.gap
		end
		badge, fps, ping, clock = slots.badge, slots.fps, slots.ping, slots.clock
		write(badge, { { text = "v" .. game.PlaceVersion, color = white, face = "small" } })
		-- The frame chart: a plate of 16 by 7, a column a frame, taller the longer the frame took.
		chart, columns = slots.chart, {}
		px(chart, 1, 1, 16, 7, ink)
		px(chart, 0, 0, 16, 7, hex("1c222b"))
		for i = 1, 14 do columns[i] = px(chart, i, 6, 1, 1, GOOD) end
		-- The link: two tracks, the delay over the unevenness, each lit as far as it is well.
		link, tracks = slots.link, {}
		px(link, 0, 0, 12, 6, ink)
		for i, y in { 1, 4 } do
			px(link, 0, y, 12, 2, hex("343943"))
			tracks[i] = px(link, 0, y, 0, 2, hex("75d3a9"))
		end
	end

	-- Someone comes in: their name, large, in the face of a handle.
	local function arrive(name)
		arrival:ClearAllChildren()
		local big = math.max(1, unit - 1)
		local letters, wide = Type.draw(arrival, name, white, big, "bold", true)
		letters.Position = UDim2.fromOffset(math.floor((view.X - wide * big) / 2), safeY + 26 * unit)
		task.delay(4, function()
			if letters.Parent then letters:Destroy() end
		end)
	end

	-- The line under the place. It is laid by the screen's own pixel and margins, so it is written again when
	-- they are first known and when they change (it used to be written once, by the numbers of a screen not
	-- yet measured, and lay over the place). Too long for one row, it goes on in rows under it.
	local saying, layNews = nil, nil
	layNews = function()
		news:ClearAllChildren()
		if not saying or os.clock() > saying.till then return end
		local room = (view.X - 2 * safeX) / unit
		local face = if Type.wide(saying.text) > room then "small" else nil
		local rows, now_ = {}, ""
		for word in saying.text:gmatch("%S+") do
			local next_ = if now_ == "" then word else now_ .. " " .. word
			if Type.wide(next_, face) > room and now_ ~= "" then
				table.insert(rows, now_)
				now_ = word
			else now_ = next_ end
		end
		table.insert(rows, now_)
		news.Position = UDim2.fromOffset(safeX, safeY + 13 * unit)
		for i, text in rows do
			local line = Instance.new("Frame")
			line.BackgroundTransparency, line.BorderSizePixel, line.Position, line.Parent = 1, 0, UDim2.fromOffset(0, (i - 1) * (if face then 9 else 11) * unit), news
			row(line, { { text = text, color = saying.color, face = face } }, {})
		end
	end
	local function say(text, color)
		saying = { text = text, color = color, till = os.clock() + NEWS }
		layNews()
		task.delay(NEWS + 0.05, layNews)
	end
	-- What the last update changed, under the place, for a while after it is known.
	local told = false
	local function tell()
		local version, _, words = tostring(shared:GetAttribute("Update") or ""):match("^(%d+) (%d+) (.+)$")
		if told or not version then return end
		told = true
		say(`New in raX. {words}.`, hex("8fffd4"))
	end
	shared:GetAttributeChangedSignal("Update"):Connect(tell)
	-- What is said to the room from outside, on the same line.
	shared:GetAttributeChangedSignal("Said"):Connect(function()
		local words = tostring(shared:GetAttribute("Said") or ""):match("^%S+ (.+)$")
		if not words then return end
		say(words, white)
	end)

	local function device()
		if Input.PreferredInput.Name == "Touch" then return "touch", {} end
		if Input.PreferredInput.Name ~= "Gamepad" then return "keys", {} end
		local cross = Input:GetStringForKeyCode(Enum.KeyCode.ButtonA) == "ButtonCross"
		return "pad", if Wire.device(Gui:IsTenFootInterface(), cross, "Gamepad") == "PlayStation" then SHAPES else {}
	end

	-- Is the key or button of this cap down?
	local function down(name, sticks)
		if sticks[name] ~= nil then return sticks[name] end
		if BUTTONS[name] then
			local pads = Input:GetConnectedGamepads()
			return #pads > 0 and Input:IsGamepadButtonDown(pads[1], Enum.KeyCode[BUTTONS[name]])
		end
		if name == "click" then return Input:IsMouseButtonPressed(Enum.UserInputType.MouseButton1) end
		return KEYS[name] ~= nil and Input:IsKeyDown(Enum.KeyCode[KEYS[name]])
	end

	-- The frames, newest last, and the link's two measures (rax/connection.mjs).
	local frames, rtt, jitter, pinged, fpsAt = table.create(14, 1000 / 60), nil, 0, 0, 0
	Run.RenderStepped:Connect(function(dt)
		table.remove(frames, 1)
		table.insert(frames, dt * 1000)
	end)

	-- The pulse (rax/gait.mjs stepVitals): rest, a gun in hand, effort, a shot fired, and health lost.
	local rest = 66 + (player.UserId % 4) * 2
	local bpm, phase, thrill, beatLit, beatSaid = rest, 0, 0, nil, nil
	local lastHealth, hurtAt = 100, -math.huge

	local stillSince, tookAt = os.clock(), 0
	local lastPlace, lastClock, lastFilled, lastRounds = "", "", nil, nil
	Run.Heartbeat:Connect(function(dt)
		local camera, now = workspace.CurrentCamera, os.clock()
		local body = player.Character
		local root, human = body and body:FindFirstChild("HumanoidRootPart"), body and body:FindFirstChildOfClass("Humanoid")
		local gun = body ~= nil and body:FindFirstChild(Feel.GUN) ~= nil
		local input, names = device()
		local which = if input == "touch" then "none" else input .. (if gun then "Gun" else "")
		-- The screen's size sets the size of a HUD pixel, and the margins keep clear of a television's edge.
		local size = camera.ViewportSize
		if size ~= view or which ~= shown then
			if which ~= shown and gun then tookAt = now end
			view, shown = size, which
			unit = math.max(2, math.floor(size.Y / 360))
			safeX, safeY = math.max(8 * unit, math.floor(size.X * 0.04)), math.max(6 * unit, math.floor(size.Y * 0.04))
			legend(which, names)
			corner()
			line()
			layNews()
			lastPlace, lastClock, lastFilled, beatLit, beatSaid, lastRounds = "", "", nil, nil, nil, nil
		end
		tell()

		-- The place, in metres, each axis in its colour.
		if root then
			local at = root.Position * METRES
			local text = string.format("%.1f,%.1f,%.1f", at.X, at.Y, at.Z)
			if text ~= lastPlace then
				lastPlace = text
				local spans, n = {}, 0
				for value in text:gmatch("[^,]+") do
					n += 1
					if n > 1 then table.insert(spans, { text = ",", color = dim }) end
					table.insert(spans, { text = value, color = AXES[n] })
				end
				place.Position = UDim2.fromOffset(safeX, safeY)
				write(place, spans)
			end
			if root.AssemblyLinearVelocity.Magnitude > 2 then stillSince = now end
		end

		-- Health, as a hundred. The hearts empty from the right. A hit turns the rim red for 350 ms.
		local health = if human and human.MaxHealth > 0 then math.clamp(human.Health / human.MaxHealth * 100, 0, 100) else 0
		if health < lastHealth then hurtAt = now end
		lastHealth = health
		local hurt = now - hurtAt
		rim.BackgroundColor3 = if hurt < 0.35 then POOR else hex("5a5f70")
		local red = if hurt < 0.35 then (1 - hurt / 0.35) * 0.55 else 0
		if health > 0 and health < 35 then red = math.max(red, (0.5 + 0.5 * math.sin(now / 0.16)) * 0.25 * (1 - health / 35)) end
		face.ImageColor3 = if health <= 0 then Color3.new(0.25, 0.25, 0.25) else white:Lerp(hex("ff2a2a"), red)
		if health ~= lastFilled then
			lastFilled = health
			for _, heart in hearts do
				heart.dot.BackgroundColor3 = if health > heart.need then (if heart.high then hex("ff9cad") else hex("ff496e")) else hex("49303d")
			end
		end

		-- The pulse climbs in about a second and settles over five. The small heart lights for the first fifth of a beat.
		local alive = health > 0
		if alive then
			local speed = if root then (root.AssemblyLinearVelocity * Vector3.new(1, 0, 1)).Magnitude * METRES else 0
			thrill = if now - (player:GetAttribute("Shot") or -math.huge) < 0.4 then 1 else thrill * math.exp(-dt / 2.6)
			local target = rest + (if gun then 12 else 0) + 38 * math.min(1, speed / 7) + 30 * thrill + 14 * (1 - health / 100)
			if bpm == 0 then bpm = rest end
			bpm += (target - bpm) * (1 - math.exp(-dt / (if target > bpm then 1.15 else 5.5)))
			phase = (phase + dt * bpm / 60) % 1
		else
			bpm, phase = 0, 0
		end
		local left = if gun then player:GetAttribute("Rounds") or Feel.CLIP else false
		if left ~= lastRounds then
			lastRounds = left
			rounds:ClearAllChildren()
			beats.Position = UDim2.fromOffset(if left then (9 + Type.wide("88", "small") + 4) * unit else 0, 0)
			if left then
				for r, line in { ".###.", ".###.", ".###.", ".###.", "..#.." } do
					for c = 1, 5 do
						if line:sub(c, c) == "#" then
							px(rounds, c + 1, r, 1, 1, ink)
							px(rounds, c, r - 1, 1, 1, hex("ffc400"))
						end
					end
				end
				local count = holder("Count", rounds)
				count.Position = UDim2.fromOffset(9 * unit, -unit)
				write(count, { { text = tostring(left), color = if left <= 3 then POOR else hex("ffe066"), face = "small" } })
			end
		end
		local lit = if not alive then "flat" elseif phase < 0.2 then "beat" else "rest"
		if lit ~= beatLit then
			beatLit = lit
			beatShape(lit == "flat", if lit == "beat" then hex("ff797e") else hex("ad525f"))
		end
		local said = tostring(math.round(bpm))
		if said ~= beatSaid then
			beatSaid = said
			write(number, { { text = said, color = hex("f4bcc2"), face = "small" } })
		end

		-- The frame chart: the last 14 frames, 3 pixels to a sixtieth of a second, to 7.
		for i, ms in frames do
			local tall = math.clamp(math.round(ms / (1000 / 60) * 3), 1, 7)
			local column = columns[i]
			column.Position, column.Size = UDim2.fromOffset(i * unit, (7 - tall) * unit), UDim2.fromOffset(unit, tall * unit)
			column.BackgroundColor3 = if ms < 20 then hex("77dda2") elseif ms < 34 then hex("ffcf69") else hex("ff8580")
		end
		if now - fpsAt > 0.5 then
			fpsAt = now
			local sum = 0
			for _, ms in frames do sum += ms end
			local mean = sum / #frames
			write(fps, { { text = math.round(1000 / mean) .. "fps", color = if mean < 20 then hex("77dda2") elseif mean < 34 then hex("ffcf69") else hex("ff8580"), face = "small" } })
		end

		-- The link, asked once a second. Delay and unevenness each dim their own track.
		if now - pinged > 1 then
			pinged = now
			local trip = player:GetNetworkPing() * 1000
			jitter = if rtt then jitter + (math.abs(trip - rtt) - jitter) * 0.15 else 0
			rtt = if rtt then rtt + (trip - rtt) * 0.15 else trip
			local delay, uneven = into(rtt, 60, 460) * 0.85, into(jitter, 12, 125)
			local bars = math.max(1, math.round(4 * (1 - math.max(delay, uneven))))
			for i, lost in { delay, uneven } do -- (the delay is the upper track)
				tracks[i].Size = UDim2.fromOffset(math.round((1 - lost) * 12) * unit, 2 * unit)
				tracks[i].BackgroundColor3 = if lost < 0.1 then hex("75d3a9") elseif i == 1 then hex("ffbd73") else hex("70bdea")
			end
			write(ping, { { text = math.round(rtt) .. " ms", color = if bars >= 3 then GOOD elseif bars >= 2 then FAIR else POOR, face = "small" } })
		end

		-- The time of day: the hour bright, the minutes paler, the seconds dim, am or pm in orange by day and violet by night.
		local date = os.date("*t")
		local text = string.format("%d:%02d:%02d", (date.hour + 11) % 12 + 1, date.min, date.sec)
		if text ~= lastClock then
			lastClock = text
			local hour, minute, second = text:match("(%d+):(%d+):(%d+)")
			local day = date.hour >= 6 and date.hour < 18
			write(clock, {
				{ text = hour, color = white, gap = 1, face = "small" }, { text = ":", color = dim, gap = 1, face = "small" },
				{ text = minute, color = pale, gap = 1, face = "small" }, { text = ":", color = dim, gap = 1, face = "small" },
				{ text = second, color = dim, gap = 3, face = "small" },
				{ text = if date.hour < 12 then "am" else "pm", color = if day then hex("ffb86b") else hex("b46bff"), face = "small" },
			})
		end

		-- The keys show while the body stands, and light while they are down.
		foot.Visible = now - tookAt < INTRO or now - stillSince > STILL
		if not foot.Visible then return end
		local sticks = { mouse = false }
		local pads = Input:GetConnectedGamepads()
		if #pads > 0 then
			for _, state in Input:GetGamepadState(pads[1]) do
				local key, at = state.KeyCode, state.Position
				if key == Enum.KeyCode.Thumbstick1 then sticks.LS = at.Magnitude > 0.3
				elseif key == Enum.KeyCode.Thumbstick2 then sticks.RS = at.Magnitude > 0.3
				elseif key == Enum.KeyCode.ButtonL2 then sticks.LT = at.Z > 0.1
				elseif key == Enum.KeyCode.ButtonR2 then sticks.RT = at.Z > 0.1 end
			end
		end
		for _, cap in caps do
			local lit = down(cap.name, sticks) == true
			if lit ~= cap.lit then
				cap.lit = lit
				cap.box.BackgroundColor3 = if lit then cap.color else cap.color:Lerp(ink, 0.72)
				Type.tint(cap.letters, if lit then ink else cap.color)
			end
		end
	end)

	Players.PlayerAdded:Connect(function(other) arrive(other.DisplayName) end)
	task.delay(1, arrive, player.DisplayName)
end
