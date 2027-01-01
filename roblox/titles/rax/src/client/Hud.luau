-- rax's screen over the room, in rax's type (rax/hud-strips.mjs): the place at
-- the top left, the clock at the top right, the name at the bottom left and
-- the keys at the foot. A key's cap takes the colour of what it does, and is
-- lit while it is down. The keys show while the body stands still, and for a
-- while after the gun is taken.
local Players, Input, Gui, Run = game:GetService("Players"), game:GetService("UserInputService"), game:GetService("GuiService"), game:GetService("RunService")
local hex = Color3.fromHex
local dim, pale, white, ink = hex("8b90a0"), hex("d0d4e0"), hex("ffffff"), hex("0a0a14")
local ACTION = { move = hex("6bb6ff"), look = hex("8fd3ff"), jump = hex("3fb950"), camera = hex("b46bff"), zoom = hex("8fd3ff"), fire = hex("ff9f43"), dash = hex("ffe066") }
local AXES = { hex("ff6b6b"), hex("3fb950"), hex("6bb6ff") }
local METRES = 0.3 -- to a stud
local INTRO, STILL = 14, 2.5 -- seconds the keys stay after the gun is taken, and of standing still before they come back
local LEGEND = {
	pad = { "[LS] move / [RS] look", "[A] jump" },
	padGun = { "[LS] move / [RS] look", "[RT] fire / [LT] zoom", "[A] jump / [L3] dash", "[Y] camera" },
	keys = { "[w][a][s][d] move", "[space] jump" },
	keysGun = { "[w][a][s][d] move / [mouse] look", "[click] fire / [z] zoom", "[space] jump / [v] camera" },
}
-- What a PlayStation pad calls them.
local SHAPES = { A = "✕", B = "○", X = "□", Y = "△", RT = "R2", LT = "L2" }
local BUTTONS = { A = "ButtonA", Y = "ButtonY", L3 = "ButtonL3" }
local KEYS = { w = "W", a = "A", s = "S", d = "D", z = "Z", v = "V", space = "Space" }

return function(shared)
	local player = Players.LocalPlayer
	local Type, Feel, Wire = require(shared:WaitForChild("Type")), require(shared:WaitForChild("Feel")), require(shared:WaitForChild("Wire"))
	local gui = Instance.new("ScreenGui")
	gui.Name, gui.ResetOnSpawn, gui.IgnoreGuiInset, gui.DisplayOrder = "Rax", false, true, 5
	gui.Parent = player:WaitForChild("PlayerGui")

	local unit, safeX, safeY, view = 2, 16, 12, Vector2.new(1280, 720)
	local function holder(name)
		local frame = Instance.new("Frame")
		frame.Name, frame.BackgroundTransparency, frame.BorderSizePixel, frame.Parent = name, 1, 0, gui
		return frame
	end
	local place, clock, card, foot, arrival = holder("Place"), holder("Clock"), holder("Card"), holder("Foot"), holder("Arrival")

	-- Spans on one row, left to right. A span is { text, color, gap } or a cap, { cap, color }. → its width in type pixels
	local function row(parent, spans, caps)
		local x = 0
		for _, span in spans do
			if span.cap then
				local wide = Type.wide(span.cap) + 3
				local box = Instance.new("Frame")
				box.BorderSizePixel, box.Position, box.Size = 0, UDim2.fromOffset(x * unit, 0), UDim2.fromOffset(wide * unit, Type.ROW * unit)
				box.Parent = parent
				local letters = Type.draw(box, span.cap, span.color, unit)
				letters.Position = UDim2.fromOffset(2 * unit, 0)
				table.insert(caps, { name = span.name, box = box, letters = letters, color = span.color, lit = nil })
				x += wide + 2
			else
				local letters, wide = Type.draw(parent, span.text, span.color, unit)
				letters.Position = UDim2.fromOffset(x * unit, 0)
				x += wide + (span.gap or 0)
			end
		end
		return x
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

	local caps, shown = {}, nil -- the caps at the foot, and which legend they are
	local function legend(which, names)
		foot:ClearAllChildren()
		caps = {}
		local lines = LEGEND[which]
		if not lines then return end
		local step, rows, widest = 14, {}, 0
		for i, line in lines do
			local holderRow = Instance.new("Frame")
			holderRow.BackgroundTransparency, holderRow.BorderSizePixel, holderRow.Parent = 1, 0, foot
			local wide = row(holderRow, spansOf(line, names), caps)
			rows[i], widest = { frame = holderRow, wide = wide }, math.max(widest, wide)
		end
		-- The rows stand in the bottom right, each centred across the widest, the last lowest.
		local left, top = view.X - safeX - widest * unit, view.Y - safeY - (step * #lines + 6) * unit
		for i, r in rows do
			r.frame.Position = UDim2.fromOffset(left + math.floor((widest - r.wide) / 2) * unit, top + (i - 1) * step * unit)
		end
	end

	-- The name under the face, at the bottom left.
	local function nameCard()
		card:ClearAllChildren()
		local size = 24 * unit
		local face = Instance.new("ImageLabel")
		face.BorderSizePixel, face.BackgroundColor3, face.Size = 0, ink, UDim2.fromOffset(size, size)
		face.Position = UDim2.fromOffset(safeX + unit, view.Y - safeY - 14 * unit - size)
		face.Image, face.Parent = `rbxthumb://type=AvatarHeadShot&id={player.UserId}&w=150&h=150`, card
		Type.draw(card, player.DisplayName, white, unit).Position = UDim2.fromOffset(safeX, view.Y - safeY - Type.ROW * unit)
	end

	-- Someone comes in: their name, large, in the face of a handle.
	local function arrive(name)
		arrival:ClearAllChildren()
		local big = math.max(1, unit - 1)
		local letters, wide = Type.draw(arrival, name, white, big, true)
		letters.Position = UDim2.fromOffset(math.floor((view.X - wide * big) / 2), safeY + 16 * unit)
		task.delay(4, function()
			if letters.Parent then letters:Destroy() end
		end)
	end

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

	local stillSince, tookAt = os.clock(), 0
	local lastPlace, lastClock = "", ""
	Run.Heartbeat:Connect(function()
		local camera, now = workspace.CurrentCamera, os.clock()
		local body = player.Character
		local root, gun = body and body:FindFirstChild("HumanoidRootPart"), body and body:FindFirstChild(Feel.GUN) ~= nil
		local input, names = device()
		local which = if input == "touch" then "none" else input .. (if gun then "Gun" else "")
		-- The screen's size sets the size of a type pixel, and the margins keep clear of a television's edge.
		local size = camera.ViewportSize
		if size ~= view or which ~= shown then
			if which ~= shown and gun then tookAt = now end
			view, shown = size, which
			unit = math.max(2, math.floor(size.Y / 360))
			safeX, safeY = math.max(8 * unit, math.floor(size.X * 0.04)), math.max(6 * unit, math.floor(size.Y * 0.04))
			legend(which, names)
			nameCard()
			lastPlace, lastClock = "", ""
		end

		-- The place, in metres, each axis in its colour.
		if root then
			local at = root.Position * METRES
			local text = string.format("%.1f,%.1f,%.1f", at.X, at.Y, at.Z)
			if text ~= lastPlace then
				lastPlace = text
				place:ClearAllChildren()
				local spans, n = {}, 0
				for number in text:gmatch("[^,]+") do
					n += 1
					if n > 1 then table.insert(spans, { text = ",", color = dim }) end
					table.insert(spans, { text = number, color = AXES[n] })
				end
				place.Position = UDim2.fromOffset(safeX, safeY)
				row(place, spans, {})
			end
			if root.AssemblyLinearVelocity.Magnitude > 2 then stillSince = now end
		end

		-- The time of day: the hour bright, the minutes paler, the seconds dim, am or pm in orange by day and violet by night.
		local date = os.date("*t")
		local text = string.format("%d:%02d:%02d", (date.hour + 11) % 12 + 1, date.min, date.sec)
		if text ~= lastClock then
			lastClock = text
			clock:ClearAllChildren()
			local hour, minute, second = text:match("(%d+):(%d+):(%d+)")
			local day = date.hour >= 6 and date.hour < 18
			local wide = row(clock, {
				{ text = hour, color = white, gap = 1 }, { text = ":", color = dim, gap = 1 },
				{ text = minute, color = pale, gap = 1 }, { text = ":", color = dim, gap = 1 },
				{ text = second, color = dim, gap = 3 },
				{ text = if date.hour < 12 then "am" else "pm", color = if day then hex("ffb86b") else hex("b46bff") },
			}, {})
			clock.Position = UDim2.fromOffset(view.X - safeX - wide * unit, safeY)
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
