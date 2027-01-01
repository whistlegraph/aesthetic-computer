-- 🔫 The held gun's card, at the bottom middle of the screen (rax/view.mjs:11556 its place, 13937 its
-- drawing): the SMG side on, its $code over it, the trigger's pressure charted in the slide's window with
-- the break line, the trigger itself moving, and every round in the magazine in two rows of 16, spent
-- from the far end, all red at three left. A shot kicks the slide back 2 and flashes the muzzle for 160 ms.
-- Every part has a hard 181818 shadow one right and one down; there is no plate behind.
-- Empty, a plate under it says THROW! (view.mjs:13962): rax's house guns do not reload, the next pull throws them.
-- 🔒 A pull with the room's safety on (server/Arms.luau safe) flashes for 700 ms (view.mjs:13944, 14027): the slide
-- jerks back by round(3·sin(π·age/200)) in its first 200 ms, and a plate over its window says "safety on", pale for
-- 180 ms and then amber, with the pressure not charted under it.
-- Not here: the smoke after a shot.
return function(shared)
	local Players, Input, Run = game:GetService("Players"), game:GetService("UserInputService"), game:GetService("RunService")
	local Type, Feel = require(shared:WaitForChild("Type")), require(shared:WaitForChild("Feel"))
	local player = Players.LocalPlayer
	local hex = Color3.fromHex
	local gui = Instance.new("ScreenGui")
	gui.Name, gui.ResetOnSpawn, gui.IgnoreGuiInset, gui.DisplayOrder, gui.Enabled = "RaxCard", false, true, 5, false
	gui.Parent = player:WaitForChild("PlayerGui")

	local COLS, ROWS, INSET, WIDE, TALL = 16, 2, 6, 65, 63
	local DARK, MID, STEEL = hex("5a5f70"), hex("4a4f5e"), hex("8b90a0")
	local unit, box, slide, trigger, chart, flash, cells, plate, word = 2, nil, nil, nil, {}, {}, {}, nil, nil
	local safe, safeWord, breakLine = nil, nil, nil
	local samples = table.create(30, 0)

	-- A part and its shadow. cx from the gun's left, cy up from its foot.
	local function px(parent, cx, cy, w, h, color)
		local shadow, dot = Instance.new("Frame"), Instance.new("Frame")
		for _, f in { shadow, dot } do f.BorderSizePixel = 0 end
		shadow.BackgroundColor3, shadow.ZIndex, dot.BackgroundColor3, dot.ZIndex = hex("181818"), 1, color, 2
		local x, y = (INSET + cx) * unit, (35 - (cy + h)) * unit
		dot.Position, dot.Size = UDim2.fromOffset(x, y), UDim2.fromOffset(w * unit, h * unit)
		shadow.Position, shadow.Size = UDim2.fromOffset(x + unit, y + unit), dot.Size
		shadow.Parent, dot.Parent = parent, parent
		return dot, shadow
	end
	local function group(parent)
		local f = Instance.new("Frame")
		f.BackgroundTransparency, f.BorderSizePixel, f.Size, f.Parent = 1, 0, UDim2.fromScale(1, 1), parent
		return f
	end

	local function build(view)
		if box then box:Destroy() end
		unit = math.max(2, math.floor(view.Y / 360))
		local safeY = math.max(6 * unit, math.floor(view.Y * 0.04))
		box = Instance.new("Frame")
		box.BackgroundTransparency, box.BorderSizePixel = 1, 0
		box.Size = UDim2.fromOffset(WIDE * unit, TALL * unit)
		box.Position = UDim2.fromOffset(math.round((view.X - WIDE * unit) / 2), view.Y - safeY - TALL * unit)
		box.Parent = gui
		-- The frame, grip, magazine, stock and guard stay; the slide and what is on it kick back.
		px(box, 6, 7, 24, 2, DARK)
		px(box, 6, 8, 20, 1, hex("ff78c8"))
		for r = 0, 5 do px(box, 7, 6 - r - 1, 5, 1, if r % 2 == 0 then DARK else MID) end
		for r = 0, 11 do px(box, 24, 6 - r - 1, 4, 1, if r % 3 == 2 then hex("3a3f50") else MID) end
		px(box, 0, 15, 4, 1, DARK)
		px(box, 0, 11, 4, 1, DARK)
		px(box, 0, 11, 1, 5, DARK)
		px(box, 14, 2, 8, 1, DARK)
		px(box, 21, 3, 1, 4, DARK)
		slide = group(box)
		px(slide, 4, 9, 32, 9, STEEL)
		px(slide, 5, 10, 30, 7, hex("1b1e26"))
		px(slide, 36, 12, 4, 3, STEEL)
		px(slide, 40, 13, 1, 1, hex("10131c"))
		px(slide, 10, 18, 2, 2, DARK)
		px(slide, 30, 18, 2, 2, DARK)
		px(slide, 10, 19, 22, 1, MID)
		-- The pressure, a column a sample, and the line where the trigger breaks (0.62 of its pull).
		chart = {}
		for i = 1, 30 do
			local column = Instance.new("Frame")
			column.BorderSizePixel, column.ZIndex, column.Parent = 0, 3, slide
			chart[i] = column
		end
		local line = px(slide, 5, 14, 30, 1, hex("ff5a5f"))
		line.ZIndex = 3
		breakLine = line
		-- "safety on": a plate (floor(sx+16−p/2), 9, p, 9) over the window, p the words' width and 2, the words in the
		-- middle of it. It is on the slide, and jerks back with it.
		safe = group(slide)
		safe.ZIndex = 6
		local said = Type.wide("safety on", "small")
		local cover = px(safe, math.floor(20 - (said + 2) / 2), 9, said + 2, 9, hex("272331"))
		cover.ZIndex = 5
		safeWord = Type.draw(safe, "safety on", hex("fff5bb"), unit, "small")
		safeWord.Position, safeWord.ZIndex = UDim2.fromOffset((INSET + 20) * unit - math.floor(said * unit / 2), (35 - 17) * unit), 6
		for _, d in safeWord:GetDescendants() do if d:IsA("GuiObject") then d.ZIndex = 6 end end
		safe.Visible = false
		flash = { group(slide) }
		px(flash[1], 41, 11, 3, 5, hex("fff3c4"))
		px(flash[1], 44, 12, 3, 3, hex("ffb000"))
		px(flash[1], 47, 13, 2, 1, hex("ff5a5f"))
		flash[1].Visible = false
		trigger = { px(box, 18, 3, 2, 4, hex("f2f2f2")) }
		-- The rounds: a body of 2 by 4 and a tip, 3 apart, the second row 8 lower.
		cells = {}
		local first = math.round(20 - (COLS * 3 - 1) / 2)
		for k = 0, COLS * ROWS - 1 do
			local x, b = first + (k % COLS) * 3, -16 - 8 * (k // COLS)
			cells[k + 1] = { (px(box, x, b, 2, 4, hex("ffc400"))), (px(box, x, b + 4, 1, 1, hex("ffc400"))) }
		end
		plate = group(box)
		local wide = Type.wide("THROW!", "small") + 4
		px(plate, math.floor(20 - wide / 2), -18, wide, 9, hex("272331"))
		word = Type.draw(plate, "THROW!", hex("ffbd51"), unit, "small")
		word.Position, word.ZIndex = UDim2.fromOffset((INSET + math.floor(20 - wide / 2) + 2) * unit, (35 + 18 - 9) * unit), 4
		for _, d in word:GetDescendants() do if d:IsA("GuiObject") then d.ZIndex = 4 end end
		plate.Visible = false
		-- The $code over the gun: the $ and the number in the card's own pair (view.mjs: 5fd0d6, 7dff7a).
		local code = Instance.new("Frame")
		code.BackgroundTransparency, code.BorderSizePixel, code.Parent = 1, 0, box
		local dollar, a = Type.draw(code, "$", hex("5fd0d6"), unit, nil, true)
		local digits, b = Type.draw(code, "754", hex("7dff7a"), unit, nil, true)
		digits.Position = UDim2.fromOffset(a * unit, 0)
		code.Position = UDim2.fromOffset((INSET + 20) * unit - math.floor((a + b) * unit / 2), 3 * unit)
	end

	local view, lastLeft, lastTrigger = Vector2.zero, nil, nil
	Run.RenderStepped:Connect(function()
		local body = player.Character
		local holds = body ~= nil and body:FindFirstChild(Feel.GUN) ~= nil and Input.PreferredInput.Name ~= "Touch"
		gui.Enabled = holds
		if not holds then return end
		local camera = workspace.CurrentCamera
		if camera.ViewportSize ~= view then
			view, lastLeft, lastTrigger = camera.ViewportSize, nil, nil
			build(view)
		end
		local now = os.clock()
		local since = now - (player:GetAttribute("Shot") or -10)
		-- The trigger: the pad's own pressure, or with keys and the mouse a fall of 200 ms from each shot.
		local pressure = 0
		local pads = Input:GetConnectedGamepads()
		if #pads > 0 then
			for _, state in Input:GetGamepadState(pads[1]) do
				if state.KeyCode == Enum.KeyCode.ButtonR2 then pressure = state.Position.Z end
			end
		end
		if pressure < 0.02 then pressure = math.clamp(1 - since / 0.2, 0, 1) end
		table.remove(samples, 1)
		table.insert(samples, pressure)
		-- (The flash is only while the safety is still on: rax/client.mjs:12275.)
		local safeAge = if shared:GetAttribute("Safe") then now - (player:GetAttribute("Safety") or -10) else math.huge
		local safing = safeAge < 0.7
		local cock = if safeAge < 0.2 then math.round(3 * math.sin(math.pi * safeAge / 0.2)) else 0
		local shot = not safing and since < 0.16
		slide.Position = UDim2.fromOffset(-(if shot then 2 else cock) * unit, 0)
		safe.Visible, breakLine.Visible = safing, not safing
		if safing then Type.tint(safeWord, if safeAge < 0.18 then hex("fff5bb") else hex("ffbd51")) end
		flash[1].Visible = shot
		local ink = if shot then hex("7dff7a") else Color3.new(1, 1, 1)
		local was = 0
		for i, v in samples do
			local h = math.round(6 * v)
			local low, high = math.min(h, was), math.max(h, was, 1)
			if h == 0 and was == 0 then low, high = 0, 0 end
			local column = chart[i]
			column.Visible = not safing and (high > low or h > 0)
			column.BackgroundColor3 = ink
			column.Position = UDim2.fromOffset((INSET + 4 + i) * unit, (35 - 10 - math.max(high, 1)) * unit)
			column.Size = UDim2.fromOffset(unit, math.max(1, high - low) * unit)
			was = h
		end
		local pull = math.round(pressure * 4)
		local state = pull .. (if shot then "s" elseif pull > 0 then "p" else "")
		if state ~= lastTrigger then
			lastTrigger = state
			for n, f in trigger do f.Position = UDim2.fromOffset((INSET + 18 - pull) * unit, (35 - 7) * unit) end
			trigger[1].BackgroundColor3 = if shot then hex("7dff7a") elseif pull > 0 then hex("ffe066") else hex("f2f2f2")
		end
		local left = player:GetAttribute("Rounds") or Feel.CLIP
		if left ~= lastLeft then
			lastLeft = left
			local live = if left <= 3 then hex("ff5a5f") else hex("ffc400")
			for k, cell in cells do
				local color = if k <= left then live else hex("3a3f50")
				cell[1].BackgroundColor3, cell[2].BackgroundColor3 = color, color
			end
		end
		plate.Visible = left <= 0
		if left <= 0 then Type.tint(word, if math.floor(now / 0.4) % 2 == 0 then hex("ffbd51") else hex("fff5bb")) end
	end)
end
