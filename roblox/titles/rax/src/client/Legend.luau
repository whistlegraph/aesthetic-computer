-- 🎮 The bottom right: rax's controls, as rax itself draws them, in rax's own HUD pixels.
--
-- Nothing of a badge, a cap, a row's words or a colour is written here. All of it is Baked.legend, which
-- ../../legend.mjs asks of rax's own modules at every `check`: the boxes of each badge and cap from rax's
-- drawSpans (rax/highlight.mjs:245), the rows from movementHints and trickHints (rax/trick-hud.mjs:14, :61),
-- the board's keys (rax/view.mjs:320), what a held control says (rax/hud.mjs:534) and the numbers.
--
-- What stands there, from the top (rax/view.mjs:10278-10381):
--
--   a board's keys     for 6 s after getting on, each cap lit while it is down (view.mjs:10287)
--   what can be done   now: a flip in the air or the pool, a jump from a duck, tricks over a board (view.mjs:10343)
--   the first line     how to move, while the body stands 2.5 s; in the first 14 s, moving, the next thing to
--                      try: jump, then duck, each until it is done once. With words over it, it is their last
--                      row (view.mjs:10351); alone it stands at the foot (view.mjs:12990, hud-strips.mjs:48)
--   a control down     what it does, after those 14 s, for as long as it is down and 850 ms after: five at
--                      most, the held ones last (view.mjs:10356-10380)
--
-- The rows are right-aligned on the screen's own margins, a row 16 apart on a pad and 14 on the keys, its line
-- 4 under its top (view.mjs:10402, :10437-10440, :10477-10490). Rows wider than 26% of the screen are their
-- keys alone, a key's words said only while it is down (view.mjs:10403, :411 briefRow); while they are wider
-- than 40% of it or taller than a third, the top rows go (view.mjs:10413). Nothing stands there on the glass
-- (view.mjs:10276) or while down (trick-hud.mjs:62).
--
-- A badge is a pad's button in rax's colours, sized to its letters: two clear pixels round them, lit white
-- while held. A stick's badge has a well with a dot that goes where the stick does, and a trigger's fills as it
-- is pulled (highlight.mjs:68-99). A cap is a key's name in an outline of its action's colour, one clear pixel
-- round the letters (highlight.mjs:161, :275). Letters are centred on their own ink on whole HUD pixels
-- (tests/legend.luau measures every one).
--
-- A PlayStation pad is said in its own buttons: a cross, a circle, a square and a triangle for A, B, X and Y,
-- and L1, R1, L2 and R2 for LB, RB, LT and RT. rax has no drawings of these: it says every pad in A, B, X and Y
-- (highlight.mjs:18 BUTTONS), and its decree only names them (INPUT.md:160). They are the room's, made by
-- ../../legend.mjs in rax's badge and rax's colours for that pad (pad-art.mjs:67). What each button does is the
-- same. Which pad is in the hand is shared/Pads.luau's to say, asked again when a pad comes or goes.
--
-- Not here: rax's wrist and its whole list of keys (no wrist in this room), a thing aimed at, the lock's name
-- and keys under its box (view.mjs:10144; its controls say what they do here while down, client/Lock.luau), a
-- drone, a game's own legend, the debug chord, the throw; the place rax's packer finds for the first line when
-- other rows stand in the corner (it is stood over them, 2 clear); the 200 ms a key list takes to open.
local Legend = {} -- (its measuring is plain Luau, which tests/legend.luau runs outside Roblox: the services are asked for in Legend.new)

local PAD = { A = "ButtonA", B = "ButtonB", X = "ButtonX", Y = "ButtonY", L3 = "ButtonL3", R3 = "ButtonR3", ["D<"] = "DPadLeft",
	RB = "ButtonR1", ["D>"] = "DPadRight" } -- (🎯 the lock's: client/Lock.luau)
local KEYS = { w = { "W" }, a = { "A" }, s = { "S" }, d = { "D" }, space = { "Space" }, shift = { "LeftShift", "RightShift" }, ctrl = { "LeftControl" },
	alt = { "LeftAlt", "RightAlt" }, c = { "C" }, x = { "X" }, z = { "Z" }, b = { "B" }, f = { "F" }, e = { "E" },
	caps = { "CapsLock" }, tab = { "Tab" }, ["["] = { "LeftBracket" }, ["]"] = { "RightBracket" } }
local STICK, PULL = 0.3, 0.1 -- how far a stick or a trigger is before it is down (this room's own: rax's is in its pad reader)
local METRES = 0.3 -- to a stud

-- "pad:0110": a body's state as ../../legend.mjs keyed it.
function Legend.key(input, flags)
	local out = table.create(#flags)
	for i, on in flags do out[i] = if on then "1" else "0" end
	return input .. ":" .. table.concat(out)
end

-- How wide a row is, in HUD pixels (highlight.mjs:216 smallSpanWidth). `small` is Baked.small.
function Legend.wide(L, small, row)
	local wide = 0
	for _, span in ipairs(row) do
		if span.b then wide += L.marks["b:" .. span.b].wide
		elseif span.k then wide += L.marks["k:" .. span.k].wide
		elseif span.d then wide += L.marks["d:" .. span.d].wide
		else
			for _, code in utf8.codes(span.t) do wide += (small[utf8.char(code)] or small["?"])[1] end
		end
	end
	return wide
end

-- A row said short (view.mjs:411 briefRow): its keys alone, and a key's words only while that key is down.
function Legend.brief(row, dim)
	local out, lit = {}, false
	for _, span in ipairs(row) do
		if span.b or span.k then
			lit = lit or span.lit == true
			table.insert(out, span)
		elseif span.d or not span.t:find("[%w]") then
			lit = false
			if #out > 0 and out[#out].t ~= " " then table.insert(out, { t = " ", c = span.c or dim }) end
		elseif lit then table.insert(out, span) end
	end
	while #out > 0 and out[#out].t == " " do table.remove(out) end
	return out
end

-- The rows that fit (view.mjs:10403-10413). Lengths in HUD pixels. → the rows, and how wide the widest is
function Legend.fit(L, small, rows, pitch, wide, high, safeY)
	local function widest(list)
		local most = 0
		for _, row in list do most = math.max(most, Legend.wide(L, small, row)) end
		return most
	end
	local brief, out = widest(rows) > wide * 0.26, {}
	local room = math.max(3, math.floor((high - 2 * safeY) / 11) - 3)
	for i = math.max(1, #rows - room + 1), #rows do
		local row = if brief and rows[i].legend then Legend.brief(rows[i], L.theme.dim) else rows[i]
		if #row > 0 then table.insert(out, row) end
	end
	while #out > 1 and (widest(out) > wide * 0.4 or #out * pitch > high / 3) do table.remove(out, 1) end
	return out, widest(out)
end

-- Where a badge's or a cap's letters stand in its face → the clear pixels left, right, over and under them.
-- (A stick's letters stand in what is left of its face beside the well: highlight.mjs:65 stickSpace.)
function Legend.margins(name, mark)
	if not mark.ink then return nil end
	local face, ink = mark.face, mark.ink
	local well = if name == "b:LS" or name == "b:RS" then 8 else 0
	return ink[1] - face[1] - well, face[1] + face[3] - ink[3], ink[2] - face[2], face[2] + face[4] - ink[4]
end

-- What a control that is down says (rax/hud.mjs:534 heldControlHints): it is remembered from its press until
-- `lingers` after its release, and controls that say the same thing share a row. → rows, the held ones last
function Legend.captions(L, memory, now, scope, said, down)
	if memory.scope ~= scope then memory.scope, memory.controls, memory.order = scope, {}, {} end
	if not said then return {} end
	for control in said do
		local old = memory.controls[control]
		if down[control] then
			if old and old.held then old.last = now
			else
				if not old then table.insert(memory.order, control) end
				memory.controls[control] = { held = true, last = now }
			end
		end
	end
	local rows, byAction = {}, {}
	for i = #memory.order, 1, -1 do
		local control = memory.order[i]
		local entry = memory.controls[control]
		if not down[control] then
			if entry.held then entry.last = now end
			entry.held = false
			if now - entry.last >= L.lingers then
				memory.controls[control] = nil
				table.remove(memory.order, i)
			end
		end
	end
	for _, control in memory.order do
		local entry, action = memory.controls[control], said[control].action
		local row = byAction[action]
		if not row then
			row = { action = action, controls = {}, held = false, last = entry.last }
			byAction[action] = row
			table.insert(rows, row)
		end
		table.insert(row.controls, { control = control, held = entry.held })
		row.held, row.last = row.held or entry.held, math.max(row.last, entry.last)
	end
	table.sort(rows, function(a, b)
		if a.held ~= b.held then return b.held end
		if a.last ~= b.last then return a.last < b.last end
		return a.action < b.action
	end)
	return rows
end

-- The screen's part. `gui` is the Hud's ScreenGui, `Type` rax's faces, `Baked` what was baked, `Gait` the body's look.
function Legend.new(gui, Type, Baked, Gait, Feel)
	local Players, Input = game:GetService("Players"), game:GetService("UserInputService")
	local Pads = require(game:GetService("ReplicatedStorage"):WaitForChild("Rax"):WaitForChild("Pads"))
	local L, small = Baked.legend, Baked.small
	local player = Players.LocalPlayer
	local hex = Color3.fromHex
	-- (The whole of the gui, whatever Roblox has inset it by: a row is measured from its own right and foot.)
	local holder = Instance.new("Frame")
	holder.Name, holder.BackgroundTransparency, holder.BorderSizePixel, holder.Size, holder.Parent = "Keys", 1, 0, UDim2.fromScale(1, 1), gui

	local self = { family = "generic" }
	-- 🎮 Which pad (shared/Pads.luau). Roblox answers for the pad connected last: asked when one comes or goes,
	-- when the hand moves between pad and keys, and once a second besides, since nothing says the answer is
	-- ready as a pad connects.
	local askedAt = -math.huge
	local function pad()
		self.family = Pads.family(Input:GetStringForKeyCode(Enum.KeyCode.ButtonA), Input:GetStringForKeyCode(Enum.KeyCode.ButtonL1))
		L = Pads.dress(Baked.legend, self.family)
	end
	local function again() askedAt = -math.huge end
	Input.GamepadConnected:Connect(again)
	Input.GamepadDisconnected:Connect(again)
	Input:GetPropertyChangedSignal("PreferredInput"):Connect(again)
	local memory, shown = {}, nil
	local seatedAt, movedAt, ridingAt = nil, -math.huge, nil
	local tried = { jump = false, duck = false }
	local sticks, triggers = {}, {} -- the dots and fills on the screen now: { frame, name, x, y } in screen pixels
	local unit = 2

	local function box(parent, x, y, wide, tall, color)
		local dot = Instance.new("Frame")
		dot.BorderSizePixel, dot.BackgroundColor3 = 0, color
		dot.Position, dot.Size, dot.Parent = UDim2.fromOffset(x, y), UDim2.fromOffset(wide, tall), parent
		return dot
	end
	-- One row, its left at `x` and its line at `y`, in screen pixels.
	local function draw(row, x, y)
		for _, span in ipairs(row) do
			local name = if span.b then "b:" .. span.b elseif span.k then "k:" .. span.k elseif span.d then "d:" .. span.d else nil
			if name then
				local mark = L.marks[name]
				for _, b in mark.boxes do
					local color = if span.lit then b[6] elseif b[7] == "tint" and span.c then span.c else b[5]
					-- (The dot between two controls stands on half a HUD pixel where its room is odd: highlight.mjs:304.)
					local frame = box(holder, x + math.floor(b[1] * unit), y + b[2] * unit, b[3] * unit, b[4] * unit, hex(color))
					if b[7] == "dot" then
						table.insert(sticks, { frame = frame, name = span.b, x = x + b[1] * unit, y = y + b[2] * unit })
					elseif b[7] == "press" then
						frame.Size = UDim2.fromOffset(0, b[4] * unit)
						table.insert(triggers, { frame = frame, name = span.b, wide = b[3] * unit, tall = b[4] * unit })
					end
				end
				x += mark.wide * unit
			else
				-- (rax's small() puts a letter's first row one pixel over its line: highlight.mjs:232 inkRows.)
				local letters, wide = Type.draw(holder, span.t, hex(span.c), unit, "small", span.t:find("%S") ~= nil)
				letters.Position = UDim2.fromOffset(x, y - unit)
				x += wide * unit
			end
		end
	end

	-- The controls that are down, by rax's names, and how far each stick and trigger is.
	local function read(input)
		local down, travel = {}, {}
		if input == "pad" then
			local pads = Input:GetConnectedGamepads()
			if #pads == 0 then return down, travel end
			for _, state in Input:GetGamepadState(pads[1]) do
				local key, at = state.KeyCode, state.Position
				if key == Enum.KeyCode.Thumbstick1 then down.LS, travel.LS = at.Magnitude > STICK, at
				elseif key == Enum.KeyCode.Thumbstick2 then down.RS, travel.RS = at.Magnitude > STICK, at
				elseif key == Enum.KeyCode.ButtonL2 then down.LT, travel.LT = at.Z > PULL, at.Z
				elseif key == Enum.KeyCode.ButtonR2 then down.RT, travel.RT = at.Z > PULL, at.Z end
			end
			for name, button in PAD do down[name] = Input:IsGamepadButtonDown(pads[1], Enum.KeyCode[button]) end
		elseif not Input:GetFocusedTextBox() then
			for name, codes in KEYS do
				for _, code in codes do
					if Input:IsKeyDown(Enum.KeyCode[code]) then down[name] = true end
				end
			end
		end
		return down, travel
	end

	-- Each frame: what the body is doing, which rows that is, and the screen again only when they change.
	-- `u`, `safeX` and `safeY` are the Hud's own pixel and margins, in screen pixels.
	function self.step(now, u, safeX, safeY)
		local body = player.Character
		local human, root = body and body:FindFirstChildOfClass("Humanoid"), body and body:FindFirstChild("HumanoidRootPart")
		local alive = human ~= nil and root ~= nil and human.Health > 0
		local input = if Input.PreferredInput == Enum.PreferredInput.Gamepad then "pad" elseif Input.PreferredInput == Enum.PreferredInput.Touch then "touch" else "keys"
		if now - askedAt >= 1 then
			askedAt = now
			pad()
		end
		local down, travel = read(input)
		local rows, intro, caseName, signature = {}, nil, "foot", { input, self.family, tostring(u), tostring(safeX), tostring(safeY) }
		local size = holder.AbsoluteSize

		if alive and input ~= "touch" then
			local look = Gait.look
			local riding, ride = body:GetAttribute("Riding") == true, look.ride
			local swimming = player:GetAttribute("Swimming") == true
			local ground = riding and not (ride and ride.air) or (not riding and human.FloorMaterial ~= Enum.Material.Air)
			local velocity = root.AssemblyLinearVelocity * METRES
			local ducked, third = look.duck == true, look.first ~= true
			-- (view.mjs:10208-10222: the first 14 s from coming in, and standing still is 2.5 s without steering or going.)
			seatedAt = seatedAt or now
			if riding then ridingAt = ridingAt or now else ridingAt = nil end
			local steering = down.LS or down.w or down.a or down.s or down.d
			if steering or (not swimming and (Vector3.new(velocity.X, 0, velocity.Z).Magnitude > 0.4 or not ground)) then movedAt = now end
			if not swimming and not ground and velocity.Y > 1 then tried.jump = true end
			if ducked then tried.duck = true end
			local still, learning = now - movedAt > L.still, now - seatedAt < L.intro

			-- A board's keys, lit while down (view.mjs:10287).
			if riding and now - ridingAt < L.board then
				for _, row in L.lists[L.ride[input]] do
					local lit = { legend = true } -- (marked, as rax marks its legend rows: a row is read by ipairs)
					for i, span in ipairs(row) do
						local name = span.b or span.k
						lit[i] = if name and down[name] then setmetatable({ lit = true }, { __index = span }) else span
						if name and down[name] then table.insert(signature, name) end
					end
					table.insert(rows, lit)
				end
				table.insert(signature, "ride")
			end
			-- What can be done now (view.mjs:10343).
			local tricks
			if riding then
				tricks = L.tricks[input .. ":" .. (if ride and ride.bail then "bail" elseif ride and ride.air then (if ride.flip then "flip" else "air") else "ground")]
			else
				local turn = look.turn
				tricks = L.tricks[Legend.key(input, { ground, swimming, ducked, turn ~= nil, turn ~= nil and (turn.at or 0) > 0, velocity.Y > 9 })]
			end
			for _, row in L.lists[tricks] do table.insert(rows, row) end
			-- The first line (view.mjs:10223-10230), not on the cloth (`trampolineBeat`). With words over it, their last row (view.mjs:10351).
			local footKey = L.first[Legend.key(input, { still, learning, swimming, ground, third, tried.jump, tried.duck })]
			local first = L.lists[footKey]
			if look.mat ~= true and #first > 0 then
				if #L.lists[tricks] > 0 then
					for _, row in first do table.insert(rows, row) end
				else intro = first end
			end
			table.insert(signature, tostring(tricks))
			table.insert(signature, if look.mat == true then "mat" else tostring(footKey))

			-- A control that is down (view.mjs:10356-10380), once the first 14 s are over.
			local tool = body:FindFirstChildOfClass("Tool")
			caseName = if riding then (if ride and ride.air then "boardAir" else "board") elseif swimming then "swim"
				elseif player:GetAttribute("Locked") then (if body:FindFirstChild(Feel.GUN) then "lock" else "lockBare") -- (🎯 client/Lock.luau)
				elseif body:FindFirstChild(Feel.GUN) then "gun" elseif tool then "item" else "foot"
			local said = if learning then nil else L.captions[input][caseName]
			local captions = Legend.captions(L, memory, now, input .. caseName, said, down)
			table.insert(signature, caseName)
			for i = math.max(1, #captions - 4), #captions do
				local caption, row = captions[i], {}
				for _, c in caption.controls do
					for _, span in said[c.control].cap do
						table.insert(row, if c.held then setmetatable({ lit = true }, { __index = span }) else span)
					end
					table.insert(signature, c.control .. (if c.held then "+" else "-"))
				end
				local words = said[caption.controls[1].control]
				for _, span in (if caption.held then words.held else words.after) do table.insert(row, span) end
				table.insert(rows, row)
			end
		else
			memory.scope = nil
			if not alive then ridingAt = nil end
		end

		-- The screen, only when what it says has changed.
		table.insert(signature, tostring(size.X) .. "x" .. tostring(size.Y))
		local key = table.concat(signature, " ")
		if key ~= shown then
			shown, unit = key, u
			holder:ClearAllChildren()
			table.clear(sticks)
			table.clear(triggers)
			local pitch = L.pitch[if input == "pad" then "pad" else "keys"]
			local visible = Legend.fit(L, small, rows, pitch, size.X / u, size.Y / u, safeY / u)
			-- (view.mjs:10437-10440, :10477-10490: each row's right on the margin, the last row's pitch ending on the foot margin.)
			local top = size.Y - safeY - #visible * pitch * u
			for i, row in visible do
				draw(row, size.X - safeX - Legend.wide(L, small, row) * u, top + (L.line + (i - 1) * pitch) * u)
			end
			if intro then
				-- (hud-strips.mjs:48 footRows: a box two wider than the widest row, its rows centred across it, its foot
				-- `lift` over the margin, since a badge hangs that far under its row. Over other rows, it stands two clear of them.)
				local widest = 0
				for _, row in intro do widest = math.max(widest, Legend.wide(L, small, row)) end
				local step = if size.Y < L.foot.shortUnder * u then L.foot.stepShort else L.foot.step
				local wide = widest + L.foot.pad
				local foot = (if #visible > 0 then top - 2 * u else size.Y - safeY) - L.foot.lift * u
				for i, row in intro do
					local left = size.X - safeX - wide * u + math.floor((wide - Legend.wide(L, small, row)) / 2) * u
					draw(row, left, foot - (L.line + (#intro - i) * step) * u)
				end
			end
		end

		-- A stick's dot goes up to three pixels with its stick, and a trigger's fill as far as it is pulled, in
		-- rax's steps (highlight.mjs:66 badgeTravel: an eighth of a pixel, a sixty-fourth of a pull). rax shares a
		-- dot between the pixels it lies across; here it is on the nearest one.
		for _, dot in sticks do
			local at = travel[dot.name]
			local dx, dy = if at then math.round(at.X * 3) else 0, if at then math.round(at.Y * 3) else 0
			if dot.dx ~= dx or dot.dy ~= dy then
				dot.dx, dot.dy = dx, dy
				dot.frame.Position = UDim2.fromOffset(dot.x + dx * unit, dot.y - dy * unit)
			end
		end
		for _, fill in triggers do
			local pull = math.round((travel[fill.name] or 0) * 64) / 64
			if fill.pull ~= pull then
				fill.pull = pull
				fill.frame.Size = UDim2.fromOffset(math.floor(fill.wide * pull), fill.tall)
			end
		end
	end

	return self
end

return Legend
