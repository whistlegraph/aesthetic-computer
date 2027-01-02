-- 🎛️ rax's controls, by its decree (rax/INPUT.md, "The Rax IO Decree '26"): one table of what each word
-- is on the pad (section 5.1), the keys (section 6) and the glass (section 7), for whatever reads it.
--
--   duck      B                    C, either Shift, Left Ctrl    Duck      (INPUT.md:110, 390, 610, 627)
--   jump      A or R3              Space                         Roblox's own Jump   (INPUT.md:103, 400)
--   use       (RT is the gun's)    F, E                          Fire, with a gun in hand   (INPUT.md:100, 622)
--   drop      X                    X                             Drop      (INPUT.md:116, 391, 624)
--   off       D-pad left           B                             —         (INPUT.md:97, 403, 635: step off a board)
--   leap      L3                   Space                         Jump      (INPUT.md:96, 399: jump off a board)
--   kick      —                    C                             —         (INPUT.md:1003: a kickflip, on a board in the air)
--   ollie     A or R3              (S twice: `back`)             Ollie     (INPUT.md:95)
--   focus     RB                   F, E                          Focus     (INPUT.md:81, 394, 622, 700: in to an aimed screen, and out)
--   leave     —                    —                             Back      (INPUT.md:702: out of a screen)
--   press     RT                   (a click: client/Focus.luau)  the screen itself   (INPUT.md:83, 524)
--   lock      RB                   —                             (a tap on the target)   (INPUT.md:394, 498: tap for auto-lock, hold for the nearest enemy)
--   caps      —                    Caps Lock                     —         (INPUT.md:621: auto-lock, on and off)
--   hunt      —                    Tab                           —         (INPUT.md:646; the middle button too, INPUT.md:615: client/Lock.luau reads it)
--   next      D-pad right          ], right arrow                —         (INPUT.md:404, 648; the arrows by rax/client.mjs:8050)
--   prev      D-pad left           [, left arrow                 —         (INPUT.md:403, 648)
--   free      B                    —                             —         (INPUT.md:390: "Tap B to release a lock")
--
-- (`prev` and `off` share D-pad left, `free` and `duck` the pad's B: with a lock they are the lock's. For
-- `off`, client/Lock.luau says so with `Io.muted`; a B that let a lock go is left alone by client/Flip.luau.
-- All six are read by client/Lock.luau.)
-- (`jump` and `leap` share Space, `duck` and `kick` share C, `ollie` and `jump` the pad's A: which it is, is
-- for what reads it, by whether the body is on a board. INPUT.md:875 R8, section 5.3 "Skateboard".)
--
-- They are read through Roblox's Input Action System: an InputContext of InputActions, each with an
-- InputBinding for a key, a pad button or a glass button (create.roblox.com/docs/input/input-action-system).
-- The context does not sink, so Roblox's own walk and jump go on under it. The same table is also asked of
-- UserInputService directly, and either saying yes is yes: nothing here has been seen to run.
--
-- The glass (rax/touch.mjs:12 playButtons, :90 touchButtons): Jump is Roblox's own, lower right. Duck is
-- left of it, and the row above is what is in hand: squares of 68 with 9 between them, or 80 and 12 when
-- the screen's shorter side is 600 or more. A cap is lit while its finger is down and for 110 ms after.
-- Not here: rax's sprites on the caps (they are plain squares with their word), the moves written over
-- them, Talk (Roblox's own chat button is there), Ride and Use (nothing here is used by a cap). Focus and
-- Back (touch.mjs:17, :41) are shown when client/Focus.luau says so: Io.glass.focus, Io.glass.back.
local Players, Input, Run = game:GetService("Players"), game:GetService("UserInputService"), game:GetService("RunService")
local Io = { down = {}, pressed = {}, released = {}, glass = {}, muted = {} } -- (muted: a word another has taken for now, by name)

local BIND = {
	duck = { keys = { "C", "LeftShift", "RightShift", "LeftControl" }, pad = { "ButtonB" }, cap = "duck" },
	jump = { keys = { "Space" }, pad = { "ButtonA", "ButtonR3" } },
	use = { keys = { "F", "E" }, cap = "fire" },
	drop = { keys = { "X" }, pad = { "ButtonX" }, cap = "drop" },
	off = { keys = { "B" }, pad = { "DPadLeft" } },
	leap = { keys = { "Space" }, pad = { "ButtonL3" } },
	kick = { keys = { "C" } },
	ollie = { pad = { "ButtonA", "ButtonR3" }, cap = "ollie" },
	back = { keys = { "S" } },
	focus = { keys = { "F", "E" }, pad = { "ButtonR1" }, cap = "focus" },
	leave = { cap = "back" },
	press = { pad = { "ButtonR2" } },
	lock = { pad = { "ButtonR1" } },
	caps = { keys = { "CapsLock" } },
	hunt = { keys = { "Tab" } },
	next = { keys = { "RightBracket", "Right" }, pad = { "DPadRight" } },
	prev = { keys = { "LeftBracket", "Left" }, pad = { "DPadLeft" } },
	free = { pad = { "ButtonB" } },
}
Io.BIND = BIND
-- A cap's colour (rax/touch.mjs:22, 37, 41, 49, 50).
local CAPS = { duck = Color3.fromHex("b0e9ab"), fire = Color3.fromHex("ff9078"), drop = Color3.fromHex("c7b2ff"), ollie = Color3.fromHex("ffb764"), focus = Color3.fromHex("8be2ff"), back = Color3.fromHex("ff9078") }
local ORDER = { "duck", "ollie", "fire", "drop", "focus", "back" } -- (duck beside Jump, then the row above from the right)
local KEPT = 0.11 -- seconds a cap stays lit after its finger lifts (INPUT.md:679)

local actions, caps, fingers, asked = {}, {}, {}, {}
local started = false

-- One line to another module: Gun's Y, tapped on a board, is Board's step off.
function Io.ask(name) asked[name] = true end
function Io.take(name)
	local was = asked[name] == true
	asked[name] = nil
	return was
end

local function polled(name)
	local bind = BIND[name]
	for _, key in bind.keys or {} do
		if Input:IsKeyDown(Enum.KeyCode[key]) then return true end
	end
	local pads = Input:GetConnectedGamepads()
	if #pads > 0 then
		for _, button in bind.pad or {} do
			if Input:IsGamepadButtonDown(pads[1], Enum.KeyCode[button]) then return true end
		end
	end
	return bind.cap ~= nil and fingers[bind.cap] == true
end

-- Is this button of the pad down? (For a chord: both sticks in is the debug layer, and neither acts alone. INPUT.md:876 R9)
function Io.pad(button)
	local pads = Input:GetConnectedGamepads()
	return #pads > 0 and Input:IsGamepadButtonDown(pads[1], Enum.KeyCode[button])
end

function Io.held(name)
	-- (A line being typed takes the keys: INPUT.md:608, "In chat, these keys type text".)
	if Input:GetFocusedTextBox() or Io.muted[name] then return false end
	local action = actions[name]
	if action then
		local fine, on = pcall(action.GetState, action)
		if fine and on == true then return true end
	end
	return polled(name)
end

-- Which way the body is asked to go, as rax's command has it: ahead and to the right of the look, each
-- -1 to 1. Roblox's own controls say it for the keys, the stick and the glass alike (Humanoid.MoveDirection).
function Io.move()
	local body = Players.LocalPlayer.Character
	local human, camera = body and body:FindFirstChildOfClass("Humanoid"), workspace.CurrentCamera
	if not human or not camera then return 0, 0 end
	local look = camera.CFrame.LookVector * Vector3.new(1, 0, 1)
	if look.Magnitude < 0.01 then look = camera.CFrame.UpVector * Vector3.new(1, 0, 1) end
	look = look.Unit
	local way = human.MoveDirection
	return way:Dot(look), way:Dot(Vector3.new(-look.Z, 0, look.X))
end

function Io.start(shared)
	if started then return end
	started = true
	local player = Players.LocalPlayer
	local Type = require(shared:WaitForChild("Type"))
	local gui = Instance.new("ScreenGui")
	gui.Name, gui.ResetOnSpawn, gui.IgnoreGuiInset, gui.DisplayOrder, gui.Enabled = "RaxGlass", false, true, 6, false
	pcall(function() gui.ScreenInsets = Enum.ScreenInsets.DeviceSafeInsets end) -- (inside the safe area: INPUT.md:681)
	gui.Parent = player:WaitForChild("PlayerGui")
	for _, name in ORDER do
		local button = Instance.new("TextButton")
		button.Name, button.Text, button.AutoButtonColor, button.BorderSizePixel, button.Visible = name, "", false, 0, false
		button.BackgroundColor3, button.BackgroundTransparency, button.Parent = CAPS[name], 0.45, gui
		-- (A button owns its finger until release: INPUT.md:703.)
		button.InputBegan:Connect(function(input)
			if input.UserInputType == Enum.UserInputType.Touch or input.UserInputType == Enum.UserInputType.MouseButton1 then
				fingers[name] = true
				local conn
				conn = input.Changed:Connect(function()
					if input.UserInputState == Enum.UserInputState.End or input.UserInputState == Enum.UserInputState.Cancel then
						conn:Disconnect()
						fingers[name] = nil
					end
				end)
			end
		end)
		caps[name] = { button = button, lit = -10, word = nil }
	end
	-- The actions. A room without the Input Action System is read by the table alone.
	pcall(function()
		local context = Instance.new("InputContext")
		context.Name, context.Priority, context.Sink = "RaxIo", 2000, false
		for name, bind in BIND do
			local action = Instance.new("InputAction")
			action.Name, action.Type = name, Enum.InputActionType.Bool
			for _, key in bind.keys or {} do
				local binding = Instance.new("InputBinding")
				binding.Name, binding.KeyCode, binding.Parent = key, Enum.KeyCode[key], action
			end
			for _, button in bind.pad or {} do
				local binding = Instance.new("InputBinding")
				binding.Name, binding.KeyCode, binding.Parent = button, Enum.KeyCode[button], action
			end
			if bind.cap then
				local binding = Instance.new("InputBinding")
				binding.Name, binding.UIButton, binding.Parent = "Glass", caps[bind.cap].button, action
			end
			action.Parent = context
			actions[name] = action
		end
		context.Parent = game:GetService("ReplicatedStorage")
	end)

	local laid, wasDropping = nil, false
	Run:BindToRenderStep("RaxIo", Enum.RenderPriority.Input.Value, function()
		local now = os.clock()
		for name in BIND do
			local on = Io.held(name)
			Io.pressed[name], Io.released[name], Io.down[name] = on and not Io.down[name], not on and Io.down[name] == true, on
		end
		-- 📱 The glass: only under a finger (INPUT.md:704, "Hide play buttons ... on controller input").
		local touch = Input.PreferredInput == Enum.PreferredInput.Touch
		gui.Enabled = touch
		-- (Drop on the glass is the X of the pad and the keys, which init.client.luau sends: one item a press, INPUT.md:869 R2.)
		local dropping = touch and fingers.drop == true
		if dropping and not wasDropping then
			local use = shared:FindFirstChild("Use")
			if use then use:FireServer() end
		end
		wasDropping = dropping
		if not touch then return end
		local body = player.Character
		local human = body and body:FindFirstChildOfClass("Humanoid")
		local alive = human ~= nil and human.Health > 0
		local riding = alive and body:GetAttribute("Riding") == true
		local tool = alive and body:FindFirstChildOfClass("Tool") or nil
		local show = { duck = alive, ollie = riding, fire = alive and not riding and tool ~= nil and (tool.Name == "SMG" or tool.Name == "Rox"), drop = tool ~= nil, focus = alive and Io.glass.focus == true, back = alive and Io.glass.back == true }
		local view = workspace.CurrentCamera.ViewportSize
		local large = math.min(view.X, view.Y) >= 600
		local side, gap, margin = if large then 80 else 68, if large then 12 else 9, if large then 20 else 10
		-- Roblox's own Jump, where it is. Without one, where rax's would be.
		local jump = player.PlayerGui:FindFirstChild("JumpButton", true)
		local jx, jy, jw, jh = view.X - margin - side, view.Y - margin - side, side, side
		if jump and jump:IsA("GuiObject") and jump.AbsoluteSize.X > 0 then
			jx, jy, jw, jh = jump.AbsolutePosition.X, jump.AbsolutePosition.Y, jump.AbsoluteSize.X, jump.AbsoluteSize.Y
		end
		local key, slot = string.format("%d %d %d %d %d", jx, jy, jw, jh, side), 0
		for _, name in ORDER do
			local cap = caps[name]
			cap.button.Visible = show[name] == true
			if not cap.button.Visible then fingers[name] = nil continue end
			local at
			if name == "duck" then
				at = Vector2.new(jx - gap - side, jy + jh - side)
			else
				at = Vector2.new(jx + jw - side - slot * (side + gap), jy - gap - side)
				slot += 1
			end
			cap.button.Position, cap.button.Size = UDim2.fromOffset(at.X, at.Y), UDim2.fromOffset(side, side)
			if laid ~= key or not cap.word then
				if cap.word then cap.word:Destroy() end
				local unit = if large then 3 else 2
				local word, wide = Type.draw(cap.button, name, Color3.fromHex("181818"), unit)
				word.Position, cap.word = UDim2.fromOffset(math.floor((side - wide * unit) / 2), math.floor((side - 10 * unit) / 2)), word
			end
			if fingers[name] then cap.lit = now end
			cap.button.BackgroundTransparency = if now - cap.lit < KEPT then 0 else 0.45
		end
		laid = key
	end)
end

return Io
