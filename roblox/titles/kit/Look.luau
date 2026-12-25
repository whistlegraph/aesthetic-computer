-- Turning a camera of our own by hand, at the speeds of Roblox's: the right mouse button,
-- a trackpad, the arrows, the right stick; the wheel, I and O for nearer and farther.
local Look = {}
Look.__index = Look
local TILT = 0.77 -- up and down go slower than round

-- How far a stick is over → how fast to turn: nothing by the middle, gentle after it.
function Look.curve(x)
	local far = (math.abs(x) - 0.1) / 0.9
	return math.sign(x) * math.clamp((math.exp(2 * far) - 1) / (math.exp(2) - 1), 0, 1)
end
-- The angle of view that keeps `half` (sideways over ahead) in a screen of this shape.
function Look.fov(aspect, half) return math.clamp(math.deg(2 * math.atan(half / aspect)), 70, 90) end

-- `down` is how far it looks down, in radians, and `zoom` how far off it stands.
function Look.new(down, zoom, near, far)
	local input = game:GetService("UserInputService")
	local self = setmetatable({ down = down, zoom = zoom, near = near, far = far, input = input, stick = Vector2.zero, held = false }, Look)
	self.settings = UserSettings():GetService("UserGameSettings")
	self:clear()
	local right = Enum.UserInputType.MouseButton2
	local function hold(on)
		if self.held == on then return end
		self.held = on
		input.MouseBehavior = if on then Enum.MouseBehavior.LockCurrentPosition else Enum.MouseBehavior.Default
	end
	input.InputBegan:Connect(function(press, taken) if press.UserInputType == right and not taken then hold(true) end end)
	input.InputEnded:Connect(function(press) if press.UserInputType == right then hold(false) end end)
	input.WindowFocusReleased:Connect(function() hold(false) end)
	input.InputChanged:Connect(function(move)
		if move.KeyCode == Enum.KeyCode.Thumbstick2 then self.stick = Vector2.new(Look.curve(move.Position.X), -Look.curve(move.Position.Y)) end
	end)
	input.PointerAction:Connect(function(wheel, pan, pinch, taken)
		if taken then return end
		self:turn(pan.X * math.rad(7), pan.Y * math.rad(7))
		self:closer(wheel + pinch)
	end)
	return self
end
function Look:clear() self.yaw, self.pitch = 0, self.down end
function Look:turn(across, up)
	self.yaw -= across
	-- Never from below: a stair is read from above.
	self.pitch = math.clamp(self.pitch + up * TILT * self.settings:GetCameraYInvertValue(), math.rad(8), math.rad(70))
end
function Look:closer(by) self.zoom = math.clamp(self.zoom - by, self.near, self.far) end
-- Once a frame, before `yaw`, `pitch` and `zoom` are read.
function Look:step(dt)
	local input = self.input
	if self.held then
		local moved = input:GetMouseDelta() * math.rad(0.5)
		self:turn(moved.X, moved.Y)
	end
	local pad = self.stick * math.rad(240) * self.settings.GamepadCameraSensitivity * dt
	self:turn(pad.X, pad.Y)
	if input:GetFocusedTextBox() then return end
	local function key(name) return if input:IsKeyDown(Enum.KeyCode[name]) then 1 else 0 end
	self:turn((key("Right") - key("Left")) * math.rad(120) * dt, 0)
	self:closer((key("I") - key("O")) * 12 * dt)
end
return Look
