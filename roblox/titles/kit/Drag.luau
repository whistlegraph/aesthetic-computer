-- The whole screen is the control. A finger anywhere moves the place you will land,
-- from the first pixel: no stick, no dead zone. A slow finger is exact, a quick
-- swipe reaches further.
local Drag = {}
Drag.__index = Drag
Drag.most, Drag.reach = 64, 44 -- studs a second, and the furthest a swipe can still have to go

-- How far the landing moves for each stud the finger does, by the finger's own speed
-- in screens a second.
function Drag.gain(speed)
	local s = math.clamp(speed / 2.5, 0, 1)
	return 1.6 + 1.6 * s * (2 - s)
end
-- What is left to go → how fast to go there now.
function Drag.speed(left, dt)
	return if left <= 0 then 0 else math.min(Drag.most, left * 16, left / dt)
end

-- `studs()` → how many studs one pixel covers where the landing is.
function Drag.new(studs)
	local self = setmetatable({ x = 0, z = 0 }, Drag)
	local input, fingers = game:GetService("UserInputService"), {}
	game:GetService("GuiService").TouchControlsEnabled = false
	input.TouchStarted:Connect(function(touch, taken)
		if not taken then fingers[touch] = { touch.Position, os.clock() } end
	end)
	input.TouchMoved:Connect(function(touch)
		local was = fingers[touch]
		if not was then return end
		local at, now = touch.Position, os.clock()
		local moved = Vector2.new(at.X - was[1].X, at.Y - was[1].Y)
		local speed = moved.Magnitude / workspace.CurrentCamera.ViewportSize.Y / math.max(1 / 120, now - was[2])
		local go = moved * studs() * Drag.gain(speed)
		self.x, self.z = self.x + go.X, self.z + go.Y
		local far = math.sqrt(self.x ^ 2 + self.z ^ 2)
		if far > Drag.reach then self.x, self.z = self.x * Drag.reach / far, self.z * Drag.reach / far end
		fingers[touch] = { at, now }
	end)
	input.TouchEnded:Connect(function(touch) fingers[touch] = nil end)
	return self
end
function Drag:clear() self.x, self.z = 0, 0 end
-- → the velocity for this step, taken off what is left.
function Drag:take(dt)
	local left = math.sqrt(self.x ^ 2 + self.z ^ 2)
	local speed = Drag.speed(left, dt)
	if speed == 0 then return 0, 0 end
	local x, z = self.x / left * speed, self.z / left * speed
	self.x, self.z = self.x - x * dt, self.z - z * dt
	return x, z
end
return Drag
