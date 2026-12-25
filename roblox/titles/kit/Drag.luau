-- The whole screen is the control, and it goes where it is touched: a tap is the
-- place to land, and a drag carries that place along under the finger. No stick
-- and no dead zone.
local Drag = {}
Drag.__index = Drag
Drag.most = 90 -- studs a second

-- How much of its lag a place makes up as the finger crosses this much of the screen.
function Drag.back(part) return 1 - math.exp(-part * 14) end
-- What is left to go → how fast to go there now.
function Drag.speed(left, dt)
	return if left <= 0 then 0 else math.min(Drag.most, left * 16, left / dt)
end
-- A touch just past a round edge means the edge. → x, z from its middle
function Drag.edge(x, z, radius, slack)
	local far = math.sqrt(x * x + z * z)
	if far <= radius or far > radius + slack then return x, z end
	return x * (radius - 2) / far, z * (radius - 2) / far
end

-- `under(position)` → the place in the world below a point on the glass.
-- `settle(place)` → the place to use for it.
-- `self.tapped(place)`, if set, hears each new touch.
function Drag.new(under, settle)
	local self = setmetatable({ settle = settle }, Drag)
	local input, finger, was = game:GetService("UserInputService"), nil, nil
	game:GetService("GuiService").TouchControlsEnabled = false
	-- Positions are turned into places in the world at once, so an inch of finger is what it
	-- covers there: the same on any screen, at any density, either way up.
	local function down(id, at)
		finger, was, self.target = id, at, under(at)
		if self.tapped then self.tapped(self.settle(self.target)) end
	end
	local function move(at)
		-- The camera closes in all the while. A still finger keeps the place it chose; one that
		-- moves carries it along, and has it back underneath within a small part of the screen.
		local to, view = under(at), workspace.CurrentCamera.ViewportSize
		local back = Drag.back((at - was).Magnitude / math.min(view.X, view.Y))
		self.target = if self.target then (self.target + to - under(was)):Lerp(to, back) else to
		was = at
	end
	input.TouchStarted:Connect(function(touch, taken) if not taken then down(touch, touch.Position) end end)
	input.TouchMoved:Connect(function(touch) if touch == finger then move(touch.Position) end end)
	input.TouchEnded:Connect(function(touch) if touch == finger then finger = nil end end)
	-- A mouse does the same with its button held.
	local button = Enum.UserInputType.MouseButton1
	input.InputBegan:Connect(function(press, taken) if press.UserInputType == button and not taken then down(button, press.Position) end end)
	input.InputChanged:Connect(function(press) if finger == button and press.UserInputType == Enum.UserInputType.MouseMovement then move(press.Position) end end)
	input.InputEnded:Connect(function(press) if finger == button and press.UserInputType == button then finger = nil end end)
	return self
end
function Drag:clear() self.target = nil end
-- From where the flight is going now → how far there is to go, along x and z.
function Drag:left(x, z)
	if not self.target then return 0, 0 end
	local to = self.settle(self.target)
	return to.X - x, to.Z - z
end
-- → the velocity for this step.
function Drag:take(dt, x, z)
	local dx, dz = self:left(x, z)
	local far = math.sqrt(dx * dx + dz * dz)
	if far < 0.05 then return 0, 0 end
	local speed = Drag.speed(far, dt)
	return dx / far * speed, dz / far * speed
end
return Drag
