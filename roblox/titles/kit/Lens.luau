-- rax's film lens (rax/film/camera.mjs), for any of our games. It pulls focus as an
-- operator does: off the wrong way a little, past the subject, and back. It punches
-- wide on a hit, closes in on a face, and leans into a turn.
local calm = false
local Lens = {}
Lens.__index = Lens

-- One step of a spring toward `want`. Small steps, so that a slow frame cannot blow it up.
function Lens.spring(at, rate, want, speed, damping, dt)
	while dt > 1e-6 do
		local step = math.min(dt, 1 / 240)
		rate += (speed * speed * (want - at) - 2 * damping * speed * rate) * step
		at += rate * step
		dt -= step
	end
	return at, rate
end
-- A focus ring turns evenly in one over the distance, not in the distance.
local function turned(far) return 10 / math.max(far, 1) end

-- `open` 0…1: how much of what is out of focus is lost.
function Lens.new(fov, open)
	calm = game:GetService("GuiService").ReducedMotionEnabled
	local depth = Instance.new("DepthOfFieldEffect")
	depth.InFocusRadius, depth.FarIntensity, depth.NearIntensity, depth.Parent = 9, open, open / 4, game:GetService("Lighting")
	return setmetatable({ fov = fov, depth = depth, ring = turned(40), turning = 0, wide = 0, widening = 0, roll = 0, on = nil }, Lens)
end
-- `hard` 0…1, as the gongs have it.
function Lens:hit(hard) if not calm then self.widening += 190 * hard end end
-- `on` names what is in focus: a new name is a pull to it, the same one is followed.
-- `close` 0…1 tightens the lens; `lean` −1…1 tips it.
function Lens:frame(at, dt, on, far, close, lean)
	local want = turned(far)
	if on ~= self.on then
		self.on = on
		if not calm then self.turning -= (want - self.ring) * 4 end
	end
	self.ring, self.turning = Lens.spring(self.ring, self.turning, want, 11, 0.5, dt)
	self.depth.FocusDistance = 10 / math.max(self.ring, 0.02)
	self.wide, self.widening = Lens.spring(self.wide, self.widening, 0, 12, 0.42, dt)
	self.roll += ((if calm then 0 else math.clamp(lean, -1, 1) * 4) - self.roll) * (1 - math.exp(-6 * dt))
	local camera = workspace.CurrentCamera
	camera.CameraType = Enum.CameraType.Scriptable
	camera.FieldOfView = math.clamp(self.fov + self.wide - (if calm then 0 else 7 * close), 30, 100)
	camera.CFrame = at * CFrame.Angles(0, 0, math.rad(self.roll))
end
return Lens
