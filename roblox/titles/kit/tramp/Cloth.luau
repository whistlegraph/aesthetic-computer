-- The mat as cloth, after rax/trampoline.mjs: nodes with a spring back to rest,
-- sharing tension with their neighbours, pinned at the rim. No Roblox objects.
local Cloth = {}
Cloth.__index = Cloth
Cloth.size, Cloth.reach, Cloth.dip = 11, 24, 6 -- nodes a side, how wide a body presses, how deep
-- rax's 72 between nodes is for seven a side; finer nodes pull harder to match.
local TENSION, STIFFNESS, DAMPING = 72 * ((Cloth.size - 1) / 6) ^ 2, 46, 2.2
local STEP = 1 / 60

function Cloth.new(radius)
	local self = setmetatable({ radius = radius, gap = radius * 2 / (Cloth.size - 1), h = {}, v = {}, free = {}, still = true, over = 0 }, Cloth)
	for j = 0, Cloth.size - 1 do for i = 0, Cloth.size - 1 do
		local k = j * Cloth.size + i + 1
		local x, z = i * self.gap - radius, j * self.gap - radius
		self.h[k], self.v[k] = 0, 0
		if x * x + z * z < (radius * 0.97) ^ 2 then table.insert(self.free, { k = k, x = x, z = z }) end
	end end
	return self
end
-- How far below rest a body landing at this speed carries the cloth.
function Cloth.depth(speed) return math.clamp(speed / 170 * Cloth.dip, 1.8, Cloth.dip) end

-- Hold the cloth down by `depth` under a body at x, z (from the middle).
function Cloth:press(x, z, depth)
	self.still = false
	for _, n in self.free do
		local w = 1 - ((n.x - x) ^ 2 + (n.z - z) ^ 2) / Cloth.reach ^ 2
		if w > 0 then
			-- Slack at the rail, where the pins take the load.
			local edge = 1 - (n.x * n.x + n.z * n.z) / self.radius ^ 2
			local low = -depth * w * w * math.min(1, edge * 2.5)
			if self.h[n.k] > low then self.v[n.k], self.h[n.k] = (low - self.h[n.k]) * 8, low end
		end
	end
end
function Cloth:settle()
	for k in self.h do self.h[k], self.v[k] = 0, 0 end
	self.still = true
end
function Cloth:step(dt)
	if self.still then return end
	self.over = math.min(self.over + dt, STEP * 4)
	while self.over >= STEP do
		self.over -= STEP
		local h, v, wide, moving = self.h, self.v, Cloth.size, false
		for _, n in self.free do
			local k = n.k
			local pull = h[k - 1] + h[k + 1] + h[k - wide] + h[k + wide] - 4 * h[k]
			v[k] += STEP * (TENSION * pull - STIFFNESS * h[k] - DAMPING * v[k])
		end
		for _, n in self.free do
			local k = n.k
			h[k] = math.clamp(h[k] + v[k] * STEP, -Cloth.dip * 1.2, Cloth.dip * 0.6)
			if math.abs(h[k]) > 0.01 or math.abs(v[k]) > 0.1 then moving = true end
		end
		if not moving then
			for _, n in self.free do h[n.k], v[n.k] = 0, 0 end
			self.still = true
			return
		end
	end
end
function Cloth:height(x, z)
	local u = math.clamp((x + self.radius) / self.gap, 0, Cloth.size - 1.001)
	local w = math.clamp((z + self.radius) / self.gap, 0, Cloth.size - 1.001)
	local i, j = math.floor(u), math.floor(w)
	local a, b, k, h = u - i, w - j, j * Cloth.size + i + 1, self.h
	return (1 - b) * ((1 - a) * h[k] + a * h[k + 1]) + b * ((1 - a) * h[k + Cloth.size] + a * h[k + Cloth.size + 1])
end
return Cloth
