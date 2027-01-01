--!native
--!optimize 2
-- 🎨 The bowl's paint (rax/bowl-paint.mjs, bowl-surface.mjs): one picture over the unrolled bowl, which the
-- room owns. A can's spray goes into it as strokes, and every screen lays the same stroke with the same
-- brush, so the paint is the same on all of them.
--
--   the map     flat on the court; up the bank both coordinates are multiplied by paintScale(r), which
--               keeps a metre uphill as long on the map as a metre along the contour; RIM_SCALE on the walk
--   a dab       a capsule between two samples, of radius sprayRadius(range, pressure), inked grain by
--               grain through rax's own hash: dense in the middle, a mist at the edge, thinner from far
--   a pixel     source-over, as paint on paint
--
-- rax's map is 1472 pixels for 40.25 m. A texture here is 1024 at most, so a pixel is 3.9 cm, not 2.7.
local Paint = {}
local COURT, BANK, LIP, LIP_HIGH, LIP_ANGLE = 10.3, 3.3, 13.6, 4.1, 1.4
Paint.SIZE, Paint.SPAN, Paint.OUTER, Paint.REACH = 1024, 40.25, 16.4, 10
Paint.PX = Paint.SIZE / Paint.SPAN

local rings = {}
for i = 0, 8 do
	local a = i / 8 * LIP_ANGLE
	rings[i + 1] = { COURT + BANK * math.sin(a) / math.sin(LIP_ANGLE), LIP_HIGH * (1 - math.cos(a)) / (1 - math.cos(LIP_ANGLE)) }
end
local bands, factor = {}, 1
for i = 2, #rings do
	local a, b = rings[i - 1], rings[i]
	local t = math.sqrt((b[1] - a[1]) ^ 2 + (b[2] - a[2]) ^ 2) / (b[1] - a[1])
	table.insert(bands, { a = a[1], b = b[1], t = t, start = factor })
	factor *= (b[1] / a[1]) ^ (t - 1)
end
Paint.RIM_SCALE = factor

function Paint.scale(r)
	if r <= COURT then return 1 end
	if r < LIP then
		for _, p in bands do
			if r <= p.b then return p.start * (r / p.a) ^ (p.t - 1) end
		end
	end
	return factor
end
-- A place on the ground (metres) → its pixel on the map, and how many pixels a metre is there.
function Paint.at(x, z)
	local k = Paint.scale(math.sqrt(x * x + z * z)) * Paint.PX
	return Paint.SIZE / 2 + x * k, Paint.SIZE / 2 + z * k, k
end

-- rax/skate-bowl.mjs sprayColors, RAINBOW, and the two pattern cans.
Paint.COLORS = { 0xff1493, 0x40e0d0, 0xffd700, 0x8a2be2, 0x7cfc00, 0xff4500, 0x000000, 0xffffff, 0xc0c0c0, 0x1e90ff, 0xff69b4, 0xff976b, 0x4133f5, 0x00ebaa, 0x2e8b57, 0xff8c00, 0xff00ff, 0x87cefa, 0x008080, 0xff0000, 0xff4979, 0x00cdfb, 0xd9ff48, 0xffff00, 0x000080, 0xffdab9, 0x00ff7f, 0xc71585, 0x00bfff, 0xba78ff, 0xffbf44, 0x41ffe2, 0xfffff0 }
Paint.RAINBOW = { 0xff2048, 0xff8700, 0xffdf00, 0x36e740, 0x00dfff, 0x315cff, 0xbf3dff }
Paint.RAINBOW_CAN, Paint.ZEBRA_CAN = -1, -2
-- The ink a can lays at a sixtieth `seq` (sprayInk): a zebra's edge every 0.2 s, a rainbow's swatch every sixth of a second.
function Paint.ink(color, seq)
	if color == Paint.ZEBRA_CAN then return if math.floor(seq / 12) % 2 == 1 then 0xffffff else 0 end
	if color ~= Paint.RAINBOW_CAN then return color end
	local t = seq / 10
	local i, f = math.floor(t), t % 1
	local a, b = Paint.RAINBOW[i % 7 + 1], Paint.RAINBOW[(i + 1) % 7 + 1]
	local function mix(shift)
		local p, q = bit32.band(bit32.rshift(a, shift), 255), bit32.band(bit32.rshift(b, shift), 255)
		return math.floor(p + (q - p) * f + 0.5)
	end
	return mix(16) * 65536 + mix(8) * 256 + mix(0)
end
-- What a wave brings (rax/armory.mjs waveSprays, by day): two colours either side of a pattern can.
function Paint.wave(cycle)
	local drop = cycle // 2
	local start = drop * 2 % #Paint.COLORS
	local pattern = if drop % 2 == 1 then Paint.RAINBOW_CAN else Paint.ZEBRA_CAN
	return { Paint.COLORS[start + 1], pattern, Paint.COLORS[(start + 1) % #Paint.COLORS + 1] }
end

function Paint.radius(range, pressure)
	return math.min(1.45, (0.082 + 0.056 * range + 0.045 * math.max(0, range - 3)) * (0.65 + 0.35 * pressure))
end
local band, bxor, rshift = bit32.band, bit32.bxor, bit32.rshift
local function imul(a, b) -- (Math.imul: the low 32 bits of a product)
	a, b = band(a, 0xffffffff), band(b, 0xffffffff)
	return band(band(a, 0xffff) * b + band(rshift(a, 16) * band(b, 0xffff), 0xffff) * 65536, 0xffffffff)
end
local function hash(x, y, seed)
	local n = bxor(imul(x, 73856093), imul(y, 19349663), imul(seed, 83492791))
	n = imul(bxor(n, rshift(n, 15)), 0x85ebca6b)
	return bxor(n, rshift(n, 13)) / 4294967296
end

-- One stroke into a picture (a buffer of SIZE by SIZE pixels, four bytes each, alpha not multiplied in).
-- → the corner and size of what changed, or nil
function Paint.stroke(pixels, x0, z0, x1, z1, color, seed, range, pressure)
	local u0, v0, k0 = Paint.at(x0, z0)
	local u1, v1, k1 = Paint.at(x1, z1)
	local radius = Paint.radius(range, pressure) * (k0 + k1) / 2
	local density = 1 / (1 + 0.25 * math.max(0, range - 3))
	local SIZE = Paint.SIZE
	local left, top = math.max(0, math.floor(math.min(u0, u1) - radius)), math.max(0, math.floor(math.min(v0, v1) - radius))
	local right, bottom = math.min(SIZE - 1, math.ceil(math.max(u0, u1) + radius)), math.min(SIZE - 1, math.ceil(math.max(v0, v1) + radius))
	if right < left or bottom < top then return nil end
	local du, dv = u1 - u0, v1 - v0
	local long = du * du + dv * dv
	local sr, sg, sb = band(rshift(color, 16), 255), band(rshift(color, 8), 255), band(color, 255)
	for y = top, bottom do
		for x = left, right do
			local t = if long > 0 then math.clamp(((x - u0) * du + (y - v0) * dv) / long, 0, 1) else 0
			local far = math.sqrt((x - u0 - du * t) ^ 2 + (y - v0 - dv * t) ^ 2) / radius
			if far < 1 then
				local mist = (1 - far * far) ^ 1.5
				local grain = hash(x, y, seed)
				if grain <= (0.15 + 1.12 * mist) * density then
					local sa = math.min(255, math.floor((38 + 176 * mist) * pressure * (0.84 + 0.32 * grain) + 0.5)) / 255
					local i = (y * SIZE + x) * 4
					local remains = (1 - sa) * buffer.readu8(pixels, i + 3) / 255
					local a = sa + remains
					buffer.writeu8(pixels, i, math.floor((sr * sa + buffer.readu8(pixels, i) * remains) / a + 0.5))
					buffer.writeu8(pixels, i + 1, math.floor((sg * sa + buffer.readu8(pixels, i + 1) * remains) / a + 0.5))
					buffer.writeu8(pixels, i + 2, math.floor((sb * sa + buffer.readu8(pixels, i + 2) * remains) / a + 0.5))
					buffer.writeu8(pixels, i + 3, math.floor(a * 255 + 0.5))
				end
			end
		end
	end
	return left, top, right - left + 1, bottom - top + 1
end

return Paint
