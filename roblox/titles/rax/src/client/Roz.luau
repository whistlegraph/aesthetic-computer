--!native
--!optimize 2
-- $roz as rax runs it (rax/roz-kernel.mjs, kidlisp/graph/roz-graph.wgsl `feedback`, roz-plan.mjs):
-- a picture of 128 by 128 that feeds back on itself sixty times a second. A step is
--
--   the last picture → its middle column inked → spun and zoomed → contrast, every half second
--   → scrolled → a circle at the middle → the next picture
--
-- and the spin, the zoom and the circle are not worked out here: they are KidLisp's own rasterizer's,
-- as tables of where each pixel comes from (shared/Roz*.luau, made by roz.mjs from rax's kernel), so
-- a pixel lands where it does on the web. What is shown is the picture over its first frame, the
-- fade red-blue-black-blue-red.
--
--   fade:red-blue-black-blue-red
--   ink (? rainbow white 0) (1s... 24 64)
--   line w/2 0 w/2 h
--   (spin (2s... -1.125 1.125)) (zoom 1.1)
--   (0.5s (contrast 1.05))
--   (scroll (? -0.1 0 0.1) (? -0.1 0 0.1))
--   ink (? cyan yellow magenta) 8
--   circle w/2 h/2 (? 2 4 8)
local W, COUNT = 128, 128 * 128
local band, rshift, lshift, bor = bit32.band, bit32.rshift, bit32.lshift, bit32.bor
local readu32, writeu32, readu16, readu8 = buffer.readu32, buffer.writeu32, buffer.readu16, buffer.readu8

local CODE = {}
for i = 0, 63 do CODE[string.byte("ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/", i + 1)] = i end
local function decode(text)
	local tail = if text:sub(-2) == "==" then 2 elseif text:sub(-1) == "=" then 1 else 0
	local out = buffer.create(#text / 4 * 3 - tail)
	local size, at = buffer.len(out), 0
	for i = 1, #text, 4 do
		local a, b, c, d = string.byte(text, i, i + 3)
		local n = CODE[a] * 262144 + CODE[b] * 4096 + (CODE[c] or 0) * 64 + (CODE[d] or 0)
		if at < size then buffer.writeu8(out, at, rshift(n, 16)) end
		if at + 1 < size then buffer.writeu8(out, at + 1, band(rshift(n, 8), 255)) end
		if at + 2 < size then buffer.writeu8(out, at + 2, band(n, 255)) end
		at += 3
	end
	return out
end
-- (A byte as a Uint8ClampedArray takes a number: to the nearest, a half to the even one.)
local function byte(v)
	local low = math.floor(v)
	local part = v - low
	local n = if part > 0.5 then low + 1 elseif part < 0.5 then low elseif low % 2 == 0 then low else low + 1
	return math.clamp(n, 0, 255)
end
local RAINBOW = { { 255, 0, 0 }, { 255, 165, 0 }, { 255, 255, 0 }, { 0, 128, 0 }, { 0, 0, 255 }, { 75, 0, 130 }, { 238, 130, 238 } }
local THIRDS = { -0.1, 0, 0.1 }
local INKS = { { 0, 255, 255 }, { 255, 255, 0 }, { 255, 0, 255 } }

return function(shared)
	local function table_(name) return decode(require(shared:WaitForChild("Roz" .. name))) end
	local first = table_("First")
	local maps = { [0] = table_("Zoom"), [-2] = table_("SpinM2"), [-1] = table_("SpinM1"), [1] = table_("SpinP1"), [2] = table_("SpinP2") }
	local circles = require(shared:WaitForChild("RozCircles"))
	-- What ink of 8 in 255 does to a channel that is `value` under an alpha of `a`: low where the ink has none of that channel, high where it has all.
	local lut = buffer.create(65536 * 4)
	for a = 0, 255 do
		for value = 0, 255 do
			local low, high, alpha
			if a == 255 then
				low, high, alpha = rshift(247 * value, 8), rshift(9 * 255 + 247 * value, 8), 255
			else
				local src, dst = 8 / 255, a / 255
				local both = src + (1 - src) * dst
				low, high, alpha = byte(value * (1 - src) * dst / (both + 1e-10)), byte((255 * src + value * (1 - src) * dst) / (both + 1e-10)), byte(both * 255)
			end
			writeu32(lut, (a * 256 + value) * 4, low + high * 256 + alpha * 65536)
		end
	end
	local contrast = table.create(256, 0)
	for i = 0, 255 do contrast[i + 1] = math.clamp(math.round(((i / 255 - 0.5) * 1.05 + 0.5) * 255), 0, 255) end

	local from, to = buffer.create(COUNT * 4), buffer.create(COUNT * 4)
	buffer.copy(from, 0, first)
	local frame, turned, sx, sy, hue = 0, 0, 0, 0, 0
	local roz = {}

	function roz.reset()
		buffer.copy(from, 0, first)
		frame, turned, sx, sy, hue = 0, 0, 0, 0, 0
	end

	function roz.step()
		local seconds = frame / 60
		-- This frame's words.
		local ink
		local pick = math.random(3)
		if pick == 1 then
			hue = (hue + 1) % 7
			ink = RAINBOW[hue + 1]
		else ink = if pick == 2 then { 255, 255, 255 } else { 0, 0, 0 } end
		local ia = if math.floor(seconds) % 2 == 0 then 24 else 64
		local ir, ig, ib, inv = ink[1] * ia, ink[2] * ia, ink[3] * ia, 255 - ia
		turned += if math.floor(seconds / 2) % 2 == 0 then -1.125 else 1.125
		local whole = math.floor(turned)
		turned -= whole
		local map = maps[whole]
		local sharp = frame % 30 == 0
		sx += THIRDS[math.random(3)]
		sy += THIRDS[math.random(3)]
		local dx, dy = if sx >= 0 then math.floor(sx) else math.ceil(sx), if sy >= 0 then math.floor(sy) else math.ceil(sy)
		sx -= dx
		sy -= dy

		local i = 0
		for y = 0, W - 1 do
			local row = ((y - dy) % W) * W
			for x = 0, W - 1 do
				local source = readu16(map, (row + (x + dx) % W) * 2)
				local p = readu32(from, source * 4)
				if source % W == 64 or sharp then
					local r, g, b, a = band(p, 255), band(rshift(p, 8), 255), band(rshift(p, 16), 255), rshift(p, 24)
					if source % W == 64 then
						r, g, b, a = rshift(ir + r * inv, 8), rshift(ig + g * inv, 8), rshift(ib + b * inv, 8), ia + rshift(a * inv, 8)
					end
					if sharp and a > 0 then r, g, b = contrast[r + 1], contrast[g + 1], contrast[b + 1] end
					p = r + g * 256 + b * 65536 + a * 16777216
				end
				writeu32(to, i * 4, p)
				i += 1
			end
		end
		-- The circle, over the scrolled picture.
		local c = INKS[math.random(3)]
		local cr, cg, cb = if c[1] > 0 then 8 else 0, if c[2] > 0 then 8 else 0, if c[3] > 0 then 8 else 0
		local cells = circles[math.random(3)]
		for k = 1, #cells, 2 do
			local at = cells[k] * 4
			local p = readu32(to, at)
			for _ = 1, cells[k + 1] do
				local base = rshift(p, 24) * 256
				local r = readu32(lut, (base + band(p, 255)) * 4)
				local g = readu32(lut, (base + band(rshift(p, 8), 255)) * 4)
				local b = readu32(lut, (base + band(rshift(p, 16), 255)) * 4)
				p = band(rshift(r, cr), 255) + band(rshift(g, cg), 255) * 256 + band(rshift(b, cb), 255) * 65536 + band(rshift(r, 16), 255) * 16777216
			end
			writeu32(to, at, p)
		end
		from, to = to, from
		frame += 1
	end

	-- The picture over its first frame, as bytes of red, green, blue and a full alpha, into `out`:
	-- every pixel a square of `scale` by `scale`, since a texture here is always smoothed and a
	-- pixel drawn large keeps its hard edge.
	function roz.show(out, scale)
		local wide = W * scale * 4
		for y = 0, W - 1 do
			local row = y * scale * wide
			for x = 0, W - 1 do
				local i = (y * W + x) * 4
				local p, under = readu32(from, i), readu32(first, i)
				local a = rshift(p, 24)
				if a > 0 then a += 1 end
				local back = 256 - a
				local r = rshift(a * band(p, 255) + back * band(under, 255), 8)
				local g = rshift(a * band(rshift(p, 8), 255) + back * band(rshift(under, 8), 255), 8)
				local b = rshift(a * band(rshift(p, 16), 255) + back * band(rshift(under, 16), 255), 8)
				local v, at = r + g * 256 + b * 65536 + 4278190080, row + x * scale * 4
				for k = 0, scale - 1 do writeu32(out, at + k * 4, v) end
			end
			for k = 1, scale - 1 do buffer.copy(out, row + k * wide, out, row, wide) end
		end
	end
	return roz
end
