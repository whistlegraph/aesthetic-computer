-- 🔢 rax's big count of the cloth's bounces (rax/trampoline-combo.mjs bounceCounter; view.mjs:12689), over
-- the sight in the bowl's own scheme, where the small "x5" stands in any other:
--
--   the number    seven columns by nine rows to a digit (:114 digits), 6% of the screen high at the first
--                 bounce and a hundredth more with each, to 14% at the eighth (:566). Its middle is 43% of
--                 the way down, clear of the rider's head (:570)
--   its face      changes every second bounce, of five: leaning, liquid crystal, leaning lamps, swaying,
--                 crystal lamps (:155 faces)
--   its colours   five bands down the strokes, by how worked up the count is: mint and blue to 2, gold to
--                 orange from 3, pinks from 5, and from 8 the last digit in fire and the others in the first
--                 (:164 ramps, :625; trick-calls.mjs:80 callHeat). Each stroke has a dark edge, a violet
--                 shade three quarters of a cell under it, and a lighter left edge (:601 stripe, :643)
--   the X         before it, the rax X in its three axis colours (:608). rax puts it there when the sums do
--                 not fit beside the number, and here they never do: see below
--   its squash    14% taller as it is thrown, easing off over the first third of the rise, and up to 18%
--                 shorter as the cloth carries the body down, its foot staying where it is (:592-595)
--
-- It is built once a bounce, of plain frames, and a bounce only changes its height.
-- Lengths are rax's game pixels, `unit` screen pixels each (client/Hud.luau).
--
-- Not here: the two sums beside the number ("3+4=" and "=14÷2", with their beads and pictures, :28-110,
-- :351), the sparks at a throw (:456), the light that travels over the strokes (:619), the mint and pink
-- ghosts that part at a throw (:602), the alphabet and its animals (:479), and the number making way for
-- other things on the screen (view.mjs:5346 placeInk).
local DIGITS = { -- (trampoline-combo.mjs:114, from 0)
	{ 62, 127, 99, 99, 99, 99, 99, 127, 62 },
	{ 12, 28, 60, 12, 12, 12, 12, 62, 62 },
	{ 62, 127, 99, 3, 14, 56, 96, 127, 127 },
	{ 126, 127, 3, 3, 30, 3, 3, 127, 126 },
	{ 6, 14, 30, 54, 102, 127, 127, 6, 6 },
	{ 127, 127, 96, 126, 127, 3, 3, 127, 126 },
	{ 30, 62, 96, 126, 127, 99, 99, 127, 62 },
	{ 127, 127, 3, 6, 12, 24, 24, 24, 24 },
	{ 62, 127, 99, 99, 62, 99, 99, 127, 62 },
	{ 62, 127, 99, 99, 127, 63, 3, 62, 60 },
}
-- A liquid-crystal face, of its seven segments: top, upper left and right, middle, lower left and right, bottom (:147).
local SEGMENTS = { 0b1110111, 0b0010010, 0b1011101, 0b1011011, 0b0111010, 0b1101011, 0b1101111, 0b1010010, 0b1111111, 0b1111011 }
local CRYSTAL = {}
for d, lit in SEGMENTS do
	local rows = {}
	for row = 0, 8 do
		local bits = 0
		if row % 4 == 0 then
			if bit32.band(lit, bit32.rshift(64, row // 4 * 3)) ~= 0 then bits = 62 end
		else
			if bit32.band(lit, if row < 4 then 32 else 4) ~= 0 then bits += 96 end
			if bit32.band(lit, if row < 4 then 16 else 2) ~= 0 then bits += 3 end
		end
		rows[row + 1] = bits
	end
	CRYSTAL[d] = rows
end
-- (`lean`: how far a row stands to the right of the one under its foot. `dots`: each pixel apart, as lamps.)
local FACES = {
	{ bits = DIGITS, lean = function(r) return (8 - r) / 8 end },
	{ bits = CRYSTAL, lean = function() return 0.5 end },
	{ bits = DIGITS, lean = function(r) return (8 - r) / 8 end, dots = true },
	{ bits = DIGITS, lean = function(r, i) return (1 + math.sin(r * 1.1 + i * 2)) / 2 end },
	{ bits = CRYSTAL, lean = function(r) return (8 - r) / 8 end, dots = true },
}
local hex = Color3.fromHex
local OUTLINE, SHADE, ARM = hex("140e30"), hex("562494"), hex("902897")
local RAMPS = {
	{ hex("edffff"), hex("79ffef"), hex("3eeed1"), hex("24c4fb"), hex("3471dc") },
	{ hex("fffbd9"), hex("ffef62"), hex("ffc346"), hex("ff8243"), hex("e93d66") },
	{ hex("fff1fc"), hex("ffa8eb"), hex("ff67cb"), hex("fc4197"), hex("a62bdd") },
	{ hex("ffffc5"), hex("ffed54"), hex("ff9841"), hex("ff5283"), hex("da37d6") },
}
local SAFE = 4 -- (hud.mjs:166 EDGE_INSET)
local floor, ceil, round, min, max = math.floor, math.ceil, math.round, math.min, math.max

return function(gui)
	local holder, built, plan, tall = nil, "", nil, 0
	local Count = {}

	local function build(n, view, unit)
		if holder then holder:Destroy() end
		holder = Instance.new("Frame")
		holder.Name, holder.BackgroundTransparency, holder.BorderSizePixel = "Count", 1, 0
		local W, H = floor(view.X / unit), floor(view.Y / unit)
		local value = tostring(n)
		local heat = if n >= 8 then 3 elseif n >= 5 then 2 elseif n >= 3 then 1 else 0 -- (trick-calls.mjs:80)
		local face = FACES[(n - 1) // 2 % #FACES + 1]
		local room, columns = floor(W / 2) - SAFE, #value * 8
		local size = min(H, W * 1.35, 540)
		local h = max(10, min(round(size * (0.06 + 0.01 * min(n, 8))), floor(room * 0.82 * 9 / columns)))
		local cell = h / 9
		local cx, radius = round(W / 2), ceil(h * 0.7) + 1
		local cy = min(round(H * 0.43), floor(H / 2) - radius - 6)
		local prefix = 5
		local half = ceil((columns + prefix) * cell / 2)
		local edge, drop = max(1, round(cell * 0.52)), round(cell * 0.75)
		local lamp = if face.dots then max(1, round(cell * 0.3)) else 0
		local function col(i) return cx - half + round(i * cell) end
		-- A box from column x, `wide` across, on row `r` of nine: `dy` and `dh` are pixels off that row.
		local function box(x, wide, r, dy, dh, color, depth)
			local f = Instance.new("Frame")
			f.BorderSizePixel, f.BackgroundColor3, f.ZIndex = 0, color, depth
			f.Position, f.Size, f.Parent = UDim2.new(0, x * unit, r / 9, dy * unit), UDim2.new(0, wide * unit, 1 / 9, dh * unit), holder
		end
		local function stripe(x, wide, r, less, ink, shade)
			box(x - edge, wide + edge * 2, r, -edge, edge * 2 + drop - less, OUTLINE, 1)
			box(x, wide, r, drop, -less, shade, 2)
			box(x, wide, r, 0, -less, ink, 3)
		end
		-- The three axis colours of the rax X meet in the multiplier.
		for r = 0, 4 do
			local function arm(c, ink) stripe(col(0.5 + c * 0.8), ceil(cell), r + 2, 0, ink, ARM) end
			arm(r, if r == 2 then hex("61ff87") else hex("ff5576"))
			if r ~= 2 then arm(4 - r, hex("58a8ff")) end
		end
		for i = 0, #value - 1 do
			local glyph = face.bits[tonumber(value:sub(i + 1, i + 1)) + 1]
			local colors = if heat == 3 and i < #value - 1 then RAMPS[1] else RAMPS[heat + 1]
			for r = 0, 8 do
				local start, band = prefix + 8 * i + face.lean(r, i), (r + 1) // 2
				local c = 0
				while c < 7 do
					if bit32.band(glyph[r + 1], bit32.rshift(64, c)) == 0 then
						c += 1
						continue
					end
					local x = col(start + c)
					c += 1
					while not face.dots and c < 7 and bit32.band(glyph[r + 1], bit32.rshift(64, c)) ~= 0 do c += 1 end
					local wide = max(x + 1, col(start + c) - lamp) - x
					stripe(x, wide, r, lamp, colors[band + 1], SHADE)
					if band > 0 and wide >= edge * 3 then box(x, edge, r, 0, -lamp, colors[band], 4) end
				end
			end
		end
		holder.Parent = gui
		plan = { h = h, foot = cy + floor(h / 2), over = (H / 2 - (cy - radius) + 12) * unit, unit = unit, wide = view.X }
		tall = 0
	end

	-- The count `n` of a bounce (`beat`: client/Tramp.luau says it). → how far over the middle of the screen the lines above it begin
	function Count.show(n, beat, view, unit)
		local key = n .. "|" .. view.X .. "x" .. view.Y .. "|" .. unit
		if key ~= built then
			built = key
			build(n, view, unit)
		end
		local pop = if beat.lift then max(0, 1 - beat.lift * 3) ^ 2 else 0
		local press = if beat.sunk then math.clamp(beat.sunk, 0, 1) ^ 2 else 0
		local height = max(9, round(plan.h * (1 + 0.14 * pop - 0.18 * press)))
		if height ~= tall then
			tall = height
			holder.Position, holder.Size = UDim2.fromOffset(0, (plan.foot - height) * unit), UDim2.fromOffset(plan.wide, height * unit)
		end
		return plan.over
	end

	function Count.hide()
		if holder then holder:Destroy() end
		holder, built = nil, ""
	end

	return Count
end
