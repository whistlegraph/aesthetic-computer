-- The raxbowl's stones (rax/flagstones.mjs): the marble is not a grid. Seeds are laid on a
-- jittered 1.3 m grid in the bowl's unrolled disc (a metre there is a metre along the marble,
-- up the bank too), and each stone is its seed's Voronoi cell. Every stone is a fan from its
-- middle with a worn edge: its corners come 7.5% in for the flat face, and the shared edge
-- between two stones lies 25 mm down, which is all the grout there is.
--
-- Pure numbers, in rax's metres with the court at 0: → { points = {x, y, z ...}, colors = {r, g, b ...},
-- faces = {a, b, c ...} }, a colour to a point, indexes from 1.
local Stones = {}
local SIZE, HALF, SIDES = 1.3, 14, 96
local COURT, BANK, LIP_HIGH, LIP_ANGLE = 10.3, 3.3, 4.1, 1.4
local PALETTE = { 0x9b887b, 0x848d91, 0x948b9b, 0x879281, 0xa49986, 0x8e8881 }

local function hash(i, k, s)
	local v = math.sin(i * 127.1 + k * 311.7 + s * 74.7) * 43758.5453
	return v - math.floor(v)
end

-- The bowl's height at a distance from its middle: the bank's eight cone rings, as skate-bowl.mjs.
local rings = {}
for i = 0, 8 do
	local a = i / 8 * LIP_ANGLE
	rings[i + 1] = { COURT + BANK * math.sin(a) / math.sin(LIP_ANGLE), LIP_HIGH * (1 - math.cos(a)) / (1 - math.cos(LIP_ANGLE)) }
end
function Stones.height(r)
	if r <= COURT then return 0 end
	for i = 2, #rings do
		local a, b = rings[i - 1], rings[i]
		if r <= b[1] then return a[2] + (b[2] - a[2]) * (r - a[1]) / (b[1] - a[1]) end
	end
	return LIP_HIGH
end

local built
function Stones.build()
	if built then return built end
	-- Unroll the profile: how far along the marble each distance from the middle is.
	local N, along = 400, { 0 }
	for i = 1, N do
		local r0, r1 = (i - 1) / N * HALF, i / N * HALF
		along[i + 1] = along[i] + math.sqrt((r1 - r0) ^ 2 + (Stones.height(r1) - Stones.height(r0)) ^ 2)
	end
	local most = along[N + 1]
	local function rOf(d)
		local lo, hi = 1, N + 1
		while hi - lo > 1 do
			local mid = (lo + hi) // 2
			if along[mid] <= d then lo = mid else hi = mid end
		end
		local span = along[hi] - along[lo]
		return ((lo - 1) + (if span > 0 then (d - along[lo]) / span else 0)) / N * HALF
	end
	-- A point of the disc → where it is on the bowl. (rax's z is Roblox's -z.)
	local function place(u, v)
		local d = math.min(math.sqrt(u * u + v * v), most)
		local a, r = math.atan2(u, v), rOf(math.min(math.sqrt(u * u + v * v), most))
		return math.sin(a) * r, Stones.height(r), -math.cos(a) * r, r, d
	end

	local n, seeds = math.ceil(most / SIZE) + 2, {}
	for i = -n, n do
		for k = -n, n do
			local u, v = (i + 0.15 + 0.7 * hash(i, k, 1)) * SIZE, (k + 0.15 + 0.7 * hash(i, k, 2)) * SIZE
			if math.sqrt(u * u + v * v) <= most + 1.95 then seeds[i * 100 + k] = { u, v } end
		end
	end
	-- Keep the part of a polygon on the near side of a line through `m` with normal `(nx, ny)`.
	local function clip(poly, mx, my, nx, ny)
		local out = {}
		for j = 1, #poly do
			local p, q = poly[j], poly[j % #poly + 1]
			local dp, dq = (p[1] - mx) * nx + (p[2] - my) * ny, (q[1] - mx) * nx + (q[2] - my) * ny
			if dp <= 0 then table.insert(out, p) end
			if (dp < 0 and dq > 0) or (dp > 0 and dq < 0) then
				local t = dp / (dp - dq)
				table.insert(out, { p[1] + (q[1] - p[1]) * t, p[2] + (q[2] - p[2]) * t })
			end
		end
		return out
	end

	local points, colors, faces, cells, corners, bins = {}, {}, {}, {}, {}, {}
	local HOLE = 3.6 + 0.14
	local function point(u, v, drop, color)
		local x, y, z, r = place(u, v)
		if drop then y -= math.min(0.025, math.max(0, (HALF * math.cos(math.pi / SIDES) - r) * 0.04)) end
		table.insert(points, x); table.insert(points, y); table.insert(points, z)
		table.insert(colors, color[1]); table.insert(colors, color[2]); table.insert(colors, color[3])
		return #points // 3
	end
	local count = 0
	for i = -n, n do
		for k = -n, n do
			local seed = seeds[i * 100 + k]
			if not seed then continue end
			local R = 2.2 * SIZE
			local poly = { { seed[1] - R, seed[2] - R }, { seed[1] + R, seed[2] - R }, { seed[1] + R, seed[2] + R }, { seed[1] - R, seed[2] + R } }
			for di = -2, 2 do
				for dk = -2, 2 do
					local other = (di ~= 0 or dk ~= 0) and seeds[(i + di) * 100 + k + dk]
					if other and #poly >= 3 then
						poly = clip(poly, (seed[1] + other[1]) / 2, (seed[2] + other[2]) / 2, other[1] - seed[1], other[2] - seed[2])
					end
				end
			end
			-- At the edge the stones stop on the roof's own 96 sides.
			if math.sqrt(seed[1] ^ 2 + seed[2] ^ 2) > most - 3.25 then
				for side = 0, SIDES - 1 do
					if #poly < 3 then break end
					local a = (side + 0.5) / SIDES * 2 * math.pi
					poly = clip(poly, math.sin(a) * most * math.cos(math.pi / SIDES), math.cos(a) * most * math.cos(math.pi / SIDES), math.sin(a), math.cos(a))
				end
			end
			if #poly < 3 then continue end
			local cu, cv = 0, 0
			for _, p in poly do cu += p[1]; cv += p[2] end
			cu, cv = cu / #poly, cv / #poly
			table.sort(poly, function(p, q) return math.atan2(p[2] - cv, p[1] - cu) < math.atan2(q[2] - cv, q[1] - cu) end)
			-- Its colour: one of six minerals, lighter or darker by the stone, a little brighter in
			-- the middle and well darker at the joints, and warmer or cooler in its red.
			local mineral = PALETTE[math.floor(hash(i, k, 8) * 6) + 1]
			local f, warm = 0.84 + 0.26 * hash(i, k, 3), 0.97 + 0.06 * hash(i, k, 4)
			local function shade(by)
				return { math.min(255, (mineral // 65536) * f * by * warm) / 255, math.min(255, (mineral // 256 % 256) * f * by) / 255, math.min(255, (mineral % 256) * f * by) / 255 }
			end
			local middle, face, joint = shade(1.025), shade(1), shade(0.72)
			-- Its note (rax/stone-song.mjs): higher the farther up the marble it lies, wandering with the
			-- bearing, and never the note of a stone it shares a corner with. 0 to 23, up a five-note scale.
			local near, joints = {}, {}
			for j, p in poly do
				joints[j] = `{math.round(p[1] * 1000)}:{math.round(p[2] * 1000)}`
				for _, note in corners[joints[j]] or {} do near[note] = true end
			end
			local bearing, far = math.atan2(cu, cv), (math.sqrt(cu * cu + cv * cv) - HOLE) / (most - HOLE)
			local tune = 1 + 21 * far + 1.35 * math.sin(5 * bearing) + 0.78 * math.sin(11 * bearing + 6 * far)
			local note, cost = 0, math.huge
			for n = 0, 23 do
				local score = math.abs(n - tune) + (if near[n] then 8 else 0)
				if score < cost then note, cost = n, score end
			end
			for _, joint in joints do
				corners[joint] = corners[joint] or {}
				table.insert(corners[joint], note)
			end
			local gx, gy, gz = place(cu, cv)
			local cell = { id = #cells + 1, x = gx, y = gy, z = gz, step = note, border = {}, first = #points // 3 + 1, count = 1 + 2 * #poly }
			local lowX, highX, lowZ, highZ = math.huge, -math.huge, math.huge, -math.huge
			for j, p in poly do
				local x, _, z = place(p[1], p[2])
				cell.border[j] = { x, z }
				lowX, highX, lowZ, highZ = math.min(lowX, x), math.max(highX, x), math.min(lowZ, z), math.max(highZ, z)
			end
			for bx = math.floor(lowX), math.floor(highX) do
				for bz = math.floor(lowZ), math.floor(highZ) do
					local key = bx * 64 + bz
					bins[key] = bins[key] or {}
					table.insert(bins[key], cell)
				end
			end
			table.insert(cells, cell)
			local c = point(cu, cv, false, middle)
			local inner, outer = {}, {}
			for j, p in poly do
				inner[j] = point(p[1] + (cu - p[1]) * 0.075, p[2] + (cv - p[2]) * 0.075, false, face)
				outer[j] = point(p[1], p[2], true, joint)
			end
			for j = 1, #poly do
				local next = j % #poly + 1
				for _, id in { c, inner[j], inner[next], inner[j], outer[j], outer[next], inner[j], outer[next], inner[next] } do table.insert(faces, id) end
			end
			count += 1
		end
	end
	built = { points = points, colors = colors, faces = faces, stones = count, most = most, cells = cells, bins = bins }
	return built
end

-- The stone under a point of the ground (metres, Roblox's x and z), or nil: off the marble, or on the mat.
function Stones.under(x, z)
	local r = math.sqrt(x * x + z * z)
	if not built or r >= HALF or r < 3.74 then return nil end
	for _, cell in built.bins[math.floor(x) * 64 + math.floor(z)] or {} do
		local inside, border = false, cell.border
		local a = border[#border]
		for _, b in border do
			if (a[2] > z) ~= (b[2] > z) and x < (b[1] - a[1]) * (z - a[2]) / (b[2] - a[2]) + a[1] then inside = not inside end
			a = b
		end
		if inside then return cell end
	end
	return nil
end

-- A stone's note as a frequency: G A B D E from the G at 49 Hz up.
local ORDER = { 0, 2, 4, 7, 9 }
function Stones.hz(step)
	return 440 * 2 ^ ((31 + 12 * (step // 5) + ORDER[step % 5 + 1] - 69) / 12)
end
-- (client/Surface.luau sets this once the stones are drawn: `light(cell, level)`, level 0 to 1.)
Stones.light = nil

return Stones
