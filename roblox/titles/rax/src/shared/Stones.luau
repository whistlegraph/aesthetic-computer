-- The raxbowl's stones (rax/flagstones.mjs): the marble is not a grid. Seeds are laid on a
-- jittered 1.3 m grid in the bowl's unrolled disc (a metre there is a metre along the marble,
-- up the bank too), and each stone is its seed's Voronoi cell. Every stone is a fan from its
-- middle with a worn edge: its corners come 7.5% in for the flat face, and the shared edge
-- between two stones lies 25 mm down, which is all the grout there is.
-- A stone on the bank has each edge split in two, so it follows the bank's curve (flagstones.mjs:262),
-- and a face that crosses the lip is folded on the lip's own ring (flagstones.mjs:80 lipCrossing, :85 foldLip).
--
-- The bowl's own numbers are rax's, from shared/Shapes.luau (shapes.mjs writes it). The stone's size, its
-- minerals, its arris and its grout are inside rax's flagstones() and are copied here by hand.
--
-- The stones that start a thing are rax's sockets (shared/Places.luau, which places.mjs writes; view.mjs:1388):
-- no seed lies within a socket's spacing of it, and the socket is a seed of its own (flagstones.mjs:145, :150).
-- rax draws no flagstone there but the plug in its recess. Here the cell is drawn as the plain stone round a
-- plug, grey to a dark joint, and the plug itself is the room's part on it (server/Scheme.luau, server/Obby.luau).
-- The stones are made in rax's own order, a twenty-fourth of a turn at a time and outward (flagstones.mjs:166),
-- which is the order their notes are given in, so a stone's note is rax's (tests/places.luau holds both to it).
--
-- Pure numbers, in rax's metres with the court at 0: → { points = {x, y, z ...}, colors = {r, g, b ...},
-- faces = {a, b, c ...} }, a colour to a point, indexes from 1.
local Stones = {}
local Shapes = if script then require(script.Parent.Shapes) else require("./Shapes")
local Places = if script then require(script.Parent.Places) else require("./Places")
local SIZE, HALF, SIDES = 1.3, Shapes.bowl.half, Shapes.bowl.sides
local COURT, LIP, LIP_HIGH = Shapes.bowl.court, Shapes.bowl.lip, Shapes.bowl.high
local PALETTE = { 0x9b887b, 0x848d91, 0x948b9b, 0x879281, 0xa49986, 0x8e8881 }

local function hash(i, k, s)
	local v = math.sin(i * 127.1 + k * 311.7 + s * 74.7) * 43758.5453
	return v - math.floor(v)
end

-- The bowl's height at a distance from its middle: the bank's eight cone rings, as skate-bowl.mjs.
local rings = {}
for i = 1, #Shapes.bowl.rings, 2 do table.insert(rings, { Shapes.bowl.rings[i], Shapes.bowl.rings[i + 1] }) end
-- How far along the marble a distance from the middle is (bowl-surface.mjs:50 extraRun, with the distance itself).
local function run(r)
	local far = math.min(r, COURT)
	for i = 2, #rings do
		local a, b = rings[i - 1], rings[i]
		if r <= a[1] then break end
		local reach = math.min(r, b[1]) - a[1]
		far += reach * math.sqrt((b[1] - a[1]) ^ 2 + (b[2] - a[2]) ^ 2) / (b[1] - a[1])
	end
	return far + math.max(0, r - LIP)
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

	-- (`seeds`: a seed by its place in the grid, which its neighbours find it by. `order`: the seeds as they are made.)
	local n, seeds, order = math.ceil(most / SIZE) + 2, {}, {}
	local sockets = Places.stones
	for i = -n, n do
		for k = -n, n do
			local u, v = (i + 0.15 + 0.7 * hash(i, k, 1)) * SIZE, (k + 0.15 + 0.7 * hash(i, k, 2)) * SIZE
			local kept = math.sqrt(u * u + v * v) <= most + 1.95
			for _, socket in sockets do
				if math.sqrt((u - socket.u) ^ 2 + (v - socket.v) ^ 2) < socket.spacing then kept = false end
			end
			if kept then
				local seed = { u, v, i = i, k = k, at = #order + 1 }
				table.insert(order, seed)
				seeds[i * 100 + k] = seed
			end
		end
	end
	-- (A socket takes its square of the grid, whoever had it: flagstones.mjs:151.)
	for _, socket in sockets do
		local seed = { socket.u, socket.v, i = math.floor(socket.u / SIZE), k = math.floor(socket.v / SIZE), at = #order + 1, socket = socket }
		table.insert(order, seed)
		seeds[seed.i * 100 + seed.k] = seed
	end
	-- (flagstones.mjs:166: by the twenty-fourth of a turn a seed is in, and then outward. As made, where two are the same.)
	for _, seed in order do
		seed.sector, seed.far = math.floor(math.atan2(seed[1], seed[2]) * 12 / math.pi), seed[1] * seed[1] + seed[2] * seed[2]
	end
	table.sort(order, function(a, b)
		if a.sector ~= b.sector then return a.sector < b.sector end
		if a.far ~= b.far then return a.far < b.far end
		return a.at < b.at
	end)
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
	-- `reach`: how much of a stone's glow a point takes, 1 its middle, 0.85 its face, 0.35 its joint. `radii`: how far out it is.
	local reach, radii = {}, {}
	local HOLE = Shapes.mat.hole
	local function put(x, y, z, r, color, glow)
		table.insert(points, x); table.insert(points, y); table.insert(points, z)
		table.insert(colors, color[1]); table.insert(colors, color[2]); table.insert(colors, color[3])
		table.insert(reach, glow); table.insert(radii, r)
		return #reach
	end
	local function point(u, v, drop, color, glow)
		local x, y, z, r = place(u, v)
		if drop then y -= math.min(0.025, math.max(0, (HALF * math.cos(math.pi / SIDES) - r) * 0.04)) end
		return put(x, y, z, r, color, glow)
	end
	-- Where the edge from point `a` to point `b` crosses the lip: a new point on the lip's ring, as deep under the
	-- marble there as the two are, in their colour between (flagstones.mjs:80 lipCrossing, :89 cut).
	local lipRun = run(LIP)
	local function crossing(a, b)
		local t = (lipRun - run(radii[a])) / (run(radii[b]) - run(radii[a]))
		local function mix(k, list) return list[a * 3 - k] + (list[b * 3 - k] - list[a * 3 - k]) * t end
		local x, z = mix(2, points), mix(0, points)
		local k = LIP / math.sqrt(x * x + z * z)
		local dipA, dipB = points[a * 3 - 1] - Stones.height(radii[a]), points[b * 3 - 1] - Stones.height(radii[b])
		return put(x * k, LIP_HIGH + dipA + (dipB - dipA) * t, z * k, LIP, { mix(2, colors), mix(1, colors), mix(0, colors) }, reach[a] + (reach[b] - reach[a]) * t)
	end
	local count = 0
	-- (rax's song measures a stone's way up the marble to the roof's edge: stone-song.mjs:11.)
	local songEdge = run(HALF)
	do
		for _, seed in order do
			local i, k = seed.i, seed.k
			local R = 2.2 * SIZE
			local poly = { { seed[1] - R, seed[2] - R }, { seed[1] + R, seed[2] - R }, { seed[1] + R, seed[2] + R }, { seed[1] - R, seed[2] + R } }
			-- (Near a socket the seeds are not a square apart, and a stone looks further for its neighbours: flagstones.mjs:174.)
			local range = 2
			for _, socket in sockets do
				if math.sqrt((seed[1] - socket.u) ^ 2 + (seed[2] - socket.v) ^ 2) < 6 then range = 4 end
			end
			for di = -range, range do
				for dk = -range, range do
					local other = seeds[(i + di) * 100 + k + dk]
					if other and other ~= seed and #poly >= 3 then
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
			local function plain(ink) return { (ink // 65536) / 255, (ink // 256 % 256) / 255, (ink % 256) / 255 } end
			local middle, face, joint = shade(1.025), shade(1), shade(0.72)
			-- (A socket's stone: the plain stone round a plug, to its dark joint. stone-plug.mjs:12, :74.)
			if seed.socket then middle, face, joint = plain(Places.inks.plainMiddle), plain(Places.inks.plain), plain(Places.inks.grout) end
			-- Its note (rax/stone-song.mjs): higher the farther up the marble it lies, wandering with the
			-- bearing, and never the note of a stone it shares a corner with. 0 to 23, up a five-note scale.
			local near, joints = {}, {}
			for j, p in poly do
				joints[j] = math.round(p[1] * 1e5) * 1e7 + math.round(p[2] * 1e5) -- (stone-song.mjs:76)
				for _, note in corners[joints[j]] or {} do near[note] = true end
			end
			local bearing, far = math.atan2(cu, cv), (math.sqrt(cu * cu + cv * cv) - HOLE) / (songEdge - HOLE)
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
			local cell = { id = #cells + 1, x = gx, y = gy, z = gz, step = note, border = {}, first = #points // 3 + 1, count = 0, socket = seed.socket }
			-- (A stone on the bank has the middle of each edge in its outline too, as it is drawn: stone-song.mjs:74.)
			local curved = rOf(math.min(math.sqrt(cu * cu + cv * cv), most)) > COURT - SIZE
			local lowX, highX, lowZ, highZ = math.huge, -math.huge, math.huge, -math.huge
			local function edge(u, v)
				local x, _, z = place(u, v)
				table.insert(cell.border, { x, z })
				lowX, highX, lowZ, highZ = math.min(lowX, x), math.max(highX, x), math.min(lowZ, z), math.max(highZ, z)
			end
			for j, p in poly do
				local q = poly[j % #poly + 1]
				edge(p[1], p[2])
				if curved then edge((p[1] + q[1]) / 2, (p[2] + q[2]) / 2) end
			end
			for bx = math.floor(lowX), math.floor(highX) do
				for bz = math.floor(lowZ), math.floor(highZ) do
					local key = bx * 64 + bz
					bins[key] = bins[key] or {}
					table.insert(bins[key], cell)
				end
			end
			table.insert(cells, cell)
			-- (A stone whose middle is within a stone's size of the bank is cut finer: flagstones.mjs:194 onBank.)
			local onBank = rOf(math.min(math.sqrt(cu * cu + cv * cv), most)) > COURT - SIZE
			local c = point(cu, cv, false, middle, 1)
			local inner, outer, innerMid, outerMid = {}, {}, {}, {}
			local function worn(u, v) return point(u + (cu - u) * 0.075, v + (cv - v) * 0.075, false, face, 0.85) end
			for j, p in poly do
				inner[j] = worn(p[1], p[2])
				outer[j] = point(p[1], p[2], true, joint, 0.35)
				if onBank then
					local q = poly[j % #poly + 1]
					innerMid[j] = worn((p[1] + q[1]) / 2, (p[2] + q[2]) / 2)
					outerMid[j] = point((p[1] + q[1]) / 2, (p[2] + q[2]) / 2, true, joint, 0.35)
				end
			end
			-- A face, folded on the lip when it crosses it: the corner alone on its side keeps a triangle, and
			-- the other two a four-sided piece (flagstones.mjs:105).
			local cuts = {}
			local function cut(a, b)
				local low, high = math.min(a, b), math.max(a, b)
				local key = low * 1048576 + high
				cuts[key] = cuts[key] or crossing(low, high)
				return cuts[key]
			end
			local function tri(a, b, d)
				local ids = { a, b, d }
				local over = { radii[a] > LIP, radii[b] > LIP, radii[d] > LIP }
				if onBank and not (over[1] == over[2] and over[2] == over[3]) then
					local i = if over[2] == over[3] then 1 elseif over[3] == over[1] then 2 else 3
					local j, k = i % 3 + 1, (i + 1) % 3 + 1
					local p, q = cut(ids[i], ids[j]), cut(ids[i], ids[k])
					ids = { ids[i], p, q, p, ids[j], ids[k], p, ids[k], q }
				end
				for _, id in ids do table.insert(faces, id) end
			end
			for j = 1, #poly do
				local next = j % #poly + 1
				-- (rax goes round a stone the other way, so its arris is split from this edge's far inner corner: flagstones.mjs:269-276.)
				if onBank then
					tri(c, inner[j], innerMid[j]); tri(c, innerMid[j], inner[next])
					tri(inner[j], outer[j], innerMid[j]); tri(outer[j], outerMid[j], innerMid[j])
					tri(innerMid[j], outerMid[j], inner[next]); tri(outerMid[j], outer[next], inner[next])
				else
					tri(c, inner[j], inner[next]); tri(inner[j], outer[j], inner[next]); tri(outer[j], outer[next], inner[next])
				end
			end
			cell.count = #reach - cell.first + 1
			count += 1
		end
	end
	built = { points = points, colors = colors, faces = faces, reach = reach, stones = count, most = most, cells = cells, bins = bins }
	return built
end

-- The stone under a point of the ground (metres, Roblox's x and z), or nil: off the marble, or on the mat.
function Stones.under(x, z)
	local r = math.sqrt(x * x + z * z)
	if not built or r >= HALF or r < Shapes.mat.hole then return nil end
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

-- A point of the ground inside the mat's hole → where it is drawn, on the hole's edge, and whether it was inside.
-- The hole is 64 straight sides, as the mat's ring is drawn (flagstones.mjs:284 holed; view.mjs:1417).
function Stones.rim(x, z)
	local r, turn = math.sqrt(x * x + z * z), 2 * math.pi / Shapes.mat.sides
	local a = math.atan2(x, z)
	local edge = Shapes.mat.hole * math.cos(turn / 2) / math.cos(a - (math.floor(a / turn) + 0.5) * turn)
	if r >= edge or r == 0 then return x, z, r == 0 end
	return x / r * edge, z / r * edge, true
end

-- A stone's note as a frequency: G A B D E from the G at 49 Hz up.
local ORDER = { 0, 2, 4, 7, 9 }
function Stones.hz(step)
	return 440 * 2 ^ ((31 + 12 * (step // 5) + ORDER[step % 5 + 1] - 69) / 12)
end
-- (client/Surface.luau sets this once the stones are drawn: `light(cell, level)`, level 0 to 1.)
Stones.light = nil

return Stones
