-- The bowl's glass (src/shared/Glass.luau) held to rax's own answers (tests/glass-cases.luau, made by glass.mjs
-- from rax/glass.mjs), and its mirror's arithmetic, with no Roblox objects: `luau tests/glass.luau`.
-- → how many checks passed (tests/logic.luau adds them to its own).
local Glass = require("../src/shared/Glass")
local Cases = require("./glass-cases")
local checks = 0
local function check(value, message) assert(value, message); checks += 1 end
local function near(a, b, slack) return math.abs(a - b) < (slack or 1e-5) end

check(Glass.x == 0 and Glass.z == 6.6 and Glass.w == 4 and Glass.h == 5, "rax's glass: 4 m by 5 m, 6.6 m north of the mat")
for i, case in Cases do
	local x, y, z, far, at, padded, px, py, pz = table.unpack(case)
	check(near(Glass.distance(x, z), far), "how far north of the plane, place " .. i)
	check(Glass.at(x, y, z) == (at == 1) and Glass.at(x, y, z, 0.12, 0.3) == (padded == 1), "whether at the pane, place " .. i)
	local gx, gy, gz = Glass.point(x, y, z)
	check(near(gx, px) and near(gy, py) and near(gz, pz), "the pane's nearest point, place " .. i)
end

-- Through the plane and back is where it began, and a place on the plane stays.
local P, S = Glass.PLANE, Glass.STUDS
for _, p in { { 0, 1, 0 }, { 3, 1.7, 9 }, { -5, 0, 2 }, { 0.4, 2.5, 6.42 } } do
	local x, y, z = Glass.mirror(P, p[1], p[2], p[3])
	check(near(Glass.distance(x, z), -Glass.distance(p[1], p[3])) and y == p[2], "as far behind the glass as it is before it")
	local bx, by, bz = Glass.mirror(P, x, y, z)
	check(near(bx, p[1]) and near(by, p[2]) and near(bz, p[3]), "and back again")
	-- the same place in studs goes to the same place in studs
	local sx, sy, sz = Glass.mirror(S, p[1] / 0.3, p[2] / 0.3, -p[3] / 0.3)
	check(near(sx, x / 0.3) and near(sy, y / 0.3) and near(sz, -z / 0.3), "the plane in studs is the same plane")
end
local ox, oy, oz = Glass.mirror(P, Glass.x, 2, Glass.z)
check(near(ox, Glass.x) and oy == 2 and near(oz, Glass.z), "the pane's own middle stays")

-- A frame through the glass is still a frame a part can have: three unit ways square to each other, right-handed.
local function cross(ax, ay, az, bx, by, bz) return ay * bz - az * by, az * bx - ax * bz, ax * by - ay * bx end
for _, turn in { 0, 0.7, 2.1, -1.3 } do
	local c, s = math.cos(turn), math.sin(turn)
	-- (a part turned about the up way and leaned a little)
	local rx, ry, rz, ux, uy, uz = c, 0, -s, 0.1 * s, math.sqrt(1 - 0.01), 0.1 * c
	local l = math.sqrt(ux * ux + uy * uy + uz * uz)
	ux, uy, uz = ux / l, uy / l, uz / l
	rx, ry, rz = cross(ux, uy, uz, cross(rx, ry, rz, ux, uy, uz))
	local bx, by, bz = cross(rx, ry, rz, ux, uy, uz)
	local px, py, pz, ax, ay, az, vx, vy, vz, wx, wy, wz = Glass.frame(S, 3, 5, -12, rx, ry, rz, ux, uy, uz, bx, by, bz)
	local kx, ky, kz = cross(ax, ay, az, vx, vy, vz)
	check(near(kx, wx) and near(ky, wy) and near(kz, wz), "right across up is back: the copy is not inside out")
	check(near(ax * ax + ay * ay + az * az, 1) and near(ax * vx + ay * vy + az * vz, 0), "its ways are unit and square")
	local mx, my, mz = Glass.mirror(S, 3, 5, -12)
	check(near(px, mx) and near(py, my) and near(pz, mz), "and it stands where its image is")
	-- a point on the part's own middle plane (nothing to its right) goes exactly to its image
	local qx, qy, qz = Glass.mirror(S, 3 + 2 * ux + 0.5 * bx, 5 + 2 * uy + 0.5 * by, -12 + 2 * uz + 0.5 * bz)
	check(near(qx, px + 2 * vx + 0.5 * wx) and near(qy, py + 2 * vy + 0.5 * wy) and near(qz, pz + 2 * vz + 0.5 * wz), "a point of it is at its image")
end

-- The eye's view through the pane: the pane's four corners fall on the picture's four corners, wherever the eye is.
-- (A face 3.84 by 4.84, its middle 2.5 up, looking along +z; the eye before it.)
local W, H = 1.92, 2.42
local function corners(ex, ey, ez, most)
	local fov, ax, ay, az, bx, by, bz, cx, cy, cz, deep = Glass.view(ex, ey, ez, 0, 2.5, 0, 1, 0, 0, 0, 1, 0, 0, 0, 1, W, H, most)
	if not fov then return nil end
	local all = true
	for _, corner in { { -W, -H, -1, -1 }, { W, -H, 1, -1 }, { W, H, 1, 1 }, { -W, H, -1, 1 }, { 0, 0, 0, 0 }, { W / 2, -H / 4, 0.5, -0.25 } } do
		local x, y, before = Glass.seen(corner[1], 2.5 + corner[2], 0, ex, ey, ez, fov, ax, ay, az, bx, by, bz, cx, cy, cz, W, H)
		all = all and near(x, corner[3], 1e-6) and near(y, corner[4], 1e-6) and near(before, deep, 1e-6)
	end
	return all, fov, deep
end
for _, eye in { { 0, 2.5, 6 }, { 3, 1.7, 4 }, { -7, 0.4, 2 }, { 0.5, 4.9, 0.6 }, { 12, 1.7, 0.2 }, { 0, 1.7, 0.05 } } do
	local all, fov = corners(eye[1], eye[2], eye[3])
	check(all, "the pane fills its picture from " .. table.concat(eye, ", "))
	check(fov > 0 and fov <= 120 + 1e-9, "and the camera opens no wider than it can")
end
check(select(2, corners(0, 2.5, 6)) < 50 and near(select(2, corners(0, 1.7, 0.05)), 120), "near, the opening is at its most and the ways are stretched")
check(corners(0, 2.5, -1) == nil and corners(0, 2.5, 0) == nil, "behind the face, or in its plane, there is no view")
-- What is behind the glass in the picture is where its image is: a point p before the glass, put through it, is
-- seen at the place on the pane where the line from the eye to the image crosses it.
do
	local plane = { 0, 0, 1, 0 }
	local ex, ey, ez, px, py, pz = 1.2, 1.7, 5, -0.8, 1.1, 3
	local ix, iy, iz = Glass.mirror(plane, px, py, pz)
	local t = ez / (ez - iz)
	local hx, hy = ex + (ix - ex) * t, ey + (iy - ey) * t -- (where the pane is crossed)
	local fov, ax, ay, az, bx, by, bz, cx, cy, cz = Glass.view(ex, ey, ez, 0, 2.5, 0, 1, 0, 0, 0, 1, 0, 0, 0, 1, W, H)
	local x, y = Glass.seen(ix, iy, iz, ex, ey, ez, fov, ax, ay, az, bx, by, bz, cx, cy, cz, W, H)
	check(near(x, hx / W, 1e-6) and near(y, (hy - 2.5) / H, 1e-6), "an image is seen where its ray crosses the pane")
end

-- Who is in the glass.
local function body(x, z, own) return { x = x, z = z, own = own } end
local crowd = { body(0, 0, true), body(0, 3), body(-1, 5), body(0, 9), body(-8, -8), body(0, 40) }
local got = Glass.pick(crowd, -1)
check(#got == 4 and got[1] == 1 and got[2] == 3 and got[3] == 2 and got[4] == 5, "south of it: the eye's own first, then the nearest, none from behind it or too far")
check(#Glass.pick(crowd, 1) == 1 and Glass.pick(crowd, 1)[1] == 4, "north of it: only who is north")
local many = {}
for i = 1, 20 do many[i] = body(0, 6 - i * 0.2) end
check(#Glass.pick(many, -1) == Glass.MOST and Glass.pick(many, -1)[1] == 1, "no more than the most, the nearest")

-- 🪨 The bank's silvered stones (glass.mjs:146-261), held to rax's own answers (tests/glass-tiles.luau, made by glass.mjs).
local Stones, Shapes = require("../src/shared/Stones"), require("../src/shared/Shapes")
local T = Glass.tile
check(Glass.stands == false, "rax stands the pane by the mat down, and so does the room")
check(T.plane == 13.65 and T.wall == 11.25 and T.near == 11 and T.w == 6 and T.h == 4.2, "rax's upright mirror, its cut and the box its tiles are in")
for i, case in require("./glass-tiles") do
	check(Glass.silver(case[1], case[2], case[3]) == (case[4] == 1), "whether a stone is silvered, middle " .. i)
end
local made = Stones.build()
local silver, stones = Glass.silvered(made)
check(#stones == 12, "the bank's twelve silvered tiles: " .. #stones)
local faces, whole = 0, true
for f = 1, #made.faces, 3 do
	local a, b, c = made.faces[f], made.faces[f + 1], made.faces[f + 2]
	if silver[a] and silver[b] and silver[c] then faces += 1 end
end
for id in silver do
	local x, y, z = made.points[id * 3 - 2], made.points[id * 3 - 1], -made.points[id * 3]
	whole = whole and made.reach[id] >= 0.85 - 1e-9 and math.sqrt(x * x + z * z) <= Shapes.bowl.lip + 1e-6 and z > Shapes.bowl.court
end
check(faces >= 12 * 6 and faces < #made.faces / 3 / 50, "their faces are glass, and few: " .. faces)
check(whole, "a tile's glass is its middle and its worn corners, on the bank, and not its arris")

-- The upright mirror: a place goes as far north of it as it was south, and the plane in studs is the same plane.
for _, p in { { 0, 1, 0 }, { 3, 1.7, 9 }, { -5, 0, 2 }, { 1, 2.5, 13 } } do
	local x, y, z = Glass.mirror(Glass.BANK, p[1], p[2], p[3])
	check(x == p[1] and y == p[2] and near(z, 2 * T.plane - p[3]), "through the bank's mirror")
	local sx, sy, sz = Glass.mirror(Glass.BANK_STUDS, p[1] / 0.3, p[2] / 0.3, -p[3] / 0.3)
	check(near(sx, x / 0.3) and near(sy, y / 0.3) and near(sz, -z / 0.3), "the bank's mirror in studs is the same mirror")
end

-- The stone in the picture is cut at the bank's foot.
do
	local x, y, z, cut = Glass.cut(2, 0.5, 9)
	check(x == 2 and y == 0.5 and z == 9 and cut == false, "south of the cut a point is where it was")
	x, y, z, cut = Glass.cut(2, 3, 13)
	check(x == 2 and z == T.wall and cut == true and near(y, Stones.height(math.sqrt(4 + T.wall ^ 2))), "north of it a point is on the cut, on the marble")
	local bx, by, bz = Glass.cut(x, y, z)
	check(bx == x and by == y and bz == z, "and stays there")
end

-- The sheet the picture hangs on: under the marble everywhere, south of the mirror, under the coping, and every
-- tile before it and inside its breadth.
local back = Glass.back()
do
	local least, inside = math.huge, true
	for across = -back.wide, back.wide, 0.1 do
		for along = -back.long, back.long, 0.02 do
			local under, x, y, z = Glass.under(across, along)
			least = math.min(least, under * math.cos(back.lean)) -- (square to the sheet, where the marble is as steep as it)
			-- (Inside the ring of boxes that shades the bowl from the wall behind the lip: shared/Light.luau RIM, 14.06 m out.)
			inside = inside and z < T.plane and y <= Shapes.bowl.high - 0.1 + 1e-9 and (math.abs(x) > 3.3 or math.sqrt(x * x + z * z) < Shapes.walk.inner + 0.06)
		end
	end
	check(least > 0.02, "the sheet is under the marble everywhere: " .. least)
	check(inside, "and south of the mirror, under the coping, inside the wall")
	check(near(back.y - back.long * back.up.y, Glass.UNDER) and back.lean > 1 and back.lean < math.pi / 2, "it leans with the bank, down to under the court")
	local before = true
	for id in silver do
		local x, y, z = made.points[id * 3 - 2], made.points[id * 3 - 1], -made.points[id * 3]
		local off = (x - back.x) * back.out.x + (y - back.y) * back.out.y + (z - back.z) * back.out.z
		before = before and off > 0 and off < 2 and math.abs(x) < back.wide - 1
	end
	check(before, "every tile is before the sheet, within two metres of it and a metre inside its sides")
end

-- The eye's view through the leaning sheet: its corners are the picture's corners, and what is put through the
-- upright mirror is seen where the line from the eye to its image crosses the sheet.
do
	local u, o = back.up, back.out
	for _, e in { { 0, 1.7, 4 }, { -6, 1.7, 8 }, { 5, 0.4, 11 }, { 1, 6, 2 }, { -2, 2.4, 12.2 } } do
		local fov, ax, ay, az, bx, by, bz, cx, cy, cz = Glass.view(e[1], e[2], e[3], back.x, back.y, back.z, 1, 0, 0, u.x, u.y, u.z, o.x, o.y, o.z, back.wide, back.long, 120)
		check(fov ~= nil, "the eye is before the sheet at " .. table.concat(e, ", "))
		local all = true
		for _, k in { { -1, -1 }, { 1, -1 }, { 1, 1 }, { -1, 1 }, { 0.3, -0.6 } } do
			local px, py, pz = back.x + k[1] * back.wide, back.y + k[2] * back.long * u.y, back.z + k[2] * back.long * u.z
			local x, y = Glass.seen(px, py, pz, e[1], e[2], e[3], fov, ax, ay, az, bx, by, bz, cx, cy, cz, back.wide, back.long)
			all = all and near(x, k[1], 1e-6) and near(y, k[2], 1e-6)
		end
		check(all, "the sheet fills its picture from " .. table.concat(e, ", "))
		-- a body's head, south of the mirror
		local px, py, pz = 1.5, 1.6, 6
		local ix, iy, iz = Glass.mirror(Glass.BANK, px, py, pz)
		local dx, dy, dz = ix - e[1], iy - e[2], iz - e[3]
		local t = ((back.x - e[1]) * o.x + (back.y - e[2]) * o.y + (back.z - e[3]) * o.z) / (dx * o.x + dy * o.y + dz * o.z)
		local hx, hy, hz = e[1] + dx * t, e[2] + dy * t, e[3] + dz * t
		local x, y = Glass.seen(ix, iy, iz, e[1], e[2], e[3], fov, ax, ay, az, bx, by, bz, cx, cy, cz, back.wide, back.long)
		local along = (hy - back.y) * u.y + (hz - back.z) * u.z
		check(t > 0 and t < 1 and near(x, (hx - back.x) / back.wide, 1e-6) and near(y, along / back.long, 1e-6), "an image is seen where its ray crosses the sheet")
	end
end

-- Who is in the tiles: who is south of the mirror, the eye's own first, and no more than asked.
do
	local folk = { body(0, 0, true), body(0, 12), body(1, 13.2), body(0, 13.8), body(0, 15), body(0, -10) }
	local seen = Glass.crowd(folk)
	check(#seen == 3 and seen[1] == 1 and seen[2] == 2 and seen[3] == 3, "south of the mirror and near, the eye's own first: none from behind it or from across the bowl")
	local lots = {}
	for i = 1, 30 do lots[i] = body(0, 12 - i * 0.2) end
	check(#Glass.crowd(lots) == Glass.MOST and #Glass.crowd(lots, 16) == 16 and Glass.crowd(lots, 16)[1] == 1, "the nearest, as many as asked")
	check(Glass.pixels(0) * 2 * Glass.WIDE / 0.3 <= 1024 and Glass.pixels(30) < Glass.pixels(12) and Glass.pixels(12) < Glass.pixels(3), "the picture is no more than 1024 across, and less from far off")
end
return checks
