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
return checks
