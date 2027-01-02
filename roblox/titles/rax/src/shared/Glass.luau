-- 🪞 The bowl's glass (rax/glass.mjs): a tall pane of silvered glass on the court, 6.6 m north of the mat's
-- middle, a mirror on both its faces, solid as a wall. Its numbers are rax's own (shared/GlassBaked.luau, which
-- glass.mjs writes from rax's module). Here is what is worked out from them, as plain numbers, so a test can
-- hold it to rax's answers with no Roblox objects (tests/glass.luau):
--
--   where a place is by the pane     distance, across, at, point        (glass.mjs:75, :83, :85, :87)
--   a place, a way and a frame seen in a mirror   mirror, turned, frame  (marble-mirror.mjs mirrorAbout)
--   the eye's view through the pane  view, seen                          (glass.mjs:206 glassCamera, :221 glassCrop)
--
-- rax draws the world a second time from the eye put through the glass's plane, and only the part of the
-- picture the pane covers (glassCamera, aimCrop). Roblox has no second drawing of the world, so the room puts
-- copies of what is before the glass behind it, each through the plane (`frame`), in a picture of their own on
-- the pane, and looks at them from the eye's own place through the pane as through a window (`view`). The two
-- are the same picture: a point on a mirror is where what it reflects is seen (glass.mjs:10).
local Baked = if script then require(script.Parent.GlassBaked) else require("./GlassBaked") -- (made by glass.mjs)
local Glass = {}
for name, value in Baked do Glass[name] = value end

local sin, cos = math.sin(Baked.yaw), math.cos(Baked.yaw)
local offset = sin * Baked.x + cos * Baked.z
-- The plane, as { nx, ny, nz, d }: a place p is on it where n·p = d. rax's, in metres; and the same plane in the
-- room's studs (a stud is 0.3 m, and rax's z is Roblox's -z).
Glass.PLANE = { sin, 0, cos, offset }
Glass.STUDS = { sin, 0, -cos, offset / 0.3 }

-- Metres north of the glass's plane (glass.mjs:75 glassDistance), and along the pane from its middle (:83 paneAcross).
function Glass.distance(x, z) return sin * x + cos * z - offset end
function Glass.across(x, z) return cos * (x - Baked.x) - sin * (z - Baked.z) end
-- Whether a place is at the pane, within `slack` of its faces and `pad` of its sides (glass.mjs:85 glassAt).
function Glass.at(x, y, z, slack, pad)
	slack, pad = slack or 0.12, pad or 0
	return math.abs(Glass.across(x, z)) <= Baked.w / 2 + pad and y >= 0 and y <= Baked.h + pad and math.abs(Glass.distance(x, z)) <= Baked.thick / 2 + slack
end
-- The point of the pane nearest a place: on its plane, inside its rim (glass.mjs:87 glassPoint).
function Glass.point(x, y, z)
	local u = math.clamp(Glass.across(x, z), -Baked.w / 2 + Baked.rim, Baked.w / 2 - Baked.rim)
	return Baked.x + cos * u, math.clamp(y, 0.3, Baked.h - 0.2), Baked.z - sin * u
end

-- A place through a plane, and a way through it.
function Glass.mirror(plane, x, y, z)
	local far = 2 * (plane[1] * x + plane[2] * y + plane[3] * z - plane[4])
	return x - far * plane[1], y - far * plane[2], z - far * plane[3]
end
function Glass.turned(plane, x, y, z)
	local far = 2 * (plane[1] * x + plane[2] * y + plane[3] * z)
	return x - far * plane[1], y - far * plane[2], z - far * plane[3]
end
-- A thing's frame through a plane: its place, and its right, up and back ways. A mirror turns a right hand into
-- a left one, and a part cannot be turned inside out, so its right is turned about: the copy is true for every
-- shape that is the same on its two sides (a block, a ball, a cylinder, a wedge, a limb), and for the rest is
-- the shape itself where its mirror image would be.
function Glass.frame(plane, px, py, pz, rx, ry, rz, ux, uy, uz, bx, by, bz)
	px, py, pz = Glass.mirror(plane, px, py, pz)
	rx, ry, rz = Glass.turned(plane, rx, ry, rz)
	ux, uy, uz = Glass.turned(plane, ux, uy, uz)
	bx, by, bz = Glass.turned(plane, bx, by, bz)
	return px, py, pz, -rx, -ry, -rz, ux, uy, uz, bx, by, bz
end

-- 📷 The eye's view through the pane, as a camera for the pane's own picture. The eye is at e; the pane's
-- face has its middle at c, its right and up ways r and u (unit, as the eye sees them) and the way it looks n
-- (toward the eye); it is 2·wide by 2·high. A camera looks square at the plane from the eye, as wide open as
-- takes in the pane's height, `most` degrees at the most, and its picture is slid over so its middle is the
-- pane's: the camera's back way leans from the pane's middle to the eye (one deep along n), which slides a
-- point across by its depth. Past `most` the right and up ways are made longer instead, which widens it.
-- → the opening in degrees; the camera's right, up and back ways (nine numbers); how far the eye is from the plane.
-- nil when the eye is not before the face.
function Glass.view(ex, ey, ez, cx, cy, cz, rx, ry, rz, ux, uy, uz, nx, ny, nz, wide, high, most)
	local dx, dy, dz = ex - cx, ey - cy, ez - cz
	local deep = dx * nx + dy * ny + dz * nz
	if deep < 1e-3 then return nil end
	local half = math.min(math.atan(high / deep), math.rad(most or 120) / 2)
	local k = math.tan(half) * deep / high -- (1, but for an eye so near that the opening is at its most)
	return math.deg(2 * half), rx / k, ry / k, rz / k, ux / k, uy / k, uz / k, dx / deep, dy / deep, dz / deep, deep
end
-- Where a point falls in that camera's picture: -1 … 1 across and up, for a picture as wide to its height as
-- the pane is; and how far before the camera it is. (What a renderer does with the camera: the test's check.)
function Glass.seen(px, py, pz, ex, ey, ez, fov, ax, ay, az, bx, by, bz, cx, cy, cz, wide, high)
	-- (the camera's own numbers for the point: it is e + x·a + y·b + z·c)
	local vx, vy, vz = px - ex, py - ey, pz - ez
	local det = ax * (by * cz - bz * cy) - bx * (ay * cz - az * cy) + cx * (ay * bz - az * by)
	local x = (vx * (by * cz - bz * cy) - bx * (vy * cz - vz * cy) + cx * (vy * bz - vz * by)) / det
	local y = (ax * (vy * cz - vz * cy) - vx * (ay * cz - az * cy) + cx * (ay * vz - az * vy)) / det
	local z = (ax * (by * vz - bz * vy) - bx * (ay * vz - az * vy) + vx * (ay * bz - az * by)) / det
	local t = math.tan(math.rad(fov) / 2)
	return x / (-z * t * wide / high), y / (-z * t), -z
end

-- 🧮 What the glass costs a screen is what stands in its picture, so the picture is held to these (client/Mirror.luau):
--   FAR     metres from the pane past which nothing is drawn in it · NEAR: a body further from it than this is left out
--   MOST    bodies in it at once, the nearest · SIDES: the sides of the bowl in it (the room's own has 96)
--   PIXELS  of its picture to a stud · THIN: closer to its plane than this (metres) the eye sees it edge on
Glass.FAR, Glass.NEAR, Glass.MOST, Glass.SIDES, Glass.PIXELS, Glass.THIN = 30, 18, 6, 48, 40, 0.04

-- Which of the bodies are in the glass: those on the eye's side of it (glass.mjs:247 beyondGlass: only what is on
-- the eye's side is in the glass), within NEAR of its middle, the nearest MOST, the eye's own first.
-- bodies: { { x, z: its place in rax's metres, own: the eye's own body } … }, side: 1 the eye north, -1 south.
-- → their places in the list, nearest first
function Glass.pick(bodies, side)
	local kept = {}
	for i, body in bodies do
		local far = math.sqrt((body.x - Baked.x) ^ 2 + (body.z - Baked.z) ^ 2)
		if far <= Glass.NEAR and Glass.distance(body.x, body.z) * side > -0.3 then table.insert(kept, { i, if body.own then -1 else far }) end
	end
	table.sort(kept, function(a, b) return a[2] < b[2] end)
	local out = {}
	for i = 1, math.min(#kept, Glass.MOST) do out[i] = kept[i][1] end
	return out
end

-- 🪨 The bank's silvered stones (glass.mjs:146-201; 2027-01-01, @jeffrey: "embed it into the side of the bowl").
-- rax stands the pane by the mat down (glass.mjs:99 GLASS_STANDS, `stands` here) and silvers twelve stones of the
-- north bank instead. They are not twelve mirrors, each leaning its own way: they share one upright mirror,
-- a plane behind the uppermost of them (glass.mjs:146-150 tilePlane), so who stands before the bank sees
-- themself upright, and the stones are twelve holes that one picture is seen through.
--
--   which stones                 silver, silvered         (glass.mjs:187; view.mjs:1382: a stone's middle chooses)
--   the upright mirror           BANK, BANK_STUDS        (glass.mjs:208 mirrorAbout [0, 0, 1], tilePlane)
--   the stone in the picture     cut                     (glass.mjs:257: cut back to the bank's foot)
--   the box they are in          BOX                     (glass.mjs:224 glassCrop's corners)
--   where the picture hangs      back                    (this room's: below)
--   who is in it                 crowd                   (glass.mjs:257: what is south of the mirror)
local Stones = if script then require(script.Parent.Stones) else require("./Stones")
local Shapes = if script then require(script.Parent.Shapes) else require("./Shapes")
local T = Baked.tile
Glass.BANK = { 0, 0, 1, T.plane }
Glass.BANK_STUDS = { 0, 0, -1, T.plane / 0.3 }
-- Whether the stone whose middle is at a place is silvered (glass.mjs:187).
function Glass.silver(x, y, z)
	return not (math.abs(x) > T.across or z < T.near or y < T.low or y > T.top)
end
-- The silvered stones of the marble as it is made (shared/Stones.luau build), and the points of their faces: a
-- stone's middle and its worn corners, and not its arris, which stays stone (bowl-walk.mjs:269: "leave the
-- bevels unpainted"). A face all of whose corners are among them is glass. A socket's stone is never one.
-- → { [point] = true }, and the stones
function Glass.silvered(made)
	local points, stones = {}, {}
	for _, cell in made.cells do
		if not cell.socket and Glass.silver(cell.x, cell.y, -cell.z) then
			table.insert(stones, cell)
			for id = cell.first, cell.first + cell.count - 1 do
				-- (Not past the lip: a stone folded over it is glass up to the fold, and its level piece stays coping.)
				local x, z = made.points[id * 3 - 2], made.points[id * 3]
				if made.reach[id] >= 0.85 - 1e-9 and x * x + z * z <= (Shapes.bowl.lip + 1e-6) ^ 2 then points[id] = true end
			end
		end
	end
	return points, stones
end
-- A point of the room's own stone as the tiles' picture has it: the marble north of the bank's foot is not in
-- it (glass.mjs:255-257: "Cut the stone back to the foot of the bank. People and objects can stand on the slope
-- between that cut and the silver backing"). A point past the cut is put on the cut, on the marble there, so a
-- face that crosses it ends on it and a face wholly past it is nothing.
function Glass.cut(x, y, z)
	if z <= T.wall then return x, y, z, false end
	return x, Stones.height(math.min(math.sqrt(x * x + T.wall * T.wall), Shapes.bowl.half)), T.wall, true
end
-- The corners of the box the tiles are in (glass.mjs:224): what is looked for on the screen.
Glass.BOX = {}
for _, x in { -T.w / 2, T.w / 2 } do
	for _, y in { 0, T.h } do
		for _, z in { T.near, T.plane } do table.insert(Glass.BOX, { x, y, z }) end
	end
end

-- 🖼️ Where the picture hangs. rax's glass is a pixel's own work: each pixel of a tile reads the second drawing
-- at its own place on the screen (glass.mjs:10, :410). A Roblox picture is on a flat face of a part, so one
-- flat sheet hangs in the wall behind the twelve holes, and its picture is the upright mirror's as the eye
-- sees it through that sheet (`view`). Where the sheet hangs does not change what is seen in a hole: only how
-- far round a hole's edge the eye can look before it is past the sheet's own.
-- The sheet leans with the bank. Its top edge is a centimetre south of the upright mirror and 0.1 m under
-- the coping; it leans back as far as it can and stay SLACK under the marble; it goes down to a metre under
-- the court, and is WIDE to either side. Worked out at the middle line, it holds everywhere: to either side
-- the marble over it is further out, and so higher.
-- → { x, y, z: its middle (rax's metres) · wide, long: half its breadth and half its height along the lean ·
--     lean: radians from level · up = { x, y, z }, out = { x, y, z }: the ways up it and out of its face }
Glass.SLACK, Glass.WIDE, Glass.UNDER = 0.05, 4.3, -1
local hung
function Glass.back()
	if hung then return hung end
	local rings = Shapes.bowl.rings
	local topZ, topY = T.plane - 0.01, Shapes.bowl.high - 0.1
	local function clear(lean)
		for i = 1, #rings, 2 do
			local r, y = rings[i], rings[i + 1]
			if y < topY and math.sin(lean) * (topZ - r) - math.cos(lean) * (topY - y) < Glass.SLACK then return false end
		end
		return true
	end
	local low, high = 0.3, math.pi / 2
	for _ = 1, 40 do
		local lean = (low + high) / 2
		if clear(lean) then high = lean else low = lean end
	end
	local lean = high
	local long = (topY - Glass.UNDER) / math.sin(lean) / 2
	hung = {
		x = 0, y = topY - long * math.sin(lean), z = topZ - long * math.cos(lean), wide = Glass.WIDE, long = long, lean = lean,
		up = { x = 0, y = math.sin(lean), z = math.cos(lean) }, out = { x = 0, y = math.cos(lean), z = -math.sin(lean) },
	}
	return hung
end
-- How far under the marble the sheet is at a place on it: across from its middle and up its lean (metres).
function Glass.under(across, along)
	local b = Glass.back()
	local x, y, z = b.x + across, b.y + along * b.up.y, b.z + along * b.up.z
	return Stones.height(math.min(math.sqrt(x * x + z * z), Shapes.bowl.half)) - y, x, y, z
end

-- Who is in the tiles: the bodies south of the upright mirror (what is north of it is behind it), within NEAR of
-- the tiles' middle, the nearest `most` (MOST unless told), the eye's own first.
-- bodies: { { x, z, own } … } → their places in the list
function Glass.crowd(bodies, most)
	local kept, middle = {}, (T.near + T.plane) / 2
	for i, body in bodies do
		local far = math.sqrt(body.x ^ 2 + (body.z - middle) ^ 2)
		if far <= Glass.NEAR and body.z < T.plane - 0.1 then table.insert(kept, { i, if body.own then -1 else far }) end
	end
	table.sort(kept, function(a, b) return a[2] < b[2] end)
	local out = {}
	for i = 1, math.min(#kept, most or Glass.MOST) do out[i] = kept[i][1] end
	return out
end
-- How many of the picture's pixels there are to a stud, by how far off the eye is (metres): no more than the
-- screen can show of it, and never over 1024 across the sheet.
function Glass.pixels(far)
	local most = math.floor(1024 / (2 * Glass.WIDE / 0.3))
	return if far < 9 then most elseif far < 18 then math.floor(most * 0.66) else math.floor(most * 0.42)
end

return Glass
