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

return Glass
