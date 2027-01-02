-- 🛍️ The Gib Shop's rules, with no Roblox objects (rax/midlife.mjs, gib-place.mjs), for the room
-- (server/Midlife.luau), the dead one's own screen (client/Midlife.luau) and tests/gib.luau. The numbers
-- are rax's own, out of shared/GibShop.luau (gibshop.mjs writes it from rax's modules).
--
-- WHERE IT IS. In rax the shop is a room of its own: the cube `0,-4,0` of the lattice (partitions.mjs:15,
-- INPUT.md:557), four cubes of 16 m under the origin's. It is not `linked`, so it shares no space with the
-- bowl (partitions.mjs:10-12): nothing of the bowl is seen, heard or met there, and it has walls, a floor
-- and a ceiling all round (gib-place.mjs:10 shopWalls, gib-showroom.mjs:124 gallery).
-- Here there is one space. The shop is at rax's depth, 64 m under the bowl's court and so 62.6 m under the
-- sea's face, which is drawn out to 300 m and lets no eye through (client/Surface.luau). It is not right
-- under the bowl but ASIDE of it: every rule of the bowl that goes by how far a body is from the middle
-- (the pool's float and its wading, the ear under water, the bubbles, the stones' song, the mat) would
-- take a shopper under the court for a body in the bowl. ASIDE is this room's number, not rax's.
--
-- Two sets of coordinates, both rax's, in metres:
--   the approach   midlife.mjs: the eye starts at 0, 0, 0 and the ring is 11 m ahead, along +z. Its x is
--                  the room's turned about (gib-place.mjs:37 shopEntry, :41 shopPose).
--   the room       gib-place.mjs: the middle of the shop's floor is 0, 0, 0 and the door is at `front`.
local Shop = if script then require(script.Parent.GibShop) else require("./GibShop")
local A, R = Shop.approach, Shop.room
local Gib = { Shop = Shop }

Gib.ASIDE = 120
Gib.AT = { x = Shop.cube[1] * Shop.edge + Gib.ASIDE, y = Shop.cube[2] * Shop.edge, z = Shop.cube[3] * Shop.edge }
Gib.METRE = 1 / 0.3

-- A place in the room (x, up from its floor, z ahead) → studs. rax's z is Roblox's -z.
function Gib.studs(x, y, z)
	return (Gib.AT.x + x) * Gib.METRE, (Gib.AT.y + y) * Gib.METRE, -(Gib.AT.z + z) * Gib.METRE
end
-- A place on the approach → the same place in the room (gib-place.mjs:41 shopPose, the other way).
function Gib.room(x, y, z) return -x, y - A.floor, z - R.centre end
-- rax's yaw in degrees → the turn about Y here, in radians, from looking along -Z (as client/Ghosts.luau place).
function Gib.turn(yaw) return -math.rad(yaw) end

local function clamp(n, a, b) return math.max(a, math.min(b, n)) end
local function hypot(a, b, c) return math.sqrt(a * a + b * b + (c or 0) ^ 2) end

-- (midlife.mjs:11 falling, :17 descent)
function Gib.falling() return { kind = "air", phase = "fall", x = 0, y = A.start, z = 0, vy = A.drop, elapsed = 0 } end
function Gib.descent(lead) return { kind = "water", phase = "sink", x = 0, y = 0, z = 0, elapsed = -(lead or 0) } end

-- (midlife.mjs:20 swimAxes) → ahead x, y, z and aside x, z
local function axes(yaw, pitch)
	local a, b = -math.rad(yaw or 0), math.rad(pitch or 0)
	local sin, cos = math.sin(a), math.cos(a)
	return sin * math.cos(b), math.sin(b), cos * math.cos(b), cos, -sin
end

-- (midlife.mjs:103 gravity)
local function gravity(s, up, dt)
	local jumping = up > 0
	if s.grounded and jumping and not s.jumpHeld then s.vy = 5 end
	s.jumpHeld = jumping
	s.vy = math.max(-16, (s.vy or 0) - (if up < 0 then 34 else 18) * dt)
	s.y += s.vy * dt
	s.grounded = s.y <= 0
	if s.grounded then s.y, s.vy = 0, 0 end
end

-- One step of the swim or the fall (midlife.mjs:38 swim), on `s` itself. `command` is what is held:
-- { fwd, right, buttons (1 up, 2 down), yaw, pitch }, or nil when nothing was heard this step.
-- The phase comes out "hall" when the body is through the ring, and "return" when a swim's time is up.
-- (Only the way to the ring is here. In the shop the body is a Roblox body.)
function Gib.swim(s, command, dt)
	if s.phase ~= "sink" and s.phase ~= "fall" then return s end
	if command then
		s.forward, s.side = command.fwd or 0, command.right or 0
		local buttons = command.buttons or 0
		s.vertical = bit32.band(buttons, 1) - bit32.band(bit32.rshift(buttons, 1), 1)
		s.yaw, s.pitch, s.age = command.yaw or 0, command.pitch or 0, 0
	else
		s.age = (s.age or 0) + dt
	end
	s.forward, s.side, s.vertical = s.forward or 0, s.side or 0, s.vertical or 0
	local wet = s.phase == "sink"
	local fresh = (s.age or 0) < Shop.times.hold
	local moving = hypot(s.forward, s.side) > 0.18
	local drive = fresh and moving
	local f, r, up = if drive then s.forward else 0, if drive then s.side else 0, if fresh then s.vertical else 0
	local fx, fy, fz, rx, rz = axes(s.yaw, if wet then s.pitch else 0)
	local dx, dz = f * fx + r * rx, f * fz + r * rz
	local dy = if wet then f * fy + up else 0
	local stride = (if wet then Shop.pace.swim else Shop.pace.fall) * dt / math.max(1, hypot(dx, dy, dz))
	s.elapsed += dt
	if wet then
		if s.elapsed >= Shop.times.swim - 1e-6 then
			s.phase = "return"
			return s
		end
		if not drive and up == 0 then
			if s.elapsed < 1e-6 or (s.age < 0.35 and (moving or s.vertical ~= 0)) then return s end
			s.y = math.max(-A.reach.y, s.y - dt)
			return s
		end
		s.y = clamp(s.y + dy * stride, -A.reach.y, A.reach.y)
	else
		gravity(s, up, dt)
	end
	s.x = clamp(s.x + dx * stride, -A.reach.x, A.reach.x)
	local z = s.z + dz * stride
	-- Crossing from the outside takes a deliberate forward stroke. The ring closes behind the player.
	local enter = f > 0.18 and dz > 0 and hypot(s.x - A.gate.x, s.y) < A.gate.radius
	s.z = clamp(z, -A.reach.back, if enter then A.ending else math.max(s.z, A.gate.z - A.reach.slack))
	if enter and z >= A.gate.z then
		s.phase, s.vy = "hall", 0
		s.grounded, s.jumpHeld = s.y == 0, up > 0
	end
	return s
end

-- A body falling that is making for the ring is given a little longer (midlife.mjs:90 approachingEntry; match.mjs:3404).
function Gib.approaching(s)
	if not s or s.phase ~= "fall" or (s.age or 0) >= Shop.times.hold or not ((s.forward or 0) > 0.18 and s.z > 0) then return false end
	if s.z >= A.gate.z - A.reach.slack and hypot(s.x - A.gate.x, s.y) >= A.gate.radius then return false end
	local fx, _, fz, rx, rz = axes(s.yaw, 0)
	local dx, dz = s.forward * fx + s.side * rx, s.forward * fz + s.side * rz
	return dz > 0 and dx * (A.gate.x - s.x) + dz * (A.gate.z - s.z) > 0
end

-- Where seat 0, 1, 2 … comes in by the door (gib-place.mjs:33 shopSpawn). → { x, z, yaw, pitch } in the room
function Gib.spawn(seat)
	local x = if seat > 0 then (if seat % 2 == 1 then -1 else 1) * (1 + math.floor((seat - 1) / 2) % 4) * 0.86 else 0
	return { x = x, z = R.front + 0.75 + math.floor(seat / 9) % 3 * 0.95, yaw = 0, pitch = -12 }
end
-- A body through the ring, by where it was on the approach (gib-place.mjs:37 shopEntry): where it crossed,
-- 0.65 m in from the door at the least, looking the way it looked and 12 degrees lower.
function Gib.entry(s)
	return { x = -s.x, z = math.max(R.front + 0.65, s.z - R.centre), yaw = s.yaw or 0, pitch = clamp((s.pitch or 0) - 12, -50, 15) }
end
-- Two who come in together see each other (gib-place.mjs:23 openEntrance): a place within 0.85 m of
-- a shopper is left for the first of the door's places that is free. `others`: { { x, z } … } in the room
function Gib.open(pose, others)
	local function free(x, z)
		for _, o in others do
			if hypot(o.x - x, o.z - z) <= 0.85 then return false end
		end
		return true
	end
	if free(pose.x, pose.z) then return pose end
	for i = 0, #others + 1 do
		local at = Gib.spawn(i)
		if free(at.x, at.z) then return { x = at.x, z = at.z, yaw = pose.yaw, pitch = pose.pitch } end
	end
	return pose
end
-- Standing on the hole (gib-place.mjs:44 throughShopExit).
function Gib.through(x, z) return hypot(x - R.exit.x, z - R.exit.z) < R.exit.radius - 0.12 end

-- What a screen says of where it crossed is held to what the ring allows (the room takes its word for the
-- ring, as it did: a word that is no number, or out of the ring, is the middle of it).
-- → the body's place on the approach as the room will have it: { x, y, z, yaw, pitch }
function Gib.crossing(x, y, yaw, pitch)
	local function number(v) return if type(v) == "number" and v == v and math.abs(v) < 1e6 then v else 0 end
	x, y, yaw, pitch = number(x), number(y), number(yaw), number(pitch)
	if hypot(x - A.gate.x, y) >= A.gate.radius then x, y = A.gate.x, 0 end
	return { x = x, y = y, z = A.gate.z, yaw = yaw % 360, pitch = clamp(pitch, -89, 89) }
end

return Gib
