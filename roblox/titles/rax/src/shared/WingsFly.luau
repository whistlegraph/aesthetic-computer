-- 🦋 The butterfly-wing bag, as it flies (rax/wings.mjs; footwork.mjs:274-278 calls it). Worn on the back, apart
-- from the hand. Jump pressed in the air is one flap; jump held while falling is a glide, and the start of each
-- hold a flutter; a glide gives flaps back. A torn wing lifts less and lets the body down faster, and a ruined
-- bag does nothing. The numbers are rax's own (shared/WingsBaked.luau, which wings.mjs writes from rax's module),
-- and the steps are rax's, sixty to the second, so a test holds this to rax's answers (tests/wings.luau).
--
-- A body is a plain table:
--   wings     the wings' hits left, 0 when ruined · vy: its rise, m/s
--   flaps     spent since it left the ground · floating: steps of a flap's float left · glided: steps glided
--             toward a flap back · glide: gliding this step
--   flutterT, flutters, flutterOut, flutterFrom   the flutter's envelope (wings.mjs:69)
-- and a step's `cfg` is { gravity = m/s², hz = steps a second }: the rules change its gravity, and the body's rise.
local Baked = if script then require(script.Parent.WingsBaked) else require("./WingsBaked") -- (made by wings.mjs)
local Fly = { HZ = 60, GRAVITY = 28 } -- (world.mjs:504 gravity; the room's steps)
local W, F = Baked, Baked.flutter

local function strength(p) return W.strength[(p.wings or 0) + 1] or 0 end
-- What the next flap adds to the rise, and the fall a glide holds (wings.mjs:19, :20).
function Fly.lift(p, n) return (W.lifts[(n or p.flaps or 0) + 1] or 0) * strength(p) end
function Fly.fall(p) return W.fall[(p.wings or 0) + 1] or math.huge end

-- Down, or the bag off: the wings' count for this time in the air starts over (wings.mjs:23 endWings).
function Fly.land(p)
	p.flaps, p.glide, p.floating, p.glided, p.flutterT, p.flutters, p.flutterOut, p.flutterFrom = nil, nil, nil, nil, nil, nil, nil, nil
end

-- Jump pressed in the air: one flap, if there are any left (wings.mjs:28 flap). → whether it flapped
function Fly.flap(p, cfg)
	if not ((p.wings or 0) > 0) or (p.flaps or 0) >= #W.lifts then return false end
	local lift = Fly.lift(p)
	p.vy = math.min(math.max(W.rise, p.vy + lift * W.over), math.max(p.vy, W.floor) + lift)
	p.flaps = (p.flaps or 0) + 1
	p.floating = math.round(W.float * cfg.hz)
	return true
end

-- In the air with wings on, every step: lighter, and lighter still while a flap's float lasts (wings.mjs:38 wingAir).
function Fly.air(p, cfg)
	if not ((p.wings or 0) > 0) then return Fly.land(p) end
	local k = strength(p)
	cfg.gravity *= 1 - (1 - W.gravity) * k
	if (p.floating or 0) > 0 then
		cfg.gravity *= 1 - (1 - W.floatGravity) * k
		if p.vy < 0 then p.vy *= 1 - 0.06 * k end
		p.floating -= 1
		if p.floating == 0 then p.floating = nil end
	end
end

-- Jump held while falling: the wings hold the fall to a walk. Glided long enough, a flap comes back (wings.mjs:50 glide).
-- (rax's glide also steers: any way pushed is had toward glideWish at glideAccel. That is the body's own to do.)
function Fly.glide(p, cfg)
	local fall = Fly.fall(p)
	if p.vy <= -fall then
		p.vy, cfg.gravity = -fall, 0
	else
		cfg.gravity = math.min(cfg.gravity * 0.45, (p.vy + fall) * cfg.hz) -- (eased into it, never past it)
	end
	p.glide = true
	if (p.flaps or 0) > 0 then
		p.glided = (p.glided or 0) + 1
		if p.glided >= W.refill * cfg.hz then p.flaps, p.glided = p.flaps - 1, nil end
	end
end

-- The flutter's envelope now, 0 to 1: also how loud it is (wings.mjs:62 flutterLevel).
function Fly.level(p, hz)
	hz = hz or Fly.HZ
	if p.flutterT ~= nil then
		local t = p.flutterT / hz
		return if t < F.attack then t / F.attack else math.max(0, 1 - (t - F.attack) / F.decay)
	end
	if p.flutterOut ~= nil then return (p.flutterFrom or 0) * math.max(0, 1 - p.flutterOut / hz / F.release) end
	return 0
end
-- Every step in the air: a hold that starts (a press, or a hold from the jump once it falls) sets the envelope
-- off; let go, it is released (wings.mjs:69 flutter).
function Fly.flutter(p, cfg, held, pressed)
	if not ((p.wings or 0) > 0) then return end
	local hz = cfg.hz
	if held and (pressed or (p.flutterT == nil and p.vy < 0)) then
		p.flutterT, p.flutters = 0, (p.flutters or 0) + 1
		p.flutterOut, p.flutterFrom = nil, nil
	elseif held and p.flutterT ~= nil then
		p.flutterT = math.min(p.flutterT + 1, math.round((F.attack + F.decay) * hz))
	elseif not held and p.flutterT ~= nil then
		p.flutterFrom = Fly.level(p, hz)
		p.flutterT, p.flutterOut = nil, 1
	elseif p.flutterOut ~= nil then
		p.flutterOut += 1
		if p.flutterOut >= F.release * hz then p.flutterOut, p.flutterFrom = nil, nil end
	end
	local level = Fly.level(p, hz)
	if level > 0 then cfg.gravity -= level * F.push * strength(p) * F.retrigger ^ ((p.flutters or 1) - 1) end
end

-- One step in the air, as footwork.mjs:275-278 takes it: `held`, jump is down (and the body not ducked, :275);
-- `pressed`, it went down this step. → the gravity this step falls under, and whether it flapped.
-- The body's rise is changed by the flap, the float and the glide; the fall itself is the caller's to take.
function Fly.step(p, held, pressed)
	local cfg = { gravity = Fly.GRAVITY, hz = Fly.HZ }
	p.glide = nil
	local flapped = pressed and Fly.flap(p, cfg)
	Fly.air(p, cfg)
	if (p.wings or 0) > 0 and held and p.vy < 0 then Fly.glide(p, cfg) end
	Fly.flutter(p, cfg, held, pressed)
	return cfg.gravity, flapped
end

-- 🎯 Where along a ray a body's wings are met (math.huge if not): a slab behind the back, across the shoulders
-- and out past them, from the hips to the head (wings.mjs:84 wingHit). The body's place is its eye's, its turn in
-- degrees from north toward east; all in rax's metres and rax's places.
local ACROSS, BEHIND, LOW, HIGH = 0.9, { -0.55, -0.12 }, 1.15, 0.05
function Fly.hit(wings, px, py, pz, yaw, fromX, fromY, fromZ, dirX, dirY, dirZ, travel)
	if not ((wings or 0) > 0) then return math.huge end
	local turn = math.rad(yaw)
	local fx, fz, rx, rz = math.sin(turn), math.cos(turn), math.cos(turn), -math.sin(turn)
	local ox, oz = fromX - px, fromZ - pz
	local o = { ox * rx + oz * rz, fromY - py, ox * fx + oz * fz }
	local d = { dirX * rx + dirZ * rz, dirY, dirX * fx + dirZ * fz }
	local lo, hi = { -ACROSS, -LOW, BEHIND[1] }, { ACROSS, HIGH, BEHIND[2] }
	local near, far = 0, travel
	for k = 1, 3 do
		if math.abs(d[k]) < 1e-9 then
			if o[k] < lo[k] or o[k] > hi[k] then return math.huge end
		else
			local a, b = (lo[k] - o[k]) / d[k], (hi[k] - o[k]) / d[k]
			if a > b then a, b = b, a end
			near, far = math.max(near, a), math.min(far, b)
			if near > far then return math.huge end
		end
	end
	return near
end

-- 🎁 The prize (obby.mjs:27 wingDrop; match.mjs:1640 popWings, :1677 stepLoot, :1646 takeWings; obby.mjs:37 wingPrize).
-- When a climb that was won folds, the stone opens and spits a bag: it flies 5.2 m in toward the middle, 14 m
-- at its arc's height, and comes down on the court or the water. There it lies 30 s, and is gone. It is taken
-- on purpose, by a body within 1.85 m of it whose feet are within 1.35 m of its height; a bag let go is not
-- taken again by that body for a second (match.mjs:1016).
Fly.POP, Fly.REACH, Fly.REACH_HIGH, Fly.LIES, Fly.COOL, Fly.FLOAT = Baked.pop, 1.85, 1.35, 30, 1, 0.04
Fly.THROW, Fly.ARC = 5.2, 14
-- Where the bag is `age` ticks after the stone opened: from the stone at (x, y, z), whose bearing is `bearing`,
-- to a floor at `floor` under where it is now. → x, y, z, and how far along its flight it is (0 to 1).
function Fly.drop(age, x, y, z, bearing, floor)
	local t = Baked.pop.flight[math.clamp(math.floor(age), 0, Baked.pop.ticks) + 1]
	local px, pz = x - Fly.THROW * t * math.sin(bearing), z - Fly.THROW * t * math.cos(bearing)
	return px, y + (floor - y) * t + Fly.ARC * t * (1 - t), pz, t
end
-- Whether a body whose feet are at (x, y, z) can take a bag lying at (bx, by, bz). → how far it is, or nil
function Fly.reach(x, y, z, bx, by, bz)
	if math.abs(y - by) > Fly.REACH_HIGH then return nil end
	local far = math.sqrt((bx - x) ^ 2 + (bz - z) ^ 2)
	return if far < Fly.REACH then far else nil
end

-- 🪽 How the wings are held, a frame at a time (view.mjs:3983 wornWings): `w` is kept from one frame to the next
-- ({ fold, flaps, beat: seconds since the last flap's beat began }). Folded and breathing on the ground, spread
-- in the air, one beat back and out at each flap with its tips kicked up, a fast flutter while it glides or
-- flutters (faster and wider on the envelope's push), and hanging shut when ruined.
-- p: { wings, flaps, glide, push: the flutter's level, ground }, now: seconds, dt: seconds since the last frame.
-- → fold (0 spread, about 1.4 folded flat behind), lift (how far the tips are tipped up), whether it shimmers
function Fly.pose(w, p, now, dt)
	dt = math.clamp(dt, 0, 0.1)
	if (p.flaps or 0) > (w.flaps or 0) then w.beat = 0 else w.beat = (w.beat or math.huge) + dt end
	w.flaps = p.flaps or 0
	local beat, ruined = w.beat / 0.32, not ((p.wings or 0) > 0)
	local push = if ruined then 0 else (p.push or 0)
	local flutters, beating = not ruined and (p.glide or push > 0), not ruined and beat >= 0 and beat < 1
	local want = if ruined then 1.4 elseif p.ground then 1.05 + 0.07 * math.sin(now * 1000 / 640) else 0.35
	if flutters then want = 0.32 + (0.3 + 0.25 * push) * math.sin(now * 2 * math.pi * (9 + 5 * push)) end
	if beating then want = 0.15 + 1.15 * math.sin(math.pi * beat) end
	w.fold = (w.fold or 1) + (want - (w.fold or 1)) * math.min(1, dt * (if flutters or beating then 40 else 8))
	local kick = if beating then 0.55 * math.sin(math.pi * math.min(1, beat * 1.6)) else 0 -- (a flap's tips kick up as it pushes down)
	return w.fold, if ruined then -0.45 else 0.22 + kick, (flutters or beating) and true or false
end
-- Which colour a wing is in, by how face-on the eye sees it: `facing` is the cosine between the wing's own
-- way out of its face and the way to the eye (wings.mjs:148 iridBin). → 0 … bins - 1
function Fly.bin(facing) return math.min(Baked.bins - 1, math.floor(math.abs(facing) * Baked.bins)) end

-- 🎨 A wing's colours by the angle it is seen at, as one mesh and a tint. rax makes a wing again in each of its
-- eight colours (wings.mjs:107 IRID_BINS, :148). A mesh is dear here (client/Slim.luau), and a part's colour is
-- free: it is multiplied into every corner's own. So a wing is made once, each corner that changes in the
-- brightest it ever is (`ref`), and for a bin the part is tinted by how much of that brightness the bin has,
-- over all those corners (`tints`). The corners that do not change are the dark veins, which a tint leaves dark.
-- plan: one of Baked.wings → ref = { { r, g, b } … } for its moving corners (0 to 255), tints = { { r, g, b } … }
-- for its bins (0 to 1), and `flat`, each bin's mean colour (0 to 1), for a wing drawn as a plain part
function Fly.tints(plan)
	local function ink(row, k)
		local c = tonumber(row:sub(k * 6 - 5, k * 6), 16)
		return c // 65536, c // 256 % 256, c % 256
	end
	local ref = {}
	for k = 1, #plan.moving do
		local most = { 0, 0, 0 }
		for _, row in plan.bins do
			local r, g, b = ink(row, k)
			most[1], most[2], most[3] = math.max(most[1], r), math.max(most[2], g), math.max(most[3], b)
		end
		ref[k] = most
	end
	local tints, flat = {}, {}
	for i, row in plan.bins do
		local sum, all = { 0, 0, 0 }, { 0, 0, 0 }
		for k = 1, #plan.moving do
			local rgb = { ink(row, k) }
			for j = 1, 3 do
				sum[j] += rgb[j]
				all[j] += ref[k][j]
			end
		end
		local n = math.max(1, #plan.moving)
		tints[i] = { if all[1] > 0 then sum[1] / all[1] else 1, if all[2] > 0 then sum[2] / all[2] else 1, if all[3] > 0 then sum[3] / all[3] else 1 }
		flat[i] = { sum[1] / n / 255, sum[2] / n / 255, sum[3] / n / 255 }
	end
	return ref, tints, flat
end

return Fly
