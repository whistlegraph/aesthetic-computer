-- Made by rox.mjs from rax/raxette.mjs, match.mjs, world.mjs, trampoline.mjs, armory.mjs, rox-model.mjs, rocket-show.mjs
-- and rocket-fire.mjs. Do not edit. Run it again when rax moves a thing:  node roblox/titles/rax/rox.mjs
-- 🚀 Rocket Fight's numbers: rax's metres and seconds, rax's places (its z is Roblox's -z), the court's top at 0.
--   rocket   how fast it flies (m/s, straight: nothing pulls it down); the seconds before it bursts by itself; how
--            many fly at once
--   gun      its rockets; the seconds before the next, which is twice as long after the last of them, when it has
--            filled itself again
--   blast    how far it reaches (m), falling off evenly to nothing there; where on a body it is measured to, under
--            the eye; what it takes of a body it met (direct) and of one at its middle (splash); the part of that
--            its own shooter takes (self); the throw at its middle (knock, m/s) and the least of it that is upward
--            (lift); how near a body comes apart; the slack a wall is given (cover); and how fast up or down a
--            body must be going to have been hit in the air
--   duel     a fighter's health at the count; the seconds of the count, of the result, and of a launcher left
--            alone; where the two stand at the count (x, and z is 0), 15 m apart and facing; how far the aim looks
--   stone    the stone's bearing in the bank: who stands on which side of it takes which launcher
--   eye      a standing body's eye over its soles · mat: the cloth a rocket comes off, its middle, radius and height
--   inks     the two fighters (rose and ice)
--   rox      the launcher: each part { ink, x0, y0, z0, x1, y1, z1 } a slab by its corners, or with a width after
--            them a rod by its ends; the first is the grip · muzzle: the end the rocket leaves (y, z)
--   glass    the display on its upper facet: the way it faces (nx, ny), its middle's height and z; the bezel and
--            the glass { wide, tall, out, ink }; the five cells: their pitch along it, their row, their size,
--            how far out, and lit, the last one, and dark
--   missile  the rocket: its hull's rings { z0, z1, radius, ink }; its nose (radius, from, to); a fin (its root
--            and its tip out from the axis, its front and back along it); the jet behind it (radius, its two
--            lengths, how far back, its three inks); and its roll, radians a second
--   wake     the exhaust left behind: seconds it lasts, how thick it is seen, its radius and how it grows
--   burst    the fire: seconds of its front, the front's radius r0 + r1·(1 − e^(−rate·age)), all of it `scale`
--            times that; its lobes; the glare's seconds and reach; the seconds until all of it is gone
--   fire     the colours of a cloud's middle: the fire new, half burnt and dying; soot; exhaust new and old; glare
return {
	hz = 60, eye = 1.7,
	rocket = { speed = 28, fuse = 3, most = 12 },
	gun = { clip = 5, every = 0.8 },
	blast = { reach = 4, chest = 0.7, direct = 100, splash = 80, self = 0.5, knock = 20, lift = 0.3, apart = 2.2, cover = 0.05, air = 1 },
	duel = { health = 100, lead = 3, party = 2.4, idle = 60, stand = 7.5, aim = 160 },
	stone = { bearing = -2.06167 },
	mat = { x = 0, z = 0, y = 0, half = 3.6 },
	inks = { 0xff619b, 0x53eaff },
	rox = {
		{ 0x231c45, -0.034, 0, -0.052, 0.034, 0.108, 0.026 },
		{ 0x231c45, 0, 0.065, -0.013, 0, 0.332, 0.055, 0.084 },
		{ 0x231c45, 0, 0.162, 0.216, 0, 0.335, 0.316, 0.062 },
		{ 0xff4168, -0.036, 0.018, -0.056, 0.036, 0.05, 0.03 },
		{ 0xff4168, -0.019, 0.211, 0.083, 0.019, 0.291, 0.105 },
		{ 0x251d45, 0, 0.4, -0.269, 0, 0.4, 0.547, 0.16 },
		{ 0xe2efff, 0, 0.4, -0.16, 0, 0.4, 0.212, 0.211 },
		{ 0xfa4167, 0, 0.4, -0.191, 0, 0.4, -0.16, 0.213 },
		{ 0x4ef4f8, 0, 0.4, -0.212, 0, 0.4, -0.191, 0.19 },
		{ 0x4ef4f8, 0, 0.4, 0.212, 0, 0.4, 0.227, 0.19 },
		{ 0x6965aa, 0, 0.4, -0.263, 0, 0.4, -0.212, 0.179 },
		{ 0xd3e7ff, 0, 0.4, 0.27, 0, 0.4, 0.424, 0.174 },
		{ 0xff4864, 0, 0.4, 0.433, 0, 0.4, 0.513, 0.191 },
		{ 0x3a3363, 0, 0.4, 0.512, 0, 0.4, 0.54, 0.169 },
		{ 0x67fcfa, 0, 0.4, 0.54, 0, 0.4, 0.55, 0.153 },
		{ 0x0f0b23, 0, 0.4, 0.558, 0, 0.4, 0.582, 0.09 },
		{ 0x2a2052, -0.037, 0.482, -0.105, -0.017, 0.534, -0.068 },
		{ 0x2a2052, 0.017, 0.482, -0.105, 0.037, 0.534, -0.068 },
		{ 0x2a2052, -0.008, 0.47, 0.38, 0.008, 0.529, 0.408 },
		{ 0x59ffef, -0.008, 0.529, 0.38, 0.008, 0.541, 0.408 },
	},
	muzzle = { y = 0.4, z = 0.627 },
	glass = { nx = 0.8, ny = 0.6, y = 0.4, z = 0.03,
		bezel = { 0.282, 0.144, 0.105, 0x958cde }, pane = { 0.243, 0.111, 0.11, 0x0b102c },
		cells = { pitch = 0.035, row = -0.033, wide = 0.027, tall = 0.009, out = 0.112, lit = 0x69ffef, last = 0xff4873, dark = 0x393762 } },
	missile = {
		hull = { { -0.26, -0.208, 0.113, 0x251939 }, { -0.208, -0.18, 0.117, 0x66fff4 }, { -0.18, -0.02, 0.127, 0xfffbec }, { -0.02, 0.114, 0.127, 0x332b56 }, { 0.114, 0.135, 0.124, 0xfffbec }, { 0.135, 0.235, 0.118, 0xff3969 }, { -0.31, -0.26, 0.115, 0x7761a1 }, { -0.334, -0.31, 0.116, 0xff3969 }, { -0.34, -0.334, 0.116, 0xf9fbff } },
		nose = { 0.089, 0.235, 0.365 }, fin = { root = 0.09, tip = 0.27, front = -0.055, back = -0.343 },
		jet = { r = 0.088, long = 0.87, short = 0.58, back = 0.33, inks = { 0x75faff, 0xfffff8, 0xff792c } }, spin = 6, mint = 0x66fff4, berry = 0xff3969,
	},
	wake = { life = 0.64, from = 0.32, seen = 0.32, wide = 0.23, grows = 0.41 },
	burst = { front = 0.7, r0 = 0.36, r1 = 1.64, rate = 15, scale = 1.17, lobes = 6, glare = 0.25, glareWide = 3.75, after = 2.25 },
	fire = { new = 0xffffe2, half = 0xffffe2, dying = 0x522124, soot = 0x534950, exhaust = 0xffdfc2, smoke = 0xc0c0ca, glare = 0xfffcc8 },
}
