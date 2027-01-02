-- Made by places.mjs from rax/bank-stone.mjs, obby.mjs, raxette.mjs, bowl-soccer.mjs, jungle-door.mjs, fungus-stone.mjs,
-- battlefield-stones.mjs, view.mjs, stone-plug.mjs, heads-round.mjs, world.mjs, bell-grip.mjs, bowl-walk.mjs, trampoline.mjs,
-- bowl-ship.mjs and match.mjs. Do not edit. Run it again when rax moves a thing:  node roblox/titles/rax/places.mjs
-- Where the raxbowl's things are: rax's metres, rax's places (its z is Roblox's -z), the court's top at 0.
--   stones   a stone of the bank that starts a thing, in the order rax's floor takes them: its name, whether the room
--            runs it (on) and whether it is a door (reached from the water too); its seed on the unrolled marble and
--            how much of the floor it keeps clear (u, v, spacing); its middle on the bank, its face's reach, and
--            where what comes out of it comes to rest (hatch)
--   press    within `reach` of the stone over the ground, the feet within `near` of the marble, and the look within
--            `facing` (a cosine) of the way to it, which nobody within `over` needs · door: its own reach, and the feet
--            from `low` to `high` over the stone
--   plug     a stone's face: how much of its flagstone it is, and how far under the bank's face it lies
--   inks     a stone that can be pressed, its middle and its face; one that cannot; the flagstone round it and its grout
--   spawns   where a seat first stands: { x, z, yaw … }, yaw in rax's degrees · sky: how high over it a body comes
--            back, and how fast down, out of the air and out of the sea
--   lead     seconds from a press to the round · reels: when each of the three stops
--   tide     the sea clock: its first second, a wave's length, and the seconds into one that the flood starts, the
--            pool is full, it drains, it is gone, and the wave's things are left · sea: the sea's face
--   oil      the burning lip: the seconds of a wave it kills from and to, how near, and the line it is on,
--            walk.outer - (age - lead) * speed
--   drop     what a wave leaves on the walk (rimDrop): bearing = slot * pi / turn + sway * sin(cycle * beat + slot * skip),
--            radius = walk.inner + out + wander * cos(cycle + slot * step). A can's slot is three times its lane,
--            and cans come on the odd waves
--   bells    the five on the rail: a post's place in 64ths of a turn, the bracket, the hang, the cup, the fan, the grip
--   mat      the court's mat: its middle, its radius and ring, what a landing and a standing jump get back, and
--            where a full return starts and how far it is eased over
return {
	seed = 13.16, spacing = 1.72,
	stones = {
		{ id = "foundry-zombies", name = "Foundry Zombies", on = false, door = true, u = 11.72565, v = 5.97451, spacing = 1.72, x = 11.26443, y = 1.4357, z = 5.73951, radius = 0.63808 },
		{ id = "silt-zombies", name = "Silt Zombies", on = false, door = true, u = 9.77979, v = -8.80576, spacing = 1.72, x = 9.39511, y = 1.4357, z = -8.45939, radius = 0.6847 },
		{ id = "blackout", name = "Blackout Zombies", on = false, door = true, u = -9.14223, v = 9.46601, spacing = 1.5, x = -8.78263, y = 1.4357, z = 9.09367, radius = 0.57229 },
		{ id = "soccer", name = "Raxball", on = false, door = false, u = -13.04, v = 0, spacing = 1.8, x = -12.57522, y = 1.33624, z = 0, radius = 0.74606, hatch = { x = -11.21522, y = 1.16624, z = 0 } },
		{ id = "obby", name = "Obby", on = true, door = false, u = -6.30924, v = 11.54899, spacing = 1.72, x = -6.06107, y = 1.4357, z = 11.09472, radius = 0.71304, hatch = { x = -5.54329, y = 1.2657, z = 10.14693 } },
		{ id = "fire", name = "Sad Campfire", on = false, door = false, u = -6.55712, v = -11.41007, spacing = 1.72, x = -6.2992, y = 1.4357, z = -10.96127, radius = 0.64366 },
		{ id = "flower", name = "Freaky Flower", on = false, door = false, u = 0, v = -13.16, spacing = 1.72, x = 0, y = 1.4357, z = -12.64236, radius = 0.71662, hatch = { x = 0, y = 1.2657, z = -11.56236 } },
		{ id = "saber", name = "Saber duel", on = false, door = false, u = 12.15825, v = -5.03611, spacing = 1.72, x = 11.68002, y = 1.4357, z = -4.83802, radius = 0.64298, hatch = { x = 10.68223, y = 1.2657, z = -4.42473 } },
		{ id = "flying-heads", name = "Flying Heads", on = true, door = false, u = 9.30553, v = 9.30553, spacing = 1.72, x = 8.9395, y = 1.4357, z = 8.9395, radius = 0.61927, hatch = { x = 8.17583, y = 1.2657, z = 8.17583 } },
		{ id = "rocket", name = "Rocket Fight", on = false, door = false, u = -11.60608, v = -6.20358, spacing = 1.72, x = -11.14957, y = 1.4357, z = -5.95957, radius = 0.68712, hatch = { x = -10.19709, y = 1.2657, z = -5.45046 } },
		{ id = "jungle", name = "Jungle door", on = false, door = true, u = -11.39689, v = 6.58, spacing = 1.72, x = -10.94861, y = 1.4357, z = 6.32118, radius = 0.67611 },
		{ id = "drawing", name = "Drawing stone", on = false, door = false, u = 5.65294, v = 11.88402, spacing = 1.72, x = 5.43059, y = 1.4357, z = 11.41657, radius = 0.66003 },
	},
	press = { reach = 3.2, near = 1, facing = 0.34, over = 0.6 },
	door = { reach = 3.4, low = -0.5, high = 2.5 },
	plug = { scale = 0.62, inset = 0.925, depth = 0.032 },
	inks = { ready = 0x90b0a9, readyMiddle = 0xa6c8bf, plain = 0x888888, plainMiddle = 0x8b8b8b, grout = 0x626262 },
	spawns = { 0, -5.4, 0, 0, 5.4, 180, -5.4, 0, 90, 5.4, 0, 270, -3.818, -3.818, 45, 3.818, 3.818, 225, -3.818, 3.818, 135, 3.818, -3.818, 315, -2.602, -6.282, 22.5, 2.602, 6.282, 202.5, -6.282, 2.602, 112.5, 6.282, -2.602, 292.5, -6.282, -2.602, 67.5, 6.282, 2.602, 247.5, -2.602, 6.282, 157.5, 2.602, -6.282, 337.5 },
	spawn = { near = 5.4, far = 6.8, eye = 1.7 },
	sky = { high = 30, fall = 3, dive = 22 },
	lead = 3, reels = { 0.85, 1.45, 2.05 },
	tide = { epoch = 1797120000, period = 199, flood = 9, full = 12, drain = 42, ends = 58, wash = 10 },
	sea = -1.4,
	oil = { from = 4.7, to = 10.7, near = 0.85, lead = 4.97, speed = 6.1 },
	drop = { turn = 5, sway = 0.18, beat = 2.4, skip = 4, out = 1, wander = 0.35, step = 3 },
	walk = { inner = 14, outer = 16.4, y = 4.1, rail = 1, railAt = 16.15 },
	bells = { posts = { 2.4, 3.4, 4.4, 28.1, 29.1 }, arm = 0.45, rise = 1.14, lip = 0.4, fan = 0.62832, notes = { "G", "A", "B", "D", "E" },
		hold = 0.62, reach = 1.3, tall = 1.1, swing = 0.7, ease = 0.5, high = 22 },
	mat = { x = 0, z = 0, y = 0, half = 3.6, ring = 0.14, back = 3, start = 7, edge = 0.15, span = 0.65 },
}
