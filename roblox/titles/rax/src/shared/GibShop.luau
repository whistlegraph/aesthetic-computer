-- Made by gibshop.mjs from rax/midlife.mjs, gib-place.mjs, partitions.mjs, lattice.mjs, gib-showroom.mjs and rax-mark.mjs. Do not edit.
-- Run it again when rax's shop changes:  node roblox/titles/rax/gibshop.mjs
-- The Gib Shop, in rax's metres.
--   address, cube, edge   the shop's cube in rax's lattice and a cube's side: four cubes under the origin's
--   approach   the swim or the fall to the shop, in its own coordinates (midlife.mjs): the eye starts at 0, 0, 0, ahead
--              is +z, and x is turned about when it is drawn. gate: the ring. reach: how far aside, up, down and back
--              a body may go. tables and exit: where they are on the way. floor: the gallery's floor under the eye's level
--   room       the shop as a room (gib-place.mjs): its middle is 0, 0, 0 on the floor, ahead is +z (Roblox's -z).
--              centre: the approach's z of the room's middle. half, front, back, roof: its walls. walls: shopWalls,
--              { xMin, xMax, yMin, yMax, zMin, zMax }. tables: { x, z, wide, deep, high }. exit: the hole back to the bowl
--   pace       metres a second: the swim, the fall, and a walk and a run in the shop (world.mjs:1191)
--   times      seconds: the swim, its warning, the pull down the hole, and what a body making for the ring is given
--   water, air the two palettes, by what the body died of
--   mark       the end wall's mark: its pixels across and down, and each as { x, y, colour }
return {
	address = "0,-4,0", cube = { 0, -4, 0 }, edge = 16,
	approach = { gate = { x = 0, z = 11, radius = 1.65 }, floor = -1.65, ceiling = 3.15, ending = 26.3,
		reach = { x = 14, y = 6, back = 12, slack = 0.4 }, start = 2.75, drop = -2,
		exit = { x = 0, z = 22.2, radius = 1.8 } },
	room = { centre = 18.65, half = 5.55, front = -7.65, back = 7.65, roof = 4.8,
		walls = { { -6.55, -5.55, -1, 4.8, -7.65, 7.65, shop = true }, { 5.55, 6.55, -1, 4.8, -7.65, 7.65 }, { -6.55, 6.55, -1, 4.8, -8.65, -7.65 }, { -6.55, 6.55, -1, 4.8, 7.65, 8.65 }, { -5.55, 5.55, 4.8, 5.3, -7.65, 7.65, ceiling = true }, { 1.26, 3.46, 0, 0.86, -3.42, -1.88 }, { -3.46, -1.26, 0, 0.86, -3.42, -1.88 }, { 1.26, 3.46, 0, 0.86, -0.57, 0.97 } },
		tables = { { x = 2.36, z = -2.65, wide = 2.2, deep = 1.54, high = 0.86 }, { x = -2.36, z = -2.65, wide = 2.2, deep = 1.54, high = 0.86 }, { x = 2.36, z = 0.2, wide = 2.2, deep = 1.54, high = 0.86 } },
		exit = { x = 0, z = 3.55, radius = 1.8 } },
	pace = { swim = 5, fall = 12.5, walk = 2.5, run = 5 },
	times = { swim = 4, warning = 2.85, pull = 1.6, grace = 0.96, hold = 0.25 },
	water = { deep = "041937", shade = "09537e", accent = "16a9e7", glow = "81f7ff", sky = "b8efff", glass = "649dcc" },
	air = { deep = "320e2b", shade = "98123f", accent = "f6374b", glow = "ffb46a", sky = "ffe6d3", glass = "ed8293" },
	mark = { wide = 22, high = 10, pixels = { { 0, 2, "e7bedf" }, { 2, 2, "e7bedf" }, { 3, 2, "e7bedf" }, { 4, 2, "e7bedf" }, { 0, 3, "d9a6cf" }, { 1, 3, "d9a6cf" }, { 5, 3, "d9a6cf" }, { 0, 4, "d9a6cf" }, { 5, 4, "d9a6cf" }, { 0, 5, "e7bedf" }, { 0, 6, "e7bedf" }, { 0, 7, "d9a6cf" }, { 0, 8, "ff5ff0" }, { 0, 9, "d9a6cf" }, { 9, 2, "ff6a00" }, { 10, 2, "ff2bd6" }, { 11, 2, "ff2bd6" }, { 12, 2, "a45bff" }, { 8, 3, "a45bff" }, { 13, 3, "ff2bd6" }, { 13, 4, "1fa83a" }, { 9, 5, "ff6a00" }, { 10, 5, "a45bff" }, { 11, 5, "ffe600" }, { 12, 5, "ff6a00" }, { 13, 5, "1fa83a" }, { 8, 6, "39ff14" }, { 13, 6, "00e5ff" }, { 8, 7, "1fa83a" }, { 13, 7, "ff6a00" }, { 8, 8, "a45bff" }, { 12, 8, "00e5ff" }, { 13, 8, "00e5ff" }, { 9, 9, "ff6a00" }, { 10, 9, "ff6a00" }, { 11, 9, "ffe600" }, { 13, 9, "ff2bd6" }, { 16, 0, "e5322d" }, { 21, 0, "3a5bff" }, { 16, 1, "e5322d" }, { 21, 1, "3a5bff" }, { 17, 2, "e5322d" }, { 20, 2, "3a5bff" }, { 17, 3, "e5322d" }, { 20, 3, "3a5bff" }, { 18, 4, "e5322d" }, { 19, 4, "3a5bff" }, { 18, 5, "3a5bff" }, { 19, 5, "e5322d" }, { 17, 6, "3a5bff" }, { 20, 6, "e5322d" }, { 17, 7, "3a5bff" }, { 20, 7, "e5322d" }, { 16, 8, "3a5bff" }, { 21, 8, "e5322d" }, { 16, 9, "3a5bff" }, { 21, 9, "e5322d" }, { 16, 5, "2fbf3a" }, { 17, 5, "2fbf3a" }, { 18, 5, "2fbf3a" }, { 19, 5, "2fbf3a" }, { 20, 5, "2fbf3a" }, { 21, 5, "2fbf3a" } } },
}
