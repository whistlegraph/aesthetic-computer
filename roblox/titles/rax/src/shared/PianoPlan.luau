-- Made by piano.mjs from rax/bell-grip.mjs, bowl-walk.mjs, glow-stones.mjs, pool-view.mjs, walkway-piano.mjs,
-- pieces/midi-pad.mjs, panel.mjs, AC's notepat-programs.mjs and cursor-shape.mjs, and sounds.mjs. Do not edit.
-- The piano in the walkway's floor and the pad that voices it: rax's metres, rax's places (its z is Roblox's -z).
--   walk      the deck: from its inner edge to its outer, its height, and the rail's circle
--   pad       the ring of slices: how many, how much of a turn each is, and the circle their middles lie on
--   joint     how far in from a slice's edge its glass begins; bandAt, bandHalf: the inlaid band's circle and half its width
--   keys      a key: its slice, its bearing and middle, its note (MIDI), its letter, the glass at rest and lit,
--             its band at rest and lit, and the light it casts
--   letters   a letter's pixels as runs: { col, row, length … }, five across and seven down, each `cell` metres
--   name      how long a letter stays after its key is let go, how quick it turns to its readers, how far off
--             a reader counts, and how far off its look's middle (pool-view.mjs noteFacing)
--   hold, release   seconds a note nobody lets go is held, and a let-go note takes to die (walkway-piano.mjs)
--   tone      the plain tone (sounds.mjs PIANO_TONE): the pitch its loop is at, its rise, fall and rest level,
--             the most its wave reaches, and the gain it is played through
--   panel     the pad on the rail: its middle, the way it is turned (degrees), its size and its pixels;
--             reach: how near an aim is met
--   pad keys  { label, x, y, w, h } in the pad's pixels · inks: its colours · mark: the MIDI socket, { col, row, length … }
--   cursor    the mouse on a screen, up and down: { dx, dy, colour, how much of it shows }
--   peaks     the loudest each sound is, at rax's level of 1
--   programs  the 128 General MIDI names, the first at 1
return {
	walk = { inner = 14, outer = 16.4, y = 4.1, railAt = 16.15 },
	pad = { count = 56, turn = 0.1122, r = 15.075, at = 1.5708, span = 14 },
	joint = 0.022, bandAt = 0.235, bandHalf = 0.038, top = 0.012,
	keys = {
		{ k = 0, yaw = -1.5708, x = -15.075, z = 0, midi = 60, letter = "C", rest = 0x74929f, lit = 0xe7aa5f, band = 0xd69731, bandLit = 0xd69731, light = 0xff9c2e },
		{ k = 1, yaw = -1.4586, x = -14.98021, z = 1.68786, midi = 62, letter = "D", rest = 0x7c9ba9, lit = 0xe76f8d, band = 0x546a73, bandLit = 0x984e61, light = 0xff4a6b },
		{ k = 2, yaw = -1.3464, x = -14.69704, z = 3.3545, midi = 64, letter = "E", rest = 0x74929f, lit = 0xbf80fb, band = 0x4f636c, bandLit = 0x7e58a6, light = 0xc461ff },
		{ k = 3, yaw = -1.2342, x = -14.22904, z = 4.97896, midi = 65, letter = "F", rest = 0x7c9ba9, lit = 0x7ca4fc, band = 0x546a73, bandLit = 0x546fa7, light = 0x6394ff },
		{ k = 4, yaw = -1.122, x = -13.58211, z = 6.5408, midi = 67, letter = "G", rest = 0x74929f, lit = 0x4ce2fb, band = 0x4f636c, bandLit = 0x3696a6, light = 0x1febff },
		{ k = 5, yaw = -1.0098, x = -12.76437, z = 8.02038, midi = 69, letter = "A", rest = 0x7c9ba9, lit = 0x50f1b3, band = 0x546a73, bandLit = 0x39a079, light = 0x24ff9e },
		{ k = 6, yaw = -0.8976, x = -11.78611, z = 9.39911, midi = 71, letter = "B", rest = 0x74929f, lit = 0xabf170, band = 0x4f636c, bandLit = 0x729f4f, light = 0xa8ff45 },
		{ k = 7, yaw = -0.7854, x = -10.65963, z = 10.65963, midi = 72, letter = "C", rest = 0x7c9ba9, lit = 0xe7aa60, band = 0xd69731, bandLit = 0xd69731, light = 0xff9c2e },
		{ k = 8, yaw = -0.6732, x = -9.39911, z = 11.78611, midi = 74, letter = "D", rest = 0x74929f, lit = 0xe76f8d, band = 0x4f636c, bandLit = 0x984d61, light = 0xff4a6b },
		{ k = 9, yaw = -0.561, x = -8.02038, z = 12.76437, midi = 76, letter = "E", rest = 0x7c9ba9, lit = 0xbf80fc, band = 0x546a73, bandLit = 0x7f58a7, light = 0xc461ff },
		{ k = 10, yaw = -0.4488, x = -6.5408, z = 13.58211, midi = 77, letter = "F", rest = 0x74929f, lit = 0x7ca4fb, band = 0x4f636c, bandLit = 0x546fa6, light = 0x6394ff },
		{ k = 11, yaw = -0.3366, x = -4.97896, z = 14.22904, midi = 79, letter = "G", rest = 0x7c9ba9, lit = 0x4de2fc, band = 0x546a73, bandLit = 0x3796a7, light = 0x1febff },
		{ k = 12, yaw = -0.2244, x = -3.3545, z = 14.69704, midi = 81, letter = "A", rest = 0x74929f, lit = 0x50f1b3, band = 0x4f636c, bandLit = 0x389f79, light = 0x24ff9e },
		{ k = 13, yaw = -0.1122, x = -1.68786, z = 14.98021, midi = 83, letter = "B", rest = 0x7c9ba9, lit = 0xacf171, band = 0x546a73, bandLit = 0x72a04f, light = 0xa8ff45 },
		{ k = 14, yaw = 0, x = 0, z = 15.075, midi = 84, letter = "C", rest = 0x74929f, lit = 0xe7aa5f, band = 0xd69731, bandLit = 0xd69731, light = 0xff9c2e },
		{ k = 42, yaw = 3.14159, x = 0, z = -15.075, midi = 84, letter = "C", rest = 0x74929f, lit = 0xe7aa5f, band = 0xd69731, bandLit = 0xd69731, light = 0xff9c2e },
		{ k = 43, yaw = 3.25379, x = -1.68786, z = -14.98021, midi = 83, letter = "B", rest = 0x7c9ba9, lit = 0xacf171, band = 0x546a73, bandLit = 0x72a04f, light = 0xa8ff45 },
		{ k = 44, yaw = 3.36599, x = -3.3545, z = -14.69704, midi = 81, letter = "A", rest = 0x74929f, lit = 0x50f1b3, band = 0x4f636c, bandLit = 0x389f79, light = 0x24ff9e },
		{ k = 45, yaw = 3.47819, x = -4.97896, z = -14.22904, midi = 79, letter = "G", rest = 0x7c9ba9, lit = 0x4de2fc, band = 0x546a73, bandLit = 0x3796a7, light = 0x1febff },
		{ k = 46, yaw = 3.59039, x = -6.5408, z = -13.58211, midi = 77, letter = "F", rest = 0x74929f, lit = 0x7ca4fb, band = 0x4f636c, bandLit = 0x546fa6, light = 0x6394ff },
		{ k = 47, yaw = 3.70259, x = -8.02038, z = -12.76437, midi = 76, letter = "E", rest = 0x7c9ba9, lit = 0xbf80fc, band = 0x546a73, bandLit = 0x7f58a7, light = 0xc461ff },
		{ k = 48, yaw = 3.81479, x = -9.39911, z = -11.78611, midi = 74, letter = "D", rest = 0x74929f, lit = 0xe76f8d, band = 0x4f636c, bandLit = 0x984d61, light = 0xff4a6b },
		{ k = 49, yaw = 3.92699, x = -10.65963, z = -10.65963, midi = 72, letter = "C", rest = 0x7c9ba9, lit = 0xe7aa60, band = 0xd69731, bandLit = 0xd69731, light = 0xff9c2e },
		{ k = 50, yaw = 4.03919, x = -11.78611, z = -9.39911, midi = 71, letter = "B", rest = 0x74929f, lit = 0xabf170, band = 0x4f636c, bandLit = 0x729f4f, light = 0xa8ff45 },
		{ k = 51, yaw = 4.15139, x = -12.76437, z = -8.02038, midi = 69, letter = "A", rest = 0x7c9ba9, lit = 0x50f1b3, band = 0x546a73, bandLit = 0x39a079, light = 0x24ff9e },
		{ k = 52, yaw = 4.26359, x = -13.58211, z = -6.5408, midi = 67, letter = "G", rest = 0x74929f, lit = 0x4ce2fb, band = 0x4f636c, bandLit = 0x3696a6, light = 0x1febff },
		{ k = 53, yaw = 4.37579, x = -14.22904, z = -4.97896, midi = 65, letter = "F", rest = 0x7c9ba9, lit = 0x7ca4fc, band = 0x546a73, bandLit = 0x546fa7, light = 0x6394ff },
		{ k = 54, yaw = 4.48799, x = -14.69704, z = -3.3545, midi = 64, letter = "E", rest = 0x74929f, lit = 0xbf80fb, band = 0x4f636c, bandLit = 0x7e58a6, light = 0xc461ff },
		{ k = 55, yaw = 4.60019, x = -14.98021, z = -1.68786, midi = 62, letter = "D", rest = 0x7c9ba9, lit = 0xe76f8d, band = 0x546a73, bandLit = 0x984e61, light = 0xff4a6b },
	},
	cell = 0.13, ink = 0x090c1a,
	letters = {
		C = { 1, 0, 3, 0, 1, 1, 4, 1, 1, 0, 2, 1, 0, 3, 1, 0, 4, 1, 0, 5, 1, 4, 5, 1, 1, 6, 3 },
		D = { 0, 0, 3, 0, 1, 1, 3, 1, 1, 0, 2, 1, 4, 2, 1, 0, 3, 1, 4, 3, 1, 0, 4, 1, 4, 4, 1, 0, 5, 1, 3, 5, 1, 0, 6, 3 },
		E = { 0, 0, 5, 0, 1, 1, 0, 2, 1, 0, 3, 4, 0, 4, 1, 0, 5, 1, 0, 6, 5 },
		F = { 0, 0, 5, 0, 1, 1, 0, 2, 1, 0, 3, 4, 0, 4, 1, 0, 5, 1, 0, 6, 1 },
		G = { 1, 0, 3, 0, 1, 1, 4, 1, 1, 0, 2, 1, 0, 3, 1, 2, 3, 3, 0, 4, 1, 4, 4, 1, 0, 5, 1, 4, 5, 1, 1, 6, 3 },
		A = { 1, 0, 3, 0, 1, 1, 4, 1, 1, 0, 2, 1, 4, 2, 1, 0, 3, 5, 0, 4, 1, 4, 4, 1, 0, 5, 1, 4, 5, 1, 0, 6, 1, 4, 6, 1 },
		B = { 0, 0, 4, 0, 1, 1, 4, 1, 1, 0, 2, 1, 4, 2, 1, 0, 3, 4, 0, 4, 1, 4, 4, 1, 0, 5, 1, 4, 5, 1, 0, 6, 4 },
	},
	name = { seconds = 0.57, turn = 7, far = 16, cone = 0.2 },
	hold = 7, release = 0.3,
	tone = { hz = 262.5, attack = 0.003, decay = 0.3, sustain = 0.12, peak = 0.80587, gain = 0.35, volume = 0.65 },
	panel = { x = 15.56853, y = 5.59, z = 3.8186, yaw = 76.21875, w = 0.5, h = 0.75, cols = 64, rows = 96, deep = 0.02, reach = 7 },
	padKeys = {
		{ label = "1", x = 3, y = 38, w = 18, h = 13 },
		{ label = "2", x = 23, y = 38, w = 18, h = 13 },
		{ label = "3", x = 43, y = 38, w = 18, h = 13 },
		{ label = "4", x = 3, y = 52, w = 18, h = 13 },
		{ label = "5", x = 23, y = 52, w = 18, h = 13 },
		{ label = "6", x = 43, y = 52, w = 18, h = 13 },
		{ label = "7", x = 3, y = 66, w = 18, h = 13 },
		{ label = "8", x = 23, y = 66, w = 18, h = 13 },
		{ label = "9", x = 43, y = 66, w = 18, h = 13 },
		{ label = "-", x = 3, y = 80, w = 18, h = 13 },
		{ label = "0", x = 23, y = 80, w = 18, h = 13 },
		{ label = "+", x = 43, y = 80, w = 18, h = 13 },
	},
	inks = { BLACK = 0x0e0e10, CAP = 0x26262a, CAP_OVER = 0x38383e, CAP_EDGE = 0x424248, LEGEND = 0xd6d6dc, RED = 0xec322c, DIM = 0x787880, TYPED = 0xffe066 },
	typing = 0.8, asked = 1.5,
	mark = { 10, 4, 7, 9, 5, 2, 12, 5, 3, 16, 5, 2, 7, 6, 2, 12, 6, 3, 18, 6, 2, 6, 7, 2, 19, 7, 2, 6, 8, 1, 20, 8, 1, 5, 9, 1, 21, 9, 1, 4, 10, 2, 21, 10, 2, 4, 11, 1, 22, 11, 1, 4, 12, 1, 22, 12, 1, 4, 13, 1, 7, 13, 2, 17, 13, 2, 22, 13, 1, 4, 14, 1, 7, 14, 2, 17, 14, 2, 22, 14, 1, 4, 15, 1, 22, 15, 1, 4, 16, 2, 21, 16, 2, 5, 17, 1, 8, 17, 2, 16, 17, 2, 21, 17, 1, 6, 18, 1, 8, 18, 2, 12, 18, 2, 16, 18, 2, 20, 18, 1, 6, 19, 2, 12, 19, 2, 19, 19, 2, 7, 20, 2, 18, 20, 2, 9, 21, 2, 16, 21, 2, 10, 22, 7 },
	cursor = { up = { { -2, -4, 0xe8fbff, 0.04013 }, { -1, -4, 0xe8fbff, 0.06042 }, { 0, -4, 0xe8fbff, 0.06812 }, { 1, -4, 0xe8fbff, 0.06042 }, { 2, -4, 0xe8fbff, 0.04013 }, { -3, -3, 0xe8fbff, 0.05321 }, { -2, -3, 0xe8fbff, 0.09445 }, { -1, -3, 0xe8fbff, 0.12678 }, { 0, -3, 0xe8fbff, 0.13927 }, { 1, -3, 0xe8fbff, 0.12678 }, { 2, -3, 0xe8fbff, 0.09445 }, { 3, -3, 0xe8fbff, 0.05321 }, { -4, -2, 0xe8fbff, 0.04013 }, { -3, -2, 0xe8fbff, 0.09445 }, { -2, -2, 0xe8fbff, 0.15283 }, { -1, -2, 0xe8fbff, 0.20229 }, { 0, -2, 0xe8fbff, 0.22307 }, { 1, -2, 0xe8fbff, 0.20229 }, { 2, -2, 0xe8fbff, 0.15283 }, { 3, -2, 0xe8fbff, 0.09445 }, { 4, -2, 0xe8fbff, 0.04013 }, { -4, -1, 0xe8fbff, 0.06042 }, { -3, -1, 0xe8fbff, 0.12678 }, { -2, -1, 0xe8fbff, 0.20229 }, { -1, -1, 0xe8fbff, 0.27703 }, { 0, -1, 0xe8fbff, 0.31713 }, { 1, -1, 0xe8fbff, 0.27703 }, { 2, -1, 0xe8fbff, 0.20229 }, { 3, -1, 0xe8fbff, 0.12678 }, { 4, -1, 0xe8fbff, 0.06042 }, { -4, 0, 0xe8fbff, 0.06812 }, { -3, 0, 0xe8fbff, 0.13927 }, { -2, 0, 0xe8fbff, 0.22307 }, { -1, 0, 0xe8fbff, 0.31713 }, { 0, 0, 0xe8fbff, 0.42 }, { 1, 0, 0xe8fbff, 0.31713 }, { 2, 0, 0xe8fbff, 0.22307 }, { 3, 0, 0xe8fbff, 0.13927 }, { 4, 0, 0xe8fbff, 0.06812 }, { -4, 1, 0xe8fbff, 0.06042 }, { -3, 1, 0xe8fbff, 0.12678 }, { -2, 1, 0xe8fbff, 0.20229 }, { -1, 1, 0xe8fbff, 0.27703 }, { 0, 1, 0xe8fbff, 0.31713 }, { 1, 1, 0xe8fbff, 0.27703 }, { 2, 1, 0xe8fbff, 0.20229 }, { 3, 1, 0xe8fbff, 0.12678 }, { 4, 1, 0xe8fbff, 0.06042 }, { -4, 2, 0xe8fbff, 0.04013 }, { -3, 2, 0xe8fbff, 0.09445 }, { -2, 2, 0xe8fbff, 0.15283 }, { -1, 2, 0xe8fbff, 0.20229 }, { 0, 2, 0xe8fbff, 0.22307 }, { 1, 2, 0xe8fbff, 0.20229 }, { 2, 2, 0xe8fbff, 0.15283 }, { 3, 2, 0xe8fbff, 0.09445 }, { 4, 2, 0xe8fbff, 0.04013 }, { -3, 3, 0xe8fbff, 0.05321 }, { -2, 3, 0xe8fbff, 0.09445 }, { -1, 3, 0xe8fbff, 0.12678 }, { 0, 3, 0xe8fbff, 0.13927 }, { 1, 3, 0xe8fbff, 0.12678 }, { 2, 3, 0xe8fbff, 0.09445 }, { 3, 3, 0xe8fbff, 0.05321 }, { -2, 4, 0xe8fbff, 0.04013 }, { -1, 4, 0xe8fbff, 0.06042 }, { 0, 4, 0xe8fbff, 0.06812 }, { 1, 4, 0xe8fbff, 0.06042 }, { 2, 4, 0xe8fbff, 0.04013 }, { 1, 1, 0x000000, 0.3 }, { 4, 1, 0x000000, 0.3 }, { 1, 4, 0x000000, 0.3 }, { 5, 1, 0x000000, 0.3 }, { 1, 5, 0x000000, 0.3 }, { 6, 1, 0x000000, 0.3 }, { 1, 6, 0x000000, 0.3 }, { 7, 1, 0x000000, 0.3 }, { 1, 7, 0x000000, 0.3 }, { -5, 1, 0x000000, 0.3 }, { 1, -5, 0x000000, 0.3 }, { -4, 1, 0x000000, 0.3 }, { 1, -4, 0x000000, 0.3 }, { -3, 1, 0x000000, 0.3 }, { 1, -3, 0x000000, 0.3 }, { -2, 1, 0x000000, 0.3 }, { 1, -2, 0x000000, 0.3 }, { 0, 0, 0x00ffff, 0.92 }, { 3, 0, 0x00ffff, 0.92 }, { 0, 3, 0x00ffff, 0.92 }, { 4, 0, 0x00ffff, 0.92 }, { 0, 4, 0x00ffff, 0.92 }, { 5, 0, 0x00ffff, 0.92 }, { 0, 5, 0x00ffff, 0.92 }, { 6, 0, 0x00ffff, 0.92 }, { 0, 6, 0x00ffff, 0.92 }, { -6, 0, 0x00ffff, 0.92 }, { 0, -6, 0x00ffff, 0.92 }, { -5, 0, 0x00ffff, 0.92 }, { 0, -5, 0x00ffff, 0.92 }, { -4, 0, 0x00ffff, 0.92 }, { 0, -4, 0x00ffff, 0.92 }, { -3, 0, 0x00ffff, 0.92 }, { 0, -3, 0x00ffff, 0.92 } }, down = { { -2, -4, 0xfff0b0, 0.04013 }, { -1, -4, 0xfff0b0, 0.06042 }, { 0, -4, 0xfff0b0, 0.06812 }, { 1, -4, 0xfff0b0, 0.06042 }, { 2, -4, 0xfff0b0, 0.04013 }, { -3, -3, 0xfff0b0, 0.05321 }, { -2, -3, 0xfff0b0, 0.09445 }, { -1, -3, 0xfff0b0, 0.12678 }, { 0, -3, 0xfff0b0, 0.13927 }, { 1, -3, 0xfff0b0, 0.12678 }, { 2, -3, 0xfff0b0, 0.09445 }, { 3, -3, 0xfff0b0, 0.05321 }, { -4, -2, 0xfff0b0, 0.04013 }, { -3, -2, 0xfff0b0, 0.09445 }, { -2, -2, 0xfff0b0, 0.15283 }, { -1, -2, 0xfff0b0, 0.20229 }, { 0, -2, 0xfff0b0, 0.22307 }, { 1, -2, 0xfff0b0, 0.20229 }, { 2, -2, 0xfff0b0, 0.15283 }, { 3, -2, 0xfff0b0, 0.09445 }, { 4, -2, 0xfff0b0, 0.04013 }, { -4, -1, 0xfff0b0, 0.06042 }, { -3, -1, 0xfff0b0, 0.12678 }, { -2, -1, 0xfff0b0, 0.20229 }, { -1, -1, 0xfff0b0, 0.27703 }, { 0, -1, 0xfff0b0, 0.31713 }, { 1, -1, 0xfff0b0, 0.27703 }, { 2, -1, 0xfff0b0, 0.20229 }, { 3, -1, 0xfff0b0, 0.12678 }, { 4, -1, 0xfff0b0, 0.06042 }, { -4, 0, 0xfff0b0, 0.06812 }, { -3, 0, 0xfff0b0, 0.13927 }, { -2, 0, 0xfff0b0, 0.22307 }, { -1, 0, 0xfff0b0, 0.31713 }, { 0, 0, 0xfff0b0, 0.42 }, { 1, 0, 0xfff0b0, 0.31713 }, { 2, 0, 0xfff0b0, 0.22307 }, { 3, 0, 0xfff0b0, 0.13927 }, { 4, 0, 0xfff0b0, 0.06812 }, { -4, 1, 0xfff0b0, 0.06042 }, { -3, 1, 0xfff0b0, 0.12678 }, { -2, 1, 0xfff0b0, 0.20229 }, { -1, 1, 0xfff0b0, 0.27703 }, { 0, 1, 0xfff0b0, 0.31713 }, { 1, 1, 0xfff0b0, 0.27703 }, { 2, 1, 0xfff0b0, 0.20229 }, { 3, 1, 0xfff0b0, 0.12678 }, { 4, 1, 0xfff0b0, 0.06042 }, { -4, 2, 0xfff0b0, 0.04013 }, { -3, 2, 0xfff0b0, 0.09445 }, { -2, 2, 0xfff0b0, 0.15283 }, { -1, 2, 0xfff0b0, 0.20229 }, { 0, 2, 0xfff0b0, 0.22307 }, { 1, 2, 0xfff0b0, 0.20229 }, { 2, 2, 0xfff0b0, 0.15283 }, { 3, 2, 0xfff0b0, 0.09445 }, { 4, 2, 0xfff0b0, 0.04013 }, { -3, 3, 0xfff0b0, 0.05321 }, { -2, 3, 0xfff0b0, 0.09445 }, { -1, 3, 0xfff0b0, 0.12678 }, { 0, 3, 0xfff0b0, 0.13927 }, { 1, 3, 0xfff0b0, 0.12678 }, { 2, 3, 0xfff0b0, 0.09445 }, { 3, 3, 0xfff0b0, 0.05321 }, { -2, 4, 0xfff0b0, 0.04013 }, { -1, 4, 0xfff0b0, 0.06042 }, { 0, 4, 0xfff0b0, 0.06812 }, { 1, 4, 0xfff0b0, 0.06042 }, { 2, 4, 0xfff0b0, 0.04013 }, { 1, 1, 0x000000, 0.3 }, { 3, 1, 0x000000, 0.3 }, { 1, 3, 0x000000, 0.3 }, { 4, 1, 0x000000, 0.3 }, { 1, 4, 0x000000, 0.3 }, { 5, 1, 0x000000, 0.3 }, { 1, 5, 0x000000, 0.3 }, { 6, 1, 0x000000, 0.3 }, { 1, 6, 0x000000, 0.3 }, { -4, 1, 0x000000, 0.3 }, { 1, -4, 0x000000, 0.3 }, { -3, 1, 0x000000, 0.3 }, { 1, -3, 0x000000, 0.3 }, { -2, 1, 0x000000, 0.3 }, { 1, -2, 0x000000, 0.3 }, { -1, 1, 0x000000, 0.3 }, { 1, -1, 0x000000, 0.3 }, { 0, 0, 0xffe066, 0.92 }, { 2, 0, 0xffe066, 0.92 }, { 0, 2, 0xffe066, 0.92 }, { 3, 0, 0xffe066, 0.92 }, { 0, 3, 0xffe066, 0.92 }, { 4, 0, 0xffe066, 0.92 }, { 0, 4, 0xffe066, 0.92 }, { 5, 0, 0xffe066, 0.92 }, { 0, 5, 0xffe066, 0.92 }, { -5, 0, 0xffe066, 0.92 }, { 0, -5, 0xffe066, 0.92 }, { -4, 0, 0xffe066, 0.92 }, { 0, -4, 0xffe066, 0.92 }, { -3, 0, 0xffe066, 0.92 }, { 0, -3, 0xffe066, 0.92 }, { -2, 0, 0xffe066, 0.92 }, { 0, -2, 0xffe066, 0.92 } } },
	peaks = { pianoTone = 0.80587, padTick1 = 0.01089, padTick2 = 0.0107, padTick3 = 0.01186, padTick4 = 0.01168, padTick5 = 0.0117, padTick6 = 0.0115, padTick7 = 0.01124, padTick8 = 0.01136, padTick9 = 0.01166, ringOpen = 0.02889, ringBack = 0.02428, eyeClick = 0.01141 },
	programs = { "acoustic grand piano", "bright acoustic piano", "electric grand piano", "honky-tonk piano", "electric piano 1", "electric piano 2", "harpsichord", "clavi", "celesta", "glockenspiel", "music box", "vibraphone", "marimba", "xylophone", "tubular bells", "dulcimer", "drawbar organ", "percussive organ", "rock organ", "church organ", "reed organ", "accordion", "harmonica", "tango accordion", "acoustic guitar (nylon)", "acoustic guitar (steel)", "electric guitar (jazz)", "electric guitar (clean)", "electric guitar (muted)", "overdriven guitar", "distortion guitar", "guitar harmonics", "acoustic bass", "electric bass (finger)", "electric bass (pick)", "fretless bass", "slap bass 1", "slap bass 2", "synth bass 1", "synth bass 2", "violin", "viola", "cello", "contrabass", "tremolo strings", "pizzicato strings", "orchestral harp", "timpani", "string ensemble 1", "string ensemble 2", "synthstrings 1", "synthstrings 2", "choir aahs", "voice oohs", "synth voice", "orchestra hit", "trumpet", "trombone", "tuba", "muted trumpet", "french horn", "brass section", "synthbrass 1", "synthbrass 2", "soprano sax", "alto sax", "tenor sax", "baritone sax", "oboe", "english horn", "bassoon", "clarinet", "piccolo", "flute", "recorder", "pan flute", "blown bottle", "shakuhachi", "whistle", "ocarina", "lead 1 (square)", "lead 2 (sawtooth)", "lead 3 (calliope)", "lead 4 (chiff)", "lead 5 (charang)", "lead 6 (voice)", "lead 7 (fifths)", "lead 8 (bass + lead)", "pad 1 (new age)", "pad 2 (warm)", "pad 3 (polysynth)", "pad 4 (choir)", "pad 5 (bowed)", "pad 6 (metallic)", "pad 7 (halo)", "pad 8 (sweep)", "fx 1 (rain)", "fx 2 (soundtrack)", "fx 3 (crystal)", "fx 4 (atmosphere)", "fx 5 (brightness)", "fx 6 (goblins)", "fx 7 (echoes)", "fx 8 (sci-fi)", "sitar", "banjo", "shamisen", "koto", "kalimba", "bag pipe", "fiddle", "shanai", "tinkle bell", "agogo", "steel drums", "woodblock", "taiko drum", "melodic tom", "synth drum", "reverse cymbal", "guitar fret noise", "breath noise", "seashore", "bird tweet", "telephone ring", "helicopter", "applause", "gunshot" },
}
