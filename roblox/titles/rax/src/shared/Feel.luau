-- rax's numbers for a body with a gun (rax/INPUT.md, section 8). Lengths are in
-- studs: a stud is 0.3 m.
return {
	GUN = "SMG",
	YAW = 150, PITCH = 100, -- degrees a second with the right stick at its rim
	RIM_AFTER = 0.25, -- seconds at the rim before the yaw doubles
	MOUSE = 0.12, -- degrees a count
	DEAD = 0.1, -- the dead circle of a stick
	OUTER = 0.97, -- a stick is full here, short of its rim (rax/controller.mjs:163 OUTER)
	FINGER = 0.45, -- degrees a pixel under a finger on the glass (rax/controller.mjs:166 LOOK.finger)
	-- 🚶 The walking stick's three reaches (rax/controller.mjs:172 GAIT, GAIT_JOIN): how far out each ends, and how much
	-- of the run it is. Between two the pace passes over a tenth of the reach.
	WALK = { 0.42, 0.32 }, JOG = { 0.84, 0.65 }, GAIT_JOIN = 0.1,
	FOV = 85, LENS = 2.5, LENS_START = 0.06, -- the open view, the largest zoom and the LT pressure where it starts
	AIM_FULL = 2.2, AIM_PACE = 0.45, -- the zoom at which the gun is fully up, and the pace a body keeps there
	BREAK = 0.62, RESET = 0.3, -- RT fires past the break, and not again until it is below the reset
	EVERY = 0.09, FAR = 600, HIT = 20, -- seconds between rounds (rax/match.mjs AUTO_SECONDS), studs a round carries, health it takes
	ROUND = 106.7, -- studs a second a round flies: 32 m/s (rax/hitboxes.mjs ROUND_SPEED)
	CLIP = 32, -- rounds in a magazine (rax/match.mjs:129 AUTO_CLIP). An empty one is not filled: the gun is thrown (match.mjs:1797)
	-- A gun thrown (rax/match.mjs:1041 release, 1059 throwItem; nade-throw.mjs ITEM_GRAVITY): 17 m/s, lifted 2 m/s or by
	-- what carries it to the sighted point, 8 m/s at most. It falls at 22 m/s² and turns 9 radians a second.
	THROW = 56.7, THROW_LIFT = 6.67, THROW_LIFT_MOST = 26.7, THROW_FALL = 73.3, THROW_SPIN = 9,
	-- The safety's click: the room says it three times a second at most (match.mjs:1133), a screen every 140 ms (client.mjs:8517)
	SAFE_EVERY = 1 / 3, CLICK_EVERY = 0.14,
	GRAVITY = 93.3, JUMP = 33.3, -- rax/world.mjs CFG: 28 m/s² and a jump of 10 m/s, in studs
	PACE = 33.3, LIFT = 33.3, -- rax/world.mjs CFG: a run of 10 m/s, and the second jump as the first
	DUCK_PACE = 16.7, -- ducked, 5 m/s (lib/pmove.mjs:17 walkSpeed; INPUT.md:786)
	-- The camera behind the body, on its line (rax/povkite.mjs:6 POVKITE.near, client.mjs:8220 BOOM_MAX): a kite starts
	-- with 2.4 m out and has 14 m at most. Under BOOM_NEAR studs the view is the body's own eye.
	BOOM = 8, BOOM_FAR = 46.7, BOOM_NEAR = 3,
	-- 🖱️ The wheel (rax/client.mjs:8233-8235, 9419-9476): a notch is a third of the lens (0.0045 a pixel, 74 pixels a
	-- notch); behind the body a notch is the line longer or shorter by e^(74 / 250). The same way on is held for
	-- 180 ms after it clicks into the eye. Y held, the stick reels the line by e^2.6 a second and the lens by
	-- 1.55 a second, and waits 140 ms in the eye (client.mjs:8310 stickCameraZoom). Two fingers: the line by
	-- e^2.2 for each e of their spread, the lens by 1.2 (client.mjs:8349 pinchBoom).
	WHEEL_LENS = 0.45, WHEEL_LINE = 74.07 / 250, WHEEL_GAP = 0.18, REEL = 2.6, REEL_LENS = 1.55, REEL_EYE = 0.14,
	PINCH_LINE = 2.2, PINCH_LENS = 1.2,
	-- 🚶 The eye's walk (rax/view.mjs:5562): up and down 0.03 m twice a stride, aside 0.022 m once. The head on to
	-- the sights (rax/sights.mjs:19 AIM_HEAD): rolled 0.065 rad, and 0.22 of its lean (0.10) and tilt go into the eye's place.
	BOB_UP = 0.03, BOB_SIDE = 0.022, HEAD_LEAN = 0.10, HEAD_TILT = 0.065,
	-- The dash is 18 m/s with a lift of 5.5 m/s, for the 0.39 s its hop lasts.
	DASH = 60, DASH_LIFT = 18.3, DASH_TIME = 0.39, TAP = 0.25, -- and the seconds between two taps of a key
	-- 🎯 The lock (client/Lock.luau), in rax's metres, seconds and degrees.
	--   RB held 180 ms is the nearest enemy (rax/client.mjs:10227), and a second tap begun inside 150 ms gives the aim back (:3728)
	--   the eye closes on its target at 8 a second, and at 32 for a lock RB was held for (:10605); across, not
	--   at all within 0.6 m and fully from 3 m (:10598)
	--   in reach is 18 m and 4 m of height, 30 m for a body (:3735)
	--   auto-lock moves to one 0.75 m nearer, and a step by hand holds 4 s (:3858)
	--   a score is metres and 0.04 a degree of turn, less 3 within 6 m of where one fell in the last 5 s (:3870-3876)
	--   a locked round goes only within a cosine of 0.92 of the look, and leads a head 0.65 s at most (rax/hitboxes.mjs:107, 115)
	--   a tap on the glass takes what is within a cosine of 0.992 of it and 60 m, turns the eye 150 degrees a
	--   second and lasts 2.3 s (:6718, :6729, :11052)
	--   LOCK_SCAN is this room's own: rax looks for targets each frame, here every fifth of a second.
	LOCK_HOLD = 0.18, LOCK_BACK = 0.15, LOCK_TURN = 8, LOCK_TURN_HELD = 32, LOCK_NEAR = { 0.6, 2.4 },
	LOCK_REACH = 18, LOCK_RISE = 4, LOCK_REACH_BODY = 30, LOCK_SWITCH = 0.75, LOCK_STEP_HOLD = 4,
	LOCK_TURN_COST = 0.04, LOCK_FELL = { 5, 6, 3 }, LOCK_CONE = 0.92, LEAD_MOST = 0.65,
	TAP_CONE = 0.992, TAP_REACH = 60, TAP_AIM = 150, TAP_LAST = 2.3, LOCK_SCAN = 0.2,
}
