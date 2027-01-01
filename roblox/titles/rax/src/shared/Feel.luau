-- rax's numbers for a body with a gun (rax/INPUT.md, section 8). Lengths are in
-- studs: a stud is 0.3 m.
return {
	GUN = "Blaster",
	YAW = 150, PITCH = 100, -- degrees a second with the right stick at its rim
	RIM_AFTER = 0.25, -- seconds at the rim before the yaw doubles
	MOUSE = 0.12, -- degrees a count
	DEAD = 0.1, -- the dead circle of a stick
	FOV = 70, LENS = 2.5, LENS_START = 0.06, -- the open view, the largest zoom and the LT pressure where it starts
	AIM_FULL = 2.2, AIM_PACE = 0.45, -- the zoom at which the gun is fully up, and the pace a body keeps there
	BREAK = 0.62, RESET = 0.3, -- RT fires past the break, and not again until it is below the reset
	EVERY = 0.09, FAR = 600, HIT = 50, -- seconds between shots, studs a shot carries, health it takes
	PACE = 22, LIFT = 50, -- studs a second on foot, and up from the second jump
	BOOM = 13, BOOM_FAR = 37, BOOM_NEAR = 3, REEL = 24, -- the camera behind the body: usual, furthest, where first person starts, studs a second
	-- The dash is 18 m/s for the 0.39 s its hop lasts in rax. The lift gives that hop under Roblox's gravity.
	DASH = 60, DASH_LIFT = 38, DASH_TIME = 0.39, TAP = 0.25, -- and the seconds between two taps of a key
	KICK = 1.2, -- degrees a shot lifts the eye
}
