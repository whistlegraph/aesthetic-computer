-- Made by raxball.mjs from rax/ball.mjs, bowl-soccer.mjs, world.mjs, skate-bowl.mjs, soccer-panels.mjs and sfx.mjs.
-- Do not edit. Run it again when rax moves a thing:  node roblox/titles/rax/raxball.mjs
-- ⚽ Raxball's numbers: rax's metres and seconds, rax's places (its z is Roblox's -z), the court's top at 0.
--   ball     its radius; the fall (m/s²); what a bounce keeps, and the least speed into a face that bounces;
--            the roll's drag a second; the speed it stops at; the water's drag a tick, and how much of its
--            radius floats over the water's face
--   kick     a body meets it within `reach` of its middle, from the feet up to `shin` over them; it leaves with
--            the closing speed times `push`, and `loft` of that upward, `most` at the most; `strong` is the
--            speed of a kick at full voice
--   stone    the stone in the west bank, hatch and goal: its middle (brought forward of the bank), the cosine
--            and sine of its face's lean, and its outline on that face, { downhill, along … }
--   serve    who may press: within `reach` over the ground, feet within `near` of the marble, inside the court
--            (`slack` under the floor is still in, and the mat's pit counts as floor)
--   hatch    how deep the ball is parked behind the face; how fast it comes out; the throw, out and up, when it
--            is clear; how far out it must go before a return can score, and the mouth's slack
--   times    seconds: the count before the ball, the lid opening, the ball dropping home, the lid closing, the
--            celebration, the wait after a serve nobody won, a serve left alone, and a court with nobody playing
--   dome     the glass: the sphere's middle over the court, its radius, and where it stands on the marble
--   mat      the trampoline's radius and the pit under it · half: the roof's radius
--   ahead    seconds a screen flies the ball on from the room's last word · every: the ticks between words
--   inks     the ball: plum, citrus, mint, flame
return {
	hz = 60, half = 14, eye = 1.7,
	ball = { r = 0.34, g = 22, bounce = 0.55, hard = 1.5, roll = 0.6, rest = 0.08, drag = 0.96, float = 0.6 },
	kick = { reach = 0.74, shin = 1.2, push = 1.5, loft = 0.35, most = 6, strong = 13 },
	stone = { x = -12.295220520823328, y = 1.3362377629587279, z = 0, c = 0.20791169081775945, s = 0.9781476007338056,
		corners = { -0.8149123700162184, -0.9421906308783987, -1.2261050842235972, -0.6359562077895096, -1.666518349921859, -0.33834108199040136, -1.6668738210438097, -0.32937525438719356, -1.6672346993195968, -0.32040958118671853, -1.600648114920437, -0.13037400852071196, -1.5364956940165009, 0.06082217938702966, -1.0901446298168744, 0.47198450086277655, -0.6623755431914643, 0.8969243009332122, -0.3209761489086893, 0.9985913224937393, 0.00975497864053473, 1.1008506061859784, 0.3332849652055448, 0.8825087260253481, 0.6357237637845027, 0.6579533473429459, 0.8217427855687016, 0.19141006825810608, 0.9732180390620917, -0.2793728581145898, 0.7848720431822398, -0.7427563673562366, 0.5569203768859528, -1.1993095736375392, -0.10458247531730375, -1.0712088698551732 } },
	serve = { reach = 3.2, near = 1, slack = 0.2 },
	hatch = { depth = -0.64, out = 9, throwOut = 8, throwUp = 4, clear = 1.5, mouth = 0.06 },
	times = { lead = 3, lid = 0.22, drop = 0.32, close = 0.3, party = 2.4, nobody = 0.55, idle = 60, empty = 3 },
	dome = { y = 5.690231327908001, radius = 13.692656268097148, lip = 4.1, rim = 13.6 },
	mat = { half = 3.6, pit = 0.44 },
	ahead = 0.25, every = 4,
	inks = { plum = 0x321452, citrus = 0xffed65, mint = 0x5affde, flame = 0xff5124 },
}
