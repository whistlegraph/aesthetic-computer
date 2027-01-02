-- Made by glass.mjs from rax/glass.mjs. Do not edit.
-- The bowl's mirror: rax's metres, rax's places (its z is Roblox's -z).
--   x, z      its middle on the court · yaw: the way its north face looks, radians from north toward east
--   w, h      how wide and how tall the whole of it is, rim and all · thick · rim: the rim's breadth
--   nx, nz    the way its north face looks
--   heal      seconds a broken glass stays broken · smash: mph into it at which a body breaks it
--   plain     the silvered face where nothing is reflected · metal: the rim
--   code      its $code
--   stands    whether rax stands that pane up at all (glass.mjs:99 GLASS_STANDS)
--   tile      the bank's silvered stones (glass.mjs:146-201): `plane`, where their one upright mirror is (z); `w`, `h`,
--             `near`, the box they are in (across, up, and its near z); a stone is silvered whose middle is within
--             `across` of the middle line, at `near` or past it, and from `low` to `top` up; `wall`, the z the
--             stone is cut back to in their picture (glass.mjs:257); `liftY`, `liftZ`, how far the glass stands off the stone
return {
	x = 0, z = 6.6, yaw = 1.151917, w = 4, h = 5, thick = 0.1, rim = 0.08,
	nx = 0.913545, nz = 0.406737,
	heal = 40, smash = 16,
	plain = "9eadb8", metal = "2b2e38",
	code = "7aw",
	stands = false,
	tile = { plane = 13.65, w = 6, h = 4.2, near = 11, low = 0.6, across = 2.2, top = 3.5, wall = 11.25, liftY = 0.007, liftZ = 0.012 },
}
