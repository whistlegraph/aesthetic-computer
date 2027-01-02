-- 🔫 What a round does to a body, as rax has it (rax/match.mjs), with no Roblox objects: the room asks, and does
-- what is answered (server/Arms.luau). Nothing here is a screen's to say: the room flies every round itself
-- (Arms:fly, rax's stepBullets), so no screen claims a hit and none names an amount.
--
--   the rule      any round that meets a living body ends it, and the body comes apart (match.mjs:2850-2852: "Instagib",
--                 `this.hit(body, b.owner, 100, dir, 6, null)`). A body has 100 of health (match.mjs:3186), so the SMG's
--                 round, the pistol's and each of a shotgun's are one number, at any distance: rax has no falloff.
--   the head      takes no more than the rest of it. A round that meets the head is said to the room (match.mjs:2851,
--                 2853 'headshot'), and that is all.
--   whose         anybody's, its shooter's too: a round is safe to its shooter for a quarter of a second and no longer
--                 (match.mjs:1979 safeUntil, 2916), and one come back off a wall ends it (match.mjs:4274).
--   not met       a body that is not alive: the round flies on through where it was (match.mjs:2181). A body between
--                 lives is not alive in rax (match.mjs:4278-4280), so neither is a shopper in the Gib Shop here.
--   no shelter    rax spares nobody newly back: a body coming down out of the sky is alive and is met like any other
--                 (match.mjs:2181 asks only `alive`). What keeps a quiet room quiet is the safety (match.mjs:1111
--                 gunSafe, Arms:safe): no gun fires with fewer than two bodies alive and nothing else to shoot at.
--   which games   all of them. gunSafe names no game that shelters a body from a body: practice, the heads, the obby
--                 and the ball are alike (match.mjs:1111-1120). rax's `survival` does (match.mjs:2122, 4272), and
--                 that is a field this room has not.
--   the tally     the one who ended another has one more (match.mjs:4286, 4291). Ending oneself adds none to it (4291), and rax takes one from its score (4286), which this room does not keep.
local Harm = {}

Harm.HEALTH = 100 -- a body's, new (rax/match.mjs:3186)
Harm.ROUND = 100 -- what a round takes of it (rax/match.mjs:2852)
Harm.SAFE = 0.25 -- seconds a round is safe to its own shooter (rax/match.mjs:1979)
Harm.BOUNCES = 16 -- surfaces a round comes off before it is gone (rax/match.mjs:2970)

-- What is left of `health` after `amount` is taken (rax/match.mjs:4276). → left, and whether this ended it
function Harm.take(health, amount)
	if not (health > 0) then return 0, false end -- (match.mjs:4275: what is not alive is not hurt, nor ended twice)
	local left = math.max(0, health - amount)
	return left, left == 0
end

-- May this body fire? who: { alive, shop, camera, held }. → true, or false and why
function Harm.armed(who)
	if who.camera then return false, "camera" end -- (the room's camera has no hands: shared/Cameras.luau)
	if not who.alive then return false, "dead" end
	if who.shop then return false, "shop" end -- (between lives: server/Midlife.luau)
	if not who.held then return false, "empty hands" end
	return true
end

-- Is a round asked for at `fired` too soon after the one at `last`? (rax/match.mjs:129 AUTO_SECONDS; a fiftieth of the
-- wait is let go: server/Arms.luau.)
function Harm.soon(last, fired, every)
	return last ~= nil and fired - last < every * 0.98
end

-- Is a round `age` seconds old still kept from its own shooter's body? (rax/match.mjs:2916)
function Harm.own(age)
	return age < Harm.SAFE
end

-- Is a round that has come off `bounces` surfaces gone? (rax/match.mjs:2970)
function Harm.spent(bounces)
	return bounces > Harm.BOUNCES
end

-- A round has met a player's body. body: { alive, shop, camera }. → "hurt", or "through" when it is not there to be met
function Harm.meets(body)
	if body.camera or body.shop or not body.alive then return "through" end
	return "hurt"
end

-- Who is told of what, when `shooter` ends `victim` (either may be any value that says who).
-- → whether the shooter's tally goes up and it hears its kill (rax/match.mjs:4291, client.mjs:9098)
function Harm.credit(shooter, victim)
	return shooter ~= nil and shooter ~= victim
end

return Harm
