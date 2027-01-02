-- 🔫 What a round does to a body (src/shared/Harm.luau), held to rax's rule (rax/match.mjs:2850-2853, 4271-4277,
-- 2181, 1979, 2970), with no Roblox objects: `luau tests/harm.luau`. What the room's one ray decides (a wall between
-- a round and a body, which the round comes off) is Roblox's to answer and is not asked here.
local Harm = require("../src/shared/Harm")
local checks = 0
local function check(value, message) assert(value, message); checks += 1 end

-- A round's harm: rax has one number for every gun that fires a round, and one health for every body.
check(Harm.HEALTH == 100 and Harm.ROUND == 100, "a body has 100 and a round takes 100 (match.mjs:3186, 2852)")
local left, ended = Harm.take(Harm.HEALTH, Harm.ROUND)
check(left == 0 and ended, "one round ends a whole body")
left, ended = Harm.take(1, Harm.ROUND)
check(left == 0 and ended, "and a hurt one, and health is never under nothing (match.mjs:4276)")
left, ended = Harm.take(100, 34)
check(left == 66 and not ended, "less than all of it leaves the rest")

-- Death once: what is not alive is not ended again (match.mjs:4275), so Midlife hears of one death.
local deaths, health = 0, Harm.HEALTH
for _ = 1, 3 do
	local after, died = Harm.take(health, Harm.ROUND)
	health = after
	if died then deaths += 1 end
end
check(deaths == 1 and health == 0, "three rounds at a body are one death")

-- Who a round meets.
check(Harm.meets({ alive = true }) == "hurt", "a living body is met")
check(Harm.meets({ alive = false }) == "through", "a dead one is not there (match.mjs:2181)")
check(Harm.meets({ alive = true, shop = true }) == "through", "nor a shopper between lives")
check(Harm.meets({ alive = true, camera = true }) == "through", "nor the room's camera")

-- Who fires.
check(Harm.armed({ alive = true, held = true }) == true, "a living body with the gun fires")
for why, who in { dead = { held = true }, shop = { alive = true, shop = true, held = true }, camera = { alive = true, held = true, camera = true }, ["empty hands"] = { alive = true } } do
	local fine, said = Harm.armed(who)
	check(fine == false and said == why, "refused: " .. why)
end

-- How fast: rax's SMG, a round each 0.09 s (match.mjs:129), a fiftieth let go.
check(Harm.soon(nil, 5, 0.09) == false, "a first round is never too soon")
check(Harm.soon(5, 5.05, 0.09) == true, "one 0.05 s after the last is")
check(Harm.soon(5, 5.089, 0.09) == false and Harm.soon(5, 5.09, 0.09) == false, "one on the beat is not")

-- Its own shooter: safe for a quarter of a second (match.mjs:1979), and then met like anybody.
check(Harm.SAFE == 0.25 and Harm.own(0) and Harm.own(0.249) and not Harm.own(0.25) and not Harm.own(3), "a round is its shooter's too after 0.25 s")

-- How far: no distance ends a round or weakens it. Sixteen surfaces do (match.mjs:2970).
check(not Harm.spent(0) and not Harm.spent(16) and Harm.spent(17), "a round is gone off its seventeenth surface")

-- The tally and the ding are for ending another (match.mjs:4291, client.mjs:9098).
check(Harm.credit("a", "b") == true and Harm.credit("a", "a") == false and Harm.credit(nil, "b") == false, "ending oneself, or by a shooter gone, counts for nobody")

return checks
