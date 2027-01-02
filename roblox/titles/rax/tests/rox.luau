-- 🚀 Rocket Fight held to rax's own answers (tests/rox-cases.luau, made by rox.mjs by running rax's own Match):
-- what a burst takes and how it throws, the launcher's beat, whole fights from the stone to the result, the cells
-- on the glass, the board's words, where the two stand and the fuse; then what the rule refuses.  → the number of checks
local Rox = require("../src/shared/Rox")
local Cases = require("./rox-cases")
local checks = 0
local function check(value, message) assert(value, message); checks += 1 end
local function near(a, b, slack) return math.abs(a - b) <= (slack or 1e-6) end
local LEAD = Rox.LEAD

-- rax's own numbers, said once more here so a change to them is seen.
check(Rox.rocket.speed == 28 and Rox.rocket.fuse == 3 and Rox.gun.clip == 5 and Rox.gun.every == 0.8, "the rocket and the launcher")
check(Rox.blast.reach == 4 and Rox.blast.direct == 100 and Rox.blast.splash == 80 and Rox.blast.self == 0.5 and Rox.blast.knock == 20, "the blast")
check(LEAD == 180 and Rox.PARTY == 144 and Rox.IDLE == 3600, "the count, the result and the minute")

-- 💥 Blasts.
local function body(row) return { x = row[1], y = row[2], z = row[3], health = row[4], air = row[5], alive = true } end
for i, row in Cases.blasts do
	local alone, duel = row[1], Rox.new()
	duel:take(1, 0, 0, 0)
	if not alone then duel:take(2, 0, 0, 0) end
	local tick = if alone then 0 else LEAD
	check(duel:fire(1, tick) ~= nil, `blast {i}: the launcher fires`)
	local r = duel:launch(1, row[2], row[3], row[4], 1, 0, 0, tick)
	local bodies = { body(row[6]), if alone then nil else body(row[7]) }
	local hits = duel:explode(r, if row[5] == 0 then nil else row[5], bodies, nil, tick)
	local seen, want = {}, row[17]
	-- (rax reports a hit by what it took, and only one that took something: match.mjs:4357)
	for _, hit in hits do
		if hit.took <= 0 then continue end
		table.insert(seen, hit)
		local at = (#seen - 1) * 5
		check(hit.who == want[at + 1] and hit.took == want[at + 2] and hit.direct == want[at + 3] and hit.air == want[at + 4] and (hit.ko == true) == want[at + 5],
			`blast {i}, hit {#seen}: {hit.who} {hit.took} {hit.direct} {hit.air} {hit.ko} for {want[at + 1]} {want[at + 2]}`)
	end
	check(#seen * 5 == #want, `blast {i}: {#seen} hits for {#want / 5}`)
	local function thrown(who)
		for _, hit in hits do if hit.who == who then return hit.x, hit.y, hit.z end end
		return 0, 0, 0
	end
	for who = 1, if alone then 1 else 2 do
		local at = if who == 1 then 8 else 12
		local x, y, z = thrown(who)
		check(bodies[who].health == row[at], `blast {i}: {who}'s health {bodies[who].health} for {row[at]}`)
		check(near(x, row[at + 1]) and near(y, row[at + 2]) and near(z, row[at + 3]), `blast {i}: {who}'s throw {x}, {y}, {z} for {row[at + 1]}, {row[at + 2]}, {row[at + 3]}`)
	end
	check((duel.result and duel.result.winner or 0) == row[16], `blast {i}: the winner`)
end

-- ⏱️ The launcher's beat.
for i, row in Cases.beats do
	local duel, seen = Rox.new(), row[2]
	duel:take(1, 0, 0, 0)
	if not row[1] then duel:take(2, 0, 0, 0) end
	local start = if row[1] then 0 else LEAD
	for at = 1, #seen, 4 do
		local tick = start + seen[at]
		local fired = duel:fire(1, tick) ~= nil
		local gun = duel.guns[1]
		check(fired == seen[at + 1] and gun.ammo == seen[at + 2] and math.max(0, gun.ready - tick) == seen[at + 3],
			`beat {i} at {seen[at]}: {fired}, {gun.ammo}, {gun.ready - tick} for {seen[at + 1]}, {seen[at + 2]}, {seen[at + 3]}`)
	end
end

-- 🎮 Whole fights.
local PHASES = { solo = 1, countdown = 2, fight = 3, won = 4 }
for _, fight in Cases.fights do
	local duel, tick, alive = Rox.new(), 0, {}
	for id = 0, fight.people - 1 do alive[id] = true end
	for n, frame in fight.frames do
		local what, who, fired = frame[1][1], frame[1][2], false
		if what == "take" then
			duel:take(who, frame[1][3], frame[1][4], tick)
		elseif what == "step" then
			for _ = 1, who do
				tick += 1
				duel:step(tick, function(id) return alive[id] end)
			end
		elseif what == "pull" then
			if duel:fire(who, tick) then
				duel:launch(who, 0, 0, 0, 1, 0, 0, tick)
				fired = true
			end
		elseif what == "drop" then
			duel:drop(who)
		elseif what == "die" then
			alive[who] = false
			duel:step(tick, function(id) return alive[id] end)
			alive[who] = true
		elseif what == "hit" then
			local rival, mine = duel:rival(who), nil
			for _, r in duel.rockets do if r.owner == who then mine = r end end
			mine.x, mine.y, mine.z = 0, 1, 0
			duel:explode(mine, rival, { [who] = { x = 9, y = 1.7, z = 0, health = 100, alive = true }, [rival] = { x = 0, y = 1.7, z = 0, health = 100, alive = true } }, nil, tick)
		elseif what == "leave" then
			duel:leave(who)
		elseif what == "miss" then
			duel.rockets = {}
		end
		local said = `{fight.name}, frame {n} ({what})`
		check((PHASES[duel:phase(tick)] or 0) == frame[2], `{said}: the phase {duel:phase(tick)} for {frame[2]}`)
		check((duel:count(tick) or 0) == frame[3], `{said}: the count`)
		for id = 0, fight.people - 1 do check((duel:slot(id) or 0) == frame[4][id + 1], `{said}: {id}'s launcher`) end
		check((if duel.result then duel.result.winner + 1 else 0) == frame[5], `{said}: the winner`)
		for slot = 1, 2 do check((if duel.guns[slot] then duel.guns[slot].ammo else 0) == frame[6][slot], `{said}: launcher {slot}'s rockets`) end
		check(fired == frame[7], `{said}: a rocket left`)
		check(duel:taken() == frame[8], `{said}: the court is taken`)
	end
end

-- 🔋 The glass, 🪧 the board.
for i, row in Cases.glass do
	check(Rox.cells({ ammo = row[1], shotAt = if row[2] < 0 then nil else 0 }, math.max(0, row[2])) == row[3], `the glass at row {i}`)
end
local HEALTH, NAMES = { 100, 37, 80 }, { "@a", "@b", "@c" }
for i, row in Cases.boards do
	local a, b = row[1][1], row[1][2]
	local card = Rox.words({
		holders = { if a == 0 then false else a, if b == 0 then false else b }, since = if row[2] < 0 then nil else row[2],
		winner = if row[3] == 0 then nil else row[3], loser = if row[4] == 0 then nil else row[4],
		health = { HEALTH[a] or 0, HEALTH[b] or 0 }, me = row[5], near = row[5] == 3, use = row[6], named = function(id) return NAMES[id] end,
	})
	check((card ~= nil) == row[7], `board {i} is shown: {card ~= nil}`)
	if card then
		check(card.title == "ROCKET FIGHT" and card.progress == row[8] and card.count == row[9] and card.action == row[10], `board {i}: {card.progress} / {card.count} / {card.action} for {row[8]} / {row[9]} / {row[10]}`)
	end
end

-- 🧍 Where the two stand, and the fuse.
for slot = 1, 2 do
	local x, z, face = Rox.stand(slot)
	local yaw = Cases.stands[slot * 3]
	check(x == Cases.stands[slot * 3 - 2] and z == Cases.stands[slot * 3 - 1] and (face > x) == (yaw == 90), `fighter {slot} stands at {x}, {z}`)
end
do
	local row, duel = Cases.fuse, Rox.new()
	duel:take(1, 0, 0, 0)
	local r = duel:launch(1, row[1], row[2], row[3], row[4], row[5], row[6], 0)
	local burst
	for tick = 1, 400 do
		if duel:spent(r, tick) then burst = tick; break end
		r.x += r.dx * Rox.STEP; r.y += r.dy * Rox.STEP; r.z += r.dz * Rox.STEP
		if tick % 30 == 0 then
			local at = (tick / 30 - 1) * 3
			check(near(r.x, row[8][at + 1], 1e-5) and near(r.y, row[8][at + 2], 1e-5) and near(r.z, row[8][at + 3], 1e-5), `the rocket at tick {tick}`)
		end
	end
	check(burst == row[7], `the fuse: {burst} for {row[7]}`)
end

-- 🚫 What the rule refuses.
do
	local duel = Rox.new()
	check(duel:fire("a", 0) == nil, "no launcher, no rocket")
	check(duel:take("a", -9.7, -3.7, 10) == 1 and duel:take("a", -9.7, -3.7, 11) == nil, "one body takes one launcher")
	check(duel:fire("c", 12) == nil, "a bystander fires nothing")
	check(duel:fire("a", 12) ~= nil and duel:fire("a", 13) == nil and duel:fire("a", 59) == nil and duel:fire("a", 60) ~= nil, "no faster than the launcher's beat")
	local slot, began = duel:take("b", -9.7, -3.7, 70)
	check(slot == 2 and began and #duel.rockets == 0, "the second takes the other launcher; practice rockets are gone")
	check(duel:take("c", -9.7, -3.7, 71) == nil and duel:slot("c") == nil, "no third fighter")
	check(duel:fire("a", 70 + LEAD - 1) == nil and duel:fire("b", 70 + LEAD - 1) == nil, "nobody fires in the count")
	check(not duel:drop("a") and duel:slot("a") == 1, "a fighter cannot give the launcher back")
	check(duel:fire("a", 70 + LEAD) ~= nil, "the count over, it fires")
	-- (A rocket from before the count, or from a body no longer in it, does nothing.)
	local stale = duel:launch("a", 0, 1, 0, 1, 0, 0, 70 + LEAD - 1)
	check(not duel:live(stale), "a rocket from before the count does not count")
	local bodies = { a = { x = 0, y = 1.7, z = 0, health = 100, alive = true }, b = { x = 1, y = 1.7, z = 0, health = 100, alive = true }, c = { x = 0.5, y = 1.7, z = 0, health = 100, alive = true } }
	check(duel:explode(stale, nil, bodies, nil, 300) == nil and bodies.b.health == 100, "and hurts nobody")
	local r = duel:launch("a", 0.5, 1, 0, 1, 0, 0, 70 + LEAD)
	-- (A wall between stops the blast for that body alone.)
	local hits = duel:explode(r, nil, bodies, function(who) return who ~= "b" end, 300)
	check(#hits == 1 and hits[1].who == "a" and bodies.b.health == 100 and bodies.c.health == 100, "cover holds, and a bystander is never hurt")
	check(hits[1].dmg == math.ceil(80 * (1 - 0.5 / 4) * 0.5), "its own splash is half")
	-- (A bystander met by the rocket is not a direct hit either: the room never says so, and the rule would not hurt it.)
	hits = duel:explode(r, "c", bodies, nil, 300)
	check(bodies.c.health == 100, "a bystander named as met is still not hurt")
	check(duel:leave("c") == false and duel:slot("a") == 1, "a bystander leaving changes nothing")
	check(duel:leave("b") and not duel:taken() and duel.result == nil, "a fighter leaving ends it with no winner")
end
do
	-- (The mat: a rocket going down over the cloth meets it; going up, beside it, or short of it, it does not.)
	local down = { x = 0, y = 0.2, z = 0, dx = 0, dy = -1, dz = 0 }
	check(near(Rox.mat(down, Rox.STEP), 0.2), "the mat is met from above")
	check(Rox.mat({ x = 0, y = 0.2, z = 0, dx = 0, dy = 1, dz = 0 }, Rox.STEP) == nil, "not going up")
	check(Rox.mat({ x = 3.7, y = 0.2, z = 0, dx = 0, dy = -1, dz = 0 }, Rox.STEP) == nil, "not beside it")
	check(Rox.mat({ x = 0, y = 2, z = 0, dx = 0, dy = -1, dz = 0 }, Rox.STEP) == nil, "not short of it")
	check(Rox.side(Rox.stone.bearing and -9.713440084, -3.661192999) == 1 and Rox.side(-8.440668895, -6.042380413) == 2, "the stone's two sides")
end

return checks
