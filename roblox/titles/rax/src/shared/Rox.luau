-- 🚀 Rocket Fight's rules, as rax has them, over the numbers rox.mjs takes from rax (shared/RoxBaked.luau).
-- Pure numbers, in rax's metres, ticks of a sixtieth and rax's axes (its z is Roblox's -z), with no Roblox
-- objects, so the room, every screen and the tests read one thing (tests/rox.luau holds these to rax's own
-- answers, which rox.mjs gets by running rax's own Match).
--
-- The game (rax/raxette.mjs:127 Duel, kind 'rocket'; match.mjs:1357 pressStone, :1925 fireGun, :4411 stepRocket,
-- :4309 explode, :4271 damage): the stone in the southwest bank lends a Rox, a launcher of five rockets that
-- fills itself again.
--
--   one alone     has it at once and may fire at once: practice, with no count and no rival (raxette.mjs:146, :62
--                 'solo'). Its own burst throws it and takes half of what it would of another, so it can jump off
--                 one; a burst that ends it ends the practice with no winner (raxette.mjs:191). X gives the launcher
--                 back (raxette.mjs:199). Left unfired for a minute, it is taken back (raxette.mjs:252).
--   a second      body at the stone takes the other launcher, and that is a fight (raxette.mjs:176): both are made
--                 whole, stood 15 m apart across the court and facing, every practice rocket in the air is gone,
--                 both launchers are full, and neither fires for a count of three seconds (match.mjs:1533
--                 rocketStart). No third body can join, and neither fighter can give the launcher back.
--   a rocket      leaves one to a pull, 0.8 s apart, and 1.6 s after the fifth (raxette.mjs:19 rocketCooldown). It
--                 flies straight at 28 m/s, with nothing pulling it down, and bursts on what it meets or after
--                 3 s. Off the court's mat it comes back up, once or more, and is then its own shooter's to meet.
--   a burst       ends the fighter it met, whatever its health (match.mjs:4348). Within 4 m of anybody else in the
--                 fight it takes 80 at its middle, falling off evenly to nothing, and throws by the same measure,
--                 20 m/s at its middle; a wall between stops both. The rival is asked first, and a rival ended
--                 ends the burst: its shooter is not also thrown or hurt (match.mjs:4318).
--   the end       one fall. A fighter ended by anything has lost and the other has won (raxette.mjs:188, :250);
--                 the result stands 2.4 s. A fighter gone from the room, or a fight nobody fires in for a minute,
--                 ends with no winner. There are no rounds and no score: a fight's kill is not counted to the
--                 match's score (match.mjs:4286), only to the board's tally of kills (match.mjs:4291).
--   the others    are no part of it: a fighter's rockets pass through them and a burst neither hurts nor throws
--                 them (match.mjs:4323, :4418), and nothing of theirs meets a fighter (match.mjs:2124, :2181).
--                 While a launcher is out no other stone starts anything (match.mjs:1329 bowlScheme).
--
--   Rox.side(x, z)               which launcher a body at a place takes, 1 or 2              (raxette.mjs:160)
--   Rox.stand(slot)              where a fighter stands at the count → x, z, and the x it faces (match.mjs:1541)
--   Rox.hurt(at, body, own, direct, clear)   what a burst does to one body → a hit, or nil   (match.mjs:4324-4348)
--   Rox.mat(r, travel)           how far along its step a rocket meets the mat, or nil        (trampoline.mjs:160)
--   Rox.cells(gun, tick)         the cells lit on a launcher's glass                          (rox-model.mjs:90)
--   Rox.words(view)              what the board says, or nil for a body it is not shown to    (scheme-line.mjs:109)
--   Rox.new()                    a fight: take, fire, launch, live, explode, drop, leave, death, step
--
-- A body is { x, y, z, health, alive, air }: `y` is its eye, as rax's p.y is.
local Baked = if script then require(script.Parent.RoxBaked) else require("./RoxBaked")
local Bank = if script then require(script.Parent.Bank) else require("./Bank")
local Rox = {}
for name, value in Baked do Rox[name] = value end

local HZ, G, B, D = Baked.hz, Baked.gun, Baked.blast, Baked.duel
Rox.NAME = "Rox" -- (armory.mjs:247 houseRox)
Rox.LEAD, Rox.PARTY, Rox.IDLE = math.round(D.lead * HZ), math.round(D.party * HZ), math.round(D.idle * HZ)
Rox.FUSE = Baked.rocket.fuse * HZ
Rox.STEP = Baked.rocket.speed / HZ -- metres a rocket flies in a tick
local STONE = Bank.stone("rocket")

-- The nearer launcher: a body on the stone's one side takes the first, on its other the second (raxette.mjs:160).
function Rox.side(x, z)
	local bearing = Baked.stone.bearing
	return if (x - STONE.x) * math.cos(bearing) - (z - STONE.z) * math.sin(bearing) >= 0 then 1 else 2
end

-- Where a fighter stands at the count (match.mjs:1541): the first at -7.5, the second at 7.5, each facing the other.
function Rox.stand(slot)
	local x = if slot == 2 then D.stand else -D.stand
	return x, 0, -x
end

-- How long a launcher waits after a rocket, in ticks: twice as long when that was its last, and it is full again
-- (raxette.mjs:19 rocketCooldown; match.mjs:1959).
local function wait(gun) return math.round(HZ * G.every * (if gun.ammo == G.clip then 2 else 1)) end

-- What a burst at `at` does to one body (match.mjs:4324-4348). own: it is the shooter's own body. direct: the
-- rocket met this body. clear(far, dx, dy, dz): whether nothing stands between the burst and the body's middle.
-- → { dmg, far, x, y, z (the throw, m/s), apart (the body comes apart), direct, air }, or nil for a body it does not reach
function Rox.hurt(at, body, own, direct, clear)
	local dx, dy, dz = body.x - at.x, body.y - B.chest - at.y, body.z - at.z
	local far = math.sqrt(dx * dx + dy * dy + dz * dz)
	if far >= B.reach and not direct then return nil end
	if far > 0.001 then dx, dy, dz = dx / far, dy / far, dz / far else dx, dy, dz = 0, 1, 0 end
	if not direct and clear and not clear(far, dx, dy, dz) then return nil end
	local force = math.max(0, 1 - far / B.reach)
	-- (Only splash is less for its own shooter: a rocket come back and met is as deadly as any. match.mjs:4347)
	local dmg = if direct then B.direct else math.ceil(B.splash * force * (if own then B.self else 1))
	return { dmg = dmg, far = far, x = dx * force * B.knock, y = math.max(B.lift, dy) * force * B.knock, z = dz * force * B.knock,
		apart = far < B.apart or direct == true, direct = direct == true, air = body.air == true }
end

-- A rocket going down, `travel` metres of step ahead of it: how far along that it meets the mat's cloth, or nil
-- (trampoline.mjs:160 rocketContact, for a bed that lies flush with the court: the cloth is never under its rim).
function Rox.mat(r, travel)
	local mat = Baked.mat
	if r.dy >= 0 or r.y < mat.y then return nil end
	local t = (r.y - mat.y) / -r.dy
	if t > travel then return nil end
	local x, z = r.x + r.dx * t - mat.x, r.z + r.dz * t - mat.z
	return if math.sqrt(x * x + z * z) < mat.half then t else nil
end

-- The cells lit on a launcher's glass (rox-model.mjs:90 roxState): its rockets, and while it fills itself after
-- the last, as many as it has filled.
function Rox.cells(gun, tick)
	if not gun.shotAt then return gun.ammo end
	local charge = math.min(1, math.max(0, tick - gun.shotAt) / HZ / (G.every * (if gun.ammo == G.clip then 2 else 1)))
	return if charge < 1 and gun.ammo == G.clip then math.floor(charge * G.clip) else gun.ammo
end

-- What the board says (scheme-line.mjs:109 duelObjective). view: { holders = { a, b } (false for none), since (ticks
-- since the count began, nil before one), winner, loser, health = { a's, b's }, me, near (at the stone), use (the
-- control's name), named(id) }. → nil, or { title, progress, count, action, result, won }
function Rox.words(view)
	local me, a, b = view.me, view.holders[1], view.holders[2]
	local mine = me ~= nil and (a == me or b == me)
	if not mine and view.winner ~= me and view.loser ~= me and not view.near then return nil end
	local function name(id) return if id == me then "You" else view.named(id) end
	local title = "ROCKET FIGHT"
	if view.winner then return { title = title, progress = "", count = 0, action = name(view.winner) .. " won!", result = true, won = view.winner == me } end
	if not view.since then
		return { title = title, progress = "Solo", count = 0, action = if mine then view.use .. " to fire" else name(a or b) .. " is practicing" }
	end
	local count = math.max(0, math.ceil((Rox.LEAD - view.since) / HZ))
	local elapsed = view.since - Rox.LEAD
	local tips = { view.use .. " to fire", "Direct hit wins", "Splash hurts you too" }
	local action = if not mine or count > 0 or elapsed < 0 then name(a) .. " vs " .. name(b) else tips[elapsed // (3 * HZ) % #tips + 1]
	return { title = title, progress = `{view.health[1]} v {view.health[2]}`, count = count, action = action }
end

-- A fight (raxette.mjs:127 Duel). Who is in it is any value that says who: the room uses the Player.
--   holders   who has the first launcher and the second (false for none)
--   guns      each launcher: { ammo, ready (the tick it may next fire), shotAt, issuedAt }
--   startedAt the tick the second launcher was taken (nil while one practises) · lastAction, the last take or rocket
--   result    { winner, loser, endedAt } for 2.4 s after a fall · rockets, what is in the air
local Duel = {}
Duel.__index = Duel
function Rox.new()
	return setmetatable({ holders = { false, false }, guns = {}, rockets = {}, count_ = 0 }, Duel)
end

function Duel:slot(id)
	if id == nil or id == false then return nil end
	return if self.holders[1] == id then 1 elseif self.holders[2] == id then 2 else nil
end
-- (One alone is in it as two are: the same court apart. raxette.mjs:146)
function Duel:fighting(id) return self:slot(id) ~= nil end
function Duel:taken() return self.holders[1] ~= false or self.holders[2] ~= false end
function Duel:rival(id)
	local i = self:slot(id)
	local other = i and self.holders[3 - i]
	return if other then other else nil
end
-- The count before a fight: 3, 2, 1, then 0; nil while one practises (raxette.mjs:53 duelCount).
function Duel:count(tick)
	if not self.startedAt then return nil end
	return math.max(0, math.ceil((self.startedAt + Rox.LEAD - tick) / HZ))
end
-- → "won", "solo", "countdown", "fight", or nil with no launcher out (raxette.mjs:62 duelState)
function Duel:phase(tick)
	if self.result then return "won" end
	if not self:taken() then return nil end
	local count = self:count(tick)
	return if count == nil then "solo" elseif count > 0 then "countdown" else "fight"
end

function Duel:reset(result)
	self.holders, self.guns, self.rockets = { false, false }, {}, {}
	self.startedAt, self.lastAction, self.result = nil, nil, result
end

-- A body at the stone with empty hands presses it (raxette.mjs:152 take; the room has asked where it stands and
-- what it holds). → the launcher it has (1 or 2) and whether that began a fight, or nil
function Duel:take(id, x, z, tick)
	if self.startedAt or self:slot(id) then return nil end
	local near = Rox.side(x, z)
	local i = if self.holders[near] == false then near else 3 - near
	self.result = nil
	self.holders[i] = id
	self.lastAction = tick
	self.guns[i] = { ammo = G.clip, ready = 0, issuedAt = tick }
	if self.holders[3 - i] == false then return i, false end
	-- (match.mjs:1533 rocketStart: a practice shot never reaches a new rival, and both begin full, with a fresh trigger.)
	self.startedAt, self.rockets = tick, {}
	for _, gun in self.guns do gun.ammo, gun.ready, gun.shotAt = G.clip, tick + Rox.LEAD, nil end
	return i, true
end

-- Its trigger (raxette.mjs:196 use; match.mjs:1951-1959): not in the count, not before the launcher is ready.
-- → its launcher, a rocket the fewer, or nil for none
function Duel:fire(id, tick)
	local i = self:slot(id)
	local gun = i and self.guns[i]
	if not gun then return nil end
	local count = self:count(tick)
	if (count and count > 0) or tick < gun.ready or gun.ammo <= 0 then return nil end
	gun.ammo -= 1
	if gun.ammo == 0 then gun.ammo = G.clip end -- (the last fills it again at once, and the wait is twice as long)
	gun.shotAt = tick
	gun.ready = tick + wait(gun)
	self.lastAction = tick
	return gun
end

-- The rocket that leaves (match.mjs:1952): from a place, along a way. → it, and any pushed out of the air by it
-- (no more than twelve fly: match.mjs:1954)
function Duel:launch(id, x, y, z, dx, dy, dz, tick)
	self.count_ += 1
	local r = { id = self.count_, owner = id, x = x, y = y, z = z, dx = dx, dy = dy, dz = dz, born = tick, bounces = 0 }
	table.insert(self.rockets, r)
	local out = {}
	while #self.rockets > Baked.rocket.most do table.insert(out, table.remove(self.rockets, 1)) end
	return r, out
end

-- Whether a rocket still counts (match.mjs:1548 liveLauncher): its shooter is in the fight with its launcher, and
-- it left after the launcher was lent, or after the count.
function Duel:live(r)
	local i = self:slot(r.owner)
	local gun = i and self.guns[i]
	if not gun then return false end
	return r.born >= (if self.startedAt then self.startedAt + Rox.LEAD else gun.issuedAt)
end
-- Whether it has flown its three seconds (match.mjs:4456).
function Duel:spent(r, tick) return tick - r.born > Rox.FUSE end

-- A rocket bursts (match.mjs:4309 explode). direct: who it met, if anybody. bodies: { [who] = body }, and each
-- one hurt has its health taken here. clear(who, far, dx, dy, dz): nothing stands between. → the hits, each
-- { who, dmg, took, ko, far, x, y, z, apart, direct, air }, the rival's first; nil for a rocket that no longer counts
function Duel:explode(r, direct, bodies, clear, tick)
	if not self:live(r) then return nil end
	local hits, owner = {}, r.owner
	-- (The rival first, whichever its seat: one ended ends the burst before its throw can end the winner too.)
	for _, who in { self:rival(owner) or false, owner } do
		local body = who and bodies[who]
		if body and body.alive and self:fighting(who) then
			local hit = Rox.hurt(r, body, who == owner, who == direct, clear and function(far, dx, dy, dz) return clear(who, far, dx, dy, dz) end)
			if hit then
				local before = body.health
				body.health = math.max(0, before - hit.dmg)
				hit.who, hit.took = who, before - body.health
				if body.health == 0 then
					body.alive, hit.ko = false, true
					self:death(who, tick)
				end
				table.insert(hits, hit)
			end
		end
	end
	return hits
end

-- X, with the launcher in hand: one alone gives it back, and a fighter cannot (raxette.mjs:199). → whether it was given back
function Duel:drop(id)
	if not self:slot(id) or self.startedAt then return false end
	self:reset()
	return true
end
-- Gone from the room (raxette.mjs:184): the fight is over with no winner, and so is a result it was part of.
function Duel:leave(id)
	if self:slot(id) or (self.result and (self.result.winner == id or self.result.loser == id)) then
		self:reset()
		return true
	end
	return false
end
-- A holder has been ended, by a rocket or by anything (raxette.mjs:188). → the winner, or nil for one who practised
function Duel:death(id, tick)
	if not self:slot(id) then return nil end
	local winner = self:rival(id)
	if winner == nil then
		self:reset()
		return nil
	end
	self:reset({ winner = winner, loser = id, endedAt = tick })
	return winner
end
-- One tick (raxette.mjs:246 step). alive(who): whether that holder still lives. → "won" with the winner, "over" when
-- the launchers are taken back with nobody the winner, or nil
function Duel:step(tick, alive)
	if self.result and tick - self.result.endedAt >= Rox.PARTY then self.result = nil end
	for i = 1, 2 do
		local who = self.holders[i]
		if who and not alive(who) then
			local winner = self:death(who, tick)
			return if winner ~= nil then "won" else "over", winner
		end
	end
	if self.lastAction and tick - self.lastAction >= Rox.IDLE then
		self:reset()
		return "over"
	end
	return nil
end

return Rox
