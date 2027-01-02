-- ⚽ Raxball's rules, as rax has them, over the numbers raxball.mjs takes from rax (shared/RaxballBaked.luau).
-- Pure numbers, in rax's metres and on rax's axes (its z is Roblox's -z), with no Roblox objects, so the room,
-- every screen and the tests read one thing (tests/raxball.luau holds these to rax's own answers).
--
-- The game (rax/bowl-soccer.mjs createBowlSoccer): one stone in the west bank is both hatch and goal. Pressed, it
-- counts three seconds while its lid draws back and the glass closes the bowl; the ball comes out and is thrown
-- onto the court; bodies kick it by running into it; and whoever last touched it when it goes back into the stone
-- has a goal. One goal is a serve. There are no sides: everybody in the court at the press plays for themselves,
-- and a lone body can serve. Left unkicked for a minute, or with nobody playing for three seconds, the serve is
-- called off. Goals are kept from serve to serve.
--
--   Raxball.float(age, x, z)        how high the ball floats at a place, `age` seconds into a wave   (ball.mjs:68 floatAt)
--   Raxball.step(ball, age)         one tick of the ball in the bowl → whether it is afloat            (ball.mjs:126 bowlStep)
--   Raxball.kick(ball, body)        a body meets the ball → whether it kicked it                       (ball.mjs:166 kickBall)
--   Raxball.ahead(word, seconds)    the room's word flown on by a screen → x, y, z                     (ball.mjs:150 bowlAt)
--   Raxball.mouth(u, v, margin)     whether a place on the stone's face is in the goal                 (bowl-soccer.mjs:29 insideSocket)
--   Raxball.inside(x, feet, z)      whether a standing body is in the court                            (world.mjs:894 insideRaxball)
--   Raxball.serves(x, feet, z)      whether that body may press the stone                              (bowl-soccer.mjs:36 atServe)
--   Raxball.glass(elapsed, ended, scored)   how far the glass has closed, 0 … 1                        (raxball-effects.mjs:37 dome)
--   Raxball.outside(x, feet, z)     where a watcher inside the glass is put on the walk → x, z, yaw, or nil (world.mjs:951 seatRaxball)
--   Raxball.new()                   a game: open, step, leave, and what it says (see below)
--
-- A body is { id, x, feet, z, vx, vz, alive }: `feet` is the height of its soles, as rax's p.y less its eye.
local Baked = if script then require(script.Parent.RaxballBaked) else require("./RaxballBaked")
local Places = if script then require(script.Parent.Places) else require("./Places")
local Stones = if script then require(script.Parent.Stones) else require("./Stones")
local Raxball = {}
for name, value in Baked do Raxball[name] = value end

local B, K, S, H, T, DOME = Baked.ball, Baked.kick, Baked.stone, Baked.hatch, Baked.times, Baked.dome
local R, HALF, DT = B.r, Baked.half, 1 / Baked.hz
local WALK, TIDE, MAT = Places.walk, Places.tide, Places.mat
local function smooth(x)
	x = math.clamp(x, 0, 1)
	return x * x * (3 - 2 * x)
end
local function ease(t) return t * t * (3 - 2 * t) end
local function hypot(a, b, c) return math.sqrt(a * a + b * b + (c or 0) ^ 2) end
local function ticks(seconds) return math.floor(seconds / DT + 0.5) end
Raxball.LEAD, Raxball.IDLE, Raxball.PARTY = ticks(T.lead), ticks(T.idle), ticks(T.party)

-- The marble under a place (skate-bowl.mjs:47 bowlHeight): nothing past the roof's edge.
local function marble(x, z)
	local r = hypot(x, z)
	return if r > HALF + 1e-9 then 0 else Stones.height(r)
end
Raxball.marble = marble

-- 🌊 The pool (bowl-ship.mjs:96 bowlLevel, :97 washRadius, :98 drainStrength, :103 matOpening, :118 head,
-- :120 drainShare, :123 drainSurface, :208 bowlSurface with the wave's seconds alone, :270 boardWaterline).
local function level(age) return 2.55 * smooth((age - TIDE.flood) / (TIDE.full - TIDE.flood)) * smooth((TIDE.ends - age) / (TIDE.ends - TIDE.drain)) end
local function arrival(along) return 4.55 + (WALK.outer - along) / 6.1 end
local function opening(age) return if age < TIDE.drain then smooth((arrival(0) - age) / 0.65) else smooth((age - TIDE.drain) / 1.25) end
local function surface(age, x, z)
	local deep = level(age)
	if deep == 0 then return -math.huge end
	local r = hypot(x, z)
	if r >= WALK.inner or r >= WALK.outer * math.clamp((TIDE.ends - age) / 8, 0, 1) ^ 0.78 then return -math.huge end
	local y = deep
	if age > TIDE.drain then
		local flow = smooth((age - TIDE.drain) / 5) * smooth((TIDE.ends - age) / 2)
		local pool = deep - math.min(0.32, deep * 0.16) * flow * flow / (1 + r * r / (MAT.half * MAT.half))
		y = pool * (1 - opening(age) * (1 - smooth((r - (MAT.half + MAT.ring / 2)) / 2.15)))
	end
	return if y > marble(x, z) then y else -math.huge
end
function Raxball.float(age, x, z) return surface(age, x, z) - 0.08 + R * B.float end

-- What is left of a speed off a face (world.mjs:1804 reflect): `bounce` of the part into it, `slide` of the rest.
local function reflect(b, nx, ny, nz, bounce, slide)
	local d = b.vx * nx + b.vy * ny + b.vz * nz
	b.vx, b.vy, b.vz = (b.vx - d * nx) * slide - d * nx * bounce, (b.vy - d * ny) * slide - d * ny * bounce, (b.vz - d * nz) * slide - d * nz * bounce
end
-- The marble's lean under a place (skate-bowl.mjs:60 footing). → dx, dz
local function footing(x, z)
	local r = hypot(x, z)
	if r <= 0.1 or r > HALF then return 0, 0 end
	local slope = (marble(math.min(HALF, r + 0.08), 0) - marble(math.min(HALF, r - 0.08), 0)) / 0.16
	return slope * x / r, slope * z / r
end

-- The ball against the bowl (ball.mjs:71 rollInBowl): the coping turns it back, the glass over the lip turns it
-- back, and it lies on the marble or on the water, whichever is higher. → whether it is afloat
local SLIDE = 1 - B.roll * DT
local function roll(b, age)
	local radius, limit = hypot(b.x, b.z), HALF - R
	if radius > limit then
		local x, z = b.x / radius, b.z / radius
		b.x, b.z = x * limit, z * limit
		local outward = b.vx * x + b.vz * z
		if outward > 0 then
			b.vx -= (1 + B.bounce) * outward * x
			b.vz -= (1 + B.bounce) * outward * z
		end
	end
	if b.y > DOME.lip then
		local dy = b.y - DOME.y
		local far, most = hypot(b.x, dy, b.z), DOME.radius - R
		if far > most then
			local nx, ny, nz = -b.x / far, -dy / far, -b.z / far
			b.x, b.y, b.z = -nx * most, DOME.y - ny * most, -nz * most
			local approach = -(b.vx * nx + b.vy * ny + b.vz * nz)
			if approach > 0 then reflect(b, nx, ny, nz, if approach > B.hard then B.bounce else 0, SLIDE) end
		end
	end
	local floor, water = marble(b.x, b.z) + R, Raxball.float(age, b.x, b.z)
	if b.y > math.max(water, floor) then return false end
	b.y = math.max(water, floor)
	if water > floor then
		b.vy = math.max(0, b.vy)
		b.vx *= B.drag
		b.vz *= B.drag
	else
		local dx, dz = footing(b.x, b.z)
		local len = hypot(dx, 1, dz)
		local approach = (b.vx * dx + b.vz * dz - b.vy) / len
		if approach > 0 then reflect(b, -dx / len, 1 / len, -dz / len, if approach > B.hard then B.bounce else 0, SLIDE) end
	end
	if b.y == R and hypot(b.vx, b.vz) < B.rest then b.vx, b.vz = 0, 0 end
	return water > floor
end
function Raxball.step(b, age)
	b.vy -= B.g * DT
	b.x += b.vx * DT
	b.y += b.vy * DT
	b.z += b.vz * DT
	return roll(b, age)
end

-- A body meets the ball as a wall that moves (ball.mjs:166 kickBall): the ball leaves with the body's closing
-- speed and half as much again, and a little of it goes up. → true when it was kicked
function Raxball.kick(b, p)
	local feet = p.feet
	if b.y - R > feet + K.shin or b.y + R < feet then return false end
	local nx, nz = b.x - p.x, b.z - p.z
	local d = hypot(nx, nz)
	if d >= K.reach then return false end
	local pvx, pvz = p.vx or 0, p.vz or 0
	if d < 1e-4 then
		local pace = hypot(pvx, pvz)
		nx, nz = if pace > 0 then pvx / pace else 1, if pace > 0 then pvz / pace else 0
	else
		nx, nz = nx / d, nz / d
	end
	local closing = (pvx - b.vx) * nx + (pvz - b.vz) * nz
	b.x, b.z = p.x + nx * K.reach, p.z + nz * K.reach
	if closing <= 0 then return false end
	b.vx += nx * closing * K.push
	b.vz += nz * closing * K.push
	b.vy = math.max(b.vy, math.min(K.most, closing * K.loft))
	return true
end

-- The room's last word of the ball, flown on by a screen for `seconds`, a quarter second at the most
-- (ball.mjs:131 bowlHorizon, :150 bowlAt). `word` is { x, y, z, vx, vy, vz, wash }. → x, y, z
function Raxball.ahead(word, seconds)
	local b = { x = word.x, y = word.y, z = word.z, vx = word.vx, vy = word.vy, vz = word.vz }
	local steps, wash = math.min(Baked.ahead, math.max(0, seconds)) / DT, word.wash or 0
	-- (A ball asleep on the court is left asleep, unless the tide can reach it in this time.)
	if b.y == R and b.vx == 0 and b.vy == 0 and b.vz == 0 and Raxball.float(wash, b.x, b.z) <= R and Raxball.float(wash + math.ceil(steps) * DT, b.x, b.z) <= R then return b.x, b.y, b.z end
	for i = 1, math.floor(steps) do Raxball.step(b, wash + i * DT) end
	local part = steps % 1
	if part > 0 then
		local x, y, z = b.x, b.y, b.z
		Raxball.step(b, wash + math.ceil(steps) * DT)
		return x + (b.x - x) * part, y + (b.y - y) * part, z + (b.z - z) * part
	end
	return b.x, b.y, b.z
end

-- Whether a place on the stone's face, `u` downhill and `v` along the bank, is in its outline by `margin`
-- (bowl-soccer.mjs:29 insideSocket).
local corners = S.corners
function Raxball.mouth(u, v, margin)
	local count = #corners // 2
	for i = 0, count - 1 do
		local a, b = corners[2 * i + 1], corners[2 * i + 2]
		local j = (i + 1) % count
		local m, n = corners[2 * j + 1], corners[2 * j + 2]
		if (u - a) * (n - b) - (v - b) * (m - a) < (margin or 0) * hypot(m - a, n - b) then return false end
	end
	return true
end
-- A place on the stone's face, out from it, along it (bowl-soccer.mjs:28 wallPoint). → x, y, z
function Raxball.wall(u, d, v) return S.x + S.c * u + S.s * d, S.y - S.s * u + S.c * d, S.z + v end

-- Whether a standing body is in the court, under the glass (world.mjs:894 insideRaxball): on the marble or
-- over it, within the lip, and its middle under the sphere.
function Raxball.inside(x, feet, z)
	local r, middle = hypot(x, z), feet + Baked.eye * 0.5
	local ground = if r < MAT.half then -Baked.mat.pit else marble(x, z)
	return feet >= ground - Baked.serve.slack and r < DOME.rim and (middle < DOME.lip or hypot(r, middle - DOME.y) < DOME.radius)
end
-- Whether that body may press the stone (bowl-soccer.mjs:36 atServe). Nobody need look at it.
function Raxball.serves(x, feet, z)
	return Raxball.inside(x, feet, z) and hypot(x - S.x, z - S.z) < Baked.serve.reach and math.abs(feet - marble(x, z)) < Baked.serve.near
end
-- Where a body that is not playing and is inside the glass is put: on the walk at its own bearing, facing the
-- court (world.mjs:963 seatRaxball). `seat` turns a body at the very middle. → x, z, yaw (rax's radians), or nil
function Raxball.outside(x, feet, z, seat)
	local r = hypot(x, z)
	if r >= DOME.rim or feet + Baked.eye < 0 or hypot(r, math.max(0, feet - DOME.y)) >= DOME.radius then return nil end
	local yaw = if r > 0 then math.atan2(-x, -z) else (seat or 0) * math.pi / 4
	local walk = (WALK.inner + WALK.outer) / 2
	return -math.sin(yaw) * walk, -math.cos(yaw) * walk, yaw
end

-- 🔮 How far the glass has closed (raxball-effects.mjs:37): up with the count over 1.7 s, and down once the
-- ball is home, 2.25 s after a goal and 0.45 s after a serve nobody won. `ended`: seconds since, or nil.
function Raxball.glass(elapsed, ended, scored)
	local up = smooth(elapsed / 1.7)
	return if ended then up * (1 - smooth((ended - (if scored then 2.25 else 0.45)) / 0.65)) else up
end

-- A game (bowl-soccer.mjs:50 createBowlSoccer). What it says:
--   phase      "ready", "countdown", "pop", "play", "drop", "close", "scored"
--   cue        what happened in the last step: "open", "pop", "kick", "net", "goal", or nil
--   ball       { x, y, z, vx, vy, vz } · afloat · opening, the lid, 0 … 1
--   players    [id] = true for everybody in the court at the press · goals [id], kept from serve to serve
--   lastTouch  the id of whoever kicked it last · winner, the id the goal is given to, or nil
--   tick, startedAt, endedAt   the game's own ticks
local Game = {}
Game.__index = Game
local PARK = { x = S.x + S.s * H.depth, y = S.y + S.c * H.depth, z = S.z }
function Raxball.new()
	local self = setmetatable({ goals = {}, players = {}, tick = 0, ball = { x = PARK.x, y = PARK.y, z = PARK.z, vx = 0, vy = 0, vz = 0 } }, Game)
	self:reset()
	return self
end
function Game:change(phase) self.phase, self.age = phase, 0 end
-- (A serve called off has no scorer. Goals are kept for the next.)
function Game:reset()
	self:change("ready")
	self.players, self.empty = {}, 0
	self.opening, self.startedAt, self.endedAt, self.idle = 0, 0, nil, 0
	self.entry, self.cue, self.cleared, self.afloat = nil, nil, false, false
	self.winner, self.lastTouch = nil, nil
	local b = self.ball
	b.x, b.y, b.z, b.vx, b.vy, b.vz = PARK.x, PARK.y, PARK.z, 0, 0, 0
end
-- The stone is pressed (the caller has seen that the presser may: Raxball.serves). Everybody in the court plays.
function Game:open(bodies)
	if self.phase ~= "ready" then return false end
	self.startedAt, self.idle = self.tick, 0
	self:change("countdown")
	self.players, self.empty = {}, 0
	for _, p in bodies do
		if p.alive ~= false and Raxball.inside(p.x, p.feet, p.z) then self.players[p.id] = true end
	end
	return true
end
-- A body has gone from the room: it plays no more, and a ball it kicked last is nobody's.
function Game:leave(id)
	if not self.players[id] then return end
	self.players[id] = nil
	if self.phase == "play" and self.lastTouch == id then self.lastTouch = nil end
end
-- One tick. `bodies`: everybody here, alive or not; `age`: seconds into the wave. → whether anything moved
function Game:step(bodies, age)
	self.tick += 1
	self.cue = nil
	if self.phase == "ready" then return false end
	self.age += 1
	local b, phase = self.ball, self.phase
	if phase == "countdown" then
		if self.age == 1 then self.cue = "open" end
		self.opening = ease(math.min(1, self.age / ticks(T.lid)))
		if self.age >= Raxball.LEAD then
			self:change("pop")
			self.cue = "pop"
		end
	elseif phase == "pop" then
		local d = H.depth + H.out * self.age * DT
		b.x, b.y = S.x + S.s * d, S.y + S.c * d
		if d >= R then
			b.vy, b.vx, b.vz = H.throwUp, H.throwOut, 0
			self:change("play")
		end
	elseif phase == "play" then
		-- (ball.mjs:207 step: each playing body once, then the ball's own tick unless it is asleep and dry.)
		local kicked, kicker = false, nil
		for _, p in bodies do
			if p.alive ~= false and self.players[p.id] and Raxball.kick(b, p) then kicked, kicker = true, p.id end
		end
		self.afloat = false
		local moving = kicked
		if not (b.y <= R + 0.001 and b.vx == 0 and b.vy == 0 and b.vz == 0 and Raxball.float(age, b.x, b.z) <= R) then
			self.afloat = Raxball.step(b, age)
			moving = true
		end
		if #bodies > 0 and next(self.players) == nil then self.empty += 1 end
		self.idle = if kicked then 0 else self.idle + 1
		if kicked then
			self.lastTouch = kicker
			self.cue = "kick"
		end
		-- The launch must leave the stone before a return can score. A floating ball can dip to the mouth under the water.
		local dip = if self.afloat then math.max(0, b.y - S.y) else 0
		local dy = b.y - S.y - dip
		local distance, downhill = (b.x - S.x) * S.s + dy * S.c, (b.x - S.x) * S.c - dy * S.s
		if distance > H.clear then self.cleared = true end
		if self.cleared and distance <= R + H.mouth and distance >= -R and Raxball.mouth(downhill, b.z - S.z, R) then
			self.entry = { x = b.x, y = b.y, z = b.z, dip = dip }
			self.endedAt = self.tick
			b.vx, b.vy, b.vz = 0, 0, 0
			self.winner = self.lastTouch
			if self.winner ~= nil then self.goals[self.winner] = (self.goals[self.winner] or 0) + 1 end
			self:change("drop")
			self.cue = "net"
		elseif self.idle >= Raxball.IDLE or self.empty >= Raxball.LEAD then
			self:reset()
			return true
		end
		return moving or self.phase == "drop"
	elseif phase == "drop" then
		local t, e = self.age / ticks(T.drop), self.entry
		-- (Sink in front of the stone before sliding through it.)
		local slide = ease(if e.dip ~= 0 then math.max(0, 2 * t - 1) else t)
		local height = e.y - e.dip * ease(math.min(1, 2 * t))
		b.x = e.x + (PARK.x - e.x) * slide
		b.z = e.z + (PARK.z - e.z) * slide
		b.y = height + (PARK.y - height) * slide
		if t == 1 then self:change("close") end
	elseif phase == "close" then
		self.opening = 1 - ease(self.age / ticks(T.close))
		if self.opening == 0 then
			self:change("scored")
			self.cue = "goal"
		end
	elseif phase == "scored" and self.age >= (if self.winner == nil then ticks(T.nobody) else Raxball.PARTY) then
		self:reset()
	end
	return true
end

-- 🧾 The board's words, as rax's HUD has them (scheme-line.mjs:135 ballObjective). `me`: this screen's id;
-- `name(id)`: what a body is called. → the progress, and the line under it
function Raxball.words(phase, players, lastTouch, winner, me, name)
	local ready, done = phase == "ready", phase == "drop" or phase == "close" or phase == "scored"
	local function who(id) return if id == me then "You" else name(id) end
	local role = if ready then nil elseif players[me] then "Playing" else "Watching"
	local action = if ready then "Serve again"
		elseif done then (if winner == nil then "No goal" else who(winner) .. " scored!")
		elseif lastTouch ~= nil then "Last kick  " .. who(lastTouch)
		elseif role == "Watching" then "Enter before next serve"
		else "Kick back into stone"
	local progress = if ready then "Ready" elseif not done then role elseif winner == nil then "0/1" else "1/1"
	return progress, action
end
-- The board's rows (the same): goals, most first; a tie shares its place. `rows`: { { id, goals, seat } … }
function Raxball.ranks(rows)
	table.sort(rows, function(a, b)
		if a.goals ~= b.goals then return a.goals > b.goals end
		return a.seat < b.seat
	end)
	for i, row in rows do
		local prior = rows[i - 1]
		row.rank = if prior and prior.goals == row.goals then prior.rank else i
	end
	return rows
end

return Raxball
