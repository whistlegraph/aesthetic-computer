-- ⚽ Raxball held to rax's own answers (tests/raxball-cases.luau, made by raxball.mjs from rax's modules):
-- the water the ball floats on, the goal's mouth, a kick, a flight, a screen's flying on, who is in the court,
-- and whole serves played tick for tick beside rax's own createBowlSoccer.  → the number of checks
local Raxball = require("../src/shared/Raxball")
local Cases = require("./raxball-cases")
local checks = 0
local function check(value, message) assert(value, message); checks += 1 end
local function near(a, b, slack) return math.abs(a - b) <= (slack or 1e-6) end

for i, row in Cases.water do
	local got = Raxball.float(row[1], row[2], row[3])
	check(if row[4] == false then got == -math.huge else near(got, row[4]), `the water at row {i}: {got} for {row[4]}`)
end
for i, row in Cases.mouth do check(Raxball.mouth(row[1], row[2], row[3]) == row[4], `the mouth at row {i}`) end
for i, row in Cases.kicks do
	local b = { x = row[1], y = row[2], z = row[3], vx = row[4], vy = row[5], vz = row[6] }
	local kicked = Raxball.kick(b, { x = row[7], feet = row[8], z = row[9], vx = row[10], vz = row[11] })
	check(kicked == row[12], `kick {i} is {kicked}`)
	check(near(b.x, row[13]) and near(b.y, row[14]) and near(b.z, row[15]) and near(b.vx, row[16]) and near(b.vy, row[17]) and near(b.vz, row[18]), `the ball after kick {i}`)
end
for i, row in Cases.flights do
	local age, b, seen = row[1], { x = row[2], y = row[3], z = row[4], vx = row[5], vy = row[6], vz = row[7] }, row[8]
	for tick = 1, 360 do
		local afloat = Raxball.step(b, age + tick / 60)
		if tick % 10 == 0 then
			local at = (tick / 10 - 1) * 7
			check(near(b.x, seen[at + 1], 1e-5) and near(b.y, seen[at + 2], 1e-5) and near(b.z, seen[at + 3], 1e-5), `flight {i} at tick {tick}: {b.x}, {b.y}, {b.z} for {seen[at + 1]}, {seen[at + 2]}, {seen[at + 3]}`)
			check(near(b.vx, seen[at + 4], 1e-5) and near(b.vy, seen[at + 5], 1e-5) and near(b.vz, seen[at + 6], 1e-5) and afloat == (seen[at + 7] == 1), `flight {i}'s speed at tick {tick}`)
		end
	end
end
for i, row in Cases.ahead do
	local x, y, z = Raxball.ahead({ wash = row[1], x = row[2], y = row[3], z = row[4], vx = row[5], vy = row[6], vz = row[7] }, row[8])
	check(near(x, row[9]) and near(y, row[10]) and near(z, row[11]), `flown on, row {i}: {x}, {y}, {z}`)
end
for i, row in Cases.court do
	check(Raxball.inside(row[1], row[2], row[3]) == row[4], `in the court, row {i}`)
	check(Raxball.serves(row[1], row[2], row[3]) == row[5], `at the stone, row {i}`)
end

local PHASES = { [0] = "ready", "countdown", "pop", "play", "drop", "close", "scored" }
local CUES = { [0] = nil, "open", "pop", "kick", "net", "goal" }
for _, run in Cases.serves do
	local game, bodies = Raxball.new(), {}
	local function stand(frame)
		for n = 1, run.people do
			local at = (n - 1) * 5
			bodies[n] = { id = n, x = frame[1][at + 1], feet = frame[1][at + 2], z = frame[1][at + 3], vx = frame[1][at + 4], vz = frame[1][at + 5], alive = true }
		end
	end
	stand(run.frames[1])
	check(Raxball.serves(bodies[1].x, bodies[1].feet, bodies[1].z) and game:open(bodies), run.name .. ": the stone opens")
	check(not game:open(bodies), run.name .. ": and not twice")
	local tick = 0
	for _, frame in run.frames do
		-- (Between the frames kept, the bodies stand as they stood.)
		for _ = 1, run.every do
			tick += 1
			if run.every == 1 then stand(frame) end
			if run.leave and run.leave[1] == tick then game:leave(run.leave[2]) end
			game:step(bodies, run.age + tick / 60)
		end
		local b = game.ball
		local where = `{run.name}, tick {tick}`
		check(game.phase == PHASES[frame[2]], `{where}: {game.phase} for {PHASES[frame[2]]}`)
		check(run.every > 1 or game.cue == CUES[frame[3]], `{where}: the cue {game.cue} for {CUES[frame[3]]}`)
		check(near(b.x, frame[4], 1e-5) and near(b.y, frame[5], 1e-5) and near(b.z, frame[6], 1e-5), `{where}: the ball at {b.x}, {b.y}, {b.z} for {frame[4]}, {frame[5]}, {frame[6]}`)
		check(near(game.opening, frame[7]) and (game.lastTouch or 0) == frame[8], `{where}: the lid and the last touch`)
		-- (rax says the winner only while the last to touch it is the winner: bowl-soccer.mjs:156.)
		check((if game.lastTouch == game.winner then game.winner or 0 else 0) == frame[9], `{where}: the winner`)
	end
	local goals = 0
	for n = 1, run.people do
		check((game.goals[n] or 0) == run.scores[n], `{run.name}: body {n}'s goals`)
		goals += game.goals[n] or 0
	end
	check(goals == run.goals, run.name .. ": the goals")
end

-- The glass: up with the count, down once the ball is home (raxball-effects.mjs:37).
check(Raxball.glass(0) == 0 and Raxball.glass(1.7) == 1 and Raxball.glass(9) == 1 and near(Raxball.glass(0.85), 0.5), "the glass closes over 1.7 s")
check(Raxball.glass(9, 2.25, true) == 1 and Raxball.glass(9, 2.9, true) == 0 and Raxball.glass(9, 0.45, false) == 1 and Raxball.glass(9, 1.1, false) == 0, "and opens after the party, or at once with no goal")
-- A watcher inside the glass is put on the walk, at its own bearing (world.mjs:963).
local x, z, yaw = Raxball.outside(3, 0, 4, 0)
check(near(math.sqrt(x * x + z * z), 15.2) and near(x / z, 3 / 4) and near(yaw, math.atan2(-3, -4)), "a watcher goes to the walk")
check(Raxball.outside(15.2, 4.1, 0) == nil and Raxball.outside(0, 25, 0) == nil, "and one outside the glass stays")
-- The board's words (scheme-line.mjs:135).
local function name(id) return "@" .. id end
local progress, action = Raxball.words("play", { a = true }, nil, nil, "a", name)
check(progress == "Playing" and action == "Kick back into stone", "a player's words")
progress, action = Raxball.words("play", { a = true }, "a", nil, "b", name)
check(progress == "Watching" and action == "Last kick  @a", "a watcher's words")
progress, action = Raxball.words("countdown", { a = true }, nil, nil, "b", name)
check(progress == "Watching" and action == "Enter before next serve", "a watcher before a kick")
progress, action = Raxball.words("scored", { a = true }, "a", "a", "a", name)
check(progress == "1/1" and action == "You scored!", "a goal's words")
progress, action = Raxball.words("close", { a = true }, nil, nil, "a", name)
check(progress == "0/1" and action == "No goal", "no goal's words")
progress, action = Raxball.words("ready", {}, nil, nil, "a", name)
check(progress == "Ready" and action == "Serve again", "the words between serves")
local rows = Raxball.ranks({ { id = "a", goals = 1, seat = 2 }, { id = "b", goals = 3, seat = 3 }, { id = "c", goals = 1, seat = 1 } })
check(rows[1].id == "b" and rows[2].id == "c" and rows[3].id == "a" and rows[2].rank == 2 and rows[3].rank == 2, "the board's places")

return checks
