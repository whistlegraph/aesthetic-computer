-- Notes in time (src/shared/Notes.luau), with no Roblox objects: `luau tests/notes.luau`.
local Notes = require("../src/shared/Notes")
local checks = 0
local function check(value, message) assert(value, message); checks += 1 end
local function near(a, b, by) return math.abs(a - b) <= (by or 1e-9) end
local FRAME = 1 / 60

-- One listener's screen: notes come at their times, frames pass, and what sounds is written down with its time.
-- `sent`: { when struck, trip }, a trip being the seconds a note took to come. The striker's reading of the
-- room's clock is `skew` ahead of the listener's. → the time each note sounded at (nil: never), by its place
-- in `sent`, and the line.
local function play(sent, skew, lead)
	local line, heard, coming = Notes.line(), {}, {}
	for i, note in sent do table.insert(coming, { i = i, stamp = note[1] + (skew or 0), at = note[1] + note[2] }) end
	table.sort(coming, function(a, b) return a.at < b.at end)
	local last = coming[#coming].at + 2
	local now, k = 0, 1
	while now < last do
		while coming[k] and coming[k].at <= now do
			Notes.take(line, "a", coming[k].stamp, now, coming[k].i, lead)
			k += 1
		end
		for _, note in Notes.due(line, now, FRAME) do heard[note.what] = now + note.wait end
		now += FRAME
	end
	return heard, line
end

-- the numbers are rax's
check(near(Notes.BASE, 0.1) and near(Notes.MOST, 0.5) and Notes.STALE == 0.5 and near(Notes.JUMP, 1 / 3) and Notes.TRIPS == 30, "rax's ticks, as seconds")

-- a steady link: every note a tenth of a second after it came, whatever the trip and however the clocks differ
for _, skew in { 0, 0.03, -0.03 } do
	local sent = {}
	for i = 1, 12 do sent[i] = { 1 + i * 0.25, 0.08 } end
	local heard = play(sent, skew, 1)
	for i = 1, 12 do check(near(heard[i], sent[i][1] + 0.08 + Notes.BASE, 2 * FRAME), "a note sounds a tenth of a second after it came") end
	for i = 2, 12 do check(near(heard[i] - heard[i - 1], 0.25, 0.004), "evenly struck, evenly heard: " .. heard[i] - heard[i - 1]) end
end

-- an uneven link: the trips differ by up to 70 ms, and the spaces heard are the spaces struck
do
	local trips, sent = { 0.06, 0.13, 0.07, 0.12, 0.06, 0.1, 0.13, 0.06, 0.09, 0.12, 0.07, 0.06, 0.13, 0.08, 0.06, 0.11, 0.13, 0.06, 0.1, 0.07 }, {}
	for i, trip in trips do sent[i] = { 1 + i * 0.2, trip } end
	local heard = play(sent, 0.02, 1)
	local worst, raw = 0, 0
	for i = 2, #sent do
		check(heard[i] ~= nil and heard[i] >= sent[i][1] + sent[i][2] - 1e-9, "none is lost, and none sounds before it has come")
		raw = math.max(raw, math.abs(trips[i] - trips[i - 1]))
		if i > 4 then worst = math.max(worst, math.abs(heard[i] - heard[i - 1] - 0.2)) end
	end
	check(raw >= 0.069, "the link is as uneven as it is meant to be")
	check(worst <= 0.006, "the spaces are kept, to what the fading lateness bends them: " .. worst)
end

-- what sounds on its own frame is handed over on the frame nearest its time
do
	local heard = play({ { 1, 0.05 }, { 1.5, 0.05 }, { 2, 0.05 } }, 0, 0.5)
	for i, at in { 1.15, 1.65, 2.15 } do check(math.abs(heard[i] - at) <= FRAME, "the nearest frame") end
end

-- a note after its time sounds at once, and the ones after it are held further back
do
	local heard, line = play({ { 1, 0.05 }, { 1.2, 0.05 }, { 1.4, 0.3 }, { 1.6, 0.25 }, { 1.8, 0.05 }, { 2, 0.2 } }, 0, 1)
	check(near(heard[2], 1.35, 2 * FRAME), "in time")
	check(near(heard[3], 1.7, FRAME), "late, it sounds as it comes")
	check(Notes.delay(line.clocks.a) > Notes.BASE + 0.1, "a link that clumps is played further behind")
	check(heard[4] > 1.85 + FRAME and heard[5] - heard[4] > 0.15 and heard[6] - heard[5] > 0.15, "so the next that take as long are in their places")
end

-- lateness: the worst lately over the quickest trip, to half a second, fading
do
	local c = Notes.clock()
	Notes.hear(c, 10, 10.05)
	check(near(Notes.delay(c), Notes.BASE) and near(c.floor, 0.05), "the first trip is the quickest yet")
	Notes.hear(c, 10.5, 10.75)
	check(near(Notes.delay(c), Notes.BASE + 0.2), "behind by the lateness")
	Notes.hear(c, 11, 11.05)
	check(Notes.delay(c) < 0.3 and Notes.delay(c) > 0.25, "which fades")
	Notes.hear(c, 12, 13)
	check(near(Notes.delay(c), Notes.BASE + Notes.MOST), "never more than half a second")
	Notes.hear(c, 40, 40.05)
	check(near(Notes.delay(c), Notes.BASE, 1e-3), "and is let go in a long quiet")
	Notes.hear(c, 50, 50.02)
	check(near(c.floor, 0.02), "a quicker trip is the new best")
	for i = 1, 40 do Notes.hear(c, 50 + i, 50 + i + 0.08) end
	check(near(c.floor, 0.08) and #c.trips == Notes.TRIPS, "the best of the last thirty, and no older")
	Notes.hear(c, 200, 200.3)
	check(#c.trips == 1 and near(c.floor, 0.3), "nor of longer ago than half a minute")
end

-- the pace is bent, never more than a tenth, and a long way is a cut
do
	local c = Notes.clock()
	Notes.hear(c, 10, 10.1)
	check(near(Notes.sample(c, 10.1), 10 - Notes.BASE), "it begins a tenth behind")
	check(near(Notes.sample(c, 10.1 + FRAME), 10 - Notes.BASE + FRAME) and c.rate == 1, "and keeps its own pace")
	Notes.sample(c, 10.57)
	Notes.hear(c, 10.5, 10.58) -- (a quicker trip: the clock is behind where it should be)
	Notes.sample(c, 10.58 + FRAME)
	check(near(c.rate, 1.1), "hurried by a tenth")
	local d = Notes.clock()
	Notes.hear(d, 10, 10.1)
	Notes.sample(d, 10.1)
	Notes.sample(d, 10.3)
	Notes.sample(d, 10.45)
	Notes.hear(d, 10.2, 10.45) -- (a late one: the clock is to be further behind)
	Notes.sample(d, 10.45 + FRAME)
	check(near(d.rate, 0.9), "slowed by a tenth")
	local e = Notes.clock()
	Notes.hear(e, 10, 10.6)
	for i = 0, 44 do Notes.sample(e, 10.6 + i / 100) end
	Notes.hear(e, 11, 11.05)
	check(near(Notes.sample(e, 11.05 + FRAME), 11.05 + FRAME - 0.05 - Notes.delay(e)) and e.rate == 1, "twenty ticks behind is a cut")
	local at = Notes.sample(e, 11.5)
	check(Notes.sample(e, 12) >= at, "a long frame never goes back")
end

-- too old, too many, and what is always heard
do
	local line = Notes.line()
	check(not Notes.take(line, "a", 4.5, 5, "x"), "half a second old, it is never sounded")
	check(Notes.take(line, "a", 4.51, 5, "x"), "a little sooner, it is")
	check(Notes.take(line, "a", 2, 5, "lift", 0.5, true), "a let-go is heard however old")
	check(not Notes.take(line, "a", 0 / 0, 5, "x") and not Notes.take(line, "a", 1, 0 / 0, "x"), "no number, no note")
	local out = Notes.due(line, 5 + 1, FRAME)
	check(#out == 2 and out[1].what == "x" and out[2].what == "lift" and out[1].wait == 0, "in the order they came")
	local alone = Notes.line()
	check(Notes.take(alone, "c", 2, 5, "lift", 0.5, true) and #Notes.due(alone, 5, FRAME) == 1, "and at once, from a striker not heard before")
	for _ = 1, Notes.FULL + 8 do Notes.take(line, "b", 9, 9, "x") end
	check(#line.queue == Notes.FULL, "no more than the line holds")
	Notes.leave(line, "b")
	check(#line.queue == 0 and line.clocks.b == nil and line.clocks.a ~= nil, "a striker gone takes their notes")
	Notes.due(line, 9 + Notes.FORGET + 1, FRAME)
	check(line.clocks.a == nil, "a striker long quiet is forgotten")
end

-- the room: the stamp, the age, the gate, the numbers
check(Notes.stamp(99.9, 100) == 99.9 and Notes.stamp(100.05, 100) == 100.05, "a fresh stamp is kept")
check(Notes.stamp(101, 100) == 100, "one from the time to come is now")
check(Notes.stamp(99.5, 100) == nil and Notes.stamp(99.4, 100, true) == 99.5 and Notes.stamp(nil, 100, true) == 100, "one too old is not passed on, but a let-go")
check(Notes.stamp("1", 100) == nil and Notes.stamp(0 / 0, 100) == nil and Notes.stamp(math.huge, 100) == nil, "only a number")
check(near(Notes.age(99.95, 100), 0.05, 1e-6) and Notes.age(90, 100) == Notes.BASE and Notes.age(101, 100) == 0 and Notes.age(nil, 100) == 0 and Notes.age(0 / 0, 100) == 0, "how long ago, a tenth at the most")
do
	local g, through = {}, 0
	for _ = 1, 100 do through += if Notes.gate(g, 50) then 1 else 0 end
	check(through == Notes.BURST, "twenty at once")
	check(not Notes.gate(g, 50) and Notes.gate(g, 50.03) and not Notes.gate(g, 50.03), "and forty a second")
	through = 0
	for i = 1, 400 do through += if Notes.gate(g, 51 + i / 100) then 1 else 0 end
	check(through >= 159 and through <= 181, "over four seconds, about a hundred and sixty")
end
check(Notes.fits("stone", 12, 0.5) and not Notes.fits("stone", 0, 0.5) and not Notes.fits("stone", 1.5, 0.5) and not Notes.fits("stone", 12, 1.1) and not Notes.fits("stone", 12, "1"), "a stone's numbers")
check(Notes.fits("bell", 4, -1, 1) and not Notes.fits("bell", 5, 0, 1) and not Notes.fits("bell", 0, 2, 1) and not Notes.fits("bell", 0, 0, 0 / 0), "a bell's")
check(Notes.fits("key", 55, 1, nil, 56) and not Notes.fits("key", 56, 1, nil, 56) and not Notes.fits("key", -1, 1, nil, 56), "a key's")
check(Notes.fits("lift") and not Notes.fits("gong", 1, 1), "and no other kind")
for code, kind in Notes.KINDS do check(Notes.CODE[kind] == code, "a kind has its number") end
check(Notes.SURE.key and Notes.SURE.lift and not Notes.SURE.stone and not Notes.SURE.bell and Notes.ALWAYS.lift, "what is held is sure to come")
return checks
