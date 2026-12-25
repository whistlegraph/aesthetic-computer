local Round, Baked, Pen = require("../src/shared/Round"), require("../src/shared/Baked"), require("../src/shared/Pen")
local Spiral = require("../src/shared/Spiral")(Baked.stones)
local checks = 0
local function check(value, message) assert(value, message); checks += 1 end
local function sung(n) return Baked.strokes[n].text end

-- What came from rax is whole: a syllable, a note, a stroke and a stone each.
check(#Baked.strokes == 20 and #Baked.notes == 20 and #Baked.stones == 20, "twenty of everything")
local words = {}
for n = 1, 20 do words[n] = sung(n) end
check(table.concat(words, " ") == "I'm a but ter fly flap ping for you guys just a cos tume I put on in my room", "the song, in order")
check(table.concat(Baked.notes, " ") == "60 67 60 60 60 60 72 60 60 60 67 65 64 62 64 64 62 60 60 60", "the tune")
local wings = 0
for _, stroke in Baked.strokes do wings += math.abs(stroke.side) end
check(wings == 6, "two wings and a detail each side")

-- The spiral: mats never touch, every middle is found, and the way up is clear.
local rim, long = Spiral.net + 1.5, 0
for a = 0, 20 do
	local x, y, z = Spiral.at(a)
	check(Spiral.find(x, z, y) == a and Spiral.find(x, z, y + 40) == a, "found tramp " .. a)
	for b = a + 1, 20 do
		local u, v, w = Spiral.at(b)
		local apart = math.sqrt((x - u) ^ 2 + (z - w) ^ 2)
		check(apart > 2 * rim or v - y > 200, a .. " is clear of " .. b)
		if b == a + 1 then
			long = math.max(long, apart)
			local rise = v - y
			check(Round.climb ^ 2 / (2 * Round.gravity) > rise + 12, "a launch clears tramp " .. b)
			-- Thrown short, a rider who steers most of the flight still gets there.
			local short = apart * (1 - Spiral.carry(b)) - Spiral.net
			check(short < 32 * Round.flight(Round.climb, rise) * 0.5, "tramp " .. b .. " is in reach")
		end
	end
end
check(long < 67, "Court.apart covers the longest gap: " .. long)
check(Spiral.carry(1) == 1 and Spiral.carry(20) < 0.5, "easy, then not")
check(Spiral.find(0, 0, 10) == nil, "nothing in the middle")

-- The pen starts at the first point, ends on the last, and only goes forward.
for n, stroke in Baked.strokes do
	local last = -1
	check(#Pen.trace(stroke, 0) == 0, "nothing at first")
	for t = 0, 1, 0.05 do
		local along = 0
		for _, p in (Pen.trace(stroke, stroke.seconds * t)) do along += math.sqrt((p[3] - p[1]) ^ 2 + (p[4] - p[2]) ^ 2) end
		check(along >= last - 1e-9, "stroke " .. n .. " goes forward")
		last = along
	end
	local pieces, done = Pen.trace(stroke, math.huge)
	local tip, stop = pieces[#pieces], stroke.points[#stroke.points]
	check(done and #pieces == #stroke.points - 1 and math.abs(tip[3] - stop[1]) + math.abs(tip[4] - stop[2]) < 1e-9, "stroke " .. n .. " is finished")
	for _, p in stroke.points do
		local x, y, z = Pen.bend(stroke.side, p[1], p[2], 0)
		check(math.abs(x - p[1]) < 1e-9 and y == p[2] and z == 0, "flat at rest")
		check(select(3, Pen.bend(stroke.side, p[1], p[2], 1)) >= 0, "both wings come forward")
	end
end

-- A whole climb.
local r, now = Round.new({ sums = sung, length = 20 }), 0
local function wait() now += Round.flight(r.launch) + 0.3 end
for i = 1, 5 do
	local result = r:land(0, 0, now)
	check(result.kind == "again" and result.count == i and result.at == 0 and result.drawn == 0, "the start only bounces")
	check(r:land(0, 0, now + 0.1) == nil, "too soon is refused")
	wait()
end
local go = r:land(0, 1, now)
check(go.at == 1 and go.launch == Round.climb and not go.sang, "its pad sets off")
for n = 1, 20 do
	wait()
	if n > 1 then
		local stray = r:land(n - 1, 0, now)
		check(stray.kind == "stray" and stray.at == n and not stray.sang and stray.drawn == n - 1, "short of it draws nothing")
		wait()
	end
	local result = r:land(n, 0, now)
	check(result.kind == "right" and result.sang == n and result.drawn == n and result.ask.line == sung(n) and result.count == n, "tramp " .. n .. " sings and draws")
	check(result.at == math.min(20, n + 1), "and sends you on")
end
check(r.drawn == 20 and r.launch == Round.high, "the butterfly is complete")
wait()
check(r:land(20, 0, now).kind == "again", "a bow")
wait()
local finish = r:land(20, 0, now)
check(finish.kind == "finish" and finish.drop and finish.at == 0 and finish.drawn == 20, "then home, with it still in the sky")
check(r:land(0, 0, now + 1.3).drawn == 20, "until")
wait()
check(r:land(0, 1, now + 1.3).drawn == 0, "the next climb")
now += 1.3

-- Falling.
for n = 1, 9 do wait(); r:land(n, 0, now) end
check(r:at() == 10 and r.streak == 29, "nine up, on a streak")
local fell = r:fall(now, function() return false end)
check(fell.kind == "fell" and fell.at == 7 and fell.lost == 29 and fell.streak == 0 and fell.drawn == 9, "back a little, strokes kept")
local back = r:land(7, 0, now + 1.3)
check(back.sang == 7 and back.drawn == 9 and back.at == 8, "it sings again on the way back")
now += 1.3
wait()
r:land(8, 0, now)
check(r:fall(now, function() return true end).at == 8 and r.streak == 2, "a saver goes back only to the last tramp")
for _ = 1, 5 do r:fall(now) end
check(r:at() == 1, "never below the first")
r:home()
check(r:fall(now).at == 0 and r.drawn == 0, "a fall at the start stays at the start")
r.n, r.bow = 20, 1
check(r:fall(now).at == 0 and r.bow == 0, "over the edge at the top goes home")
print("ok " .. checks .. " checks")
