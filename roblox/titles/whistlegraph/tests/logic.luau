local Trace, Book, Baked = require("../src/shared/Trace"), require("../src/shared/Book"), require("../src/shared/Baked")
local checks = 0
local function check(value, message) assert(value, message); checks += 1 end
local near = function(a, b) return math.abs(a - b) < 1e-6 end

-- A corner: 10 along x, then 10 up.
local corner = { { 0, 0 }, { 10, 0 }, { 10, 10 } }
local d = Trace.measure(corner)
check(d[1] == 0 and d[2] == 10 and d[3] == 20, "a line is measured")
local s, off = Trace.follow(corner, d, 0, 3, 1, 4, 8)
check(near(s, 3) and near(off, 1), "the pen follows the feet")
check(Trace.follow(corner, d, 5, 2, 0, 4, 8) == 5, "and never goes back")
check(Trace.follow(corner, d, 0, 3, 6, 4, 8) == 0, "feet off the line leave the pen where it is")
check(near(Trace.follow(corner, d, 0, 10, 9, 20, 8), 8), "it runs no further ahead than it may in a step")
check(near(Trace.follow(corner, d, 8, 11, 4, 4, 8), 14), "it turns the corner")
check(near(Trace.follow(corner, d, 18, 10, 30, 40, 8), 20), "and stops at the end")
check(#Trace.inked(corner, d, 0) == 0, "no ink before the pen moves")
local ink = Trace.inked(corner, d, 14)
check(#ink == 2 and ink[1][3] == 10 and near(ink[2][4], 4), "ink as far as the pen")
check(#Trace.inked(corner, d, 20) == 2 and Trace.inked(corner, d, 20)[2][4] == 10, "and all of it at the end")

-- Every song can be drawn by feet that walk its lines, each word sung once and in order.
local book = Book.open(Baked.songs, Trace)
check(#book.songs >= 2, "there are songs in the book")
local function walk(song, stride, wander)
	local at, sung, events, steps = Book.start(song), {}, {}, 0
	local strokes = book.songs[song].strokes
	local function stand(x, y)
		local event, sang = Book.step(book, at, x, y)
		steps += 1
		if sang then table.insert(sung, sang) end
		if event then table.insert(events, event) end
		return event
	end
	for i, stroke in strokes do
		check(at.stroke == i and not at.down, "mark " .. i .. " waits for the pen")
		local event
		for k = 2, #stroke.points do
			local a, b = stroke.points[k - 1], stroke.points[k]
			local far = math.sqrt((b[1] - a[1]) ^ 2 + (b[2] - a[2]) ^ 2)
			for n = 0, math.ceil(far / stride) do
				if at.stroke ~= i then break end
				local f = math.min(1, n * stride / math.max(far, 1e-9))
				event = stand(a[1] + (b[1] - a[1]) * f + wander, a[2] + (b[2] - a[2]) * f - wander)
			end
			-- Feet carry on a little past the end of a line, as feet do.
			if k == #stroke.points and at.stroke == i then
				event = stand(b[1] + (b[1] - a[1]) / far * 3 + wander, b[2] + (b[2] - a[2]) / far * 3 - wander)
			end
		end
		check(at.stroke == i + 1, book.songs[song].name .. ": mark " .. i .. " (" .. stroke.text .. ") is drawn by walking it")
		check(event == (if i == #strokes then "whole" else "done"), "and it ends as it should")
	end
	check(#sung == #strokes, "every word is sung once")
	for i, n in sung do check(n == i, "in order") end
	check(Book.step(book, at, 0, 0) == nil, "a finished drawing takes no more ink")
	return at, steps
end
for song = 1, #book.songs do
	local at = walk(song, 1.2, 0)
	check(Book.steady(at) > 0.98, "feet on the line are steady")
	local loose = walk(song, 3, 2)
	check(Book.steady(loose) < 0.9 and Book.steady(loose) > 0, "wandering feet still draw, less steadily")
	check(Book.turn(book, at).song == song % #book.songs + 1, "the page turns to the next song")
end

-- Standing still away from the line does nothing, and a far jump along the line is not taken.
local at = Book.start(1)
check(Book.step(book, at, 999, 999) == nil and not at.down, "far from the first point, the pen stays up")
local first = book.songs[1].strokes[1]
local event, sang = Book.step(book, at, first.points[1][1], first.points[1][2])
check(event == "down" and sang == 1 and at.down, "on the first point, it comes down and the word is sung")
local last = first.points[#first.points]
Book.step(book, at, last[1], last[2])
check(at.stroke == 1 and at.s <= Book.AHEAD, "the end of a mark cannot be jumped to")

-- What the page must hold: sizes in studs.
local most, longest, dots, total = 0, 0, 0, 0
for _, song in book.songs do
	for _, stroke in song.strokes do
		most, longest, total = math.max(most, #stroke.points - 1), math.max(longest, stroke.long), total + stroke.long
		if stroke.long < Book.DOT then dots += 1 end
		for _, p in stroke.points do check(math.abs(p[1]) <= 52 and math.abs(p[2]) <= 58, "a mark is on the page") end
		check(stroke.seconds > 0.3 and stroke.seconds < 1.2 and stroke.midi > 30 and stroke.midi < 90, "a mark has its time and its note")
	end
end
print(checks .. " checks; longest mark " .. math.floor(longest) .. " studs in " .. most .. " pieces, " .. dots .. " dots, " .. math.floor(total) .. " studs to walk")
