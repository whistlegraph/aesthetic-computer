-- The rules of drawing a whistlegraph on foot, with no Roblox objects in them.
-- A drawer stands on a mark's first point, the pen comes down and the word is
-- sung. The pen follows the feet to the end of the mark. Then the next mark.
local Book = {}
Book.SCALE = 90 -- studs to one unit of the drawing
Book.REACH = 4 -- how far the feet may be from the line
Book.AHEAD = 8 -- how far the pen may run in one step
Book.DOT = 3 -- a mark shorter than this is a dot: to stand on it is to draw it
Book.END = 2 -- this near the end of a mark is the end, for feet that stop short

-- songs: what titles.mjs baked. → the book, its lines in studs and measured
function Book.open(songs, Trace)
	local book = { songs = {}, Trace = Trace }
	for n, song in songs do
		local strokes = {}
		for i, stroke in song.strokes do
			local points = {}
			for k, p in stroke.points do points[k] = { p[1] * Book.SCALE, p[2] * Book.SCALE } end
			local d = Trace.measure(points)
			strokes[i] = { text = stroke.text, midi = stroke.midi, seconds = stroke.seconds, side = stroke.side, points = points, d = d, long = d[#d] }
		end
		book.songs[n] = { name = song.name, strokes = strokes }
	end
	return book
end

-- A drawer's place in the book: which song, which mark, how far along it, and
-- whether the pen is on the page. `off` and `steps` say how steady the hand was.
function Book.start(song) return { song = song or 1, stroke = 1, s = 0, down = false, off = 0, steps = 0 } end
function Book.turn(book, at) return Book.start(at.song % #book.songs + 1) end
-- 0…1: 1 is feet on the line all the way.
function Book.steady(at) return if at.steps == 0 then 1 else 1 - at.off / at.steps / Book.REACH end

-- Feet at x, y on the page, in studs. → what happened, and the mark whose word is to
-- be sung now, if any. "down": the pen met the page. "done": the mark is finished.
-- "whole": and it was the last.
function Book.step(book, at, x, y)
	local strokes = book.songs[at.song].strokes
	local stroke, sang = strokes[at.stroke], nil
	if not stroke then return nil, nil end
	if not at.down then
		local p = stroke.points[1]
		if math.sqrt((x - p[1]) ^ 2 + (y - p[2]) ^ 2) > Book.REACH then return nil, nil end
		at.down, at.s, sang = true, 0, at.stroke
	end
	if stroke.long >= Book.DOT then
		local s, off = book.Trace.follow(stroke.points, stroke.d, at.s, x, y, Book.REACH, Book.AHEAD)
		if off <= Book.REACH then at.off, at.steps = at.off + off, at.steps + 1 end
		at.s = s
		if s < stroke.long - Book.END then return if sang then "down" else nil, sang end
	end
	at.stroke, at.s, at.down = at.stroke + 1, 0, false
	return if at.stroke > #strokes then "whole" else "done", sang
end

return Book
