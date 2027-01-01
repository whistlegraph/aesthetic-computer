-- 📐 The bottom right's controls, measured outside Roblox: `luau tests/legend.luau`, after `titles.mjs check rax`
-- has baked them. Every badge's and cap's letters must stand in the middle of their face, on their own ink
-- (the lit pixels' box, not the letter's cell), both ways, to within half a HUD pixel; on whole pixels; and
-- the boxes baked from rax's drawing must be the letters this room's own small face draws.
local Legend = require("../src/client/Legend")
local Baked = require("../src/shared/Baked")
local L, small = Baked.legend, Baked.small
local checks, worst = 0, 0
local function check(value, message) assert(value, message); checks += 1 end

-- The ink of `text` in the room's small face (shared/Type.luau draws these runs) → left, top, right, foot.
local function inkOf(text)
	local at, x0, y0, x1, y1 = 0, math.huge, math.huge, -math.huge, -math.huge
	for _, code in utf8.codes(text) do
		local glyph = small[utf8.char(code)] or small["?"]
		for _, run in glyph[2] do
			x0, y0 = math.min(x0, at + run[1]), math.min(y0, run[2])
			x1, y1 = math.max(x1, at + run[1] + run[3]), math.max(y1, run[2] + 1)
		end
		at += glyph[1]
	end
	return x0, y0, x1, y1
end

local names = {}
for name in L.marks do table.insert(names, name) end
table.sort(names)
for _, name in names do
	local mark = L.marks[name]
	for _, b in mark.boxes do
		-- (Only the dot between two controls may stand on a half, where rax puts it: highlight.mjs:304.)
		local whole = name:sub(1, 2) == "d:" or (b[1] % 1 == 0 and b[2] % 1 == 0)
		check(whole and b[3] % 1 == 0 and b[4] % 1 == 0 and b[3] > 0 and b[4] > 0, name .. " has a box off the HUD's pixels")
	end
	local left, right, over, under = Legend.margins(name, mark)
	if left then
		local across, down = math.abs(left - right) / 2, math.abs(over - under) / 2
		worst = math.max(worst, across, down)
		check(across <= 0.5, string.format("%s is %.1f off centre across: %d clear on the left, %d on the right", name, across, left, right))
		check(down <= 0.5, string.format("%s is %.1f off centre down: %d clear over it, %d under", name, down, over, under))
		check(left >= 1 and right >= 1 and over >= 1 and under >= 1, name .. " touches its edge")
		-- The same letters in the room's own face are as wide and as tall as rax drew them.
		local x0, y0, x1, y1 = inkOf(name:sub(3))
		check(x1 - x0 == mark.ink[3] - mark.ink[1] and y1 - y0 == mark.ink[4] - mark.ink[2], name .. " is not the small face's letters")
		-- (And on the same line as the words beside them: the room draws words one pixel over the line.)
		check(y0 - 1 == mark.ink[2], name .. " is not on the line of the words beside it")
	end
	if name == "b:LS" or name == "b:RS" then
		-- A stick's well stands as far from the top as from the foot, and its dot in the well's middle.
		local well, dot
		for _, b in mark.boxes do
			if b[7] == "dot" then dot = b elseif b[3] == 7 and b[4] == 7 then well = b end
		end
		check(well and dot, name .. " has a well and a dot")
		check(well[2] - mark.face[2] == mark.face[2] + mark.face[4] - (well[2] + 7), name .. "'s well is off centre down")
		check(dot[1] - well[1] == 3 and dot[2] - well[2] == 3 and dot[3] == 1 and dot[4] == 1, name .. "'s dot is off the well's middle")
	end
end

-- Every row is made of marks that were baked, and is as wide as its parts.
for _, rows in L.lists do
	for _, row in rows do
		for _, span in row do
			local name = if span.b then "b:" .. span.b elseif span.k then "k:" .. span.k elseif span.d then "d:" .. span.d else nil
			check(name == nil or L.marks[name] ~= nil, "a row asks for a mark that was not baked")
			check(name ~= nil or (type(span.t) == "string" and #span.c == 6), "a row's words have a colour")
		end
		check(Legend.wide(L, small, row) % 1 == 0, "a row is a whole number of pixels wide")
	end
end
-- Every state the room can ask for was baked.
for _, input in { "pad", "keys" } do
	for n = 0, 127 do
		local flags = {}
		for i = 1, 7 do flags[i] = bit32.band(n, bit32.lshift(1, i - 1)) ~= 0 end
		check(L.lists[L.first[Legend.key(input, flags)]] ~= nil, "a first line is missing")
		if n < 64 then
			table.remove(flags)
			check(L.lists[L.tricks[Legend.key(input, flags)]] ~= nil, "a trick's line is missing")
		end
	end
	for _, name in { "ground", "air", "flip", "bail" } do check(L.lists[L.tricks[input .. ":" .. name]] ~= nil, "a board's line is missing") end
	check(L.lists[L.ride[input]] ~= nil, "the board's keys are missing")
	for _, case in { "foot", "gun", "item", "swim", "board", "boardAir" } do check(L.captions[input][case] ~= nil, case) end
end

-- A row said short keeps its keys, and a key's words only while it is down (rax/view.mjs:411).
local ride = L.lists[L.ride.pad][1]
local short = Legend.brief(ride, L.theme.dim)
for _, span in short do check(span.b ~= nil or span.t == " ", "a short row has words with no key down") end
-- What is down is said, lingers, and goes (rax/hud.mjs:534).
local memory, said = {}, L.captions.pad.foot
local rows = Legend.captions(L, memory, 0, "pad", said, { A = true })
check(#rows == 1 and rows[1].action == "jump" and rows[1].held, "a button down says what it does")
rows = Legend.captions(L, memory, 0.5, "pad", said, {})
check(#rows == 1 and not rows[1].held, "and for a while after it is let go")
rows = Legend.captions(L, memory, 0.5 + L.lingers, "pad", said, {})
check(#rows == 0, "and then no more")
-- The rows that fit: on a small screen the top rows go (rax/view.mjs:10413).
local all = L.lists[L.ride.keys]
local fitted = Legend.fit(L, small, all, L.pitch.keys, 640, 360, 14)
check(#fitted >= 1 and #fitted * L.pitch.keys <= 360 / 3, "the rows keep to a third of the screen")

print(string.format("ok legend %d checks, %d marks, worst off centre %.1f px", checks, #names, worst))
