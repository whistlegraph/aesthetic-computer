-- What to say for a line of a math title, as words of the voice sprite.
-- No Roblox objects in it, so plain luau can test it.
local Say = {}
-- How much a word laps over the one before, inside a number; and the breath between words.
Say.lap, Say.breath = 0.03, 0.05

local SIGNS = {
	["+"] = "plus", ["−"] = "minus", ["×"] = "times", ["÷"] = "divided-by", ["/"] = "divided-by", ["="] = "equals",
	["√"] = "square-root-of", ["∛"] = "cube-root-of", ["Σ"] = "add-one-through", ["!"] = "factorial",
}
local POWERS = { ["⁰"] = 0, ["¹"] = 1, ["²"] = 2, ["³"] = 3, ["⁴"] = 4, ["⁵"] = 5, ["⁶"] = 6, ["⁷"] = 7, ["⁸"] = 8, ["⁹"] = 9 }

local function number(voice, n, list)
	if voice[tostring(n)] then table.insert(list, tostring(n))
	elseif n >= 100 then
		-- "one hundred" is one take; past it, "two" + "hundred".
		local unit, word = if n >= 1000 then 1000 else 100, if n >= 1000 then "thousand" else "hundred"
		if n < 200 and voice["100"] then table.insert(list, "100")
		else number(voice, n // unit, list); table.insert(list, word) end
		if n % unit > 0 then number(voice, n % unit, list) end
	elseif n > 20 and n % 10 > 0 then
		number(voice, n // 10 * 10, list)
		number(voice, n % 10, list)
	else table.insert(list, tostring(n)) end
	return list
end
-- A number in one take where `voice` has it whole, else joined: { "40", "2" }.
function Say.number(voice, n) return number(voice, n, {}) end

-- "12×7=84" → { {"12"}, {"times"}, {"7"}, {"equals"}, {"84"} }: a group is said as one.
function Say.line(voice, line)
	local groups, power, digits = {}, nil, ""
	local function flush()
		if digits ~= "" then table.insert(groups, Say.number(voice, tonumber(digits))); digits = "" end
		if power == 2 then table.insert(groups, { "squared" })
		elseif power == 3 then table.insert(groups, { "cubed" })
		elseif power then table.insert(groups, { "to-the-power-of" }); table.insert(groups, Say.number(voice, power)) end
		power = nil
	end
	for c in line:gmatch("[%z\1-\127\194-\244][\128-\191]*") do
		if c:match("%d") then
			if power then flush() end
			digits ..= c
		elseif POWERS[c] then
			power = (power or 0) * 10 + POWERS[c]
		elseif c ~= " " then
			flush()
			table.insert(groups, { SIGNS[c] or c })
		end
	end
	flush()
	return groups
end

-- { 12, 14, 9 } → twelve, or fourteen, or nine.
function Say.answers(voice, list)
	local groups = {}
	for i, n in list do
		if i > 1 then table.insert(groups, { "or" }) end
		table.insert(groups, Say.number(voice, n))
	end
	return groups
end

-- The notes the takes were made on (words.json): numbers on E3, signs on F#3, calls on A3.
Say.level = 52
local CALLS = { bounce = true, ["pick-a-pad"] = true, nice = true, oops = true, ["new-floor"] = true }
local function made(word)
	if tonumber(word) or word == "hundred" or word == "thousand" then return Say.level end
	return if CALLS[word] then 57 else 54
end
-- A note, moved by octaves to where the voice can reach it and still be itself.
function Say.near(midi) return Say.level - 5 + (midi - Say.level + 5) % 12 end
-- A line sung over a chord { root, a, b, c }: its numbers climb the chord, its signs stay on the root.
function Say.tune(groups, chord)
	local notes, n = {}, 0
	for g, group in groups do
		if made(group[1]) == Say.level then
			n += 1
			notes[g] = chord[(n - 1) % (#chord - 1) + 2]
		else notes[g] = chord[1] end
	end
	return notes
end

-- Groups, laid out in time, each on its own note if `notes` has one → { { at, from, length, speed } … } and how long it all lasts,
-- or nil and the first word `voice` has no take for.
function Say.plan(voice, groups, notes)
	local cues, at = {}, 0
	for g, group in groups do
		for i, word in group do
			local clip = voice[word]
			if not clip then return nil, word end
			if #cues > 0 then at += if i > 1 then -Say.lap else Say.breath end
			local note = notes and notes[g]
			local speed = if note then 2 ^ ((Say.near(note) - made(word)) / 12) else 1
			table.insert(cues, { at = at, from = clip[1], length = clip[2], speed = speed })
			at += clip[2] / speed
		end
	end
	return cues, at
end
return Say
