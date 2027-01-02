-- Which pad is in the hand, and its marks (src/shared/Pads.luau), with no Roblox objects: `luau tests/pads.luau`.
local Pads = require("../src/shared/Pads")
local Legend = require("../src/client/Legend")
local Baked = require("../src/shared/Baked")
local L, small = Baked.legend, Baked.small
local checks = 0
local function check(value, message) assert(value, message); checks += 1 end

-- Roblox's own answers for ButtonA and ButtonL1, as its reference for GetStringForKeyCode lists them.
check(Pads.family("ButtonCross", "ButtonL1") == "playstation", "a cross is a PlayStation pad")
check(Pads.family("ButtonCross") == "playstation", "whatever else it says")
check(Pads.family("ButtonA", "ButtonLB") == "xbox", "an A and an LB is an Xbox pad")
check(Pads.family("ButtonA", "ButtonL1") == "generic", "a pad Roblox does not know answers with the key codes' own names")
check(Pads.family("", "") == "generic" and Pads.family(nil, nil) == "generic" and Pads.family("ButtonA") == "generic", "no answer is no family")
for family in L.pads do check(table.find(Pads.FAMILIES, family) ~= nil, family .. " was baked and is no family") end

-- An Xbox pad and one that is not known are said as rax says every pad: nothing is changed.
check(Pads.dress(L, "xbox") == L and Pads.dress(L, "generic") == L and Pads.dress(L, "nintendo") == L, "rax's own marks")
check(Pads.mark(L, "xbox", "A") == "b:A" and Pads.mark(L, "generic", "RB") == "b:RB", "and rax's own names")
check(Pads.name(L, "xbox", "A") == "A" and Pads.name(L, "generic", "LT") == "LT", "in words too")

-- A PlayStation pad's: the four shapes and the numbered shoulders (rax/INPUT.md:160-161).
local want = { A = "cross", B = "circle", X = "square", Y = "triangle", LB = "L1", RB = "R1", LT = "L2", RT = "R2" }
local ps = Pads.dress(L, "playstation")
check(ps ~= L and Pads.dress(L, "playstation") == ps, "made once")
for button, name in want do
	check(Pads.mark(L, "playstation", button) == "b:" .. name, button .. " is drawn as " .. name)
	check(L.marks["b:" .. name] ~= nil and ps.marks["b:" .. button] == L.marks["b:" .. name], name .. " was baked, and stands under rax's name")
	check(L.marks["b:" .. button] ~= ps.marks["b:" .. button], button .. " is left as it was for the other pads")
end
check(Pads.name(L, "playstation", "A") == "Cross" and Pads.name(L, "playstation", "Y") == "Triangle" and Pads.name(L, "playstation", "RT") == "R2", "their names")
check(Pads.name(L, "playstation", "START") == "Options" and Pads.name(L, "playstation", "D<") == "D<", "and rax's where it has no other")
-- What is not a PlayStation pad's own is rax's still: the sticks, their clicks, the d-pad, the keys, the numbers.
for _, name in { "b:LS", "b:RS", "b:L3", "b:R3", "b:D<", "b:D>", "k:space" } do check(ps.marks[name] == L.marks[name], name) end
check(ps.lists == L.lists and ps.captions == L.captions and ps.pitch == L.pitch and ps.theme == L.theme, "only the marks differ")

-- A shape stands in the middle of its face on whole pixels, two clear each side as a letter has, and its badge is
-- as tall as a letter's and stands where a letter's does. A trigger has its fill and does not light.
local letter = L.marks["b:A"]
for _, name in { "cross", "circle", "square", "triangle" } do
	local mark = L.marks["b:" .. name]
	local face, at = mark.face, mark.shape
	check(face[2] == letter.face[2] and face[4] == letter.face[4] and mark.wide == face[3] + 1, name .. "'s badge is rax's")
	check(at[1] - face[1] == 2 and face[1] + face[3] - at[3] == 2, name .. " is two clear of each side")
	check(at[2] - face[2] == face[2] + face[4] - at[4], name .. " is off centre down")
	check(at[3] - at[1] == 5 and at[4] - at[2] == 5, name .. " is five square")
	local lit = 0
	for i, b in mark.boxes do
		check(b[1] % 1 == 0 and b[2] % 1 == 0 and b[3] >= 1 and b[4] >= 1, name .. " has a box off the HUD's pixels")
		if i > 2 then
			check(b[1] >= at[1] and b[1] + b[3] <= at[3] and b[2] >= at[2] and b[2] + b[4] <= at[4], name .. " has ink outside its box")
			check(b[5] ~= mark.boxes[2][5] and b[6] ~= mark.boxes[2][6], name .. " is the colour of its face")
			lit += b[3] * b[4]
		end
	end
	check(lit >= 9 and lit <= 16, name .. " is an outline")
end
for _, name in { "L2", "R2" } do
	local press, lights = nil, false
	for _, b in L.marks["b:" .. name].boxes do
		if b[7] == "press" then press = b end
		lights = lights or b[5] ~= b[6]
	end
	check(press and not lights, name .. " fills as it is pulled and does not light")
end

-- A row is as wide as its own marks: a cross is wider than an A, and the row is still on whole pixels.
local row = { { b = "A" }, { t = " jump", c = L.theme.text } }
check(Legend.wide(ps, small, row) == Legend.wide(L, small, row) + L.marks["b:cross"].wide - L.marks["b:A"].wide, "a row is measured in the pad's own marks")
for _, rows in L.lists do
	for _, r in rows do check(Legend.wide(ps, small, r) % 1 == 0, "a row is a whole number of pixels wide") end
end
return checks
