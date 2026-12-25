-- `luau kit/tests/keys.luau`
local Keys = require("../Keys")
local function type(answers, ...)
	local text = ""
	for _, press in { ... } do text = Keys.join(text, press[1], press[2], answers) end
	return text, Keys.find(text, answers)
end
local function is(want, which, text, found) assert(text == want and found == which, `{text} {found}, not {want} {which}`) end
local answers = { 56, 5, 65 }
is("5", 2, type(answers, { "5", 9 }))
is("56", 1, type(answers, { "5", 9 }, { "6", 0.2 }))
is("56", 1, type(answers, { "5", 9 }, { "6", 3 })) -- slow, but still on the way to 56
is("7", nil, type(answers, { "5", 9 }, { "7", 3 })) -- slow, and going nowhere: a new number
is("57", nil, type(answers, { "5", 9 }, { "7", 0.2 }))
is("65", 3, type(answers, { "5", 9 }, { "7", 0.2 }, { "6", 0.2 }, { "5", 0.2 })) -- too long: from the start
is("7", 1, type({ 7, 8 }, { "8", 9 }, { "7", 0.1 }))
is("144", 2, type({ 132, 144, 14 }, { "1", 9 }, { "4", 0.3 }, { "4", 0.3 }))
print("ok keys")
