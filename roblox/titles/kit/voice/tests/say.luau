-- Every number and sign the three games can show, said from the words there are.
-- `luau tests/say.luau` (make.mjs --test runs it from anywhere)
local Say, Voice = require("../Say"), require("../Voice")
local Answers = require("../../Answers")
local Tramp, Tower = require("../../../math-tramp/src/shared/Sums"), require("../../../times-tower/src/shared/Sums")
local Baked, Climb = require("../../../math-jump/src/shared/Baked"), require("../../../math-jump/src/shared/Climb")
local random = { NextInteger = function(_, a, b) return math.random(a, b) end }
local checks, most, missing, whole, lines = 0, 0, {}, 0, 0

-- What a group of words comes to, worked out again from the words.
local function worth(group)
	local total, part = 0, 0
	for _, word in group do
		if word == "hundred" then part *= 100
		elseif word == "thousand" then total, part = part * 1000, 0
		else part += tonumber(word) end
	end
	return total + part
end
local function number(n)
	local group = Say.number(Voice, n)
	assert(worth(group) == n, n .. " said as " .. table.concat(group, " "))
	local cues, word = Say.plan(Voice, { group })
	if not cues then missing[word] = true end
	checks += 1
	return cues ~= nil
end
local seen = {}
local function answers(n, by) for _, count in { 2, 3 } do for _, a in Answers(n, count, random, by) do
	most = math.max(most, a)
	seen[a] = true
end end end
local function line(text)
	lines += 1
	local cues, word = Say.plan(Voice, Say.line(Voice, text))
	if cues then
		whole += 1
		local ends = 0
		for _, c in cues do
			assert(c.length > 0.1 and c.at >= ends - Say.lap - 1e-6 and c.at <= ends + Say.breath + 1e-6, text .. " has a hole in it")
			ends = c.at + c.length
		end
	else missing[word] = true end
	checks += 1
end
for _ = 1, 300 do
	for road = 1, 4 do for n = 1, 30 do local text, total = Tramp.make(road, n, random); line(text); answers(total) end end
	for floor = 1, 12 do for step = 1, 6 do local text, total, _, by = Tower.make(floor, step, random); line(text); answers(total, by) end end
end
for _, q in Baked.questions do line(q.line); for _ = 1, 40 do answers(q.n) end end
for n in seen do assert(number(n), "no way to say " .. n) end
-- The start counts for as long as anybody bounces.
for n = 0, 199 do assert(number(n), "no way to say " .. n) end
for n = 200, 9999 do number(n) end

local list = {}
for word in missing do table.insert(list, word) end
table.sort(list)
print(`{checks} checks. Every answer (to {most}) and count to 199 can be said. Lines said whole: {whole} of {lines}. No take for: {if #list > 0 then table.concat(list, ", ") else "nothing"}`)
if ... == "strict" then assert(#list == 0, "words are missing") end
