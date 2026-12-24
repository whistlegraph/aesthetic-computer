local Round, Baked = require("../src/shared/Round"), require("../src/shared/Baked")
local Answers = require("../../kit/Answers")
local checks = 0
local function check(value, message) assert(value, message); checks += 1 end
local random = { NextInteger = function(_, a, b) return math.random(a, b) end }

for i, tier in Baked.tiers do
	check(#tier > 20, "tier " .. i .. " has enough questions")
	for _, index in tier do
		local q = Baked.questions[index]
		check(q and q.line ~= "" and Baked.lessons[q.why], "question is whole")
	end
end

local r = Round.new(Baked, Answers, random)
local now = 0
check(r:land(0, now).kind == "start", "first contact starts the run")
for i = 1, 60 do
	local ask = r:ask()
	check(#ask.answers == (if i <= 2 then 2 else 3) and ask.answers[r.right_pad] == r.question.n, "the right pad holds the answer")
	check(ask.answers[1] ~= ask.answers[2] and ask.answers[2] ~= ask.answers[3] and ask.answers[1] ~= ask.answers[3], "answers differ")
	check(math.min(table.unpack(ask.answers)) > 0, "answers are positive")
	check(ask.n == nil and ask.right == nil, "the client is not told which")
	check(r:land(r.right_pad, now + 0.1) == nil, "too soon is refused")
	now += Round.flight(r.launch)
	local before = r.launch
	local result = r:land(r.right_pad, now)
	check(result.kind == "right" and result.streak == i, "right answer counts")
	check(result.launch >= before and result.launch <= Round.most, "each launch is higher, to a limit")
end
check(Round.tier(r.streak) == 5, "a long run reaches the hardest tier")

r:ask(); now += 10
local saved = r:land(0, now, function() return true end)
check(saved.kind == "saved" and saved.streak == 60, "a saver keeps the run")
r:ask(); now += 10
local miss = r:land(r.right_pad % 3 + 1, now, function() return false end)
check(miss.kind == "miss" and miss.lost == 60 and miss.streak == 0 and miss.why, "a miss ends it and explains")
check(r.best == 60 and miss.launch < Round.first, "best stands; the bounce is weak")
r:ask(); now += 10
check(r:land(0, now, function() error("asked with nothing to save") end).kind == "miss", "no saver spent at streak 0")
for n = 2, 150 do
	for _ = 1, 20 do
		local a, right = Answers(n, 3, random)
		check(a[right] == n and #a == 3, "answers for " .. n)
	end
end
print("ok " .. checks .. " checks")
