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
check(r:land(r.right_pad % 2 + 1, now, function() error("asked with nothing to save") end).kind == "miss", "no saver spent at streak 0")
for n = 2, 150 do
	for _ = 1, 20 do
		local a, right = Answers(n, 3, random)
		check(a[right] == n and #a == 3, "answers for " .. n)
	end
end

-- Idle bounces count; they are never wrong, and a wrong pad starts them over.
local idle = Round.new(Baked, Answers, random)
now = 0
idle:land(0, now); idle:ask()
local asked = idle.question
for i = 1, 30 do
	now += 10
	local result = idle:land(0, now)
	check(result.kind == "count" and result.count == i and not result.why and idle.question == asked, "bounce " .. i .. " counted")
	check(result.launch <= Round.first + 40, "counting stays low")
end
now += 10
check(idle:land(idle.right_pad % 2 + 1, now).kind == "miss" and idle.count == 0, "a wrong pad is still wrong")
idle:ask(); now += 10
check(idle:land(idle.right_pad, now).kind == "right", "and the right one right")
idle:ask(); now += 10
check(idle:land(0, now).kind == "miss", "with a run on, the net ends it")
for n = 2, 200 do check(#Baked.counts[n] == 2, "two ways to make " .. n) end

local Cloth = require("../src/shared/Cloth")
local cloth = Cloth.new(27)
check(cloth.still and cloth:height(3, 4) == 0, "flat to begin with")
for i = 1, 9 do cloth:press(13, 0, 6 * i / 9); cloth:step(1 / 60) end
check(cloth:height(13, 0) < -3 and cloth:height(-20, 0) > -1.5 and math.abs(cloth:height(26.9, 0)) < 1.5, "it gives under the body and holds at the rim")
local high, ticks = -9, 0
while not cloth.still and ticks < 1200 do cloth:step(1 / 60); high = math.max(high, cloth:height(13, 0)); ticks += 1 end
check(high > 0.3 and high < 6, "it springs past flat: " .. high)
check(cloth.still and ticks > 60 and ticks < 600, "and rings down in a few seconds: " .. ticks)

local held = {}
for person = 1, 50 do
	local seat = Round.emptiest(held, 12)
	held[seat] = (held[seat] or 0) + 1
	check(seat >= 1 and seat <= 12 and held[seat] <= math.ceil(person / 12), "person " .. person .. " has a court")
end
held[7] -= 5
check(Round.emptiest(held, 12) == 7, "a court left is filled first")

local Peek = require("../src/shared/Peek")
for streak = 1, 60 do
	local up = Round.speed(streak)
	check(Peek.weight(0, up) == 1, "the face fills the top of streak " .. streak)
	-- Overhead again for at least a quarter of the flight, to steer by.
	check(Peek.window(up) <= Round.flight(up) / 2 * 0.5, "time left to see the pads")
	check(Peek.weight(-up * 0.55, up) == 0 and Peek.weight(up * 0.55, up) == 0, "overhead when leaving and landing")
	local last = 1
	for v = 0, up do local w = Peek.weight(-v, up); check(w <= last and last - w < 0.12, "no jump in the camera"); last = w end
end
local before = Peek.over(0)
check(before == Peek.close and Peek.over(1000) == Peek.wide, "close for the hit, wide for the choice")
for h = 1, 60 do local back = Peek.over(h); check(back >= before and back - before < 1, "the zoom is smooth"); before = back end
check(Peek.weight(0, 0) == 0, "nothing before the first launch")

local Tones = require("../src/shared/Tones")
local major = { [9] = true, [11] = true, [1] = true, [2] = true, [4] = true, [6] = true, [8] = true }
for landing = 1, 16 do
	local heard = {}
	for pad = 0, 3 do
		local midi = Tones.strike(landing, pad)
		check(major[midi % 12], "gong " .. midi .. " is in A major")
		check(not heard[midi], "each pad has its own note"); heard[midi] = true
		local speed = Tones.speed(Tones.ping, midi)
		check(speed > 0.05 and speed < 4, "Roblox can play it")
		check(math.abs(918 * speed - 440 * 2 ^ ((midi - 69) / 12)) < 0.01, "in tune")
	end
end
check(Tones.chord(1) == Tones.chord(2) and Tones.chord(2) ~= Tones.chord(3) and Tones.chord(9) == Tones.chord(1), "the chord moves on and comes round")
print("ok " .. checks .. " checks")
