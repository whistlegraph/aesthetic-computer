local Round, Baked, Sums = require("../src/shared/Round"), require("../src/shared/Baked"), require("../src/shared/Sums")
local Answers = require("../../kit/Answers")
local checks = 0
local function check(value, message) assert(value, message); checks += 1 end
local random = { NextInteger = function(_, a, b) return math.random(a, b) end }
local kit = { sums = Sums.make, answers = Answers, lessons = Baked.lessons, length = 30 }

-- Every sum comes to what it says, worked out again from its own line.
local sign = { "%+", "−", "×", "÷" }
for road = 1, 4 do for n = 1, 30 do for _ = 1, 60 do
	local line, total, why = Sums.make(road, n, random)
	local a, op, b = line:match("^(%d+)([^%d]+)(%d*)$")
	a, b = tonumber(a), tonumber(b)
	local root = line:match("^√(%d+)$")
	local worked = if root then math.sqrt(tonumber(root)) elseif op == "+" then a + b elseif op == "−" then a - b elseif op == "×" then a * b elseif op == "÷" then a / b elseif op == "²" then a * a else nil
	check(worked == total and total >= 1 and total % 1 == 0, line .. " is " .. total)
	check(root or op == "²" or line:find(sign[road]), line .. " belongs on its road")
	check(Baked.lessons[why], "there is a lesson for " .. line)
end end end

local r, now = Round.new(kit, random), 0
local function wait() now += Round.flight(r.launch) end
-- The start counts, for as long as anybody likes.
for i = 1, 30 do
	local result = r:land(0, 0, now)
	check(result.kind == "count" and result.count == i and result.at == 0 and not result.ask, "bounce " .. i .. " counted")
	check(r:land(0, 0, now + 0.1) == nil, "too soon is refused")
	check(result.launch <= Round.first + 40, "counting stays low")
	wait()
end
-- A whole road, one sum a tramp.
local go = r:land(0, 3, now)
check(go.kind == "go" and go.at == 3001 and go.ask and r.count == 0, "a pad at the start sets off down its road")
for n = 1, 30 do
	wait()
	check(r:at() == 3000 + n, "on tramp " .. n)
	local line = r.line
	local again = r:land(r:at(), 0, now)
	check(again.kind == "again" and not again.ask and again.at == 3000 + n and r.line == line, "the net keeps the sum and the place")
	wait()
	local result = r:land(r:at(), r.right_pad, now)
	check(result.streak == n and result.launch <= Round.most, "right counts")
	check(result.kind == (if n == 30 then "finish" else "right") and result.at == (if n == 30 then 0 else 3001 + n), "and goes on one tramp")
	if result.ask then
		check(#result.ask.answers == (if n + 1 <= 2 then 2 else 3) and result.ask.answers[r.right_pad] == r.sum, "the right pad holds the answer")
		check(result.ask.sum == nil and result.right == nil, "the client is not told which")
	end
end
wait()
check(r:land(0, 1, now).at == 1001 and r.streak == 30, "a finished road keeps its streak for the next")
wait()
check(r:land(1001, r.right_pad % 2 + 1, now, function() return true end).kind == "saved" and r:at() == 1001 and r.streak == 30, "a saver keeps the run and the place")
wait()
local miss = r:land(1001, r.right_pad % 2 + 1, now, function() return false end)
check(miss.kind == "miss" and miss.at == 0 and miss.lost == 30 and miss.streak == 0 and miss.why and miss.line, "wrong goes back to the start, and says why")
check(r.best == 30, "the best stands")
wait()
check(r:land(2001, 1, now).kind == "go" and r:at() == 2001, "wandering onto a road starts it")
wait()
check(r:land(2003, 1, now).kind == "stray" and r:at() == 2001, "no skipping ahead")
wait()
check(r:land(2001, r.right_pad, now).at == 2002, "back on it")
check(r:fall(now, function() return false end).kind == "fell" and r:at() == 0 and r.launchedAt == nil, "a fall goes back to the start")
check(r:land(0, 0, now).count == 1, "and the count begins again")
for n = 1, 150 do for _ = 1, 20 do
	local a, right = Answers(n, 3, random)
	check(a[right] == n and #a == 3 and a[1] ~= a[2] and a[2] ~= a[3] and a[1] ~= a[3] and math.min(a[1], a[2], a[3]) > 0, "answers for " .. n)
end end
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

local Peek = require("../src/shared/Peek")
local before = Peek.over(0)
check(before == Peek.close and Peek.over(1000) == Peek.wide, "close for the hit, wide for the choice")
for h = 1, 60 do local back = Peek.over(h); check(back >= before and back - before < 1.1, "the zoom is smooth"); before = back end

local Tones = require("../../kit/Tones")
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
local Letters = require("../../kit/Letters").use(require("../../../shared/Glyphs"), require("../../kit/Signs"))
local Ink = require("../../kit/Ink")
for _, line in { "12 + 34", "9 − 4", "7 × 8", "9 ÷ 3", "√81", "∛27", "2³", "Σ4", "10⁰¹²³⁴⁵⁶⁷⁸⁹", "Saved! Streak 12", "Bounce to start!", "AHHHHH!", "over the edge!" } do
	local plain, wide = Letters.lay(line)
	local inked, same = Letters.lay(Ink(line))
	check(plain and #plain > 0 and #plain == #inked and wide == same, "drawn alike with and without colour: " .. line)
	for _, r in plain do check(r.x >= 0 and r.x + r.w <= wide + 1 and r.y >= 0 and r.y < Letters.high, "inside its box: " .. line) end
end
check(Letters.lay("🛟") == nil, "no drawing, no letters")
for _, q in Baked.questions or {} do check(Letters.lay(Ink(q.line or q[1])), "every sum can be drawn") end
for road = 1, 4 do for n = 1, 30 do for _ = 1, 10 do check(Letters.lay(Ink((Sums.make(road, n, random)))), "every road's sums can be drawn") end end end
-- A finger moves the landing from its first pixel, all of the way it asked, and never past it.
local Drag = require("../../kit/Drag")
check(Drag.gain(0) >= 1, "no dead zone")
for i = 1, 40 do check(Drag.gain(i / 10) >= Drag.gain((i - 1) / 10), "a quicker finger reaches further") end
for _, dt in { 1 / 60, 1 / 20, 1 / 5 } do for _, far in { 0.01, 3, 20, Drag.reach } do
	local left, t = far, 0
	while t < 1.5 do left -= Drag.speed(left, dt) * dt; t += dt; check(left >= -1e-9, "never overshoots") end
	check(left < 0.05, "gets there: " .. far)
end end
print("ok " .. checks .. " checks")
