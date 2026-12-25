local Round, Baked, Sums = require("../src/shared/Round"), require("../src/shared/Baked"), require("../src/shared/Sums")
local Answers = require("../../kit/Answers")
local checks = 0
local function check(value, message) assert(value, message); checks += 1 end
local random = { NextInteger = function(_, a, b) return math.random(a, b) end }
local kit = { sums = Sums.make, answers = Answers, lessons = Baked.lessons, length = 72, each = 6 }

-- Every floor is its own table, every sum is true, and the whole table turns up.
for floor = 1, 12 do
	local met = {}
	for step = 1, 6 do for _ = 1, 200 do
		local line, n, why, by = Sums.make(floor, step, random)
		local a, b = line:match("^(%d+)×(%d+)$")
		a, b = tonumber(a), tonumber(b)
		check(a * b == n and (a == floor or b == floor) and by == floor and Baked.lessons[why], line .. " on floor " .. floor)
		met[n // floor] = true
		local answers, right = Answers(n, 3, random, by)
		check(#answers == 3 and answers[right] == n and answers[1] ~= answers[2] and answers[2] ~= answers[3] and answers[1] ~= answers[3] and math.min(answers[1], answers[2], answers[3]) > 0, "answers for " .. line)
	end end
	for by = 1, 12 do check(met[by], floor .. "×" .. by .. " is asked") end
end

local r, now = Round.new(kit, random), 0
local function wait() now += Round.flight(r.launch, 30) + 0.2 end
for i = 1, 20 do
	local result = r:land(0, 0, now)
	check(result.kind == "count" and result.count == i and result.at == 0, "the start counts")
	check(r:land(0, 0, now + 0.1) == nil, "too soon is refused")
	wait()
end
check(r:land(0, 1, now).at == 1, "its pad sets off up the tower")
for n = 1, 72 do
	wait()
	check(r:at() == n, "on tramp " .. n)
	local line = r.line
	check(r:land(n, 0, now).kind == "again" and r.line == line, "the net keeps the sum")
	wait()
	if n > 1 then check(r:land(n - 1, 1, now).kind == "stray" and r:at() == n and r.line == line, "short of it is only a stray"); wait() end
	local result = r:land(n, r.right_pad, now)
	check(result.kind == (if n == 72 then "finish" else "right") and result.at == n % 72 + (if n == 72 then 0 else 1), "right goes up one")
	-- The way up always clears the next tramp and never reaches the floor above.
	local peak = result.launch ^ 2 / (2 * Round.gravity)
	check(peak > 60 and peak + 46 < 178, "room overhead: " .. peak)
end
check(r:at() == 0 and r.streak == 72, "the top, and round again")
r.launchedAt = nil
r:land(0, 1, now)
for n = 1, 9 do wait(); r:land(n, r.right_pad, now) end
wait()
check(r:at() == 10, "on the second floor")
check(r:land(10, r.right_pad % 3 + 1, now, function() return true end).kind == "saved" and r:at() == 10, "a saver holds the place")
wait()
local miss = r:land(10, r.right_pad % 3 + 1, now, function() return false end)
check(miss.kind == "miss" and miss.drop and miss.at == 7 and miss.streak == 0 and miss.ask and miss.why and miss.line, "wrong drops to the bottom of the floor, and says why")
local line = r.line
check(r:land(7, r.right_pad % 3 + 1, now + 1.3).kind == "again" and r.line == line, "and the first landing back is free")
wait()
r:land(7, r.right_pad, now)
local fell = r:fall(now, function() return false end)
check(fell.kind == "fell" and fell.at == 7 and fell.ask and r.launchedAt == nil, "so does a fall")
check(r:land(7, r.right_pad, now + 1.3).kind == "again", "free after a fall too")
wait()
check(r:land(7, r.right_pad, now + 1.3).kind == "right", "but only the first")
check(Round.new(kit, random):fall(0).at == 0, "a fall at the start stays at the start")
print("ok " .. checks .. " checks")
