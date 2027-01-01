-- The room's weather (src/shared/Weather.luau) held to rax's own answers (tests/weather-cases.luau, made by
-- weather.mjs from rax/weather.mjs, sky.mjs and air.mjs), with no Roblox objects: `luau tests/weather.luau`.
-- → how many checks passed (tests/logic.luau adds them to its own).
local Weather = require("../src/shared/Weather")
local Cases = require("./weather-cases")
local checks = 0
local function check(value, message) assert(value, message); checks += 1 end
local function near(a, b) return math.abs(a - b) < 1e-9 end
local NAMES = { "rain", "snow", "cloud", "wind", "gust", "from", "rise", "set" }

for i, case in Cases.at do
	local base, seconds, want, x, z = case[1], case[2], case[3], case[4], case[5]
	local got, all = Weather.at(base, seconds), true
	for _, name in NAMES do all = all and near(got[name], want[name]) end
	local hx, hz = Weather.heading(got)
	check(all and near(hx, x) and near(hz, z), `weatherAt and the wind's heading, as rax has them: case {i} at {seconds}`)
end
for i, case in Cases.sky do
	local phase = Weather.sky(case[1], case[2], case[3])
	check(near(phase, case[4]) and Weather.step(phase) == case[5], `the sky's hour and its picture, as rax has them: case {i}`)
end
for i, case in Cases.lines do
	local got, all = Weather.read(case[1], case[4] + 60), true
	check(got ~= nil, `a line rax wrote is read: {i}`)
	for _, name in NAMES do all = all and got[name] == case[2][name] end
	check(all and got.shift == case[3] and got.at == case[4], `and holds the reading it was written from: {i}`)
end
check(near(Weather.clock(1798848000, -28800), 16 / 24) and near(Weather.clock(5, -28800), (86400 - 28795) / 86400), "the place's clock is the second, shifted to its zone")
local line, at = Cases.lines[2][1], Cases.lines[2][4]
check(Weather.read(line, at + Weather.FRESH + 1) == nil and Weather.read(line, at + Weather.FRESH) ~= nil, "a line is believed for as long as it lives, and no longer")
check(Weather.read(line, at - 301) == nil and Weather.read(line) ~= nil, "nor one from ahead of the clock")
for _, bad in { "", "hello", line .. " 1", line:sub(1, -12), " " .. line, line .. " ", (line:gsub(" ", "  ", 1)), (line:gsub(" ", "\n", 1)), (line:gsub("270", "@ada")),
	(line:gsub("^0.2", "2")), (line:gsub("^0.2", "-0.2")), (line:gsub("^0.2", "nan")), (line:gsub("^0.2", "1e-1")), (line:gsub("^0.2", "0x1")), (line:gsub("^0.2", "0.20000")), (line:gsub("^0.2", ".2")),
	(line:gsub("3.1", "81")), (line:gsub("270", "361")), (line:gsub("0.2882", "0.5")), (line:gsub("0.7035", "0.5")), (line:gsub("%-25200", "-99999")), (line:gsub("%d+$", "12")), string.rep("1 ", 300) } do
	check(Weather.read(bad) == nil, "not a line: " .. bad)
end
check(Weather.read(42) == nil and Weather.read(nil) == nil and Weather.read({}) == nil, "only a string is a line")
check(Weather.KEY == "weather-web" and not Weather.KEY:find("[%./:]"), "the line's item is named by a word, not an address")
print(checks .. " weather checks")
return checks
