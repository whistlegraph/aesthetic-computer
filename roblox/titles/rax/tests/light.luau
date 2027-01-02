-- The room's light (src/shared/Light.luau) held to rax's own answers (tests/light-cases.luau, made by light.mjs
-- from rax/sky.mjs and bowl-ship.mjs), with no Roblox objects: `luau tests/light.luau`.
-- → how many checks passed (tests/logic.luau adds them to its own).
local Light = require("../src/shared/Light")
local Cases = require("./light-cases")
local checks = 0
local function check(value, message) assert(value, message); checks += 1 end
local function near(a, b, by) return math.abs(a - b) < (by or 1e-9) end

for i, case in Cases.sun do
	local x, y, z = Light.sun(case[1])
	check(near(x, case[2]) and near(y, case[3]) and near(z, case[4]), `the sun, as rax has it: case {i}`)
end
for i, case in Cases.heading do
	check(near(Light.heading(case[1]), case[2], 1e-6), `the raft's heading, as rax has it: case {i}`)
end
for i, case in Cases.deck do
	local x, y, z = Light.sun(case[1])
	x, y, z = Light.deck(x, y, z, case[2])
	check(near(x, case[3]) and near(y, case[4]) and near(z, case[5]), `the sun as the deck sees it, as rax has it: case {i}`)
end

-- The lamp is the sun while it is up and the moon across from it, half as strong, while it is down.
local lx, ly, lz, power = Light.lamp(0.6, 0.8, 0)
check(lx == 0.6 and ly == 0.8 and lz == 0 and power == 1, "the sun is the lamp by day")
lx, ly, lz, power = Light.lamp(0.6, -0.8, 0)
check(lx == -0.6 and ly == 0.8 and lz == 0 and power == 0.5, "the moon is the lamp by night")

-- The pictures: noon is rax's day and midnight its night.
local zenith, mid, horizon, sunColor, midnight, stars = Light.row(240)
check(zenith == 0x6fa8e6 and mid == 0x9ec4e9 and horizon == 0xcfe3f5 and sunColor == 0xfff4c8 and midnight == 0 and stars == 0, "noon's picture")
zenith, mid, horizon, sunColor, midnight, stars = Light.row(0)
check(zenith == 0x030516 and horizon == 0x191438 and midnight == 1 and stars == 1, "midnight's picture")
check(select(1, Light.row(480)) == zenith and select(1, Light.row(240, true)) ~= 0x6fa8e6, "the day comes round, and snow has its own sky")

-- The lamp's light (lens-host.mjs:107): 2.3 of nearly white well up, a quarter of it from the moon, none at the horizon's foot.
local r, g, b = Light.direct(0.86, 1)
check(near(r, 2.3) and near(g, 2.3 * 0.96) and near(b, 2.3 * 0.9), "the sun well up")
r, g, b = Light.direct(0.86, 0.5)
check(near(r, 0.575) and near(g, 0.575 * 0.96), "the moon is a quarter of it")
r, g, b = Light.direct(0, 1)
check(near(r, 2.3 * 0.104) and near(g, 2.3 * 0.104 * 0.62) and near(b, 2.3 * 0.104 * 0.38), "a sun on the horizon is orange and barely on")
check(Light.direct(-0.02, 1) == 0, "and under it, off")

-- The sky's light is never under a dusk's worth, and the ground gives some of what lands on it back.
local ar, ag, ab, br, bg, bb = Light.ambient(0x191438, 0x030516, 0.5, 0.86, 0.575, 0.552, 0.5175)
check(ar == 0.2 and ag == 0.22 and ab == 0.27, "the night's sky is the floor")
check(near(br, 0.16 * (0.575 * 0.86 + 0.1)) and near(bb, 0.14 * (0.5175 * 0.86 + 0.135)), "the ground under it")
ar, ag, ab = Light.ambient(0xcfe3f5, 0x6fa8e6, 1, 0.86, 2.3, 2.2, 2.07)
check(near(ar, ((0xcf + 0x6f) / 2 / 255) ^ 2.2) and near(ab, ((0xf5 + 0xe6) / 2 / 255) ^ 2.2), "the day's sky is half its horizon and half its zenith")

-- What Roblox is given.
local noon, night, snow = Light.look(240, 0.86, false), Light.look(0, -0.86, false), Light.look(240, 0.86, true)
check(near(noon.brightness, 2.3) and near(night.brightness, 0.575), "the lamp's strength")
check(near(noon.exposure, math.log(0.78, 2)) and noon.exposure < 0, "the exposure is rax's 0.78, in stops")
check(noon.night == 0 and noon.tint[1] == 1 and noon.tint[3] == 1, "no tint by day")
check(near(night.tint[1], 0.69) and near(night.tint[2], 0.75) and near(night.tint[3], 0.915) and night.night == 1, "midnight's tint")
for _, look in { noon, night, snow, Light.look(120, 0, false), Light.look(360, 0.01, true) } do
	local fine = look.brightness >= 0 and look.glare >= 0 and look.glare <= 1
	for _, color in { look.shift, look.outdoor, look.ambient, look.tint, look.near, look.far } do
		for c = 1, 3 do fine = fine and color[c] >= 0 and color[c] <= 1 end
	end
	for c = 1, 3 do fine = fine and look.ambient[c] <= look.outdoor[c] end
	check(fine, "every colour is a colour, and the light under cover is never more than the open air's")
end
check(noon.outdoor[3] > noon.outdoor[1] and night.outdoor[1] > 0.4, "the day's air is blue, and the night is dim and not black")
check(near(noon.glare, 0.2) and snow.glare == 0 and night.glare == 0, "the glow round the sun: a fifth well up, none through snow or at night")
check(Light.look(120, 0, false).glare > noon.glare, "and wider with the sun low")
check(snow.far[1] ~= noon.far[1] and near(snow.brightness, noon.brightness), "snow changes the sky and leaves the lamp")

-- The hour and the latitude for a sun, asked of two made-up engines that turn them into a sun differently:
-- the search supposes nothing of either.
local function engine(tilt, swap)
	return function(hour, latitude)
		local a, l = hour / 24 * 2 * math.pi, math.rad(latitude + tilt)
		local x, y, z = math.sin(a), -math.cos(a) * math.cos(l), -math.cos(a) * math.sin(l)
		if swap then return -x, y, -z end
		return x, y, z
	end
end
for _, probe in { engine(0, false), engine(23.5, false), engine(-11, true) } do
	local hour, latitude
	for _, t in { 0.02, 0.2, 0.25, 0.31, 0.5, 0.62, 0.75, 0.8, 0.97 } do
		for _, heading in { 0, 63, 200 } do
			local x, y, z = Light.sun(t)
			x, y, z = Light.deck(x, y, z, heading)
			local off
			hour, latitude, off = Light.aim(x, y, -z, probe, hour, latitude)
			check(off < 0.2 and hour >= 0 and hour < 24, `the sun is put where rax has it: hour {t}, heading {heading}, {off} degrees off`)
		end
	end
	-- A sun that has moved a little is found again from where the last one was, in few askings.
	local asked = 0
	local x, y, z = Light.sun(0.9701)
	x, y, z = Light.deck(x, y, z, 200)
	local _, _, off = Light.aim(x, y, -z, function(h, l) asked += 1 return probe(h, l) end, hour, latitude)
	check(off < 0.2 and asked < 200, `a sun that moved a little is followed cheaply: {asked} askings`)
end

check(Light.tier(0, "phone") == 1 and Light.tier(0, "PlayStation") == 2 and Light.tier(0, "computer") == 2, "left to Roblox: a phone has the court's lamps, the rest everything")
check(Light.tier(1, "computer") == 0 and Light.tier(3, "phone") == 0 and Light.tier(5, "PlayStation") == 1 and Light.tier(10, "phone") == 2, "a level a player set is kept to")
return checks
