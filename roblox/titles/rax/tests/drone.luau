-- 🎥 The room's cameras (src/shared/Cameras.luau), the stream camera's shots (src/client/Shot.luau) and the
-- live line (src/shared/Live.luau), with no Roblox objects: `luau tests/drone.luau`.
-- → how many checks passed (tests/logic.luau adds them to its own).
local Cameras = require("../src/shared/Cameras")
local Shot = require("../src/client/Shot")
local Live = require("../src/shared/Live")
local Baked = require("../src/shared/Baked")
local checks = 0
local function check(value, message) assert(value, message); checks += 1 end
local function near(a, b, by) return math.abs(a - b) < (by or 1e-6) end
local function hypot(a, b, c) return math.sqrt(a * a + b * b + (c or 0) ^ 2) end

-- Who is a camera.
check(Cameras.is(12383401050) and Cameras.is({ UserId = 12383401050 }), "the room's camera, by its number or as a player")
check(not Cameras.is(1) and not Cameras.is({ UserId = 2 }) and not Cameras.is(nil) and not Cameras.is("12383401050"), "nobody else")
check(Cameras.people({ { UserId = 1 }, { UserId = 12383401050 }, { UserId = 3 } }) == 2 and Cameras.people({}) == 0, "a camera is not counted")

-- Who is filmed.
local function still(seat) return { seat = seat, eligible = true, vx = 0, vy = 0, vz = 0 } end
local function moving(seat) return { seat = seat, eligible = true, vx = 3, vy = 0, vz = 0 } end
do
	local pick, station = Shot.director()
	check(pick({}, 0) == -1, "nobody to film")
	check(pick({ still(7) }, 1000) == 7 and not station.busy, "the one who is here")
	check(pick({ still(7), moving(9) }, 1100) == 7, "kept until the next scoring, a fifth of a second on")
	check(pick({ still(7), moving(9) }, 1300) == 7, "a mover does not take the shot at once")
	check(pick({ still(7), moving(9) }, 1700) == 9 and station.busy, "one who keeps moving does, past 0.3 s")
	check(#station.activeSeats == 1 and station.activeSeats[1] == 9, "only the busiest tier is in the shot's company")
	check(pick({ still(7), still(9) }, 1800) == 9, "held to the next scoring though it stopped")
	check(pick({ still(7), { seat = 9, eligible = false } }, 1810) == 7, "one who dies is dropped at once")
end
do
	local pick = Shot.director()
	check(pick({ still(1), still(2) }, 0) == 1, "level, the first")
	local cut
	for now = 200, 40000, 200 do
		if pick({ still(1), still(2) }, now) == 2 then cut = now break end
	end
	-- (held past its ninth second it loses 0.8 a second, the other gains 0.1 a second to 2.5: a point apart at 10.1 s or so)
	check(cut and cut > 9000 and cut < 12000, "two who stand still take turns, some ten seconds each")
	check(pick({ still(1), still(2) }, cut + 4400) == 2, "a shot holds 4.5 s at the least")
end

-- The shot of a person.
local HALF = 14
local function floorR(r) return if r <= 10.3 or r > HALF then 0 else 4.1 * (r - 10.3) / 3.3 end
local function floorXZ(x, z) return floorR(hypot(x, z)) end
do
	local live, station = Shot.live(), { subject = 5, activeSeats = { 5 }, busy = false }
	local p = { x = 2, y = 1.7, z = -3, vx = 0, vz = 0, yaw = 40 }
	local before
	for frame = 0, 1800 do -- thirty seconds: more than a whole turn of the ring (2π / 0.24 s)
		local t = 500 + frame / 60
		local s = live(p, t, HALF, floorR, nil, { [5] = p }, false, t, station)
		local away = hypot(s.x - p.x, s.y - p.y, s.z - p.z)
		check(s.x == s.x and s.y == s.y and s.z == s.z and s.focalLength == s.focalLength, "a shot is numbers")
		check(away > 1.2 and away < 7.5, "the eye stays on its ring round the body")
		check(s.y > floorXZ(s.x, s.z) + 0.3, "over the marble")
		check(hypot(s.lx - p.x, s.ly - p.y, s.lz - p.z) < 3.2, "and looks at the body, or a little past it")
		check(s.focalLength > 8 and s.focalLength < 70, "through a lens a camera has")
		if before then check(hypot(s.x - before.x, s.y - before.y, s.z - before.z) < 0.35, "and it glides: no jump from one frame to the next") end
		before = s
	end
	-- Up on the bank the eye keeps to the open side.
	local live2 = Shot.live()
	local rim = { x = 0, y = 1.7 + floorR(12.5), z = 12.5, vx = 0, vz = 0, yaw = 180 }
	for frame = 0, 1800 do
		local t = 900 + frame / 60
		local s = live2(rim, t, HALF, floorR, nil, { [5] = rim }, false, t, station)
		check(hypot(s.x, s.z) < HALF + 0.5, "never behind the bank's wall")
		check(s.y > floorXZ(s.x, s.z) + 0.3, "over the bank")
	end
	-- A new subject is a cut.
	local s1 = live(p, 531, HALF, floorR, nil, {}, false, 531, station)
	local far = { x = -6, y = 1.7, z = 6, vx = 0, vz = 0, yaw = 0 }
	local s2 = live(far, 531.02, HALF, floorR, nil, {}, false, 531.02, { subject = 6, activeSeats = { 6 } })
	check(hypot(s2.x - far.x, s2.z - far.z) < 7.5 and hypot(s2.x - s1.x, s2.z - s1.z) > 2, "a new subject is cut to, not flown to")
end

-- The empty bowl.
do
	local tour = Shot.tour()
	local function water(x, z) return if hypot(x, z) < HALF then 0 else -1.4 end
	local seen, before = {}, nil
	for frame = 0, 80 * 30 do
		local now = 100 + frame / 30
		local s = tour(now, HALF, floorXZ, nil, water)
		local index = math.floor((now - 100) / 8)
		check(s.stop == Shot.ROUTE[index % 10 + 1], "ten takes of eight seconds, in rax's order")
		check(s.x == s.x and s.y == s.y and s.focalLength > 15 and s.focalLength < 50, "each a shot")
		if before and before.stop == s.stop and before.index == index then
			check(hypot(s.x - before.x, s.y - before.y, s.z - before.z) < 2.5, "a glide within a take")
		end
		if s.stop ~= "pullback" and s.stop ~= "horizon" and s.stop ~= "swell" then check(s.y >= floorXZ(s.x, s.z) + 1.1 - 1e-9, "clear of the bank") end
		if s.stop == "swell" then check(hypot(s.x, s.z) > 40, "the swell is run from out at sea") end
		seen[s.stop] = true
		before = { x = s.x, y = s.y, z = s.z, stop = s.stop, index = index }
	end
	for _, stop in Shot.ROUTE do check(seen[stop], "every take is taken: " .. stop) end
	check(tour(100 + 80 + 5, HALF, floorXZ, nil, water).stop == "art", "after a gap the tour starts again")
	-- With paintings to look at, a painting's take looks at one.
	local tour2 = Shot.tour()
	local s = tour2(0, HALF, floorXZ, function() return { { x = 3, z = -4 } } end, water)
	check(s.stop == "art" and near(s.lx, 3) and near(s.lz, -4), "a painting is looked at where it is")
	-- Under water the look comes up to the water's face.
	local tour3 = Shot.tour()
	local wet = tour3(0, HALF, floorXZ, function() return { { x = 3, z = -4 } } end, function() return 2.55 end)
	check(near(wet.ly, 2.55) and wet.y >= 2.55 + 1.1, "and rises with the wash")
end

-- A fall, a death, a new life.
do
	local follow = Shot.follow()
	local walk = { inner = 14, outer = 16.4, y = 4.1, lip = 13.6 }
	check(follow(0, -1, {}, walk) == nil, "nobody to keep")
	local body = { x = 0, y = 1.7, z = 0, vx = 0, vz = 0, yaw = 0, alive = true, life = "a" }
	local kept = follow(0, 4, { [4] = body }, walk)
	check(kept.seat == 4 and not kept.locked, "a living body is only a shot on offer")
	check(near(hypot(kept.shot.x, kept.shot.z), 6.5) and near(kept.shot.y, 1.7 + 2.5) and kept.shot.focalLength == 23, "from 6.5 m behind and 2.5 m up, on 23 mm")
	check(near(kept.shot.lz, 1.6) and near(kept.shot.ly, 1.7 - 0.65), "looking a little ahead of it")
	body.alive = false
	kept = follow(100, -1, { [4] = body }, walk)
	check(kept and kept.seat == 4 and kept.locked, "dead, it is held on though the picker has moved on")
	check(near(kept.shot.ly, 1.7 - 1.25) and near(kept.shot.lz, 0), "and looked at lower, with no lead")
	local again = { x = 5, y = 31.7, z = 0, vx = 0, vz = 0, yaw = 0, alive = true, skyEntry = true, life = "b" }
	kept = follow(200, 9, { [4] = again, [9] = body }, walk)
	check(kept.seat == 4 and kept.locked, "through its new life's fall from the sky")
	again.skyEntry, again.y = nil, 1.7
	check(follow(300, 9, { [4] = again, [9] = body }, walk).locked, "and 1.2 s past its landing")
	check(follow(1300, 9, { [4] = again, [9] = body }, walk).seat == 4, "still")
	local moved = follow(1600, 9, { [4] = again, [9] = { x = 1, y = 1.7, z = 1, alive = true, life = "c" } }, walk)
	check(moved.seat == 9 and not moved.locked, "then the picker's choice again")
	check(follow(1700, 9, {}, walk) == nil, "a body that is gone is let go")
	-- A swimmer out past the walkway, facing out to sea, is filmed from outside the hull.
	local sea = Shot.follow()(0, 1, { [1] = { x = 0, y = -1, z = 20, vx = 0, vz = 0, yaw = 0, alive = true, swimming = true, life = 1 } }, walk)
	check(hypot(sea.shot.x, sea.shot.z) > 16.4 and near(sea.shot.ly, -1 - 0.15), "a swimmer is filmed from the water")
end

-- The lens and the column.
check(Shot.column(720, 1280) == 720 and near(Shot.column(1600, 900), 506.25) and near(Shot.column(800, 848), 477), "the stream's column is the upright middle")
local across = function(fov, wide, high) return math.deg(2 * math.atan(math.tan(math.rad(fov) / 2) * Shot.column(wide, high) / high)) end
for _, size in { { 720, 1280 }, { 800, 848 }, { 1600, 900 }, { 400, 1200 } } do
	check(near(across(Shot.fov(24, size[1], size[2]), size[1], size[2]), 2 * math.deg(math.atan(12 / 24)), 1e-6), "a 24 mm lens is 53 degrees across the column, whatever the window")
end
check(Shot.fov(1, 720, 1280) == 120 and Shot.fov(5000, 720, 1280) >= 1, "within what a camera here can be set to")

-- When the sign is up.
do
	local call = Shot.call(0)
	local up = call(0, true)
	check(not up, "not at once")
	for now = 125, 2875, 125 do up = call(now, true) end
	check(not up, "an empty bowl is three seconds of tour")
	local busy
	up, busy = call(3000, true)
	check(up and not busy, "then the sign is up, and says the bowl is empty")
	for now = 3125, 39000, 125 do up = call(now, true) end
	check(up, "for as long as it is")
	up = call(39125, false)
	check(up, "a frame or two of a player is not yet a player")
	up = call(39600, false)
	check(not up, "a player takes it down within half a second")
	up, busy = call(40000, false)
	check(up and busy, "the call comes 40 s in, over a player, and asks the watcher in")
	check(call(54900, false) and not call(55000, false), "for 15 s")
	check(not call(159900, false) and call(160000, false), "and every two minutes")
end
do
	-- Due while the bowl may or may not be empty, it waits those three seconds out.
	local call = Shot.call(0)
	for now = 0, 38000, 125 do call(now, false) end
	check(not call(39000, true) and not call(40000, true) and not call(41000, true), "no call in the three seconds of doubt")
	local up, busy = call(42000, true)
	check(up and not busy, "then the empty bowl's sign")
end

-- The sign, in the room's small face.
do
	local function wide(text)
		local n = -1
		for _, code in utf8.codes(text) do n += (Baked.small[utf8.char(code)] or Baked.small["?"])[1] end
		return n
	end
	local plan = Shot.sign(wide)
	check(plan.W <= 240, "the sign is no wider than the stream's 240 dots: " .. plan.W)
	check(plan.said.y == 4 and plan.enter.y == 26 and plan.mark.y == 68 and plan.H == 112, "its rows, top down")
	for _, row in { plan.said, plan.enter, plan.mark } do check(row.x >= 4 and row.x + row.w <= plan.W - 4, "each row inside its edge") end
	for _, size in { { 720, 1280 }, { 800, 848 }, { 1600, 900 }, { 1080, 1920 } } do
		local u, left, top = Shot.place(plan.W, size[1], size[2])
		local column = Shot.column(size[1], size[2])
		check(u >= 1 and u % 1 == 0 and left >= (size[1] - column) / 2 and left + plan.W * u <= (size[1] + column) / 2, "whole pixels, and inside the column")
		check(top == math.round(size[2] * 0.13), "13% down")
	end
	check((Shot.place(plan.W, 720, 1280)) == 3 and (Shot.place(plan.W, 800, 848)) == 1, "three pixels to a dot on a 720 stream")

	-- Where the stream is live.
	local now = 1798850030
	local got = Live.read("tiktok 12 youtube 3 at 1798850000", now)
	check(got and got.tiktok == 12 and got.youtube == 3 and got.twitch == nil, "a line is read")
	check(Live.read("twitch ? at 1798850000", now).twitch == false, "a count not known is still live")
	check(Live.read("tiktok 12 at 1798849939", now) == nil and Live.read("tiktok 12 at 1798849940", now) ~= nil, "a line older than 90 s is no line")
	check(Live.read("tiktok 12 at 1798850200", now) == nil, "nor one from a clock far ahead")
	for _, bad in { "", "tiktok 12", "tiktok at 1798850000", "at 1798850000", "roblox 4 at 1798850000", "tiktok 12 tiktok 3 at 1798850000",
		"tiktok -1 at 1798850000", "tiktok 1.5 at 1798850000", "tiktok 12  youtube 3 at 1798850000", " tiktok 12 at 1798850000",
		"tiktok 12 youtube at 1798850000", "tiktok 1234567890 at 1798850000", "tiktok twelve at 1798850000", "tiktok 12 at now" } do
		check(Live.read(bad, now) == nil, "not a line: " .. bad)
	end
	check(Live.read(nil, now) == nil and Live.read(12, now) == nil and Live.read("tiktok 1 at 1798850000", nil) == nil, "only a string, against a clock")
	check(Live.count(0) == "0" and Live.count(9999) == "9999" and Live.count(10000) == "10K" and Live.count(999999) == "999K" and Live.count(2500000) == "2M" and Live.count(false) == "LIVE", "a count as the sign writes it")
	local row = Live.fit(got, plan.W, wide)
	check(row and #row.items == 2 and row.items[1].key == "tiktok" and row.items[1].word == "TikTok 12" and row.items[2].word == "YouTube 3", "the row: each service, its name and its count, in rax's order")
	check(row.h == 29 and row.w <= plan.W and row.items[1].x >= 0 and row.items[2].x == row.items[1].x + row.items[1].width + 5, "laid out left to right")
	check(row.items[2].x + row.items[2].width <= row.w and row.flag.x >= 0 and row.handle == row.flag.x + 27, "inside its own width")
	local four = Live.fit(Live.read("tiktok 12000 twitch 7 youtube ? instagram 44 at 1798850000", now), plan.W, wide)
	check(four and #four.items == 4 and four.items[1].word == "12K" and four.items[3].word == "LIVE", "four services go to marks and counts alone")
	check(Live.fit(nil, plan.W, wide) == nil and Live.fit(got, 40, wide) == nil, "no line, no row; and none wider than the sign")
	for _, service in Live.SERVICES do
		local mark = Live.MARKS[service[1]]
		check(#mark == 10, "a mark is ten rows")
		for _, line in mark do
			check(#line == 10, "of ten squares")
			for ch in line:gmatch("[^%.]") do check(Live.INKS[ch] ~= nil, "each in a known ink") end
		end
	end
end
return checks
