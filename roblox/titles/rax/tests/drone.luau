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

-- The court from above, a body's own view, and when the eye is cut to them.
do
	local s = Shot.overview(HALF)
	check(Shot.sane(s) and near(s.x, 0) and near(s.y, HALF * 1.72) and near(s.z, -HALF * 0.62) and s.focalLength == 14, "the overview is rax's: over the middle, 1.72 of the half up, 0.62 back, on 14 mm")
	check(near(s.lx, 0) and near(s.ly, 2) and near(s.lz, 0), "looking at a point 2 m over the drain")
	-- Every point of the rim, and of the court's floor, is inside the upright column (12 mm to the short side's edge, 16/9 of it up and down).
	local fx, fy, fz = s.lx - s.x, s.ly - s.y, s.lz - s.z
	local fl = hypot(fx, fy, fz)
	fx, fy, fz = fx / fl, fy / fl, fz / fl
	local rl = hypot(fz, -fx)
	local rx, rz = fz / rl, -fx / rl -- right, level
	local ux, uy, uz = -rz * fy, rz * fx - rx * fz, rx * fy -- up = right × forward
	for i = 0, 71 do
		local a = i / 72 * 2 * math.pi
		for _, ring in { { HALF, floorR(HALF) }, { 10.3, 0 }, { 0, 0 } } do
			local px, py, pz = ring[1] * math.sin(a) - s.x, ring[2] - s.y, ring[1] * math.cos(a) - s.z
			local depth = px * fx + py * fy + pz * fz
			local across, up = px * rx + pz * rz, px * ux + py * uy + pz * uz
			check(depth > 1 and math.abs(across) / depth < 12 / 14 and math.abs(up) / depth < 12 / 14 * 16 / 9, "the overview sees the whole court")
		end
	end
	-- A body's own view.
	for _, yaw in { 0, 40, 90, 180, -90, 725 } do
		local p = { x = 2, y = 1.7, z = -3, vx = 0, vy = 0, vz = 0, yaw = yaw }
		local v = Shot.pov(p)
		check(Shot.sane(v) and v.x == p.x and v.y == p.y and v.z == p.z, "a body's own view is from its eyes")
		check(near(v.lx - v.x, 8 * math.sin(math.rad(yaw)), 1e-9) and near(v.lz - v.z, 8 * math.cos(math.rad(yaw)), 1e-9) and near(v.ly, p.y), "along its yaw, level when its pitch is not known")
		check(near(2 * math.deg(math.atan(12 / v.focalLength)), 85), "through the player's own 85 degrees")
	end
	local up = Shot.pov({ x = 0, y = 1.7, z = 0, yaw = 0, lookPitch = 30 })
	check(near(up.ly - up.y, 4) and near(up.lz, 8 * math.cos(math.rad(30))), "and up or down with its pitch when it is")
	check(Shot.sane(Shot.pov({ x = 0, y = 1.7, z = 0, yaw = 0, lookPitch = 90 })) and Shot.sane(Shot.pov({ x = 0, y = 1.7, z = 0, yaw = 0, lookPitch = 0 / 0 })), "a pitch straight up, or one that is no number, is still a view")
	-- When: rax's lap of 36 s.
	local attract = Shot.attract()
	local cast = { [7] = true, [9] = true }
	check(attract(1000, -1, cast) == nil, "nobody, no rotation")
	local said = {}
	for ms = 0, 35900, 100 do
		local kind, lead = attract(5000 + ms, 7, cast)
		said[ms] = kind or "ring"
		if kind == "pov" then check(lead == 7, "the view is of whoever was filmed at the cut") end
	end
	check(said[0] == "ring" and said[11900] == "ring" and said[12000] == "ring" and said[17900] == "ring", "the ring for the first 18 s")
	check(said[18000] == "pov" and said[22900] == "pov", "the body's own view from 18 s to 23 s")
	check(said[23000] == "ring" and said[29900] == "ring", "the ring again to 30 s")
	check(said[30000] == "wide" and said[35900] == "wide", "the court from above from 30 s to 36 s")
	check(attract(5000 + 36000, 7, cast) == nil and attract(5000 + 36000 + 18000, 7, cast) == "pov", "and round again")
	-- The view stays with its body though the director moves on, and is finished over the bowl if the body goes.
	local kind, lead = attract(5000 + 36000 + 19000, 9, cast)
	check(kind == "pov" and lead == 7, "only borrowed at a cut")
	cast[7] = false
	check(attract(5000 + 36000 + 20000, 9, cast) == "wide", "a body that dies mid-view: the rest is over the bowl")
	cast[7] = true
	check(attract(5000 + 36000 + 21000, 9, cast) == "wide", "with no cutting back")
	check(attract(5000 + 36000 + 23000, 9, cast) == nil, "until the next cut")
	check(attract(80000, -1, cast) == nil and attract(80100, 9, cast) == nil and attract(80100 + 18000, 9, cast) == "pov", "an empty bowl starts the clock again")
	local back = Shot.attract()
	back(50000, 7, cast)
	check(back(40000, 7, cast) == nil, "a clock gone backwards is the ring")
	for _, now in { 0 / 0, math.huge, -math.huge } do
		local k = Shot.attract()(now, 7, cast)
		check(k == nil or k == "pov" or k == "wide", "and no clock at all still answers")
	end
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

-- 🧯 Hostile rooms. The frame's own chain (client/Drone.luau subjectShot: the director, the follow, the ring)
-- is run here over thousands of frames of people doing what people do and what they should not be able to,
-- and every frame must end, in a bounded number of steps, with nobody, or with a shot a camera can be set to.
do
	local walk = { inner = 14, outer = 16.4, y = 4.1, lip = 13.6 }
	local steps = 0
	local function counted(r) steps += 1 return floorR(r) end
	local function chain()
		local pick, station = Shot.director()
		local live, follow, attract = Shot.live(), Shot.follow(), Shot.attract()
		return function(raw, now)
			local bodies, members = {}, {}
			for seat, b in raw do
				if Shot.body(b) then
					bodies[seat] = b
					table.insert(members, { seat = seat, eligible = b.alive and not b.midlife, vx = b.vx, vy = b.vy, vz = b.vz })
				end
			end
			table.sort(members, function(a, b) return a.seat < b.seat end)
			local ghostOf = pick(members, now * 1000)
			station.subject = ghostOf
			local cast = {}
			for _, m in members do cast[m.seat] = m.eligible and bodies[m.seat] ~= nil end
			local view, lead = attract(now * 1000, if bodies[ghostOf] then ghostOf else -1, cast)
			local kept = follow(now * 1000, ghostOf, bodies, walk)
			if kept and kept.locked then return kept.shot, "follow" end
			if kept and ghostOf ~= -1 and bodies[ghostOf] and (bodies[ghostOf].swimming or hypot(bodies[ghostOf].x, bodies[ghostOf].z) > walk.outer) then return kept.shot, "sea" end
			local subject = if ghostOf ~= -1 then bodies[ghostOf] else nil
			if not subject then return nil, "nobody" end
			if view == "wide" then return Shot.overview(HALF), "wide" end
			if view == "pov" and bodies[lead] then return Shot.pov(bodies[lead]), "pov", bodies[lead] end
			return live(subject, (1728000 + now) % 86400, HALF, counted, nil, bodies, false, now, station), "ring"
		end
	end
	local function body(x, y, z, more)
		local b = { x = x, y = y, z = z, vx = 0, vy = 0, vz = 0, yaw = 0, alive = true, life = 1 }
		for key, value in more or {} do b[key] = value end
		return b
	end
	local nan, huge = 0 / 0, math.huge
	-- Each room is a function of the frame → seat → body.
	local rooms = {
		{ "one at the very middle of the mat, still", function() return { [11] = body(0, 1.5, 0) } end },
		{ "one on the bank", function() return { [11] = body(9, 1.5 + floorR(12.7), 9) } end },
		{ "one on the coping, looking out", function() return { [11] = body(0, 1.5 + 4.1, 13.9, { yaw = 0 }) } end },
		{ "one out past the rail, in the sea", function() return { [11] = body(0, -1, 22, { swimming = true }) } end },
		{ "one dropping in from 30 m at 22 m/s, again and again", function(f)
			local t = (f % 240) / 60
			local y = math.max(1.5, 31.5 - 22 * t)
			return { [11] = body(5.4, y, 0, { vy = if y > 1.5 then -22 else 0, skyEntry = y > 1.5, life = f // 240 }) }
		end },
		{ "one running rings, fast", function(f)
			local a = f / 40
			return { [11] = body(8 * math.sin(a), 1.5, 8 * math.cos(a), { vx = 12 * math.cos(a), vz = -12 * math.sin(a), yaw = math.deg(a) + 90 }) }
		end },
		{ "one who dies, lies, and comes back", function(f)
			local phase = f % 600
			return { [11] = body(3, 1.5, 3, { alive = phase < 200 or phase >= 400, midlife = phase >= 200 and phase < 400, life = if phase >= 400 then f // 600 + 100 else f // 600 }) }
		end },
		{ "one whose body comes and goes", function(f) return if f % 7 < 3 then {} else { [11] = body(2, 1.5, -2) } end },
		{ "two side by side, the very same place", function() return { [11] = body(1, 1.5, 1), [12] = body(1, 1.5, 1) } end },
		{ "two, one circling the other", function(f)
			local a = f / 25
			return { [11] = body(0, 1.5, 0), [12] = body(3 * math.sin(a), 1.5, 3 * math.cos(a), { vx = 7 * math.cos(a), vz = -7 * math.sin(a) }) }
		end },
		{ "two, one of them in the shop and so not there", function(f) return { [11] = body(4, 1.5, 0), [12] = if f % 300 < 150 then nil else body(-4, 1.5, 0) } end },
		{ "two who swap places every frame", function(f)
			local s = if f % 2 == 0 then 1 else -1
			return { [11] = body(6 * s, 1.5, 0), [12] = body(-6 * s, 1.5, 0) }
		end },
		{ "one that teleports across the bowl each frame", function(f) return { [11] = body(if f % 2 == 0 then 12 else -12, 1.5, 0) } end },
		{ "one with no number where its place should be", function(f) return { [11] = body(if f % 3 == 0 then nan else 2, 1.5, 2) } end },
		{ "one flung to nowhere and back", function(f) return { [11] = body(2, if f % 50 < 5 then huge else 1.5, 2, { vy = if f % 50 < 5 then -huge else 0 }) } end },
		{ "one whose speed is not a number", function(f) return { [11] = body(2, 1.5, 2, { vx = if f % 11 == 0 then nan else 1 }) } end },
		{ "one a kilometre under the sea", function() return { [11] = body(0, -1000, 0, { alive = false }) } end },
		{ "one spinning a thousand turns a second", function(f) return { [11] = body(3, 1.5, 3, { yaw = f * 6000 }) } end },
	}
	local FRAMES = 3000
	local kinds = {}
	for _, room in rooms do
		local frame, began, rings = chain(), os.clock(), 0
		steps = 0
		for f = 0, FRAMES do
			local shot, kind, whose = frame(room[2](f), 50 + f / 60)
			kinds[kind] = (kinds[kind] or 0) + 1
			-- A body's own view is from that living body's eyes this very frame, and the court from above is always the one place.
			if kind == "pov" and not (shot.x == whose.x and shot.y == whose.y and shot.z == whose.z and whose.alive and not whose.midlife) then error("a view from no living body's eyes, in: " .. room[1] .. " (frame " .. f .. ")") end
			if kind == "wide" and not (shot.x == 0 and shot.y == HALF * 1.72 and shot.z == -HALF * 0.62) then error("the overview has moved, in: " .. room[1]) end
			if shot ~= nil and not Shot.sane(shot) then error("not a shot a camera can be set to, in: " .. room[1] .. " (frame " .. f .. ", " .. kind .. ")") end
			if kind == "ring" then rings += 1 end
			if shot then
				local fov = Shot.fov(shot.focalLength, 800, 848)
				if not (fov >= 1 and fov <= 120) then error("no field of view, in: " .. room[1]) end
			end
		end
		check(true, room[1])
		-- (The ring asks the bowl's height sixteen times a frame and not once more: its only loops are counted ones.)
		check(steps == rings * 9, "a bounded number of steps a frame, in: " .. room[1])
		check(os.clock() - began < 2, "and no time to speak of (" .. FRAMES .. " frames), in: " .. room[1])
	end

	check((kinds.pov or 0) > 1000 and (kinds.wide or 0) > 1000 and (kinds.ring or 0) > 1000 and (kinds.follow or 0) > 100 and (kinds.sea or 0) > 100, "every kind of shot was taken in them: the ring, the fall, the sea, the body's own view and the court from above")
	check(not Shot.sane(Shot.pov(body(nan, 1.5, 2))) and type(Shot.overview(nan)) == "table" and not Shot.sane(Shot.overview(nan)), "a view from no place, or over no bowl, is no shot")

	-- What the makers do with bad numbers handed straight to them: no shot, and never a hang. A maker that
	-- has taken one is poisoned, which is why the screen makes it again (Drone.luau fresh).
	local live = Shot.live()
	local good = body(2, 1.5, 2)
	check(Shot.sane(live(good, 10, HALF, floorR, nil, {}, false, 10, { subject = 1 })), "a good body, a good shot")
	check(not Shot.sane(live(body(nan, 1.5, 2), 10.02, HALF, floorR, nil, {}, false, 10.02, { subject = 1 })), "a body with no place is no shot")
	check(not Shot.sane(live(good, 10.04, HALF, floorR, nil, {}, false, 10.04, { subject = 1 })), "and the maker that met it is spoiled")
	check(Shot.sane(Shot.live()(good, 10.06, HALF, floorR, nil, {}, false, 10.06, { subject = 1 })), "a new one is not")
	for _, t in { nan, huge, -huge, 1e300 } do
		local out = Shot.live()(good, t, HALF, floorR, nil, {}, false, 10, { subject = 1 })
		check(type(out) == "table", "a clock that is no clock still returns")
	end
	check(not Shot.sane(Shot.follow()(0, 1, { [1] = body(nan, nan, nan) }, walk).shot), "the follow of no place is no shot")
	check(not Shot.body(body(nan, 1, 1)) and not Shot.body(body(1, huge, 1)) and not Shot.body(body(1, 1, 1, { vx = nan })) and not Shot.body({}) and not Shot.body(nil) and Shot.body(good), "a body is numbers, all of them")
	check(not Shot.sane({ x = 1, y = 1, z = 1, lx = 1, ly = 1, lz = 1, focalLength = 30 }), "an eye on its own target is no shot")
	check(not Shot.sane({ x = 1, y = 1, z = 1, lx = 2, ly = 1, lz = 1, focalLength = nan }) and not Shot.sane({ x = huge, y = 1, z = 1, lx = 2, ly = 1, lz = 1, focalLength = 30 }) and not Shot.sane(nil), "nor one with a number missing, or out of the world")
	check(not Shot.sane({ x = 1, y = 1, z = 1, lx = 2, ly = 1, lz = 1, focalLength = 0 }) and Shot.sane({ x = 1, y = 1, z = 1, lx = 2, ly = 1, lz = 1, focalLength = 30 }), "nor with no lens")
	check(Shot.fov(nan, 800, 848) == 70 and Shot.fov(30, 0, 0) == 70 and Shot.fov(30, nan, 848) == 70 and Shot.fov(huge, 800, 848) == 70, "a lens or a window that is no number is an ordinary view")
	-- The director and the sign's clock with clocks that run backwards or not at all.
	local pick = Shot.director()
	for _, now in { 0, -5000, nan, huge, 100, 100, 100 } do
		local seat = pick({ { seat = 3, eligible = true, vx = nan, vy = 0, vz = 0 }, { seat = 4, eligible = true, vx = 0, vy = 0, vz = 0 } }, now)
		check(seat == 3 or seat == 4 or seat == -1, "the director always answers")
	end
	local call = Shot.call(0)
	for _, now in { 0, nan, -1, huge, 50 } do check(type((call(now, true))) == "boolean", "and so does the sign's clock") end
	-- The tour, handed a sea or a clock that is not a number, still returns.
	check(type(Shot.tour()(0, HALF, floorXZ, nil, function() return nan end)) == "table", "a tour over no water returns")
	for _, now in { nan, huge, -huge } do check(type(Shot.tour()(now, HALF, floorXZ, nil, function() return 0 end)) == "table", "and so does a tour at no time") end
end
return checks
