-- 🌧️ rax's weather, as the room works it out (rax/weather.mjs, rax/sky.mjs, rax/air.mjs).
-- What falls over Los Angeles falls in rax, and so here. rax's server keeps a reading of it, asked every ten
-- minutes (rax/server.mjs askWeather), and writes that reading as one line of numbers to the room's memory
-- map (rax/cross-weather.mjs). server/Weather.luau reads the line and hands it to every screen as an
-- attribute. Nothing more is sent: the fronts and gusts that pass over a reading are worked out here from
-- the reading and the clock, as each page of rax works them out (weather.mjs:53 weatherAt).
--
-- The clock is whole seconds since 1970, the server's (Weather.now). rax counts the same seconds
-- (client.mjs `second`, from its roomUTC; match.mjs:280), so a front is over both at once. (The tide's clock
-- is the same one less a day in 2026, because rax's tide counts from that day: shared/Tide.luau.)
--
-- A line is "0.2 0 0.75 3.1 6.2 270 0.2882 0.7035 -28800 1798800000":
--   rain snow cloud   0 to 1 (weather.mjs:12)
--   wind gust         metres a second · from: the bearing the wind comes from
--   rise set          the sunrise and sunset there, as shares of the day (sky.mjs:36 sunTimes)
--   shift             Los Angeles's clock less UTC, in seconds: the room cannot ask what the hour is there
--   at                when rax wrote the line, in seconds since 1970
-- Lengths are rax's metres, and x and z are rax's (its z is Roblox's -z).
local Baked = if script then require(script.Parent.WeatherBaked) else require("./WeatherBaked") -- (made by weather.mjs)
local Weather = { KEY = Baked.key, FRESH = Baked.fresh, FIELDS = Baked.fields, CLEAR = Baked.clear, STEPS = Baked.steps }
local TURN = 2 * math.pi

-- A line, read: { rain = …, at = … }, or nil. Ten plain numbers, each in its range, or nothing, so no word
-- gets in. With `now` (seconds since 1970) a line older than FRESH, or from five minutes ahead, is nothing too.
function Weather.read(text, now)
	if type(text) ~= "string" or #text > 120 then return nil end
	local reading, count = {}, 0
	for token in text:gmatch("[^ ]+") do
		count += 1
		local field = Weather.FIELDS[count]
		if not field then return nil end
		local whole, part = token:match("^%-?(%d+)$"), nil
		if not whole then whole, part = token:match("^%-?(%d+)%.(%d+)$") end
		if not whole or #whole > 10 or (part and #part > 4) then return nil end
		local n = tonumber(token)
		if not n or n ~= n or n < field[2] or n > field[3] then return nil end
		reading[field[1]] = n
	end
	-- (One space between two numbers and none at the ends, as rax writes it.)
	if count ~= #Weather.FIELDS or #text ~= select(2, text:gsub("[^ ]", "")) + count - 1 then return nil end
	if now and (now - reading.at > Weather.FRESH or reading.at - now > 300) then return nil end
	return reading
end

-- A reading under the fronts passing at a second (weather.mjs:53-65 weatherAt, number for number).
function Weather.at(base, seconds)
	local front = 0.5 + 0.30 * math.sin(seconds * TURN / 211) + 0.20 * math.sin(seconds * TURN / 389)
	local gust = 0.5 + 0.5 * math.sin(seconds * TURN / 43)
	local cloud = math.clamp(base.cloud * (0.65 + 0.35 * front) + 0.28 * front, 0, 1)
	local shower = math.max(0, (front - 0.60) / 0.40) * cloud
	local wind = base.wind * (0.8 + 0.4 * front) + 2.5 * front
	local out = table.clone(base)
	out.cloud, out.wind = cloud, wind
	out.gust = math.max(wind, base.gust * (0.8 + 0.4 * gust) + 2 * front)
	out.from = (base.from + 18 * math.sin(seconds * TURN / 307) + 360) % 360
	out.snow = math.clamp(base.snow * (0.75 + 0.25 * front), 0, 1)
	out.rain = if base.snow ~= 0 then 0 else math.clamp(base.rain * (0.75 + 0.25 * front) + 0.5 * shower, 0, 1)
	return out
end

-- Where the wind blows to, from the bearing it comes from: rax's x (east) and z (north) (air.mjs:23 heading).
function Weather.heading(weather)
	local to = math.rad((weather.from or 270) + 180)
	return math.sin(to), math.cos(to)
end

-- The place's own clock at a second, 0 (midnight) to 1 (sky.mjs:28 clock, with the line's shift for its zone).
function Weather.clock(seconds, shift) return ((seconds + shift) % 86400) / 86400 end
-- The sky's hour: 0.25 is sunrise and 0.75 sunset, whenever the sun truly rises and sets there (sky.mjs:39 skyOf).
function Weather.sky(c, rise, set)
	if c < rise then return 0.25 * c / rise end
	if c < set then return 0.25 + 0.5 * (c - rise) / (set - rise) end
	return 0.75 + 0.25 * (c - set) / (1 - set)
end
-- Which of the day's pictures an hour of the sky is: one every three minutes (sky.mjs:14, :41 stepOf).
function Weather.step(phase) return math.floor(phase * Weather.STEPS) % Weather.STEPS end

-- Whole seconds since 1970, by the server's clock, which every screen in the room shares.
function Weather.now() return math.floor(workspace:GetServerTimeNow()) end

return Weather
