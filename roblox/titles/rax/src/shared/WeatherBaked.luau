-- Made by weather.mjs from rax/cross-weather.mjs, rax/weather.mjs and rax/sky.mjs. Do not edit.
--   key       the item of the room's memory map that rax writes its reading to
--   fresh     seconds a line is believed
--   fields    a number of the line, in its order: its name, the least and the most it can be
--   clear     the sky with no reading · steps: the pictures of the sky in a day
return {
	key = "weather-web", fresh = 1500, steps = 480,
	fields = { { "rain", 0, 1 }, { "snow", 0, 1 }, { "cloud", 0, 1 }, { "wind", 0, 80 }, { "gust", 0, 80 }, { "from", 0, 360 }, { "rise", 0.1, 0.45 }, { "set", 0.55, 0.95 }, { "shift", -50400, 50400 }, { "at", 1000000000, 9000000000 } },
	clear = { rain = 0, snow = 0, cloud = 0, wind = 0, gust = 0, from = 270, rise = 0.25, set = 0.75 },
}
