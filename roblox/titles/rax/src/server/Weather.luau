-- 🌧️ rax's weather, read for the room (shared/Weather.luau says what it is and how it is worked out).
-- rax's server writes its reading to the room's memory map (init.server.luau `map`, Baked.map) as one line
-- of numbers, after each asking, with the Open Cloud key (rax/cross-weather.mjs). This reads that line once
-- a minute, in its own thread, and puts it on the shared folder as the attribute "Weather" for every screen
-- to work the passing fronts out of. The game itself asks nothing of the web.
--   weather-web     written by rax's server, read here
-- Only a line that is ten numbers in their ranges, and not an old one, is handed on (Weather.read): a line
-- that is gone or wrong takes the attribute away, and the room has no weather. A read that failed leaves
-- what was there, and each screen lets it go when it is too old. In Studio the map is Studio's own, so there
-- is no line: put one on the folder by hand to see a sky.
-- (Where things are in rax would be another item of the map, with its own reader. This one is the weather's.)
local EVERY = 60 -- seconds between reads

return function(Shared)
	local Weather = require(Shared.Weather)
	task.spawn(function()
		local map
		while true do
			pcall(function()
				map = map or game:GetService("MemoryStoreService"):GetSortedMap(require(Shared.Baked).map)
				local line = (map:GetAsync(Weather.KEY))
				Shared:SetAttribute("Weather", if Weather.read(line, workspace:GetServerTimeNow()) then line else nil)
			end)
			task.wait(EVERY)
		end
	end)
end
