-- 📡 Where the stream is live and how many watch it, read for the room (shared/Live.luau says what the
-- line is). The desk writes it to the room's memory map with the Open Cloud key (../../viewers.mjs), and this
-- reads it every Live.EVERY seconds, in its own thread, and puts it on the shared folder as the attribute
-- "Live" for the camera's screen to draw from (client/Drone.luau). The game itself asks nothing of the web.
--   live-web     written by the desk, read here
-- A line that is gone, wrong or old takes the attribute away. A read that failed leaves what was there,
-- and the screen lets it go when its stamp is too old.
return function(Shared)
	local Live = require(Shared.Live)
	task.spawn(function()
		local map
		while true do
			pcall(function()
				map = map or game:GetService("MemoryStoreService"):GetSortedMap(require(Shared.Baked).map)
				local line = (map:GetAsync(Live.KEY))
				Shared:SetAttribute("Live", if Live.read(line, workspace:GetServerTimeNow()) then line else nil)
			end)
			task.wait(Live.EVERY)
		end
	end)
end
