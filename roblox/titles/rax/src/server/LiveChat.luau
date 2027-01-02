-- 💬 What the stream's watchers say, read for the room's camera and given to it alone (shared/LiveChat.luau
-- says what a line is and what of rax's is kept). The desk writes the lines to the room's memory map with
-- the Open Cloud key (../../chat.mjs); the game itself asks nothing of the web.
--   live-chat    written by the desk, read here
-- It is read every LiveChat.EVERY seconds, and only while a camera is in the room and the desk's "Live"
-- line is fresh (server/Live.luau): with no stream, nothing is read and nothing is asked of the filter.
--
-- Words from outside are nobody's here, and Roblox checks words as somebody's who is in the server: they
-- are checked as the camera's own, for it is the one screen they are for, and in the form for words
-- everybody may see, which is the strictest. New lines are checked together, in one asking, at most once
-- each LiveChat.PACE seconds. A check that fails, or does not come back as the lines it was given, shows
-- none of them, and is not asked again. A line Roblox wrote over any word of is not shown.
--
-- A line goes to a camera by the event "LiveChat", fired to that one account. It is never an attribute,
-- a value or anything else another screen is sent.
return function(Shared)
	local LiveChat, Live, Cameras = require(Shared.LiveChat), require(Shared.Live), require(Shared.Cameras)
	local Players, Text = game:GetService("Players"), game:GetService("TextService")
	local send = Instance.new("RemoteEvent")
	send.Name, send.Parent = "LiveChat", Shared
	task.spawn(function()
		local map, new, waiting, asked = nil, LiveChat.seen(), {}, -math.huge
		while true do
			task.wait(LiveChat.EVERY)
			pcall(function()
				local camera
				for _, player in Players:GetPlayers() do
					if Cameras.is(player) then camera = player break end
				end
				local now = workspace:GetServerTimeNow()
				if not camera or not Live.read(Shared:GetAttribute("Live"), now) then
					table.clear(waiting)
					return
				end
				map = map or game:GetService("MemoryStoreService"):GetSortedMap(require(Shared.Baked).map)
				for _, line in LiveChat.read((map:GetAsync(LiveChat.KEY)), now) do
					if new(line.id) and LiveChat.due(line, now) and #waiting < LiveChat.LINES then table.insert(waiting, line) end
				end
				if #waiting == 0 or os.clock() - asked < LiveChat.PACE then return end
				local lines = waiting
				waiting, asked = {}, os.clock()
				local ok, checked = pcall(function()
					return Text:FilterStringAsync(LiveChat.join(lines), camera.UserId):GetNonChatStringForBroadcastAsync()
				end)
				local words = if ok then LiveChat.split(checked, #lines) else nil
				if not words or camera.Parent ~= Players then return end
				for i, line in lines do
					if words[i] then send:FireClient(camera, line.id, line.service, words[i]) end
				end
			end)
		end
	end)
end
