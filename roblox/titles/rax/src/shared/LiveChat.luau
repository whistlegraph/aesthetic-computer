-- 💬 What the stream's watchers say, for the camera's own picture (client/Drone.luau) and for nobody else:
-- no player in the room is sent a word of it (2027-01-01, @jeffrey: "adding the chat / tiktok chat
-- forwarding too").
--
-- In rax a watcher's comment comes into the room through the signed camera (rax/server.mjs:4017-4038,
-- toolchain/tv/rax-live/live-chat.mjs): cut to 140 letters, one each 700 ms, the same words not twice in
-- two minutes, checked by the room's filter before anybody has them (rax/server.mjs:2599), and shown in
-- the chat's lines for 14 seconds with its service's mark before it (rax/client.mjs:1833,
-- rax/chat-label.mjs:34-42). What is NOT rax's here, and why:
--   no name      rax writes "@name" after the mark. Roblox keeps "usernames and handles not linked to
--                Roblox" out of a game (its Community Standards, Sharing Personal Information), so a line
--                here is the mark and the words.
--   no way off   the desk sends no line that names an address, another service or a number (../../chat.mjs).
--   its filter   every line is checked by Roblox's own filter on the server, as words from outside must
--                be (server/LiveChat.luau). A line it will not pass, or wrote over any word of, is not shown.
--   the camera   rax's stream picture draws no chat (live-overlay.mjs:315 "Never re-enable the normal chat
--                HUD"; rax/server.mjs:2610): its room does, for the people in it. Here it is the other way
--                about: the room's people are players of Roblox, and words from outside are kept from them.
--   not spoken   rax reads a comment out (live-voice.mjs). This camera has no voice.
--
-- The game asks nothing of the web. The desk writes the last few lines as one item in the room's memory
-- map (Baked.map), beside the viewers' (shared/Live.luau), and keeps it 60 seconds:
--   live-chat    "k3f9a1 1798850000 tiktok nice kickflip\n…"
-- Each line: an id, the moment it was written in Unix seconds, its service, and the words.
local LiveChat = {
	KEY = "live-chat", FRESH = 60,
	EVERY = 3, -- the room reads the item this often, and only while a camera is in and the stream is live
	PACE = 6, -- and asks Roblox's filter at most this often, all the new lines in one asking
	LATE = 20, -- a line older than this when first read is an old backlog, and is not replayed (live-chat.mjs:87)
	LINES = 6, -- (rax/stream-wall.mjs:7 WALL_LINES)
	SHOWN = 14, -- seconds a line stays (rax/client.mjs:1833 CHAT_SHOWN_MS)
	LONGEST = 140, -- (rax/server.mjs:4023)
	ROWS = 2, -- a long line is two rows and "..." (rax/chat-label.mjs:73)
	PITCH = 9, -- dots from one row to the next (live-overlay.mjs:384)
	MARK = 12, SPACE = 3, -- the mark's room before the words, and the gap after it (rax/chat-label.mjs:42)
	FOOT = 0.58, -- the lines stand on this much of the picture's height, over the stream app's own chat
	GAP = " | ",
}
local SERVICES = { tiktok = true }

-- The item → its lines, oldest first: { { id, at, service, text } … }. A line that is wrong in any way is
-- no line. `now` is Unix seconds.
function LiveChat.read(value, now)
	local lines = {}
	if type(value) ~= "string" or #value > 4000 or type(now) ~= "number" then return lines end
	for row in value:gmatch("[^\n]+") do
		if #lines >= 16 then break end
		local id, at, service, text = row:match("^(%w+) (%d+) (%l+) (.+)$")
		local long = text and utf8.len(text)
		if id and #id <= 12 and #at <= 12 and SERVICES[service] and long and long <= LiveChat.LONGEST
			and not text:find("[%c|#]") and math.abs(now - tonumber(at)) <= LiveChat.FRESH then
			table.insert(lines, { id = id, at = tonumber(at), service = service, text = text })
		end
	end
	return lines
end

-- → new(id): true the first time an id is met, false after. The last `keep` ids are remembered.
function LiveChat.seen(keep)
	keep = keep or 64
	local has, order = {}, {}
	return function(id)
		if has[id] then return false end
		has[id] = true
		table.insert(order, id)
		if #order > keep then has[table.remove(order, 1)] = nil end
		return true
	end
end

-- Is a line met for the first time still news? (`now` in Unix seconds.)
function LiveChat.due(line, now) return now - line.at <= LiveChat.LATE end

-- The words as this room's small face can draw them: the letters it has (space to "~"), single spaces,
-- LONGEST at most. → nil where nothing of a word is left.
function LiveChat.plain(text)
	if type(text) ~= "string" or not utf8.len(text) then return nil end
	local out = {}
	for _, code in utf8.codes(text) do
		table.insert(out, if code >= 32 and code <= 126 then string.char(code) else " ")
		if #out >= 4 * LiveChat.LONGEST then break end
	end
	local words = table.concat(out):gsub("%s+", " "):match("^ ?(.-) ?$"):sub(1, LiveChat.LONGEST):match("^(.-) ?$")
	return if words:find("%w") then words else nil
end

-- Lines are checked together, in one asking of the filter: joined by GAP, and taken apart after.
function LiveChat.join(lines)
	local texts = {}
	for _, line in lines do table.insert(texts, line.text) end
	return table.concat(texts, LiveChat.GAP)
end
-- What the filter gave back for `n` lines → { words or false … }, a line it wrote over any word of
-- ("#") being false; or nil where it did not come back as `n` lines, and then none is shown.
function LiveChat.split(checked, n)
	if type(checked) ~= "string" then return nil end
	local parts = {}
	for part in (checked .. "|"):gmatch("([^|]*)|") do table.insert(parts, part) end
	if #parts ~= n then return nil end
	for i, part in parts do parts[i] = if part:find("#", 1, true) then false else LiveChat.plain(part) or false end
	return parts
end

-- The words in rows no wider than `room` dots, broken at spaces, and a word wider than a row broken
-- where it must be (rax/chat-label.mjs:51-70). More than ROWS rows are ROWS, the last ending "..."
-- (chat-label.mjs:73-86). `wide(text)` is a text's width in dots.
function LiveChat.rows(text, room, wide)
	local rows, row = {}, ""
	for word in text:gmatch("[^ ]+") do
		local with = if row == "" then word else row .. " " .. word
		if wide(with) <= room then
			row = with
		else
			if row ~= "" then table.insert(rows, row) end
			row = ""
			for at = 1, #word do
				local letter = word:sub(at, at)
				if row ~= "" and wide(row .. letter) > room then
					table.insert(rows, row)
					row = ""
				end
				row ..= letter
			end
		end
	end
	if row ~= "" then table.insert(rows, row) end
	if #rows > LiveChat.ROWS then
		local last = rows[LiveChat.ROWS]
		while #last > 0 and wide(last .. "...") > room do last = last:sub(1, -2) end
		rows = { table.unpack(rows, 1, LiveChat.ROWS - 1) }
		table.insert(rows, (last:match("^(.-) *$")) .. "...")
	end
	return rows
end

-- The lines to draw now, standing on the stack's foot, the newest lowest. `said` is what the camera has
-- been given, oldest first: { { id, service, text, at } … }, `at` and `now` on one clock, in seconds.
-- `width` and `high` are the room there is, in dots. A line that would stand above `high` is not drawn,
-- nor any older. → { h, key, lines = { { id, service, y, rows } … } } top down, y from the stack's top;
-- or nil for nothing to draw.
function LiveChat.stack(said, now, width, high, wide)
	local room = width - LiveChat.MARK - LiveChat.SPACE
	if room < 24 then return nil end
	local lines, h = {}, 0
	for i = #said, 1, -1 do
		local line = said[i]
		if #lines >= LiveChat.LINES then break end
		if now - line.at < LiveChat.SHOWN and now >= line.at then
			-- (A line's rows are worked out once for a width and kept on the line.)
			if line.room ~= room then line.rows, line.room = LiveChat.rows(line.text, room, wide), room end
			local rows = line.rows
			local tall = math.max(#rows * LiveChat.PITCH, LiveChat.MARK) + 2
			if #rows == 0 then continue end
			if h + tall > high then break end
			h += tall
			table.insert(lines, 1, { id = line.id, service = line.service, rows = rows, tall = tall })
		end
	end
	if #lines == 0 then return nil end
	local y, key = 0, ""
	for _, line in lines do
		line.y = y
		y += line.tall
		key ..= line.id .. ";"
	end
	return { h = h, key = key, lines = lines }
end

return LiveChat
