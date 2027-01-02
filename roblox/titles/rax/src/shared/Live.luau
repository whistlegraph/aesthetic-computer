-- 📡 Where the stream is live, and how many are watching, for the camera's sign (client/Drone.luau).
-- It is the row rax's own stream picture carries under its sign (rax/live-channels.mjs; drawn by
-- toolchain/tv/rax-live/live-overlay.mjs:151): a red LIVE flag and the handle, then each service that is
-- live as its hand-pixelled mark, its name and its count.
--
-- The game asks nothing of the web. The desk writes one line to the room's memory map (init.server.luau
-- `map`, Baked.map), as rax's server writes the weather, and the room reads it every EVERY seconds and puts
-- it on the shared folder as the attribute "Live" (server/Live.luau):
--   live-web     "tiktok 12 youtube 3 at 1798850000"
-- A service's name, then its count, a whole number, or "?" where the count is not known; and last the
-- moment it was written, in Unix seconds. Names and counts only: nothing of a person. A line more than
-- FRESH seconds old, or gone, or wrong in any way, is no line: nothing is live and no mark is drawn. A
-- number is never shown stale (the screen reads the stamp again each time it draws).
local Live = { KEY = "live-web", FRESH = 90, EVERY = 15, HANDLE = "@whistlegraph", FLAG = "bd1747" }

-- Each service: its key, its name and its ink, in rax's order (rax/live-channels.mjs:10, studio-platforms.mjs:2).
Live.SERVICES = {
	{ "tiktok", "TikTok", "8dffef" },
	{ "twitch", "Twitch", "d9beff" },
	{ "youtube", "YouTube", "ffb9c6" },
	{ "instagram", "Instagram", "ff9bd1" },
}
-- Their marks, ten squares by ten (rax/symbols.mjs:46-60), and the inks of their letters (symbols.mjs:10).
Live.INKS = { o = "ffffff", r = "ff5a5f", c = "41f8f9", v = "9146ff", k = "10131c", p = "ff78c8", m = "c34e77", a = "f2a34c" }
Live.MARKS = {
	youtube = { "..........", "..........", ".rrrrrrrr.", "rrrrorrrrr", "rrrroorrrr", "rrrrooorrr", "rrrroorrrr", ".rrrorrrr.", "..........", ".........." },
	twitch = { ".vvvvvvvvv", "vvooooooov", "vvookokoov", "vvookokoov", "vvooooooov", "vvoooooov.", "vvvvvoov..", "vvvvoov...", "..vvov....", "..vvv....." },
	instagram = { "..pppppp..", ".p......p.", "p......o.p", "p..oooo..p", "m.o....o.m", "m.o....o.m", "r..oooo..r", "r........r", ".a......a.", "..aaaaaa.." },
	tiktok = { ".....coo..", ".....coor.", ".....cooor", ".....co.ro", "..cc.cor.r", ".coo.cor..", "co.r.cor..", "co..coor..", ".ooooor...", "..rrrr...." },
}

local named = {}
for _, service in Live.SERVICES do named[service[1]] = true end

-- The line → { tiktok = 12, youtube = false … } (false: live, its count not known), or nil for no line.
-- `now` is Unix seconds.
function Live.read(line, now)
	if type(line) ~= "string" or #line > 120 or type(now) ~= "number" then return nil end
	local words, at = line:match("^(.+) at (%d+)$")
	if not words or #at > 12 then return nil end
	local age = now - tonumber(at)
	if age > Live.FRESH or age < -Live.FRESH then return nil end
	local counts, name, some = {}, nil, false
	for token in words:gmatch("[^ ]+") do
		if not name then
			if not named[token] or counts[token] ~= nil then return nil end
			name = token
		else
			if token == "?" then counts[name] = false
			elseif token:match("^%d+$") and #token <= 9 then counts[name] = tonumber(token)
			else return nil end
			name, some = nil, true
		end
	end
	-- (One space between words and none at the ends, as the desk writes it.)
	if name or not some or words:find("  ", 1, true) or words:sub(1, 1) == " " or words:sub(-1) == " " then return nil end
	return counts
end

-- A count as the sign writes it (rax/tiktok-ui.mjs:114), and "LIVE" where it is not known (live-channels.mjs:26).
function Live.count(n)
	if type(n) ~= "number" then return "LIVE" end
	return if n < 10000 then tostring(n) elseif n < 1000000 then math.floor(n / 1000) .. "K" else math.floor(n / 1000000) .. "M"
end

-- The row (rax/live-channels.mjs:36 sign, its "row" and its "compact"), in the sign's dots from its own top
-- left. `wide(text)` is a line's width in the small face, less its last gap (rax/paint.mjs:124 smallWidth).
-- → { w, h, flag = { x, w }, live = x, handle = x, items = { { key, word, ink, x } … } }; an item's mark is
-- at its x and 15 down, and its word 13 on and 2 further down. The flag is 12 high, its words 3 down.
function Live.sign(counts, compact, wide)
	local items, line = {}, -5
	for _, service in Live.SERVICES do
		local n = counts[service[1]]
		if n ~= nil then
			local count = Live.count(n)
			local word = if compact then count else service[2] .. " " .. count
			local item = { key = service[1], word = word, ink = service[3], width = 13 + wide(word) }
			table.insert(items, item)
			line += item.width + 5
		end
	end
	if #items == 0 then return nil end
	local header = 27 + wide(Live.HANDLE)
	local w = 8 + math.max(header, line)
	local start, x = math.floor((w - header) / 2), math.floor((w - line) / 2)
	for _, item in items do
		item.x = x
		x += item.width + 5
	end
	return { w = w, h = 29, flag = { x = start, w = 23 }, live = start + math.floor((23 - wide("LIVE")) / 2), handle = start + 27, items = items }
end

-- The row that fits a sign `width` dots across: the names and counts if they fit in 160, else the marks and
-- counts alone, and nothing if that is wider than the sign (rax/client.mjs:4020, live-overlay.mjs:185).
function Live.fit(counts, width, wide)
	if not counts then return nil end
	local row = Live.sign(counts, false, wide)
	if row and row.w > 160 then row = Live.sign(counts, true, wide) end
	return if row and row.w <= width then row else nil
end

return Live
