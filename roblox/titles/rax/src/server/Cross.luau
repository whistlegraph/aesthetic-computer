-- 🤝 The trampoline's longest runs, traded with rax on the web (rax/cross-tricks.mjs), so each board shows
-- the other's, under where they were set.
--
-- Only counts cross, either way. No player's name or id leaves Roblox (README: rax ↔ Roblox), and a handle
-- from the web is an outside name, which Roblox's rules keep out of a game. So a row from the other side
-- is a number and nothing else, and it is called "web" here: a word, never an address.
--
-- Both ways go through the room's memory map (init.server.luau `map`, Baked.map). rax's server reads and
-- writes that map from outside, with the Open Cloud key. The game itself asks nothing of the web.
--   tricks-roblox   written here, read by rax's server
--   tricks-web      written by rax's server, read here
-- A line is "bounce 41 30 22; flip 5 4": a game, then its longest runs (Cross.line, Cross.read).
-- An item lives 45 days at most, so an unchanged line is written again each hour a server runs. In Studio
-- the map is Studio's own and nothing crosses. With no map to be had, nothing is shown and nothing breaks.
local Cross = {}

Cross.GAMES = { "bounce", "flip" } -- (trick-calls.mjs:15 TRICK_GAMES)
Cross.LEAST, Cross.MOST, Cross.ROWS = 2, 999, 3 -- (trick-calls.mjs:15, :19; scores.mjs:286)
Cross.KEYS = { web = "tricks-web", roblox = "tricks-roblox" }
Cross.WHERE = "web" -- what a row from rax is called on a screen here
local KEPT, EVERY, AGAIN = 3888000, 60, 3600 -- seconds an item lives, between reads or writes, before an unchanged line is written again

-- A row's count: the row itself, or the second of { who, count } (Scores.leaders). nil: not a run.
local function counted(row)
	local n = if type(row) == "table" then row[2] else row
	return if type(n) == "number" and n % 1 == 0 and n >= Cross.LEAST and n <= Cross.MOST then n else nil
end

-- { bounce = { 41, 30 }, flip = { { id, 5 } } } → "bounce 41 30; flip 5". The longer first, three a game,
-- and only the counts: whatever else a row holds stays here.
function Cross.line(rows)
	local parts = {}
	for _, name in Cross.GAMES do
		local counts = {}
		for _, row in (if type(rows) == "table" and type(rows[name]) == "table" then rows[name] else {}) do
			local n = counted(row)
			if n then table.insert(counts, n) end
		end
		table.sort(counts, function(a, b) return a > b end)
		if #counts > 0 then table.insert(parts, name .. " " .. table.concat(counts, " ", 1, math.min(Cross.ROWS, #counts))) end
	end
	return table.concat(parts, "; ")
end

-- A line, read back. → { bounce = { 41, 30, 22 }, flip = { 5, 4 } }
-- Anything that is not one of the games with whole counts in range is left out, so no word gets in.
function Cross.read(text)
	local rows = {}
	for _, name in Cross.GAMES do rows[name] = {} end
	if type(text) ~= "string" or #text > 200 then return rows end
	local seen = {}
	for part in text:gmatch("[^;]+") do
		local name, counts = nil, {}
		for token in part:gmatch("%S+") do
			if not name then
				name = token
			elseif token:match("^[1-9]%d?%d?$") then
				local n = counted(tonumber(token))
				if n then table.insert(counts, n) end
			end
		end
		if name and rows[name] and not seen[name] then
			seen[name] = true
			table.sort(counts, function(a, b) return a > b end)
			rows[name] = table.move(counts, 1, math.min(Cross.ROWS, #counts), 1, {})
		end
	end
	return rows
end

local theirs, asked = Cross.read(nil), -math.huge -- the web's rows as last read, and when they were asked for
local ours, sent, sentAt, wrote = {}, nil, -math.huge, -math.huge -- this side's rows, the line last written, and when
local found
local function map()
	if found then return found end
	pcall(function()
		local baked = require(game.ReplicatedStorage:WaitForChild("Rax").Baked)
		found = game:GetService("MemoryStoreService"):GetSortedMap(baked.map)
	end)
	return found
end

-- The web's line is read again when it is a minute old, behind whoever asked.
local function look()
	if os.clock() - asked < EVERY then return end
	asked = os.clock()
	task.spawn(function()
		local m = map()
		if not m then return end
		local ok, value = pcall(function() return (m:GetAsync(Cross.KEYS.web)) end)
		-- (A line that is gone reads as an empty board. A read that failed keeps the rows it had.)
		if ok then theirs = Cross.read(value) end
	end)
end

-- The web's longest runs of a game, as counts: { 41, 30, 22 }. Never waits: the rows last read.
function Cross.theirs(name)
	look()
	return theirs[name] or {}
end

-- This side's longest runs, handed over: { bounce = rows, flip = rows }, a row a count or { who, count }.
-- A game left out keeps the rows it had. Written no more than once a minute, and only the counts.
function Cross.ours(rows)
	look()
	if type(rows) ~= "table" then return end
	for _, name in Cross.GAMES do
		if type(rows[name]) == "table" then ours[name] = rows[name] end
	end
	local line, now = Cross.line(ours), os.clock()
	if line == "" or now - wrote < EVERY or (line == sent and now - sentAt < AGAIN) then return end
	wrote = now
	task.spawn(function()
		local m = map()
		if not m then return end
		if pcall(function() m:SetAsync(Cross.KEYS.roblox, line, KEPT) end) then sent, sentAt = line, now end
	end)
end

return Cross
