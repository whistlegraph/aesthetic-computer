-- 💓 The frame rate players get, by what they play on, and what the room was doing when it fell.
--
-- Each screen counts its own frames and sends a summary of about thirty seconds (client/Pulse.luau).
-- Here a summary is checked, and then:
--   1. logged with Roblox's own analytics as three custom events (Creator Hub, Analytics, Explore):
--        Pulse       the mean frames a second
--        PulseLow    the 1% low: the rate of the slowest hundredth of the frames
--        PulseSlow   the percent of frames that took over 33 ms
--      each with three fields: what is played on, a band of the mean, and the room at the worst second
--      of a summary that fell ("steady" otherwise). At most 5 x 7 x 169 values, inside Roblox's 8,000.
--   2. added to this server's sums for each kind of device, written to the room's memory map
--      (init.server.luau `map`, Baked.map) as one line of numbers, no more than once a minute:
--        pulse-roblox-<server>   "1 <version> <since> <at>; <device> <n> <mean> <low> <lowest> <frames>
--                                 <over33> <over50> <falls> <room> <count> ...; <device> ..."
--      The desk reads it with the Open Cloud key (roblox/titles/pulse.mjs). No name and no id is in it.
--   3. for the room's owner alone (the account that owns the game, or the owner of the group that does),
--      that one player's last twenty summaries are kept in a line of their own, written as each comes:
--        pulse-owner             "1; <at> <version> <device> <mean> <low> <worst> <over33> <over50>
--                                 <wide> <high> <quality> <room>; ..."      (over33, over50: in a thousand)
--      It holds no name or id either: it is the owner's by what it is. Nobody else has a line.
-- A room is "<tide>+z<zombies>+h<heads>+<scheme>+<view>", as "oil-in+z6+h0+practice+first". In the sums the
-- counts are bands (0, 1, 6, 16: that many or more); in the owner's line they are the counts.
-- An item lives two days. In Studio the map is Studio's own and analytics takes nothing. With no map or
-- no analytics, nothing is written and nothing breaks.
local Pulse = {}

Pulse.DEVICES = { "PlayStation", "Xbox", "computer", "gamepad", "phone" } -- (shared/Wire.luau devices)
Pulse.TIDES = { "dry", "in", "full", "out", "oil-in", "oil-full", "oil-out" } -- (client/Pulse.luau tide)
Pulse.SCHEMES = { "practice", "flying-heads", "obby" } -- (server/Scheme.luau LIST); any other is "other"
Pulse.VIEWS = { "first", "third" }
Pulse.KEYS = { servers = "pulse-roblox", owner = "pulse-owner" }
Pulse.GAP = 10 -- seconds between a player's summaries, at the least
Pulse.FALL = 0.75 -- a summary fell when its worst second ran under this much of its mean
Pulse.ROOMS, Pulse.TOP, Pulse.KEPT_OWNER = 40, 3, 20 -- rooms counted for a device, rooms written, owner's summaries kept
local KEPT, EVERY = 172800, 60 -- seconds an item lives, and between writes of the sums

local function set(list)
	local out = {}
	for _, name in list do out[name] = true end
	return out
end
local DEVICE, TIDE, SCHEME, VIEW = set(Pulse.DEVICES), set(Pulse.TIDES), set(Pulse.SCHEMES), set(Pulse.VIEWS)
local function real(n, least, most) return type(n) == "number" and n == n and n >= least and n <= most end
local function whole(n, least, most) return real(n, least, most) and n % 1 == 0 end
local function tenth(n) return math.floor(n * 10 + 0.5) / 10 end

-- What a screen sent → a summary that can be trusted, or nil. The mean is worked out here.
function Pulse.check(raw)
	if type(raw) ~= "table" then return nil end
	if not (type(raw.device) == "string" and DEVICE[raw.device]) then return nil end
	if not (type(raw.tide) == "string" and TIDE[raw.tide]) or not (type(raw.view) == "string" and VIEW[raw.view]) then return nil end
	if type(raw.scheme) ~= "string" or #raw.scheme > 32 then return nil end
	if not real(raw.secs, 5, 60) or not whole(raw.frames, 1, 60 * 480) then return nil end
	local mean = raw.frames / raw.secs
	if mean < 1 or mean > 480 then return nil end
	if not whole(raw.f33, 0, raw.frames) or not whole(raw.f50, 0, raw.f33) then return nil end
	if not real(raw.low, 0, 1000) or not real(raw.worst, 0, 1000) then return nil end
	if not whole(raw.w, 64, 16384) or not whole(raw.h, 64, 16384) or not whole(raw.q, 0, 10) then return nil end
	if not whole(raw.zombies, 0, 999) or not whole(raw.heads, 0, 999) then return nil end
	return {
		device = raw.device, secs = raw.secs, frames = raw.frames, f33 = raw.f33, f50 = raw.f50,
		mean = tenth(mean), low = tenth(math.min(raw.low, mean)), worst = tenth(math.min(raw.worst, mean)),
		w = raw.w, h = raw.h, q = raw.q, tide = raw.tide, zombies = raw.zombies, heads = raw.heads,
		scheme = if SCHEME[raw.scheme] then raw.scheme else "other", view = raw.view,
	}
end

function Pulse.fell(sample) return sample.worst < Pulse.FALL * sample.mean end

-- 57.3 → "45-59". Seven bands, for the analytics field.
function Pulse.band(fps)
	return if fps < 20 then "under 20" elseif fps < 30 then "20-29" elseif fps < 45 then "30-44" elseif fps < 60 then "45-59"
		elseif fps < 90 then "60-89" elseif fps < 120 then "90-119" else "120 up"
end
-- 7 → 6: a count's band is its least count.
function Pulse.some(n) return if n >= 16 then 16 elseif n >= 6 then 6 elseif n >= 1 then 1 else 0 end

-- The room at a summary's worst second, as one word. `banded`: the counts as bands.
function Pulse.room(sample, banded)
	local z, h = sample.zombies, sample.heads
	if banded then z, h = Pulse.some(z), Pulse.some(h) end
	return string.format("%s+z%d+h%d+%s+%s", sample.tide, z, h, sample.scheme, sample.view)
end
-- A room word, or nil if it is not one.
local function isRoom(word)
	local tide, z, h, scheme, view = tostring(word):match("^([%l%-]+)%+z(%d%d?%d?)%+h(%d%d?%d?)%+([%l%-]+)%+(%l+)$")
	return if tide and TIDE[tide] and (SCHEME[scheme] or scheme == "other") and VIEW[view] then word else nil
end

-- The three analytics fields of a summary: the device, the band, and the room if it fell.
function Pulse.fields(sample)
	local crowd = sample.zombies + sample.heads
	local what = if Pulse.fell(sample)
		then string.format("%s %s %s %s", sample.tide, if crowd >= 6 then "crowd" elseif crowd >= 1 then "few" else "empty", sample.scheme, sample.view)
		else "steady"
	return sample.device, Pulse.band(sample.mean), what
end

-- A summary, added to the sums of its device. sums: { [device] = { n, mean, low, lowest, frames, f33, f50, falls, rooms } }
function Pulse.add(sums, sample)
	local s = sums[sample.device]
	if not s then
		s = { n = 0, mean = 0, low = 0, lowest = math.huge, frames = 0, f33 = 0, f50 = 0, falls = 0, rooms = {}, kinds = 0 }
		sums[sample.device] = s
	end
	s.n += 1
	s.mean += sample.mean
	s.low += sample.low
	s.lowest = math.min(s.lowest, sample.worst)
	s.frames += sample.frames
	s.f33 += sample.f33
	s.f50 += sample.f50
	if not Pulse.fell(sample) then return end
	s.falls += 1
	local room = Pulse.room(sample, true)
	if not s.rooms[room] then
		if s.kinds >= Pulse.ROOMS then return end
		s.kinds += 1
	end
	s.rooms[room] = (s.rooms[room] or 0) + 1
end

-- The sums → the line. Devices in Pulse.DEVICES' order, each with the rooms it fell in most.
function Pulse.line(sums, version, since, at)
	local parts = { string.format("1 %d %d %d", version, since, at) }
	for _, device in Pulse.DEVICES do
		local s = sums[device]
		if s and s.n > 0 then
			local rooms = {}
			for room, count in s.rooms do table.insert(rooms, { room, count }) end
			table.sort(rooms, function(a, b) return if a[2] ~= b[2] then a[2] > b[2] else a[1] < b[1] end)
			local words = { string.format("%s %d %.1f %.1f %.1f %d %d %d %d", device, s.n, s.mean / s.n, s.low / s.n, s.lowest, s.frames, s.f33, s.f50, s.falls) }
			for i = 1, math.min(Pulse.TOP, #rooms) do table.insert(words, rooms[i][1] .. " " .. rooms[i][2]) end
			table.insert(parts, table.concat(words, " "))
		end
	end
	return table.concat(parts, "; ")
end

local function split(text, pattern)
	local out = {}
	for part in text:gmatch(pattern) do table.insert(out, part) end
	return out
end
local function number(word, pattern) return if type(word) == "string" and word:match(pattern) then tonumber(word) else nil end
local WHOLE, TENTH = "^%d%d?%d?%d?%d?%d?%d?%d?%d?%d?$", "^%d%d?%d?%d?%.%d$"

-- A line, read back. → { version, since, at, devices = { [device] = { n, mean, low, lowest, frames, f33,
-- f50, falls, rooms = { { room, count }, … } } } }, or nil. A device or room that is not one is left out.
function Pulse.read(text)
	if type(text) ~= "string" or #text > 2000 then return nil end
	local parts = split(text, "[^;]+")
	local head = split(parts[1] or "", "%S+")
	local version, since, at = number(head[2], WHOLE), number(head[3], WHOLE), number(head[4], WHOLE)
	if head[1] ~= "1" or #head ~= 4 or not (version and since and at) then return nil end
	local out = { version = version, since = since, at = at, devices = {} }
	for i = 2, #parts do
		local w = split(parts[i], "%S+")
		local s = {
			n = number(w[2], WHOLE), mean = number(w[3], TENTH), low = number(w[4], TENTH), lowest = number(w[5], TENTH),
			frames = number(w[6], WHOLE), f33 = number(w[7], WHOLE), f50 = number(w[8], WHOLE), falls = number(w[9], WHOLE), rooms = {},
		}
		if DEVICE[w[1]] and not out.devices[w[1]] and s.n and s.mean and s.low and s.lowest and s.frames and s.f33 and s.f50 and s.falls then
			for j = 10, math.min(#w, 8 + 2 * Pulse.TOP), 2 do
				local room, count = isRoom(w[j]), number(w[j + 1], WHOLE)
				if room and count then table.insert(s.rooms, { room, count }) end
			end
			out.devices[w[1]] = s
		end
	end
	return out
end

-- A summary as the owner's line keeps it: { at, version, device, mean, low, worst, over33, over50, w, h, q, room }.
function Pulse.owned(at, version, s)
	return {
		at = at, version = version, device = s.device, mean = s.mean, low = s.low, worst = s.worst,
		over33 = math.floor(1000 * s.f33 / s.frames + 0.5), over50 = math.floor(1000 * s.f50 / s.frames + 0.5),
		w = s.w, h = s.h, q = s.q, room = Pulse.room(s, false),
	}
end

-- The owner's summaries, oldest first → their line. Only the last twenty.
function Pulse.ownerLine(kept)
	local parts = { "1" }
	for i = math.max(1, #kept - Pulse.KEPT_OWNER + 1), #kept do
		local s = kept[i]
		table.insert(parts, string.format("%d %d %s %.1f %.1f %.1f %d %d %d %d %d %s", s.at, s.version, s.device, s.mean, s.low, s.worst, s.over33, s.over50, s.w, s.h, s.q, s.room))
	end
	return table.concat(parts, "; ")
end

-- The owner's line, read back: the same summaries, oldest first, or nil. One that is not whole is left out.
function Pulse.readOwner(text)
	if type(text) ~= "string" or #text > 4000 then return nil end
	local parts = split(text, "[^;]+")
	if (parts[1] or ""):match("^%s*(.-)%s*$") ~= "1" then return nil end
	local out = {}
	for i = 2, #parts do
		local w = split(parts[i], "%S+")
		local s = {
			at = number(w[1], WHOLE), version = number(w[2], WHOLE), device = if DEVICE[w[3]] then w[3] else nil,
			mean = number(w[4], TENTH), low = number(w[5], TENTH), worst = number(w[6], TENTH),
			over33 = number(w[7], WHOLE), over50 = number(w[8], WHOLE), w = number(w[9], WHOLE),
			h = number(w[10], WHOLE), q = number(w[11], WHOLE), room = isRoom(w[12]),
		}
		if #w == 12 and s.at and s.version and s.device and s.mean and s.low and s.worst and s.over33 and s.over50 and s.w and s.h and s.q and s.room then
			table.insert(out, s)
		end
	end
	return out
end

-- The room's half: the event the screens send on, the sums, the analytics and the two lines.
function Pulse.start(shared)
	local Players, Run = game:GetService("Players"), game:GetService("RunService")
	local event = Instance.new("RemoteEvent")
	event.Name, event.Parent = "Pulse", shared
	local server = if game.JobId == "" then "studio" else game.JobId:sub(1, 8)
	local map
	pcall(function() map = game:GetService("MemoryStoreService"):GetSortedMap(require(shared.Baked).map) end)
	local analytics
	if not Run:IsStudio() then pcall(function() analytics = game:GetService("AnalyticsService") end) end
	local fields
	pcall(function()
		local keys = Enum.AnalyticsCustomFieldKeys
		fields = { keys.CustomField01.Name, keys.CustomField02.Name, keys.CustomField03.Name }
	end)

	local sums, since, changed = {}, os.time(), false
	local last, owns = setmetatable({}, { __mode = "k" }), setmetatable({}, { __mode = "k" })
	local kept -- the owner's summaries, begun from the line a server before this one left

	-- Is this the room's owner? Asked once for each player. A group's owner is its rank 255.
	local function owner(player)
		if owns[player] == nil then
			owns[player] = false
			pcall(function()
				if game.CreatorType == Enum.CreatorType.User then
					owns[player] = player.UserId == game.CreatorId
				elseif game.CreatorType == Enum.CreatorType.Group then
					owns[player] = player:GetRankInGroupAsync(game.CreatorId) == 255
				end
			end)
		end
		return owns[player]
	end

	local function write()
		if not map or not changed then return end
		changed = false
		local line = Pulse.line(sums, game.PlaceVersion, since, os.time())
		if not pcall(function() map:SetAsync(Pulse.KEYS.servers .. "-" .. server, line, KEPT) end) then changed = true end
	end

	event.OnServerEvent:Connect(function(player, raw)
		pcall(function()
			local now = os.clock()
			if player:GetAttribute("Camera") then return end -- (🎥 the room's camera is no player's device: shared/Cameras.luau)
			if last[player] and now - last[player] < Pulse.GAP then return end
			last[player] = now
			local sample = Pulse.check(raw)
			if not sample then return end
			Pulse.add(sums, sample)
			changed = true
			if analytics and fields then
				local device, band, what = Pulse.fields(sample)
				local with = { [fields[1]] = device, [fields[2]] = band, [fields[3]] = what }
				pcall(function() analytics:LogCustomEvent(player, "Pulse", sample.mean, with) end)
				pcall(function() analytics:LogCustomEvent(player, "PulseLow", sample.low, with) end)
				pcall(function() analytics:LogCustomEvent(player, "PulseSlow", tenth(100 * sample.f33 / sample.frames), with) end)
			end
			if map and owner(player) then
				if not kept then
					local ok, value = pcall(function() return (map:GetAsync(Pulse.KEYS.owner)) end)
					kept = kept or (ok and Pulse.readOwner(value)) or {}
				end
				table.insert(kept, Pulse.owned(os.time(), game.PlaceVersion, sample))
				while #kept > Pulse.KEPT_OWNER do table.remove(kept, 1) end
				local line = Pulse.ownerLine(kept)
				pcall(function() map:SetAsync(Pulse.KEYS.owner, line, KEPT) end)
			end
		end)
	end)

	task.spawn(function()
		while task.wait(EVERY) do pcall(write) end
	end)
	pcall(function() game:BindToClose(function() pcall(write) end) end)
end

return Pulse
