-- 🏠 One room. Roblox opens a server for whoever it likes, so two people who press Play can land apart.
-- Here every server lists itself in the room's memory map, all of them agree which one is home, and the
-- others carry their people there. (2027-01-01, @jeffrey: "so its a uniroom… a singular space".)
--
-- Home is the newest build, then the most people, then the lowest name: every server works that out from
-- the same list, so two never choose each other. A home with no room for everybody is left alone, and the
-- people who do not fit stay where they are. Nothing of a player is written: a line is a build number, a
-- head count and the server's own name.
--   room-<name>   "59 3 job <JobId>" or "59 3 own <PrivateServerId>", kept 40 s and written every 8
--   code-<id>     the way in to a server this game reserved (init.server.luau `move`), kept a day
-- In Studio, and in a private server somebody bought, nothing is listed and nobody is moved.
local Room = {}

Room.EVERY, Room.KEPT, Room.CODE, Room.TWICE, Room.REST = 8, 40, 86400, 2, 25

-- "59 3 job abc" → { build = 59, people = 3, kind = "job", id = "abc" }, or nil for anything else.
function Room.read(line)
	if type(line) ~= "string" then return nil end
	local build, people, kind, id = line:match("^(%d+) (%d+) (%a+) ([%w%-]+)$")
	if not build or (kind ~= "job" and kind ~= "own") then return nil end
	return { build = tonumber(build), people = tonumber(people), kind = kind, id = id }
end

function Room.line(room) return string.format("%d %d %s %s", room.build, room.people, room.kind, room.id) end

-- a before b: the newer build, then the fuller room, then the lower name.
function Room.before(a, b)
	if a.build ~= b.build then return a.build > b.build end
	if a.people ~= b.people then return a.people > b.people end
	return a.id < b.id
end

-- Of the rooms listed and me, the one to be in: nil to stay. `most` is how many a server holds.
function Room.pick(rooms, me, most)
	local home = me
	for _, room in rooms do
		if room.id ~= me.id and room.people > 0 and room.people + me.people <= most and Room.before(room, home) then home = room end
	end
	return if home ~= me then home else nil
end

-- The reserved server a newer build was sent to tells the others its way in.
function Room.reserved(map, id, code)
	pcall(function() map:SetAsync("code-" .. id, code, Room.CODE) end)
end

function Room.start(map, say)
	local Players, Run, Teleport = game:GetService("Players"), game:GetService("RunService"), game:GetService("TeleportService")
	if not map or Run:IsStudio() or game.PrivateServerOwnerId ~= 0 then return end
	local own = game.PrivateServerId ~= ""
	local me = { build = game.PlaceVersion, people = 0, kind = if own then "own" else "job", id = if own then game.PrivateServerId else game.JobId }
	local key, chosen, times = "room-" .. me.id, nil, 0
	game:BindToClose(function() pcall(function() map:RemoveAsync(key) end) end)
	while true do
		me.people = #Players:GetPlayers()
		pcall(function()
			if me.people > 0 then map:SetAsync(key, Room.line(me), Room.KEPT) else map:RemoveAsync(key) end
		end)
		local rooms = {}
		local ok = me.people > 0 and pcall(function()
			for _, item in map:GetRangeAsync(Enum.SortDirection.Ascending, 200) do
				local room = type(item.key) == "string" and item.key:sub(1, 5) == "room-" and Room.read(item.value)
				if room then table.insert(rooms, room) end
			end
		end)
		local home = ok and Room.pick(rooms, me, Players.MaxPlayers) or nil
		-- The same answer twice running, so a list caught mid-change moves nobody.
		if home and chosen == home.id then times += 1 else times = if home then 1 else 0 end
		chosen = home and home.id
		if home and times >= Room.TWICE then
			times = 0
			local moved = pcall(function()
				local options = Instance.new("TeleportOptions")
				if home.kind == "own" then
					options.ReservedServerAccessCode = map:GetAsync("code-" .. home.id)
					if not options.ReservedServerAccessCode or options.ReservedServerAccessCode == "" then error("no way in") end
				else
					options.ServerInstanceId = home.id
				end
				if say then say("everybody is in one room: taking you there") end
				task.wait(2)
				Teleport:TeleportAsync(game.PlaceId, Players:GetPlayers(), options)
			end)
			if moved then task.wait(Room.REST) end
		end
		task.wait(Room.EVERY)
	end
end

return Room
