-- 🏅 rax's ranked runs (rax/scores.mjs recordTrick, trickLeaders; trick-calls.mjs; server.mjs:861 callTricks):
-- the trampoline's clean bounces and the flips of one air, each body's longest of each kept for good and
-- ranked against everyone's.
--
--   what is kept   two games, "bounce" and "flip" (trick-calls.mjs:15 TRICK_GAMES). A run of 2 or more places,
--                  999 at most (:19 COUNT_MAX). A bounce run is the clean ones in a row: landings near enough
--                  the middle to get all of the cloth back (trampoline.mjs:316 'good', :317 streak). It ends
--                  at the first that is not, off the cloth, or dead (trick-calls.mjs:204, :214, :226). A flip
--                  run is the turns linked in one air, said at its landing (:241)
--   the place      1 and one more for each other body whose longest is longer: a tie shares a place. `best`
--                  when the run beat the body's own longest, `record` when it also left nobody level with it
--                  or over it (scores.mjs:265-285)
--   the leaders    the three longest, the longer first and then by name (scores.mjs:286). They go with the
--                  place to the body whose run it was (server.mjs:872), and its screen says them for 4.2 s
--                  (client/Flip.luau)
--
-- rax keeps these for all time, and only that: there is no board by the day or the week. Nor does a board
-- stand anywhere in rax's bowl. The three leaders are said over the sight when a run ends, and nowhere else.
-- rax places only a signed-in handle (server.mjs:863). Here every body has a Roblox account, so every body
-- is placed, and a name is its Roblox display name.
--
-- A body is its own player's to throw here (client/Tramp.luau, client/Flip.luau), so the room does not see a
-- landing's `good`. A screen says its run when it ends, and the room checks that run against what it saw
-- itself:
--   bounce   the body was over the cloth, alive, for long enough: every clean bounce is carried down for 18
--            ticks (trampoline.mjs:10 release) after a fall of at least 3 m/s, and thrown at least as fast
--            (:295 `bouncing = impact > 3`), under 28 m/s² (world.mjs CFG)
--   flip     no more turns than the room was told began in that air ("Flip" on the Trick event,
--            server/Things.luau), each at least 12 ticks after the last (footwork.mjs:262, the shortest turn)
-- A run that fails is not placed and not answered: its screen says the count alone, as rax does for a guest.
--
-- The keeping is Roblox's ordered data stores, one to a game, a key to a body by its user id:
--   RaxTrickBounce, RaxTrickFlip    "User_<UserId>" → the longest run
-- (Keys are built from user ids so Roblox's own right-to-be-forgotten deletion finds them: two "Ordered Key"
-- templates, one to a store, key pattern User_{UserId}.)
--   a write   only when a run is longer than the body's longest known here: one UpdateAsync, which keeps the
--             longer of the two (two servers cannot undo each other)
--   a read    the 100 longest of each game, once a minute while somebody is here: two GetSortedAsync a
--             minute, of the 5 + 2 a player this server may make. Ten times slower while it fails
--   names     UserService:GetUserInfosByUserIdsAsync, at most one call with each read, and kept
-- A place is given against those 100 and the bodies that have played in this server. A body whose longest is
-- under the hundredth gets no place (its count is still said). With no data store to be had (a Studio test
-- without API access) nothing is placed, and nothing else changes.
--
-- Not here: the room hearing another body's run ended (server.mjs:872 sends every call to the room, for the
-- announcer's voice), and the alphabet game, which rax does not rank either (trick-calls.mjs:218).
-- (sound: rax voice bank "e-bounce-<n>", the run summed up: trick-calls.mjs:268 endKey, not played here)
-- (sound: rax voice bank "best" and "record", "new best" / "new record": trick-calls.mjs:269, not played here)
local Players = game:GetService("Players")
local Cross = require(script.Parent.Cross) -- the web's longest runs, and ours for the web, as counts (server/Cross.luau)
local Scores = {}
Scores.__index = Scores

Scores.GAMES = { bounce = { least = 2 }, flip = { least = 2 } } -- (trick-calls.mjs:15)
Scores.MOST = 999 -- (trick-calls.mjs:19)
Scores.STORES = { bounce = "RaxTrickBounce", flip = "RaxTrickFlip" }
Scores.KEY = "User_%d"
local ROWS, EVERY, LEADERS = 100, 60, 3 -- rows read, seconds between reads, leaders said (scores.mjs:286)
local BOUNCE = 18 / 60 + 2 * 3 / 28 -- seconds a clean bounce takes at the least: the cloth's release, and a 3 m/s fall and throw
local TURN = 12 / 60 -- seconds the shortest turn takes (footwork.mjs:262)
local SLACK = 1 -- seconds given to the wire

-- Where a run of `count` stands among `bests` (user id → longest), which is changed to hold it.
-- `floor` is the shortest of a full read: under it, who is ahead is not known.
-- → rank (or nil), best, record (scores.mjs:265 recordTrick)
function Scores.place(bests, id, count, floor)
	local best = count > (bests[id] or 0)
	if best then bests[id] = count end
	local rank, alone = 1, true
	for other, theirs in bests do
		if other ~= id then
			if theirs > bests[id] then rank += 1 end
			if theirs >= count then alone = false end
		end
	end
	if floor and bests[id] < floor then rank = nil end
	if floor and count <= floor then alone = false end
	return rank, best, best and alone
end

-- The `most` longest of `bests`, the longer first and then by name. → { { id, count } }
function Scores.leaders(bests, names, most)
	local rows = {}
	for id, count in bests do table.insert(rows, { id, count }) end
	table.sort(rows, function(a, b)
		if a[2] ~= b[2] then return a[2] > b[2] end
		local x, y = string.lower(names[a[1]] or ""), string.lower(names[b[1]] or "")
		if x ~= y then return x < y end
		return a[1] < b[1]
	end)
	return table.move(rows, 1, math.min(most, #rows), 1, {})
end

-- How many clean bounces fit in so many seconds over the cloth.
function Scores.fits(seconds) return math.floor((seconds + SLACK) / BOUNCE) end

function Scores.new(shared)
	local self = setmetatable({
		stores = {}, -- game → its ordered data store
		board = { bounce = {}, flip = {} }, -- game → user id → longest, as last read
		floor = {}, -- game → the shortest of a full read
		read = {}, -- game → whether it has been read at all
		here = { bounce = {}, flip = {} }, -- game → user id → longest, of bodies that have played in this server
		names = {}, -- user id → display name
		seen = {}, -- player → { since, left, from } over the cloth, and { turns, last, start, over } in the air
		busy = {},
	}, Scores)
	local ok = pcall(function()
		local service = game:GetService("DataStoreService")
		self.service = service
		for name, store in Scores.STORES do self.stores[name] = service:GetOrderedDataStore(store) end
	end)
	if not ok then self.stores = {} end

	local run = Instance.new("RemoteEvent")
	run.Name, run.Parent = "Run", shared
	self.event = run
	run.OnServerEvent:Connect(function(player, name, count)
		local ok, err = pcall(function() self:ended(player, name, count) end)
		if not ok and self.note then self.note("broke " .. tostring(err):sub(1, 120)) end
	end)

	-- The turns a body says it began (server/Things.luau makes the event, and passes the words on).
	task.spawn(function()
		local trick = shared:WaitForChild("Trick", 30)
		if not trick then return end
		trick.OnServerEvent:Connect(function(player, what, value)
			if what ~= "Flip" then return end
			local s, now = self:watching(player), os.clock()
			local start = if typeof(value) == "string" and #value <= 80 then string.match(value, "^%S+ %S+ %S+ (%S+)") else nil
			if not start then
				if s.turns > 0 and not s.over then s.over = now end
			elseif start ~= s.start then
				if s.turns > 0 and not s.over then
					if now - s.last >= TURN - 0.08 then s.turns, s.last = s.turns + 1, now end
				else
					s.turns, s.last, s.over = 1, now, nil
				end
				s.start = start
			end
		end)
	end)

	local function greet(player) self.names[player.UserId] = player.DisplayName end
	Players.PlayerAdded:Connect(greet)
	for _, player in Players:GetPlayers() do greet(player) end
	Players.PlayerRemoving:Connect(function(player) self.seen[player] = nil end)

	-- Who is over the cloth, ten times a second.
	task.spawn(function()
		while task.wait(0.1) do pcall(function() self:look() end) end
	end)
	-- The board, once a minute while somebody is here.
	task.spawn(function()
		local failed = 0
		while true do
			if next(self.stores) and #Players:GetPlayers() > 0 then
				local fine = false
				pcall(function() fine = self:load() end)
				failed = if fine then 0 else failed + 1
			end
			task.wait(if failed > 2 then EVERY * 10 else EVERY)
		end
	end)
	return self
end

function Scores:watching(player)
	local s = self.seen[player]
	if not s then
		s = { left = -math.huge, from = -math.huge, turns = 0, last = 0, told = { bounce = 0, flip = 0 } }
		self.seen[player] = s
	end
	return s
end

-- The cloth, in metres (server/Bowl.luau says it on workspace.Bowl).
function Scores:mat()
	if self.cloth then return self.cloth end
	local bowl = workspace:FindFirstChild("Bowl")
	local x, y, z, half = string.match(bowl and bowl:GetAttribute("Mat") or "", "(%S+) (%S+) (%S+) (%S+)")
	if not half then return nil end
	self.cloth = { x = tonumber(x), y = tonumber(y), z = tonumber(z), half = tonumber(half) }
	return self.cloth
end

function Scores:look()
	local mat, now = self:mat(), os.clock()
	if not mat then return end
	for _, player in Players:GetPlayers() do
		local body = player.Character
		local root, human = body and body:FindFirstChild("HumanoidRootPart"), body and body:FindFirstChildOfClass("Humanoid")
		local s = self:watching(player)
		local over = false
		if root and human and human.Health > 0 then
			local at = root.Position * 0.3
			over = math.sqrt((at.X - mat.x) ^ 2 + (at.Z - mat.z) ^ 2) < mat.half + 0.5 and at.Y > mat.y - 2
		end
		if over then
			s.since = s.since or now
		elseif s.since then
			s.since, s.left, s.was = nil, now, s.since
		end
	end
end

-- Whether the room can make `n` requests of a kind now.
function Scores:afford(kind, n)
	local ok, budget = pcall(function() return self.service:GetRequestBudgetForRequestType(Enum.DataStoreRequestType[kind]) end)
	return not ok or budget >= n
end

-- The 100 longest of each game, and the names of those who may be said. → whether all of it was read
function Scores:load()
	local fine = true
	for name, store in self.stores do
		if not self:afford("OrderedList", 2) then
			fine = false
			continue
		end
		local ok, page = pcall(function() return store:GetSortedAsync(false, ROWS):GetCurrentPage() end)
		if not ok or typeof(page) ~= "table" then
			fine = false
			continue
		end
		local rows, floor = {}, nil
		for _, row in page do
			local id = tonumber(string.match(tostring(row.key), "^User_(%d+)$"))
			if id and typeof(row.value) == "number" then
				rows[id] = row.value
				floor = math.min(floor or row.value, row.value)
			end
		end
		self.board[name], self.floor[name], self.read[name] = rows, if #page >= ROWS then floor else nil, true
	end
	-- (Twice the leaders of each game are named ahead: one call, at most 12 ids of the 250 a minute.)
	local wanted = {}
	for name in self.stores do
		for _, row in Scores.leaders(self:known(name), self.names, LEADERS * 2) do
			if not self.names[row[1]] and not table.find(wanted, row[1]) then table.insert(wanted, row[1]) end
		end
	end
	self:name(wanted)
	-- The three longest of each game that was read go to rax on the web, as counts with no names.
	local longest = {}
	for name in self.stores do
		if self.read[name] then longest[name] = Scores.leaders(self:known(name), self.names, LEADERS) end
	end
	pcall(Cross.ours, longest)
	return fine
end

-- Display names by user id. One that cannot be had is asked for again later.
function Scores:name(ids)
	if #ids == 0 then return end
	local ok, infos = pcall(function() return game:GetService("UserService"):GetUserInfosByUserIdsAsync(ids) end)
	if not ok or typeof(infos) ~= "table" then return end
	for _, info in infos do
		if typeof(info) == "table" and typeof(info.Id) == "number" and typeof(info.DisplayName) == "string" then self.names[info.Id] = info.DisplayName end
	end
end

-- Everyone's longest, as far as this server knows.
function Scores:known(name)
	local all = table.clone(self.board[name])
	for id, count in self.here[name] do all[id] = math.max(all[id] or 0, count) end
	return all
end

-- A screen says a run of its body's ended.
function Scores:ended(player, name, count)
	local rules = Scores.GAMES[name]
	if not rules or typeof(count) ~= "number" or count ~= count or count % 1 ~= 0 or count < rules.least or count > Scores.MOST then return end
	local s, now = self:watching(player), os.clock()
	if now - s.told[name] < 0.5 then return end
	s.told[name] = now
	if name == "bounce" then
		-- (The run began no sooner than the body came over the cloth, or its last run was said.)
		local since = s.since or (if now - s.left < 2 then s.was else nil)
		local began = if since then math.max(since, s.from) else nil
		s.from = now
		if not began or count > Scores.fits(now - began) then return end
	else
		local turns, fresh = s.turns, not s.over or now - s.over < 1.5
		s.turns, s.over = 0, nil
		if not fresh or count > turns then return end
	end
	local store, id = self.stores[name], player.UserId
	if not store or id <= 0 then return end
	-- One run of a body's at a time is placed.
	local key = id .. name
	for _ = 1, 50 do
		if not self.busy[key] then break end
		task.wait(0.1)
	end
	if self.busy[key] then return end
	self.busy[key] = true
	local ok, err = pcall(function() self:rank(player, name, count, store) end)
	self.busy[key] = nil
	if not ok then error(err, 0) end
end

function Scores:rank(player, name, count, store)
	local id = player.UserId
	-- Its longest before this run: as this server has known it, or as the board was last read.
	local prior = self.here[name][id] or self.board[name][id]
	if prior == nil or count > prior then
		-- The longer of this and what is kept, is kept. What was kept is learnt on the way.
		if not (self:afford("OrderedRead", 4) and self:afford("OrderedWrite", 4)) then return end
		local before = 0
		local ok = pcall(function()
			store:UpdateAsync(string.format(Scores.KEY, id), function(old)
				before = if typeof(old) == "number" then old else 0
				return if count > before then count else nil
			end)
		end)
		if not ok then return end
		prior = before
		self.here[name][id] = math.max(before, count)
	end
	if not self.read[name] then
		-- (Nothing is placed against a board never read.)
		pcall(function() self:load() end)
		if not self.read[name] then return end
	end
	if not player.Parent then return end
	-- Its place, against everyone's longest with its own as it was before this run.
	local all = self:known(name)
	all[id] = if prior > 0 then prior else nil
	local rank, best, record = Scores.place(all, id, count, self.floor[name])
	local top, missing = Scores.leaders(all, self.names, LEADERS), {}
	for _, row in top do
		if not self.names[row[1]] then table.insert(missing, row[1]) end
	end
	self:name(missing)
	local rows = {}
	for _, row in top do
		local said = self.names[row[1]]
		-- (With a name not to be had, no leaders are said: a list with a gap would number them wrong.)
		if not said then
			rows = {}
			break
		end
		table.insert(rows, { said, row[2], row[1] == id })
	end
	if player.Parent then self.event:FireClient(player, name, count, rank or false, best, record, rows, Cross.theirs(name)) end
end

return Scores
