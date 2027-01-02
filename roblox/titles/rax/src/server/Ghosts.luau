-- 👻 The people in rax on the web, seen in this room as ghosts, and the people here seen there
-- (rax/ghosts.mjs; 2027-01-01, @jeffrey: "ambient ghost shadows of robloxians and vice versa").
--
-- This is the one file in the game that asks anything of the web, and it asks one address one thing
-- (approved 2027-01-01, @jeffrey; the house check in titles.mjs holds every other file to the old rule).
-- About four times a second, while someone stands in the bowl, the room's bodies are posted and the
-- web's come back in the same shape (ghosts.mjs:9-10):
--   {"server":"<8 hex>","at":<unix ms>,"bodies":[[slot,x,y,z,vx,vy,vz,yaw], …]}
--   {"at":<unix ms>,"bodies":[[slot,x,y,z,vx,vy,vz,yaw], …]}
-- All of it is in rax's measure (ghosts.mjs:11-13): metres and metres a second on rax's axes, the point
-- at the feet, yaw in whole degrees where 0 looks along rax +z and 90 along +x (world.mjs:1590-1594).
-- A stud is 0.3 m and rax's z runs the other way: rax (x, y, z) = (X, Y, -Z) × 0.3.
--
-- A body is eight numbers. No name, id, look or word of a player is in it, and the slot is a small
-- number handed out as players come, which says nothing of who has it (README: rax ↔ Roblox). The
-- server's own name is eight random hex made when it starts, not its job id. Nothing is printed.
--
-- Only the living in the bowl are sent: nobody dead, in midlife, or in the Gib Shop (Midlife.luau).
-- With no secret kept for the experience under `rax_ghosts`, or in Studio with no local one, nothing
-- here runs. When an exchange fails the wait doubles, to 30 s, and the ghosts lapse by themselves
-- (client/Ghosts.luau: a body unheard for 2 s is gone). Nothing else in the room waits on this.
local Ghosts = {}

Ghosts.BODIES, Ghosts.POST = 64, 8192 -- (ghosts.mjs:31-32: the most bodies in a post, and its most bytes)
Ghosts.FAR, Ghosts.FAST = 500, 200 -- (ghosts.mjs:34: m from the middle, and m/s)
Ghosts.STUD = 0.3 -- metres
Ghosts.EVERY, Ghosts.SLOWEST = 0.25, 30 -- seconds between exchanges, and the longest wait after failures
Ghosts.REST = 2 -- seconds a slot given back lies unused
Ghosts.ROW = 27 -- bytes of a body as the screens get it: a slot, six 32-bit numbers, a yaw
local SECRET, HEADER = "rax_ghosts", "x-rax-ghosts"

local function finite(n) return type(n) == "number" and n == n and math.abs(n) ~= math.huge end
local function cm(n) return math.round(n * 100) / 100 + 0 end -- (ghosts.mjs:39; the + 0 makes -0 a 0)

-- The yaw rax keeps for a body that looks along (lx, lz) in this room. rax's direction is
-- (sin yaw, cos yaw) on its own x and z (world.mjs:1590-1594), and its z is this room's -Z.
function Ghosts.yaw(lx, lz) return math.round(math.deg(math.atan2(lx, -lz))) % 360 end

-- A body as it is sent: [slot, x, y, z, vx, vy, vz, yaw], from a root part's place and speed in
-- studs, how far its middle is over its feet, and the way it looks. nil: it is out of the world
-- rax takes bodies from (ghosts.mjs:63), and is left out. A speed past rax's is held at it.
function Ghosts.body(slot, px, py, pz, vx, vy, vz, lx, lz, over)
	local s = Ghosts.STUD
	local x, y, z = px * s, (py - over) * s, -pz * s
	if not (finite(x) and finite(y) and finite(z) and finite(vx) and finite(vy) and finite(vz) and finite(lx) and finite(lz)) then return nil end
	if math.max(math.abs(x), math.abs(y), math.abs(z)) > Ghosts.FAR then return nil end
	local function speed(v) return cm(math.clamp(v * s, -Ghosts.FAST, Ghosts.FAST)) end
	return { slot, cm(x), cm(y), cm(z), speed(vx), speed(vy), speed(-vz), Ghosts.yaw(lx, lz) }
end

-- A list of bodies, read as rax reads a post's (ghosts.mjs:53-68 readPost): each exactly eight
-- finite numbers, the slot a whole number from 0 to 255 and no slot twice, the place within 500 m
-- and the speed within 200 m/s, 64 at most. → the bodies to the centimetre, the yaw a whole degree
-- from 0 to 359; or nil. One wrong thing anywhere and none of it is taken.
function Ghosts.bodies(list)
	if type(list) ~= "table" or #list > Ghosts.BODIES then return nil end
	local count = 0
	for _ in list do count += 1 end
	if count ~= #list then return nil end
	local slots, read = {}, table.create(#list)
	for i = 1, #list do
		local body = list[i]
		if type(body) ~= "table" or #body ~= 8 then return nil end
		local n = 0
		for _ in body do n += 1 end
		if n ~= 8 then return nil end
		for k = 1, 8 do
			if not finite(body[k]) then return nil end
		end
		local slot, x, y, z, vx, vy, vz, yaw = table.unpack(body, 1, 8)
		if slot % 1 ~= 0 or slot < 0 or slot > 255 or slots[slot] then return nil end
		if math.max(math.abs(x), math.abs(y), math.abs(z)) > Ghosts.FAR or math.max(math.abs(vx), math.abs(vy), math.abs(vz)) > Ghosts.FAST then return nil end
		slots[slot] = true
		read[i] = { slot, cm(x), cm(y), cm(z), cm(vx), cm(vy), cm(vz), math.round(yaw % 360) % 360 }
	end
	return read
end

-- The answer from the web, once it is a table: { at, bodies }. → its bodies, or nil.
function Ghosts.read(reply)
	if type(reply) ~= "table" or not finite(reply.at) or reply.at < 0 then return nil end
	return Ghosts.bodies(reply.bodies)
end

-- Eight lowercase hex from two numbers of 0 to 65535: this server's name on the wire.
function Ghosts.name(a, b) return string.format("%04x%04x", a % 65536, b % 65536) end

local function digits(n)
	local text = string.format("%.2f", n):gsub("0+$", ""):gsub("%.$", "")
	return if text == "-0" then "0" else text
end

-- The post, written out: a server's name, the time in unix ms, and bodies. → the text, or nil
-- when any of it is not a post rax would take (ghosts.mjs:53-68), or it is too long.
function Ghosts.post(server, at, list)
	if type(server) ~= "string" or not server:match("^[0-9a-f]+$") or #server ~= 8 then return nil end
	if not finite(at) or at < 0 then return nil end
	local bodies = Ghosts.bodies(list)
	if not bodies then return nil end
	local rows = table.create(#bodies)
	for i, body in bodies do
		local parts = table.create(8)
		for k, n in body do parts[k] = digits(n) end
		rows[i] = "[" .. table.concat(parts, ",") .. "]"
	end
	local text = string.format('{"server":"%s","at":%.0f,"bodies":[%s]}', server, math.floor(at), table.concat(rows, ","))
	return if #text <= Ghosts.POST then text else nil
end

-- The web's bodies as the screens get them: 27 bytes each, and nothing else.
function Ghosts.pack(bodies)
	local b = buffer.create(#bodies * Ghosts.ROW)
	for i, body in bodies do
		local at = (i - 1) * Ghosts.ROW
		buffer.writeu8(b, at, body[1])
		for k = 2, 7 do buffer.writef32(b, at + 1 + (k - 2) * 4, body[k]) end
		buffer.writeu16(b, at + 25, body[8])
	end
	return b
end

-- Are the screens told of these bodies? `last` is what they were last told, `since` the seconds
-- since. An empty room is told once. A moving body is a new sample each time, even one that has not
-- moved (it is drawn ahead by its age: client/Ghosts.luau), and the still are told again each second,
-- so nobody who stands is taken for gone.
function Ghosts.tell(last, bodies, since)
	if #bodies == 0 then return last == nil or #last > 0 end
	if last == nil or #last ~= #bodies or since >= 1 then return true end
	for i, body in bodies do
		if body[5] ~= 0 or body[6] ~= 0 or body[7] ~= 0 then return true end
		for k = 1, 8 do
			if body[k] ~= last[i][k] then return true end
		end
	end
	return false
end

-- The wait before the next exchange: the usual one after one that worked, twice the last after one
-- that did not, to 30 s.
function Ghosts.wait(last, worked)
	return if worked then Ghosts.EVERY else math.min(Ghosts.SLOWEST, math.max(Ghosts.EVERY, last) * 2)
end

-- The slots: the lowest whole number from 0 to 255 nobody has, given to whoever comes and taken
-- back when they go. One given back is not given again for 2 s, so rax does not take the next
-- body for the last (ghosts.mjs:33 `gone`).
function Ghosts.slots()
	local of, held, freed = {}, {}, {}
	local slots = {}
	function slots.take(who, now)
		if of[who] then return of[who] end
		for slot = 0, 255 do
			if not held[slot] and (not freed[slot] or now - freed[slot] >= Ghosts.REST) then
				of[who], held[slot], freed[slot] = slot, true, nil
				return slot
			end
		end
		return nil
	end
	function slots.give(who, now)
		local slot = of[who]
		if not slot then return end
		of[who], held[slot], freed[slot] = nil, nil, now
	end
	return slots
end

function Ghosts.start(shared)
	local Players, Web = game:GetService("Players"), game:GetService("HttpService")
	local event = Instance.new("RemoteEvent")
	event.Name, event.Parent = "Ghosts", shared
	-- The secret is the experience's own, and is never a string here: it goes in the header as it is.
	local ok, secret = pcall(function() return Web:GetSecret(SECRET) end)
	if not ok or not secret then return end
	local random = Random.new()
	local server = Ghosts.name(random:NextInteger(0, 65535), random:NextInteger(0, 65535))
	local headers = { ["Content-Type"] = "application/json", [HEADER] = secret }

	local slots = Ghosts.slots()
	Players.PlayerAdded:Connect(function(player) slots.take(player, os.clock()) end)
	Players.PlayerRemoving:Connect(function(player) slots.give(player, os.clock()) end)

	-- The living who stand in the bowl, as the server sees them.
	local function bodies()
		local list, now = {}, os.clock()
		for _, player in Players:GetPlayers() do
			if #list >= Ghosts.BODIES then break end
			local body = player.Character
			local root, human = body and body:FindFirstChild("HumanoidRootPart"), body and body:FindFirstChildOfClass("Humanoid")
			if not root or not human or human.Health <= 0 or player:GetAttribute("Shop") or player:GetAttribute("Midlife") then continue end
			local slot = slots.take(player, now)
			if not slot then continue end
			-- (The feet are under the root's middle by half the root and the hip's height; an R6 body's legs are 2 studs.)
			local over = root.Size.Y / 2 + (if human.RigType == Enum.HumanoidRigType.R6 then 2 else human.HipHeight)
			local at, v, look = root.Position, root.AssemblyLinearVelocity, root.CFrame.LookVector
			local row = Ghosts.body(slot, at.X, at.Y, at.Z, v.X, v.Y, v.Z, look.X, look.Z, over)
			if row then table.insert(list, row) end
		end
		return list
	end

	-- One exchange. → the web's bodies, or nil when it did not go.
	local function exchange(list)
		local text = Ghosts.post(server, DateTime.now().UnixTimestampMillis, list)
		if not text then return nil end
		local sent, answer = pcall(function()
			return Web:RequestAsync({ Url = "https://rax.ac/ghosts", Method = "POST", Headers = headers, Body = text })
		end)
		if not sent or type(answer) ~= "table" or not answer.Success or type(answer.Body) ~= "string" or #answer.Body > Ghosts.POST then return nil end
		local read, reply = pcall(function() return Web:JSONDecode(answer.Body) end)
		return if read then Ghosts.read(reply) else nil
	end

	local wait, told, toldAt, posted = Ghosts.EVERY, nil, -math.huge, false
	while true do
		local began = os.clock()
		-- (A turn that breaks is a turn that failed: the room goes on, and so does this.)
		local ran = pcall(function()
			local list = bodies()
			-- (With the bowl empty nothing is asked, but for one last post that says so.)
			if #list == 0 and not posted then
				wait = Ghosts.EVERY
				return
			end
			local theirs = exchange(list)
			posted = #list > 0 and theirs ~= nil
			wait = Ghosts.wait(wait, theirs ~= nil or #list == 0)
			if not theirs or #list == 0 then
				told = nil -- (what the screens hold lapses there; the next answer is told afresh)
			elseif Ghosts.tell(told, theirs, os.clock() - toldAt) then
				told, toldAt = theirs, os.clock()
				event:FireAllClients(Ghosts.pack(theirs))
			end
		end)
		if not ran then wait, told = Ghosts.wait(wait, false), nil end
		task.wait(math.max(0.05, wait - (os.clock() - began)))
	end
end

return Ghosts
