-- The raxbowl: its court, bank and walk on the sea, and a wire from outside.
local Players, RunService = game:GetService("Players"), game:GetService("RunService")
local Shared = game.ReplicatedStorage:WaitForChild("Rax")
local Wire, Build, Baked, Type = require(Shared.Wire), require(Shared.Build), require(Shared.Baked), require(Shared.Type)
local Works = require(script.Works)
-- 🎥 The room's own cameras are nobody's body (shared/Cameras.luau). Every account is told which it is as
-- it comes in, by its number and here alone, before anything else of the room meets it (client/Drone.luau).
local Cameras = require(Shared.Cameras)
local function camera(player) player:SetAttribute("Camera", Cameras.is(player)) end
Players.PlayerAdded:Connect(camera)
for _, player in Players:GetPlayers() do camera(player) end
require(script.Eye).start(Shared, Cameras) -- 👁️ the camera seen by the room: a yellow eye where it is

local night, ink, white, lime = Color3.fromRGB(20, 14, 48), Color3.fromRGB(8, 6, 20), Color3.new(1, 1, 1), Color3.fromRGB(190, 255, 120)
local function part(size, at, color)
	local p = Instance.new("Part")
	p.Anchored, p.Size, p.Position, p.Color, p.Material = true, size, at, color, Enum.Material.SmoothPlastic
	p.TopSurface, p.Parent = Enum.SurfaceType.Smooth, workspace
	return p
end
-- The room is the raxbowl, on its sea. Its court is the floor.
require(script.Bowl).build()
local start = Instance.new("SpawnLocation")
start.Anchored, start.Size, start.Position, start.Transparency, start.CanCollide = true, Vector3.new(8, 1, 8), Vector3.new(0, 0.5, 0), 1, false
start.Parent = workspace

-- The wall stands where a new arrival is already looking.
local wall = part(Vector3.new(72, 40, 1), Vector3.new(0, 20, -48), ink)
wall.Name = "Wall"
wall.Parent = nil -- (taken down, 2027-01-01: what is said to the room is on each screen, under the place. Hud.luau)
local gui = Instance.new("SurfaceGui")
gui.Face, gui.CanvasSize, gui.LightInfluence, gui.Parent = Enum.NormalId.Back, Vector2.new(1440, 800), 0, wall
-- A place on the wall for words, in rax's text face: as large as fits, wrapped at words, each row centred.
local function line(name, y, tall, color)
	local frame = Instance.new("Frame")
	frame.Name, frame.BackgroundTransparency, frame.BorderSizePixel = name, 1, 0
	frame.Position, frame.Size, frame.Parent = UDim2.fromOffset(72, y * 800), UDim2.fromOffset(1296, tall * 800), gui
	local function write(text)
		frame:ClearAllChildren()
		for unit = 8, 1, -1 do
			local most, rows = math.floor(1296 / (6 * unit)), {}
			for part in (text .. "\n"):gmatch("(.-)\n") do
				local row = ""
				for word in part:gmatch("%S+") do
					if row ~= "" and utf8.len(row .. " " .. word) > most then
						table.insert(rows, row)
						row = word
					else
						row = if row == "" then word else row .. " " .. word
					end
				end
				table.insert(rows, row)
			end
			if unit == 1 or #rows * 12 * unit <= tall * 800 then
				for i, row in rows do
					local letters, wide = Type.draw(frame, row, color, unit)
					letters.Position = UDim2.fromOffset(math.floor((1296 - wide * unit) / 2), (i - 1) * 12 * unit)
				end
				return
			end
		end
	end
	return setmetatable({}, { __newindex = function(_, _, text) write(tostring(text)) end })
end
-- The name, in the face of a handle.
local name, wide = Type.draw(gui, "raX", white, 5, "bold")
name.Position = UDim2.fromOffset((1440 - wide * 5) / 2, 32)
local said, late, here = line("Said", 0.28, 0.3, lime), line("Late", 0.6, 0.08, white), line("Here", 0.72, 0.24, white)
said.Text = "nothing said yet"

-- The room's answers go to a map that lives in memory, a key for each server.
local server = if game.JobId == "" then "studio" else game.JobId
local map
pcall(function() map = game:GetService("MemoryStoreService"):GetSortedMap(Baked.map) end)
local function answer(key, value, seconds)
	if map then task.spawn(pcall, function() map:SetAsync(key .. "-" .. server, value, seconds) end) end
end

-- How much line a player's kite has out, for the others to draw it by (Kite.luau).
local line = Instance.new("RemoteEvent")
line.Name, line.Parent = "Line", Shared
line.OnServerEvent:Connect(function(player, out)
	if typeof(out) == "number" and out == out then player:SetAttribute("Kite", math.clamp(out, 0, 60)) end
end)

-- The open sea takes whoever falls in it (rax: a body in the sea sinks after 0.4 s, and comes back aboard).
task.spawn(function()
	local wet = setmetatable({}, { __mode = "k" })
	while task.wait(0.2) do
		for _, player in Players:GetPlayers() do
			local body = player.Character
			local root, human = body and body:FindFirstChild("HumanoidRootPart"), body and body:FindFirstChildOfClass("Humanoid")
			if root and human and human.Health > 0 and not player:GetAttribute("Shop") and root.Position.Y < (-1.4 - 0.5) / 0.3 then
				wet[body] = (wet[body] or 0) + 0.2
				if wet[body] >= 0.4 then
					body:SetAttribute("Drowned", true) -- (its midlife is a swim: server/Midlife.luau)
					human.Health = 0
				end
			elseif body then
				wet[body] = nil
			end
		end
	end
end)

-- The skateboard (client/Board.luau rides it: a body is its own player's to move). Here it is only put
-- under the feet, and the body marked as riding, for every screen to see.
local ride = Instance.new("RemoteEvent")
ride.Name, ride.Parent = "Ride", Shared
local Things, things = require(script.Things), nil -- (made below, with the gun's hands: it lays the boards and the cans)
ride.OnServerEvent:Connect(function(player, on)
	local body = player.Character
	local root, human = body and body:FindFirstChild("HumanoidRootPart"), body and body:FindFirstChildOfClass("Humanoid")
	if not root or not human then return end
	local old = body:FindFirstChild("Board")
	if old then old:Destroy() end
	-- (A board is ridden only from the floor, where the room saw it stepped on to: server/Things.luau.)
	-- (⏩ Or where its own screen saw it stepped on to, a moment before the room could: Things:claim. One the room
	-- does not give is stepped off again, by this word.)
	if on == true and not (things and (things.riding[player] or things:claim(player))) then
		on = false
		ride:FireClient(player, false)
	end
	body:SetAttribute("Riding", on == true or nil)
	if things then things:ridden(player, on == true) end
	if on ~= true then return end
	-- rax's board (server/Things.luau board). It hangs from the body by one joint, "Ride", which the
	-- rider's own screen turns (client/Board.luau).
	local board = Instance.new("Model")
	board.Name = "Board"
	local feet = CFrame.new(0, -(human.HipHeight + root.Size.Y / 2) + 0.175 / 0.3, 0)
	local deck = Things.board(board, root.CFrame * feet, false)
	local joint = Instance.new("Weld")
	joint.Name, joint.Part0, joint.Part1, joint.C0 = "Ride", root, deck, feet
	joint.Parent = deck
	board.Parent = body
end)

-- A client's note on itself, kept a while for the desk to read (say.mjs reads the map).
local tell = Instance.new("RemoteEvent")
tell.Name, tell.Parent = "Tell", Shared
tell.OnServerEvent:Connect(function(_, note)
	if typeof(note) == "string" then answer(if note:sub(1, 3) == "rig" then "diag" elseif note:sub(1, 5) == "board" then "board" else "surf", note:sub(1, 400), 900) end
end)

-- Words from outside are no player's, and Roblox checks words only as somebody's
-- who is in the server: the room's owner if here, else whoever is. Words it
-- cannot check are not shown.
local function clean(words)
	local sender
	for _, player in Players:GetPlayers() do
		if not sender or player.UserId == game.CreatorId then sender = player.UserId end
	end
	if not sender then return nil end
	local ok, checked = pcall(function()
		return game:GetService("TextService"):FilterStringAsync(words, sender):GetNonChatStringForBroadcastAsync()
	end)
	return if ok then checked else nil
end
local Feel = require(Shared.Feel)
workspace.Gravity = Feel.GRAVITY
task.spawn(function() pcall(function() require(script.Weather)(Shared) end) end) -- 🌧️ rax's weather, read from the map once a minute (server/Weather.luau)
task.spawn(function() pcall(function() require(script.Live)(Shared) end) end) -- 📡 where the stream is live and how many watch, read from the map every 15 s for the camera's sign (server/Live.luau)
task.spawn(function() pcall(function() require(script.LiveChat)(Shared) end) end) -- 💬 what the stream's watchers say, read from the map every 3 s while a camera is in and the stream is live, checked by Roblox's filter and given to the camera alone (server/LiveChat.luau)
task.spawn(function() pcall(function() require(script.Pulse).start(Shared) end) end) -- 💓 the frame rate players get, by device: analytics and a line in the map (server/Pulse.luau)
task.spawn(function() pcall(function() require(script.Ghosts).start(Shared) end) end) -- 👻 the room's bodies traded with rax on the web for its own, as slots and numbers (server/Ghosts.luau)
task.spawn(function() local ok, word = pcall(function() return map:GetAsync("auto") end) if ok and word == "1" then Shared:SetAttribute("Auto", true) end end) -- 🤖 the desk's +auto, kept across servers
task.spawn(function() pcall(function() require(script.Room).start(map, function(words) said.Text = words end) end) end) -- 🏠 one room: every server agrees which is home and the others carry their people there
local works = Works.new(clean)
local scheme = require(script.Scheme).new(Shared, works.arms)
-- 🧃 The things that lie about: spray cans and skateboards (server/Things.luau).
things = Things.new(Shared, works.arms)
things.ride = ride
do
	local said = {}
	things.note = function(text)
		table.insert(said, text)
		if #said > 12 then table.remove(said, 1) end
		answer("things-" .. server:sub(1, 8), table.concat(said, " > "), 900)
	end
	local since = 0
	game:GetService("RunService").Heartbeat:Connect(function(dt)
		since += dt
		-- (⏩ Thirty times a second, where it was ten: a thing walked over is in the hand a twentieth of a second
		-- sooner. And the gun's own floor and the safety with it, which Works.luau looks at four times a second.)
		if since < 1 / 30 then return end
		since = 0
		local ok, err = pcall(function()
			things:step()
			works.arms:step()
		end)
		if not ok then things.note("broke " .. tostring(err):sub(1, 120)) end
	end)
end
require(script.Midlife).new(Shared, works.arms, scheme)
pcall(function() require(script.Glass).build(Shared) end) -- 🪞 the bowl's glass: the sheet in the wall behind the bank's twelve silvered stones (server/Glass.luau)
-- (held back until a PlayStation is seen to load with them) pcall(function() require(script.Wings).new(Shared, works.arms, scheme).note = things.note end) -- 🦋 the butterfly-wing bag: the obby's prize, who wears it and where the loose ones lie (server/Wings.luau)
-- 🏅 The ranked runs: the cloth's clean bounces and the flips of one air, kept and placed (server/Scores.luau).
do
	local ok, scores = pcall(function() return require(script.Scores).new(Shared) end)
	if ok then scores.note = function(text) answer("scores-" .. server:sub(1, 8), text, 900) end
	else answer("scores-" .. server:sub(1, 8), "broke " .. tostring(scores):sub(1, 120), 900) end
end
-- 🔥 Every fourth wave's lip is burning oil, and kills whoever stands in it (server/Oil.luau).
do
	local Oil = require(script.Oil)
	game:GetService("RunService").Heartbeat:Connect(function()
		local ok, err = pcall(Oil.step)
		if not ok and things and things.note then things.note("oil broke " .. tostring(err):sub(1, 120)) end
	end)
end
local schemeSaid = {}
scheme.note = function(text) -- (for the desk: what the room's scheme did, in order)
	table.insert(schemeSaid, text)
	if #schemeSaid > 8 then table.remove(schemeSaid, 1) end
	answer("scheme-" .. server:sub(1, 8), table.concat(schemeSaid, " > "), 900)
end

-- What this version changed, as titles.mjs left it in the map. Every screen's
-- ticker says it, once there is someone here to check its words as.
local news
local function tellNews()
	if not news or Shared:GetAttribute("Update") then return end
	local words = clean(news.words)
	if words then Shared:SetAttribute("Update", `{news.version} {news.at} {words}`) end
end
task.spawn(function()
	if not map then return end
	local ok, value = pcall(function() return map:GetAsync("update") end)
	local version, at, words = tostring(if ok then value else ""):match("^(%d+) (%d+) (.+)$")
	if not version then return end
	news = { version = version, at = at, words = words }
	tellNews()
end)

-- A server keeps the room it started with. When a newer one is published,
-- everybody here is carried to a new server of their own, which runs it.
local moving = false
local function move()
	if moving then return end
	moving = true
	said.Text = "a newer room is ready: taking you there"
	task.wait(3)
	local Teleport = game:GetService("TeleportService")
	local ok = pcall(function()
		local options = Instance.new("TeleportOptions")
		local code, id = Teleport:ReserveServer(game.PlaceId)
		options.ReservedServerAccessCode = code
		if map then require(script.Room).reserved(map, id, code) end -- (🏠 so the other servers can follow: Room.luau)
		Teleport:TeleportAsync(game.PlaceId, Players:GetPlayers(), options)
	end)
	if not ok then said.Text, moving = "a newer room is ready: leave and come back", false end
end

-- A line is words for the wall, or with a "+" it is orders for the room.
local function hear(data)
	local line = Wire.read(data, DateTime.now().UnixTimestampMillis)
	if not line then return end
	if line.text:sub(1, 9) == "!version " then
		answer("heard", Wire.heard(line, #Players:GetPlayers(), 0), 600)
		if not Wire.newer(line.text, game.PlaceVersion) then return end
		-- (The room says so first, on every screen's news line, and moves five seconds on.)
		Shared:SetAttribute("Said", `{DateTime.now().UnixTimestampMillis} raX is restarting with a new version in 5 seconds`)
		task.wait(5)
		return move()
	end
	-- "+auto" lets a body nobody is holding walk itself (client/Auto.luau), and "-auto" ends it. The map
	-- keeps the word, so a server that starts later has it too.
	if line.text == "+auto" or line.text == "-auto" then
		local on = line.text == "+auto"
		Shared:SetAttribute("Auto", on)
		if map then task.spawn(pcall, function() map:SetAsync("auto", if on then "1" else "0", 3888000) end) end
		late.Text = Wire.late(line.late)
		return answer("heard", Wire.heard(line, #Players:GetPlayers(), 0), 600)
	end
	local orders = Build.read(line.text)
	if orders then
		local built = works:run(orders)
		late.Text = Wire.late(line.late)
		return answer("heard", Wire.heard(line, #Players:GetPlayers(), built), 600)
	end
	-- "~flying-heads" puts the room in that scheme from the desk, and "~practice" ends it (in the room it is the stone's to start).
	local game_ = line.text:match("^~([%l%-]+)$")
	if game_ then
		local went = scheme:set(game_)
		late.Text = Wire.late(line.late)
		return answer("heard", Wire.heard(line, #Players:GetPlayers(), if went then 1 else 0), 600)
	end
	-- A piece's code alone puts that piece on the trampoline's cloth: $roz, $bop, or $ink for rax's foot ink.
	local piece = line.text:match("^%$(%l+)$")
	if piece == "roz" or piece == "bop" or piece == "ink" then
		workspace.Bowl:SetAttribute("Ink", piece)
		late.Text = Wire.late(line.late)
		return answer("heard", Wire.heard(line, #Players:GetPlayers(), 0), 600)
	end
	local words = clean(line.text)
	said.Text, late.Text = words or "(words that could not be checked)", Wire.late(line.late)
	if words then Shared:SetAttribute("Said", `{os.clock()} {words}`) end
	answer("heard", Wire.heard(line, #Players:GetPlayers(), 0, words ~= nil), 600)
end

local devices = {}
local function roster()
	local names, count = {}, {}
	for _, player in Players:GetPlayers() do
		if Cameras.is(player) then continue end -- (🎥 a camera is not on the roster, nor a device in the count)
		local device = devices[player]
		table.insert(names, player.DisplayName .. if device then " · " .. device else "")
		if device then count[device] = (count[device] or 0) + 1 end
	end
	here.Text = table.concat(names, "\n")
	answer("here", Wire.count(count), 150)
end
local tell = Instance.new("RemoteEvent")
tell.Name, tell.Parent = "Here", Shared
tell.OnServerEvent:Connect(function(player, device)
	if not Wire.devices[device] or devices[player] == device then return end
	devices[player] = device
	roster()
end)
Players.PlayerAdded:Connect(roster)
Players.PlayerAdded:Connect(tellNews)
-- No Roblox name or health bar floats over a body: the screen says both (rax/SCREEN.md).
local function plain(player)
	-- (Shift is rax's duck, and the eye is rax's own: Roblox's mouse lock on Shift is put away. It can be set only here, on the server.)
	pcall(function() player.DevEnableMouseLock = false end)
	local function bare(body)
		local human = body:WaitForChild("Humanoid", 10)
		if not human then return end
		human.DisplayDistanceType, human.HealthDisplayType = Enum.HumanoidDisplayDistanceType.None, Enum.HumanoidHealthDisplayType.AlwaysOff
		human.UseJumpPower, human.JumpPower = true, Feel.JUMP -- (rax's jump, under rax's gravity)
	end
	player.CharacterAdded:Connect(bare)
	if player.Character then task.spawn(bare, player.Character) end
end
Players.PlayerAdded:Connect(plain)
for _, player in Players:GetPlayers() do plain(player) end
Players.PlayerRemoving:Connect(function(player)
	devices[player] = nil
	task.defer(roster)
end)
roster()
-- The answer lapses by itself, so an empty or dead server stops being counted.
task.spawn(function() while task.wait(60) do roster() end end)

-- Studio has no wire in from outside, so a test says its line here.
if RunService:IsStudio() then
	local test = Instance.new("BindableEvent")
	test.Name, test.Parent = "Hear", script
	test.Event:Connect(hear)
end
while true do
	local ok = pcall(function()
		game:GetService("MessagingService"):SubscribeAsync(Baked.topic, function(message) task.spawn(hear, message.Data) end)
	end)
	if ok then break end
	task.wait(5)
end
