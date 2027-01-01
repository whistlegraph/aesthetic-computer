-- The raxbowl: its court, bank and walk on the sea, and a wire from outside.
local Players, RunService = game:GetService("Players"), game:GetService("RunService")
local Shared = game.ReplicatedStorage:WaitForChild("Rax")
local Wire, Build, Baked, Type = require(Shared.Wire), require(Shared.Build), require(Shared.Baked), require(Shared.Type)
local Works = require(script.Works)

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
ride.OnServerEvent:Connect(function(player, on)
	local body = player.Character
	local root, human = body and body:FindFirstChild("HumanoidRootPart"), body and body:FindFirstChildOfClass("Humanoid")
	if not root or not human then return end
	local old = body:FindFirstChild("Board")
	if old then old:Destroy() end
	body:SetAttribute("Riding", on == true or nil)
	if on ~= true then return end
	-- rax's board (rax/skateboard-model.mjs): a deck 0.94 long and 0.30 wide whose ends turn up 7.5 cm,
	-- its middle 0.175 over the ground, trucks 0.27 either side of it, wheels of 0.07 at 0.125 out.
	-- It hangs from the body by one joint, "Ride", which the rider's own screen turns (client/Board.luau).
	local M = 1 / 0.3
	local board = Instance.new("Model")
	board.Name = "Board"
	local feet = CFrame.new(0, -(human.HipHeight + root.Size.Y / 2) + 0.175 * M, 0)
	local deck
	local function piece(size, at, color, material, shape)
		local p = Instance.new("Part")
		p.Size, p.Color, p.Material, p.Massless, p.CanCollide, p.CanQuery, p.CanTouch = size * M, Color3.fromHex(color), material, true, false, false, false
		if shape then p.Shape = shape end
		p.CFrame = root.CFrame * feet * at
		if deck then
			local weld = Instance.new("WeldConstraint")
			weld.Part0, weld.Part1, weld.Parent = deck, p, p
		end
		p.Parent = board
		return p
	end
	deck = piece(Vector3.new(0.3, 0.014, 0.6), CFrame.new(0, 0.004 * M, 0), "2b2c33", Enum.Material.Slate)
	deck.Name = "Deck"
	piece(Vector3.new(0.3, 0.008, 0.6), CFrame.new(0, -0.007 * M, 0), "64281e", Enum.Material.Wood)
	piece(Vector3.new(0.302, 0.006, 0.24), CFrame.new(0, -0.009 * M, 0), "ffffff", Enum.Material.SmoothPlastic)
	for _, way in { -1, 1 } do
		-- (rax's nose is +z; a body here looks down -z.)
		local kick = CFrame.new(0, 0.034 * M, -way * 0.385 * M) * CFrame.Angles(way * 0.42, 0, 0)
		piece(Vector3.new(0.26, 0.014, 0.19), kick * CFrame.new(0, 0.004 * M, 0), "2b2c33", Enum.Material.Slate)
		piece(Vector3.new(0.26, 0.008, 0.19), kick * CFrame.new(0, -0.007 * M, 0), "64281e", Enum.Material.Wood)
		local axle = CFrame.new(0, -0.105 * M, -way * 0.27 * M)
		piece(Vector3.new(0.1, 0.011, 0.122), axle * CFrame.new(0, 0.085 * M, 0), "979fa9", Enum.Material.Metal)
		piece(Vector3.new(0.214, 0.08, 0.08), axle, "b4bcc3", Enum.Material.Metal, Enum.PartType.Cylinder)
		piece(Vector3.new(0.31, 0.016, 0.016), axle, "636b76", Enum.Material.Metal)
		for _, side in { -1, 1 } do
			piece(Vector3.new(0.056, 0.14, 0.14), axle * CFrame.new(side * 0.125 * M, 0, 0), "e9dfc2", Enum.Material.SmoothPlastic, Enum.PartType.Cylinder)
			piece(Vector3.new(0.006, 0.066, 0.066), axle * CFrame.new(side * 0.156 * M, 0, 0), "a94c42", Enum.Material.SmoothPlastic, Enum.PartType.Cylinder)
		end
	end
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
local works = Works.new(clean)
local scheme = require(script.Scheme).new(Shared, works.arms)
require(script.Midlife).new(Shared, works.arms, scheme)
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
		options.ReservedServerAccessCode = Teleport:ReserveServer(game.PlaceId)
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
		return if Wire.newer(line.text, game.PlaceVersion) then move() else nil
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
