-- A bare room for rax: a floor, a wall of words and a wire from outside.
local Players, RunService = game:GetService("Players"), game:GetService("RunService")
local Shared = game.ReplicatedStorage:WaitForChild("Rax")
local Wire, Baked = require(Shared.Wire), require(Shared.Baked)

local night, ink, white, lime = Color3.fromRGB(20, 14, 48), Color3.fromRGB(8, 6, 20), Color3.new(1, 1, 1), Color3.fromRGB(190, 255, 120)
local function part(size, at, color)
	local p = Instance.new("Part")
	p.Anchored, p.Size, p.Position, p.Color, p.Material = true, size, at, color, Enum.Material.SmoothPlastic
	p.TopSurface, p.Parent = Enum.SurfaceType.Smooth, workspace
	return p
end
part(Vector3.new(240, 2, 240), Vector3.new(0, -1, 0), night).Name = "Floor"
local start = Instance.new("SpawnLocation")
start.Anchored, start.Size, start.Position, start.Transparency, start.CanCollide = true, Vector3.new(8, 1, 8), Vector3.new(0, 0.5, 0), 1, false
start.Parent = workspace

-- The wall stands where a new arrival is already looking.
local wall = part(Vector3.new(72, 40, 1), Vector3.new(0, 20, -48), ink)
wall.Name = "Wall"
local gui = Instance.new("SurfaceGui")
gui.Face, gui.CanvasSize, gui.LightInfluence, gui.Parent = Enum.NormalId.Back, Vector2.new(1440, 800), 0, wall
local function line(name, y, tall, color)
	local l = Instance.new("TextLabel")
	l.Name, l.Position, l.Size = name, UDim2.fromScale(0.05, y), UDim2.fromScale(0.9, tall)
	l.BackgroundTransparency, l.TextScaled, l.TextWrapped, l.Font, l.TextColor3 = 1, true, true, Enum.Font.FredokaOne, color
	l.Text, l.Parent = "", gui
	return l
end
line("Name", 0.04, 0.2, white).Text = "raX"
local said, late, here = line("Said", 0.28, 0.3, lime), line("Late", 0.6, 0.08, white), line("Here", 0.72, 0.24, white)
said.Text = "nothing said yet"

-- The room's answers go to a map that lives in memory, a key for each server.
local server = if game.JobId == "" then "studio" else game.JobId
local map
pcall(function() map = game:GetService("MemoryStoreService"):GetSortedMap(Baked.map) end)
local function answer(key, value, seconds)
	if map then task.spawn(pcall, function() map:SetAsync(key .. "-" .. server, value, seconds) end) end
end

local function hear(data)
	local line = Wire.read(data, DateTime.now().UnixTimestampMillis)
	if not line then return end
	said.Text, late.Text = line.text, Wire.late(line.late)
	answer("heard", Wire.heard(line, #Players:GetPlayers()), 600)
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
		game:GetService("MessagingService"):SubscribeAsync(Baked.topic, function(message) hear(message.Data) end)
	end)
	if ok then break end
	task.wait(5)
end
