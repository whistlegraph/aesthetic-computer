-- What the room builds when it is told to: every order becomes a thing in the world.
local Players, Lighting = game:GetService("Players"), game:GetService("Lighting")
local Shared = game.ReplicatedStorage:WaitForChild("Rax")
local Build, Type, Horde, Arms = require(Shared.Build), require(Shared.Type), require(script.Parent.Horde), require(script.Parent.Arms)
local Works = {}
Works.__index = Works

-- clean: words → words safe to show, or nil
function Works.new(clean)
	local folder = Instance.new("Folder")
	folder.Name, folder.Parent = "Works", workspace
	local self = setmetatable({ folder = folder, lines = {}, count = 0, clean = clean, horde = Horde.new(), arms = Arms.new(Shared) }, Works)
	task.spawn(function() while task.wait(0.25) do
		self.horde:step()
		self.arms:step()
	end end)
	-- A round that meets a zombie (server/Arms.luau fly). → true when it was one
	self.arms.fell = function(model, struck, at, way, by)
		if model.Parent ~= self.horde.folder then return false end
		local middle, torn, chest = self.horde:kill(model, struck, at, way)
		if middle then
			local player = by and game:GetService("Players"):GetPlayerFromCharacter(by)
			self.arms.shot:FireAllClients("gib", middle, way, torn, chest, player)
			if player then player:SetAttribute("Kills", (player:GetAttribute("Kills") or 0) + 1) end
		end
		return true
	end
	return self
end

-- Things are built for the owner of the room if they are in it, and if not, for
-- whoever is. With nobody, from the middle, facing the wall.
function Works.anchor()
	local root
	for _, player in Players:GetPlayers() do
		local body = player.Character and player.Character:FindFirstChild("HumanoidRootPart")
		if body and (not root or player.UserId == game.CreatorId) then root = body end
	end
	if not root then return { x = 0, z = 0, fx = 0, fz = -1 } end
	local look = root.CFrame.LookVector * Vector3.new(1, 0, 1)
	look = if look.Magnitude > 0.1 then look.Unit else Vector3.new(0, 0, -1)
	return { x = root.Position.X, z = root.Position.Z, fx = look.X, fz = look.Z }
end

local function part(class, name, size, at, color)
	local p = Instance.new(class)
	p.Name, p.Anchored, p.Size, p.CFrame, p.Color = name, true, size, at, color
	p.Material, p.TopSurface, p.BottomSurface = Enum.Material.SmoothPlastic, Enum.SurfaceType.Smooth, Enum.SurfaceType.Smooth
	return p
end

function Works:make(order, anchor)
	local x, y, z, turn = Build.place(order.where, anchor)
	local color, size = Color3.fromHex(order.color), order.size
	local function at(lift, more) return CFrame.new(x, y + lift, z) * CFrame.Angles(0, math.rad(turn + (more or 0)), 0) end
	if order.verb == "block" then
		return part("Part", "Block", Vector3.new(size[1], size[2], size[3]), at(size[2] / 2), color)
	elseif order.verb == "ramp" then
		-- A wedge is tall at its back, so its back is turned away: the ramp climbs as you walk on.
		return part("WedgePart", "Ramp", Vector3.new(size[1], size[2], size[3]), at(size[2] / 2, 180), color)
	elseif order.verb == "ball" then
		local ball = part("Part", "Ball", Vector3.one * size[1], at(size[1] / 2 + 0.5), color)
		ball.Shape, ball.Anchored = Enum.PartType.Ball, false
		return ball
	elseif order.verb == "pad" then
		-- The client throws its own player: a body is its player's to move.
		local pad = part("Part", "Pad", Vector3.new(8, 1, 8), at(0.5), color)
		pad.Material = Enum.Material.Neon
		pad:SetAttribute("Power", size[1])
		return pad
	elseif order.verb == "water" then
		-- Water is the ground's own. The thing is a mark of where it lies, and takes it away when it goes.
		local deep = math.min(size[2], 40)
		local where, all = at(deep / 2), Vector3.new(size[1], deep, size[3])
		local mark = part("Part", "Water", all, where, color)
		mark.Transparency, mark.CanCollide, mark.CanQuery = 1, false, false
		workspace.Terrain.WaterColor = color
		workspace.Terrain:FillBlock(where, all, Enum.Material.Water)
		mark.Destroying:Connect(function() workspace.Terrain:FillBlock(where, all, Enum.Material.Air) end)
		return mark
	elseif order.verb == "light" then
		local model = Instance.new("Model")
		model.Name = "Light"
		part("Part", "Post", Vector3.new(0.6, 9, 0.6), at(4.5), Color3.fromHex(Build.colors.black)).Parent = model
		local lamp = part("Part", "Lamp", Vector3.one * 2.6, at(10), color)
		lamp.Shape, lamp.Material, lamp.Parent = Enum.PartType.Ball, Enum.Material.Neon, model
		local glow = Instance.new("PointLight")
		glow.Color, glow.Brightness, glow.Range, glow.Parent = color, 2.5, 50, lamp
		return model
	elseif order.verb == "word" then
		local words = self.clean(order.words)
		if not words then return nil end
		-- It hangs at head height, its face to whoever it was built for.
		local sign = part("Part", "Word", Vector3.new(math.clamp(utf8.len(words) * 2.4, 10, 70), 5, 0.4), at(6, 180), Color3.fromHex(Build.colors.night))
		for _, face in { Enum.NormalId.Front, Enum.NormalId.Back } do
			-- (in rax's text face, as large as fits)
			local gui = Instance.new("SurfaceGui")
			gui.Face, gui.LightInfluence, gui.PixelsPerStud, gui.Parent = face, 0, 40, sign
			local wide, tall = sign.Size.X * 40, 200
			local unit = math.max(1, math.floor(math.min(wide * 0.9 / Type.wide(words), tall * 0.8 / 10)))
			local letters = Type.draw(gui, words, color, unit)
			letters.Position = UDim2.fromOffset(math.floor((wide - Type.wide(words) * unit) / 2), math.floor((tall - 10 * unit) / 2))
		end
		sign:SetAttribute("Words", words)
		return sign
	end
	return nil
end

function Works:clear()
	self.folder:ClearAllChildren()
	self.horde:clear()
	self.lines, self.count = {}, 0
end
local function drop(self, line)
	for _, thing in line do thing:Destroy() end
	self.count -= #line
end

-- → how many things and zombies these orders made, and how many things the room now holds
function Works:run(orders)
	local anchor, made, came = Works.anchor(), {}, 0
	for _, order in orders do
		if order.verb == "clear" then
			self:clear()
			made = {}
		elseif order.verb == "undo" then
			if #made > 0 then drop(self, made) made = {} elseif #self.lines > 0 then drop(self, table.remove(self.lines)) end
		elseif order.verb == "gun" then
			self.arms:give()
		elseif order.verb == "zombie" then
			local x, _, z = Build.place(order.where, anchor)
			came += self.horde:spawn(math.floor(order.size[1]), x, z, Color3.fromHex(order.color))
		elseif order.verb == "time" then
			Lighting.ClockTime = order.hour
			Lighting:SetAttribute("DeskHour", order.hour) -- (the hour is the desk's from here on: client/Weather.luau leaves the day alone)
		elseif order.verb == "floor" then
			local floor = workspace:FindFirstChild("Floor")
			if floor then floor.Color = Color3.fromHex(order.color) end
		elseif order.verb == "sky" then
			-- The air takes the colour, and what is far away with it.
			local color = Color3.fromHex(order.color)
			local air = Lighting:FindFirstChildOfClass("Atmosphere") or Instance.new("Atmosphere")
			air.Color, air.Decay, air.Density, air.Haze, air.Parent = color, color, 0.4, 2, Lighting
			Lighting.OutdoorAmbient = color:Lerp(Color3.new(1, 1, 1), 0.4)
			Lighting:SetAttribute("DeskSky", order.color) -- (the air and the outdoor light are the desk's from here on: client/Light.luau leaves both)
		else
			local thing = self:make(order, anchor)
			if thing then
				thing.Parent = self.folder
				table.insert(made, thing)
				self.count += 1
			end
		end
	end
	if #made > 0 then table.insert(self.lines, made) end
	-- The oldest line goes when the room is full.
	while self.count > Build.MOST and #self.lines > 1 do drop(self, table.remove(self.lines, 1)) end
	return #made + came, self.count
end

return Works
