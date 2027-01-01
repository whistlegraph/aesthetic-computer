-- Midlife: what is between dying and being back, as rax has it (rax/midlife.mjs, gib-place.mjs,
-- match.mjs respawn, world.mjs skyEntry). A body that dies is not put back at once. Its own screen
-- goes to a private approach (client/Midlife.luau): a swim if the sea took it, a fall if anything
-- else did, toward a ring that is the "o" of "gib shop". Through the ring in time, it stands alive
-- in the Gib Shop, a gallery of three tables every shopper shares, and leaves by dropping through
-- the "o" of "rax bowl" in its floor. Missing the ring, or leaving the shop, it comes back to the
-- bowl out of the sky: 30 m over a place 5.4 m from the middle, at 22 m/s from the sea and 3 from the air.
--
-- The times are rax's: 4 s to swim after the 1.25 s of sinking (which is not drawn here, so 5.25 s
-- in all), 1 s to fall with 0.96 s more while making for the ring, and in a round of waves 5, 7 or 9 s.
--
-- Not here: the shop's goods for sale (rax sells a printed shirt for money and a pop, sunglasses and
-- tees for bops, and this room has no bops), the film of the death over the exit, the gun let go
-- where its holder died (it is in the hand again here), and the return's folding stones and filaments.
-- The swim is the swimmer's own screen's to run, and the room takes its word for the ring.
local Players = game:GetService("Players")
local Stones = require(game.ReplicatedStorage:WaitForChild("Rax").Stones)
local Midlife = {}
local M = 1 / 0.3
Midlife.SHOP = Vector3.new(2400, 1500, 0) -- where the gallery's floor is, its middle: far off and high, out of the bowl's sight
local HALF, LONG, ROOF, HOLE, HOLE_Z = 5.55, 7.65, 4.8, 1.8, 3.55

local function part(into, size, at, color, material, clear)
	local p = Instance.new("Part")
	p.Size, p.CFrame, p.Color, p.Material, p.Transparency = size * M, CFrame.new(Midlife.SHOP + at * M), Color3.fromHex(color), material or Enum.Material.SmoothPlastic, clear or 0
	p.Anchored, p.TopSurface, p.BottomSurface = true, Enum.SurfaceType.Smooth, Enum.SurfaceType.Smooth
	p.Parent = into
	return p
end

-- The gallery (rax/gib-place.mjs shopWalls): 11.1 m wide, 15.3 long, 4.8 high. Ahead is -z here.
local function gallery(Type)
	local shop = Instance.new("Folder")
	shop.Name, shop.Parent = "GibShop", workspace
	-- The floor, round a hole 3.6 m across near the far end.
	local far, near = -(HOLE_Z + HOLE), -(HOLE_Z - HOLE)
	part(shop, Vector3.new(HALF * 2, 0.4, LONG + near), Vector3.new(0, -0.2, (LONG + near) / 2), "d9d4c7", Enum.Material.Marble)
	part(shop, Vector3.new(HALF * 2, 0.4, LONG + far), Vector3.new(0, -0.2, (far - LONG) / 2), "d9d4c7", Enum.Material.Marble)
	for _, side in { -1, 1 } do
		part(shop, Vector3.new(HALF - HOLE, 0.4, HOLE * 2), Vector3.new(side * (HALF + HOLE) / 2, -0.2, -HOLE_Z), "bfe6d2", Enum.Material.Marble)
		part(shop, Vector3.new(0.2, ROOF, LONG * 2), Vector3.new(side * (HALF + 0.1), ROOF / 2, 0), "649dcc", Enum.Material.Glass, 0.55)
		part(shop, Vector3.new(HALF * 2 + 0.4, ROOF, 0.2), Vector3.new(0, ROOF / 2, side * (LONG + 0.1)), "09537e")
	end
	part(shop, Vector3.new(HALF * 2 + 0.4, 0.2, LONG * 2 + 0.4), Vector3.new(0, ROOF + 0.1, 0), "ffffff")
	local light = Instance.new("PointLight")
	light.Range, light.Brightness, light.Color = 60, 1.4, Color3.fromHex("b8efff")
	light.Parent = part(shop, Vector3.new(0.2, 0.2, 0.2), Vector3.new(0, ROOF - 0.6, 0), "ffffff", Enum.Material.Neon)
	-- Three tables, and on each what rax shows there, under its name and price.
	local function words(on, text, color, high)
		local label = Instance.new("BillboardGui")
		label.Adornee, label.StudsOffset, label.LightInfluence, label.MaxDistance = on, Vector3.new(0, high, 0), 0, 90
		local letters, wide = Type.draw(label, text, Color3.fromHex(color), 3, nil, true)
		label.Size, label.Parent = UDim2.fromOffset((wide + 1) * 3, 33), on
		letters.Position = UDim2.fromOffset(0, 0)
	end
	for i, show in { { -2.36, 2.65, "Gib T $30", "01408d", Vector3.new(0.55, 0.7, 0.12) }, { 2.36, 2.65, "Pop 8 bops", "f6374b", Vector3.new(0.14, 0.14, 0.14) }, { 2.36, -0.2, "Sunglasses 16 bops", "0c0c0c", Vector3.new(0.36, 0.09, 0.05) } } do
		local table_ = part(shop, Vector3.new(2.2, 0.86, 1.54), Vector3.new(show[1], 0.43, show[2]), "b98d5a", Enum.Material.Wood)
		table_.Name = "Table" .. i
		local thing = part(shop, show[5], Vector3.new(show[1], 0.86 + show[5].Y / 2 + 0.12, show[2]), show[4])
		words(thing, show[3], "ffdf87", 2.6)
	end
	local sign = part(shop, Vector3.new(0.1, 0.1, 0.1), Vector3.new(0, 0.1, -HOLE_Z), "ffffff", nil, 1)
	sign.CanCollide = false
	words(sign, "rax b wl", "ffffff", 5)
	return shop
end

function Midlife.new(shared, arms, scheme)
	local Type = require(shared:WaitForChild("Type"))
	Players.CharacterAutoLoads = false
	gallery(Type)
	local event = Instance.new("RemoteEvent")
	event.Name, event.Parent = "Midlife", shared
	local state = setmetatable({}, { __mode = "k" }) -- player → { at, until, kind, held }

	-- Out of the sky over the bowl (world.mjs skyEntry).
	local function sky(player, drowned)
		player:SetAttribute("Shop", nil)
		player:SetAttribute("Midlife", nil)
		state[player] = nil
		task.spawn(function()
			player:LoadCharacter()
			local body = player.Character
			local root = body and body:WaitForChild("HumanoidRootPart", 5)
			if not root then return end
			local turn = math.random() * math.pi * 2
			local at = Vector3.new(math.sin(turn) * 5.4, Stones.height(5.4) + 30 + 1.7, math.cos(turn) * 5.4) * M
			root.CFrame = CFrame.lookAt(at, Vector3.new(0, at.Y, 0))
			root.AssemblyLinearVelocity = Vector3.new(0, -(if drowned then 22 else 3) * M, 0)
		end)
	end
	local function shop(player)
		player:SetAttribute("Midlife", nil)
		player:SetAttribute("Shop", state[player] and state[player].kind or "air")
		state[player] = nil
		task.spawn(function()
			player:LoadCharacter()
			local body = player.Character
			local root = body and body:WaitForChild("HumanoidRootPart", 5)
			if root then root.CFrame = CFrame.new(Midlife.SHOP + Vector3.new(0, 1.7, LONG - 0.8) * M) end
		end)
	end

	local function died(player, body)
		local kind = if body:GetAttribute("Drowned") then "water" else "air"
		if player:GetAttribute("Shop") then return sky(player, player:GetAttribute("Shop") == "water") end
		local now = workspace:GetServerTimeNow()
		local wait = if kind == "water" then 5.25 else 1
		if scheme.id == "flying-heads" then wait = 5 + 2 * math.min(2, math.max(0, #Players:GetPlayers() - 1)) end
		state[player] = { at = now, till = now + wait, kind = kind }
		player:SetAttribute("MidlifeAt", now)
		player:SetAttribute("MidlifeFor", if kind == "water" then 5.25 else wait)
		player:SetAttribute("Midlife", kind)
	end
	local function watch(player)
		local function body(b)
			local human = b:WaitForChild("Humanoid", 10)
			if human then human.Died:Connect(function() died(player, b) end) end
		end
		player.CharacterAdded:Connect(body)
		if player.Character then task.spawn(body, player.Character) else task.spawn(function() player:LoadCharacter() end) end
	end
	Players.PlayerAdded:Connect(watch)
	for _, player in Players:GetPlayers() do watch(player) end

	event.OnServerEvent:Connect(function(player, what)
		local s = state[player]
		if not s then return end
		local now = workspace:GetServerTimeNow()
		if what == "ring" and now <= s.till + 0.3 and now - s.at > 0.5 then shop(player)
		elseif what == "hold" and s.kind == "air" and not s.held then s.held, s.till = true, s.till + 0.96 end
	end)

	task.spawn(function()
		local lost = setmetatable({}, { __mode = "k" })
		while task.wait(0.1) do
			local now = workspace:GetServerTimeNow()
			for _, player in Players:GetPlayers() do
				local s, body = state[player], player.Character
				if s and now >= s.till then sky(player, s.kind == "water") end
				-- Through the shop's hole: down 5.65 m, and back to the bowl.
				local root = body and body:FindFirstChild("HumanoidRootPart")
				if player:GetAttribute("Shop") and root and root.Position.Y < Midlife.SHOP.Y - 5.65 * M then sky(player, player:GetAttribute("Shop") == "water") end
				-- (Nobody is left with no body: whatever went wrong, ten seconds without one brings a new one.)
				local human = body and body:FindFirstChildOfClass("Humanoid")
				if not s and (not human or human.Health <= 0) then
					lost[player] = (lost[player] or 0) + 0.1
					if lost[player] > 10 then lost[player] = 0 sky(player, false) end
				else lost[player] = 0 end
			end
		end
	end)
end

return Midlife
