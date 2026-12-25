local Players = game:GetService("Players")
local Shared = game.ReplicatedStorage:WaitForChild("MathTramp")
local Round, Court, Baked, Title = require(Shared.Round), require(Shared.Court), require(Shared.Baked), require(Shared.Title)
local World, Store, Shop = require(script.World), require(script.Store), require(script.Shop)

World.build()
Players.CharacterAutoLoads = true
local remote = Instance.new("RemoteEvent")
remote.Name, remote.Parent = "Tramp", Shared
local store = Store.new(Title.slug)
local seats, riders = {}, {}

local function flush(rider)
	local change = { best = rider.round.best, right = rider.round.right - rider.savedRight, savers = -rider.spent }
	if change.right == 0 and change.savers == 0 then return end
	-- Taken off the books first: a save can wait, and a player can leave during it.
	rider.savedRight += change.right
	rider.spent += change.savers
	if not store:save(rider.player.UserId, change) then
		rider.savedRight -= change.right
		rider.spent -= change.savers
	end
end

local function join(player)
	-- The emptiest court. A server can hold more people than courts: they share.
	local seat = Round.emptiest(seats, Court.count)
	seats[seat] = (seats[seat] or 0) + 1
	local rider = { player = player, seat = seat, round = Round.new(Baked, require(Shared.Answers), Random.new()), savers = 0, savedRight = 0, spent = 0 }
	riders[player] = rider
	local stats = Instance.new("Folder")
	stats.Name = "leaderstats"
	for _, name in { "Streak", "Best" } do
		local value = Instance.new("IntValue")
		value.Name, value.Parent = name, stats
	end
	stats.Parent = player
	local function seatBody(character)
		local root = character:WaitForChild("HumanoidRootPart", 10)
		local humanoid = character:WaitForChild("Humanoid", 10)
		if not root or not humanoid then return end
		humanoid.WalkSpeed, humanoid.JumpPower, humanoid.UseJumpPower = 30, 0, true
		task.wait()
		character:PivotTo(CFrame.new(Court.centre(seat) + Vector3.new(0, 6, 0)))
		rider.round.question, rider.round.launchedAt = nil, nil
	end
	player.CharacterAdded:Connect(seatBody)
	if player.Character then task.spawn(seatBody, player.Character) end

	player:SetAttribute("Seat", seat)
	local saved = store:load(player.UserId)
	if riders[player] ~= rider then return end
	rider.savers += saved.savers
	rider.round.best = math.max(rider.round.best, saved.best)
	stats.Best.Value = rider.round.best
	player:SetAttribute("Savers", rider.savers)
	for key, pass in Title.passes do
		player:SetAttribute(key, Shop.owns(player, pass.id))
	end
end

local function leave(player)
	local rider = riders[player]
	if not rider then return end
	riders[player] = nil
	seats[rider.seat] -= 1
	flush(rider)
end

remote.OnServerEvent:Connect(function(player, x, z)
	local rider = riders[player]
	local root = player.Character and player.Character:FindFirstChild("HumanoidRootPart")
	if not rider or not root or type(x) ~= "number" or type(z) ~= "number" or x ~= x or z ~= z then return end
	-- The client says where it came down; the body the server sees must agree.
	-- Ours is a little old, and a long run comes down fast: allow it a third of a second.
	local seen, late = root.Position, 25 + rider.round.launch * 0.35
	if (Vector2.new(x, z) - Vector2.new(seen.X, seen.Z)).Magnitude > 14 or math.abs(seen.Y - Court.top) > late then return end
	local pad = Court.at(rider.seat, x, z)
	if not pad then return end
	local result = rider.round:land(pad, os.clock(), function()
		if rider.savers < 1 then return false end
		rider.savers -= 1
		rider.spent += 1
		player:SetAttribute("Savers", rider.savers)
		return true
	end)
	if not result then return end
	-- Counting leaves the question up; anything else brings the next.
	if result.kind ~= "count" then result.ask = rider.round:ask() end
	player.leaderstats.Streak.Value, player.leaderstats.Best.Value = rider.round.streak, rider.round.best
	remote:FireClient(player, result)
end)

Shop.open({
	[Title.products.saver.id] = function(player, receipt)
		local kept, repeated = store:save(player.UserId, { savers = 1, receipt = receipt })
		if not kept then return false end
		local rider = riders[player]
		if rider and not repeated then
			rider.savers += 1
			player:SetAttribute("Savers", rider.savers)
		end
		return true
	end,
})

Players.PlayerAdded:Connect(join)
Players.PlayerRemoving:Connect(leave)
for _, player in Players:GetPlayers() do task.spawn(join, player) end
game:BindToClose(function() for player in table.clone(riders) do task.spawn(leave, player) end; task.wait(3) end)
while task.wait(60) do
	for _, rider in table.clone(riders) do flush(rider) end
end
