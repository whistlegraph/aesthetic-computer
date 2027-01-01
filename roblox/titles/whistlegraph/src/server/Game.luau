-- The play: who has which page, where each pen is, and what a finished drawing does.
local Players, RunService = game:GetService("Players"), game:GetService("RunService")
local Shared = game.ReplicatedStorage:WaitForChild("Whistlegraph")
local Book, Trace, Baked, Title, Song = require(Shared.Book), require(Shared.Trace), require(Shared.Baked), require(Shared.Title), require(Shared.Song)
local Pages, Store = require(script.Parent.Pages), require(script.Parent.Store)
local Game = { PACE = 1, LIFT = 4.6 } -- LIFT: a body's middle is this far over the page before it is in the air
Game.__index = Game

function Game.new(count)
	-- The butterfly has its recording; the songs after it have their notes.
	return setmetatable({ book = Book.open(Baked.songs, Trace), pages = Pages.build(count, Baked.inks, { Song }), drawers = {} }, Game)
end

local function ink(stroke) return if stroke.side < 0 then "mint" elseif stroke.side > 0 then "rose" else "paper" end

-- A drawer is a page and a place in the book. `done` is told each finished drawing.
function Game:sit(page, done)
	local drawer = { page = page, at = Book.start(1), busy = false, done = done }
	page.taken = true
	self:open(drawer)
	return drawer
end
function Game:open(drawer)
	local song = self.book.songs[drawer.at.song]
	drawer.page:clear()
	drawer.page.title.Text = song.name
	drawer.page:follow(song.strokes[1])
end
function Game:rise(drawer)
	drawer.gone = true
	drawer.page:clear()
	drawer.page.taken = false
end

-- The drawer's body is at `position`. Once a frame.
function Game:tread(drawer, position)
	if drawer.busy or drawer.gone then return end
	local page, at = drawer.page, drawer.at
	-- A jump lifts the pen: no ink from the air.
	if position.Y - Pages.TOP > Game.LIFT then return end
	local strokes, n, was = self.book.songs[at.song].strokes, at.stroke, at.s
	local event, sang = Book.step(self.book, at, position.X - page.centre.X, page.centre.Z - position.Z)
	if sang then page:sing(at.song, sang, strokes[sang]) end
	if event == "done" or event == "whole" then
		-- Wet ink is rose. A finished mark dries to the colour of paper.
		page:mark(n, strokes[n], math.huge, "paper")
		page.title.Text = `{self.book.songs[at.song].name}  {n}/{#strokes}`
		if event == "done" then page:follow(strokes[at.stroke]) else self:whole(drawer) end
	elseif at.s ~= was then
		page:mark(n, strokes[n], at.s, "rose")
	end
	return event
end

-- The finished drawing takes its colours and sings itself through, mark by mark. Then the page turns.
function Game:whole(drawer)
	drawer.busy = true
	local page, at = drawer.page, drawer.at
	local song = self.book.songs[at.song]
	page:rest()
	page.title.Text = `{song.name}  ✓  {math.floor(Book.steady(at) * 100 + 0.5)}% steady`
	return task.spawn(function()
		for n, stroke in song.strokes do page:mark(n, stroke, math.huge, ink(stroke)) end
		task.wait(0.7 * Game.PACE)
		for n, stroke in song.strokes do
			if drawer.gone then return end
			page:mark(n, stroke, math.huge, "gold")
			page.voice.Position = page:at(stroke.points[1][1], stroke.points[1][2], 0)
			page:sing(at.song, n, stroke)
			task.wait((stroke.seconds + 0.1) * Game.PACE)
			page:mark(n, stroke, math.huge, ink(stroke))
		end
		task.wait(2 * Game.PACE)
		if drawer.gone then return end
		if drawer.done then drawer.done() end
		drawer.at = Book.turn(self.book, at)
		self:open(drawer)
		drawer.busy = false
	end)
end

-- With players: each takes the first free page, and comes back to its foot.
function Game:start()
	local store = Store.new(Title.slug)
	local function join(player)
		local page
		for _, one in self.pages do if not one.taken then page = one break end end
		if not page then return end
		local stats, drawings = Instance.new("Folder"), Instance.new("IntValue")
		stats.Name, drawings.Name, drawings.Parent, stats.Parent = "leaderstats", "Drawings", stats, player
		local drawer = self:sit(page, function()
			drawings.Value += 1
			task.spawn(function() store:save(player.UserId, { right = 1 }) end)
		end)
		self.drawers[player] = drawer
		player.RespawnLocation = page.start
		local function place(character)
			local root = character:WaitForChild("HumanoidRootPart", 10)
			task.wait(0.2)
			if root and not drawer.gone and (root.Position - page.start.Position).Magnitude > 40 then
				character:PivotTo(page.start.CFrame + Vector3.new(0, 4, 0))
			end
		end
		player.CharacterAdded:Connect(place)
		if player.Character then task.spawn(place, player.Character) end
		task.spawn(function() drawings.Value = store:load(player.UserId).right or 0 end)
	end
	Players.PlayerAdded:Connect(join)
	Players.PlayerRemoving:Connect(function(player)
		local drawer = self.drawers[player]
		self.drawers[player] = nil
		if drawer then self:rise(drawer) end
	end)
	for _, player in Players:GetPlayers() do task.spawn(join, player) end
	RunService.Heartbeat:Connect(function()
		for player, drawer in self.drawers do
			local root = player.Character and player.Character:FindFirstChild("HumanoidRootPart")
			if root then self:tread(drawer, root.Position) end
		end
	end)
end

return Game
