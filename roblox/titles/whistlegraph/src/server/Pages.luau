-- The pages: one for each drawer, side by side on a dark floor. Every Roblox
-- object of the place is made here: the paper, the ink, the line to follow and the voice.
local Debris = game:GetService("Debris")
local Shared = game.ReplicatedStorage:WaitForChild("Whistlegraph")
local Trace, Tones, Book = require(Shared.Trace), require(Shared.Tones), require(Shared.Book)
local Pages = { WIDE = 112, HIGH = 124, TOP = 0.4, ACROSS = 4, APART = Vector3.new(150, 0, 170) }
Pages.__index = Pages

local night, sheet, white = Color3.fromRGB(12, 9, 30), Color3.fromRGB(30, 23, 66), Color3.new(1, 1, 1)
local THICK, FINE = 1.5, 0.5

local function part(parent, name, size, at, color)
	local p = Instance.new("Part")
	p.Name, p.Anchored, p.Size, p.Position, p.Color = name, true, size, at, color
	p.Material, p.TopSurface, p.CastShadow, p.Parent = Enum.Material.SmoothPlastic, Enum.SurfaceType.Smooth, false, parent
	return p
end
-- Ink is light, and in nobody's way.
local function bar(parent, name)
	local p = part(parent, name, Vector3.one, Vector3.zero, white)
	p.Material, p.CanCollide, p.CanTouch, p.CanQuery, p.Transparency = Enum.Material.Neon, false, false, false, 1
	return p
end
-- A flat round spot. A cylinder's length runs along X, so it is stood on end.
local function spot(parent, name)
	local p = bar(parent, name)
	p.Shape = Enum.PartType.Cylinder
	return p
end
-- Words that hang over a place on the page, turned to whoever looks.
local function words(parent, name, wide, high, lift)
	local post = bar(parent, name)
	local board, label = Instance.new("BillboardGui"), Instance.new("TextLabel")
	board.Size, board.StudsOffset, board.AlwaysOnTop, board.LightInfluence, board.MaxDistance = UDim2.fromScale(wide, high), Vector3.new(0, lift, 0), true, 0, 500
	board.Adornee, board.Parent = post, post
	label.Size, label.BackgroundTransparency, label.TextScaled, label.Font = UDim2.fromScale(1, 1), 1, true, Enum.Font.FredokaOne
	label.TextColor3, label.TextStrokeColor3, label.TextStrokeTransparency, label.Text, label.Parent = white, night, 0, "", board
	return post, label
end

function Pages.centre(slot)
	return Vector3.new(((slot - 1) % Pages.ACROSS - (Pages.ACROSS - 1) / 2) * Pages.APART.X, 0, (slot - 1) // Pages.ACROSS * Pages.APART.Z)
end

-- inks: names to hex, as baked. voices: for each song, { id, cuts } of its sung recording, or nothing.
-- → the pages, by slot
function Pages.build(count, inks, voices)
	local colors = {}
	for name, hex in inks do colors[name] = Color3.fromHex(hex) end
	local world = Instance.new("Folder")
	world.Name = "Pages"
	local rows = (count - 1) // Pages.ACROSS + 1
	part(world, "Floor", Vector3.new(Pages.ACROSS * Pages.APART.X + 200, 2, rows * Pages.APART.Z + 200), Vector3.new(0, -1, (rows - 1) * Pages.APART.Z / 2), night)
	local pages = {}
	for slot = 1, count do
		local folder, centre = Instance.new("Folder"), Pages.centre(slot)
		folder.Name, folder.Parent = "Page" .. slot, world
		part(folder, "Paper", Vector3.new(Pages.WIDE, Pages.TOP, Pages.HIGH), centre + Vector3.new(0, Pages.TOP / 2, 0), sheet)
		-- A new arrival stands at the foot of the page, looking up it.
		local start = Instance.new("SpawnLocation")
		start.Name, start.Anchored, start.Size, start.Transparency, start.CanCollide, start.Neutral = "Start", true, Vector3.new(8, 1, 8), 1, false, true
		start.Position, start.Parent = centre + Vector3.new(0, Pages.TOP + 0.5, Pages.HIGH / 2 - 8), folder
		local page = setmetatable({ slot = slot, centre = centre, folder = folder, start = start, colors = colors, voices = voices, marks = {}, line = {}, mouths = {}, turn = 0 }, Pages)
		page.voice = bar(folder, "Voice")
		page.dot, page.tip = spot(folder, "Dot"), spot(folder, "End")
		page.wordPost, page.word = words(folder, "Word", 18, 8, 7)
		page.titlePost, page.title = words(folder, "Title", 70, 8, 6)
		page.titlePost.Position = page:at(0, Pages.HIGH / 2 - 4, 0)
		local hintPost, hint = words(folder, "Hint", 80, 5, 3)
		hintPost.Position, hint.Text = page:at(0, -Pages.HIGH / 2 + 2, 0), "Stand on the glowing dot. Walk the line to draw it. Jump to lift the pen."
		for song, voice in voices do
			if voice and voice.id ~= 0 then
				page.mouths[song] = {}
				for i = 1, 2 do
					local s = Instance.new("Sound")
					s.Name, s.SoundId, s.Volume, s.PlaybackRegionsEnabled = "Song" .. song .. "Mouth" .. i, "rbxassetid://" .. voice.id, 0.9, true
					page:hear(s)
					page.mouths[song][i] = s
				end
			end
		end
		pages[slot] = page
	end
	world.Parent = workspace
	return pages
end

-- A place on the page, in studs from its middle with y up the page. → where that is in the world
function Pages:at(x, y, lift) return self.centre + Vector3.new(x, Pages.TOP + (lift or 0.15), -y) end

-- The voice is at the pen, and the drawer's eye is high over it.
function Pages:hear(sound)
	sound.RollOffMode, sound.RollOffMinDistance, sound.RollOffMaxDistance = Enum.RollOffMode.InverseTapered, 100, 230
	sound.Parent = self.voice
end

-- Lays `parts` along a line as far as `s`, making what it lacks and hiding what it has over.
function Pages:lay(parts, name, stroke, s, thick, lift, color, clear)
	local pieces = if stroke.long < Book.DOT then (if s > 0 then { { stroke.points[1][1], stroke.points[1][2], stroke.points[1][1], stroke.points[1][2] } } else {})
		else Trace.inked(stroke.points, stroke.d, s)
	for k, piece in pieces do
		local p = parts[k] or bar(self.folder, name)
		parts[k] = p
		local a, b = self:at(piece[1], piece[2], lift), self:at(piece[3], piece[4], lift)
		local long = (b - a).Magnitude
		-- A dot is as wide as it is long.
		p.Size = Vector3.new(if stroke.long < Book.DOT then thick * 1.6 else thick, 0.2, if stroke.long < Book.DOT then thick * 1.6 else long + thick)
		p.CFrame = if long > 0.01 then CFrame.lookAt((a + b) / 2, b) else CFrame.new(a)
		p.Color, p.Transparency = color, clear
	end
	for k = #pieces + 1, #parts do parts[k].Transparency = 1 end
end

-- Mark `n` of the drawing, inked as far as `s` in the named ink.
function Pages:mark(n, stroke, s, ink)
	self.marks[n] = self.marks[n] or {}
	self:lay(self.marks[n], "Ink", stroke, s, THICK, 0.2, self.colors[ink] or white, 0)
end

-- Shows the mark to draw next: its whole line, faint, the dot to stand on, and its word.
function Pages:follow(stroke)
	self:lay(self.line, "Line", stroke, math.huge, FINE, 0.12, white, 0.55)
	local first, last = stroke.points[1], stroke.points[#stroke.points]
	local flat = CFrame.Angles(0, 0, math.pi / 2)
	self.dot.Size, self.dot.CFrame = Vector3.new(0.1, Book.REACH * 2, Book.REACH * 2), CFrame.new(self:at(first[1], first[2], 0.06)) * flat
	self.dot.Color, self.dot.Transparency = self.colors.rose or white, 0.35
	self.tip.Size, self.tip.CFrame = Vector3.new(0.1, 3, 3), CFrame.new(self:at(last[1], last[2], 0.08)) * flat
	self.tip.Color, self.tip.Transparency = self.colors.mint or white, if stroke.long < Book.DOT then 1 else 0.2
	self.wordPost.Position, self.word.Text = self:at(first[1], first[2], 0), stroke.text
	self.voice.Position = self:at(first[1], first[2], 0)
end
function Pages:rest()
	for _, p in self.line do p.Transparency = 1 end
	self.dot.Transparency, self.tip.Transparency, self.word.Text = 1, 1, ""
end
function Pages:clear()
	for _, parts in self.marks do for _, p in parts do p:Destroy() end end
	self.marks = {}
	self:rest()
	self.title.Text = ""
end

-- A mark's word: its note, and jeffrey singing it where the song has a recording.
function Pages:sing(song, n, stroke)
	local note = Instance.new("Sound")
	note.SoundId, note.PlaybackSpeed, note.Volume = Tones.ping.id, Tones.speed(Tones.ping, stroke.midi + 12), 0.3
	self:hear(note)
	note:Play()
	Debris:AddItem(note, 4)
	local cut, mouths = self.voices[song] and self.voices[song].cuts[n], self.mouths[song]
	if not cut or not mouths then return end
	-- Two mouths, turn about: a word starts while the last is still ending.
	self.turn = self.turn % 2 + 1
	local mouth = mouths[self.turn]
	mouth:Stop()
	mouth.PlaybackRegion = NumberRange.new(cut[1], cut[1] + cut[2])
	mouth:Play()
end

return Pages
