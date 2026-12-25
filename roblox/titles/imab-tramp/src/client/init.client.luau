-- The butterfly. Each landing draws a stroke of it, low in the picture and in front of
-- the climb, for the tramps would hide it in the sky. Finished, it grows to fill the view.
local RunService, SoundService = game:GetService("RunService"), game:GetService("SoundService")
local still = game:GetService("GuiService").ReducedMotionEnabled
local Shared = game.ReplicatedStorage:WaitForChild("MathTramp")
local Baked, Pen, Song = require(Shared:WaitForChild("Baked")), require(Shared:WaitForChild("Pen")), require(Shared:WaitForChild("Song"))
local Letters = require(Shared:WaitForChild("Letters")).use(require(Shared:WaitForChild("Glyphs")), require(Shared:WaitForChild("Signs")))
local inks = {}
for name, hex in Baked.inks do inks[name] = Color3.fromHex(hex) end
-- Nearer than the body ever comes. Sized for the lens at rest, so it jumps with the rest
-- of the picture when a landing punches the lens wide.
local DEPTH, LINE, HIGH = 10, 0.034, 10 * math.tan(math.rad(35))

local folder = Instance.new("Folder")
folder.Name, folder.Parent = "Butterfly", workspace
local function bar()
	local p = Instance.new("Part")
	p.Material, p.Anchored, p.CastShadow, p.CanCollide, p.CanTouch, p.CanQuery = Enum.Material.Neon, true, false, false, false, false
	p.Transparency, p.Parent = 1, folder
	return p
end
local strokes = {}
for n, stroke in Baked.strokes do
	local parts = {}
	for i = 2, #stroke.points do parts[i - 1] = bar() end
	-- The eyes and the mouth are the last three, and finer.
	strokes[n] = { stroke = stroke, parts = parts, line = if n > #Baked.strokes - 3 then LINE * 0.6 else LINE }
end
local nib = bar()
nib.Shape, nib.Color = Enum.PartType.Ball, inks.paper

-- The syllable, under its feet.
local foot = bar()
foot.Size = Vector3.one
local board, word = Instance.new("BillboardGui"), Instance.new("TextLabel")
board.LightInfluence, board.MaxDistance, board.ResetOnSpawn, board.Adornee, board.Parent = 0, 2000, false, foot, foot
word.Size, word.BackgroundTransparency, word.TextScaled, word.Font = UDim2.fromScale(1, 1), 1, true, Enum.Font.FredokaOne
word.TextColor3, word.Text, word.Parent = inks.rose, "", board
Letters.label(word, Color3.fromRGB(20, 14, 48))

local shown, pen, whole = 0, nil, nil -- strokes in the sky; the one being drawn; when it was finished
-- jeffrey sings it. One recording holds the whole song, and each tramp has its own stretch.
local singer
if Song.id ~= 0 then
	singer = Instance.new("Sound")
	singer.Name, singer.SoundId, singer.Volume, singer.PlaybackRegionsEnabled, singer.Parent = "Song", "rbxassetid://" .. Song.id, 0.8, true, SoundService
	task.spawn(function() game:GetService("ContentProvider"):PreloadAsync({ singer }) end)
end
local function sing(n)
	local cut = Song.cuts[n]
	if not singer or not cut then return end
	singer:Stop()
	singer.PlaybackRegion = NumberRange.new(cut[1], cut[1] + cut[2])
	singer:Play()
end
Shared:WaitForChild("Tramp").OnClientEvent:Connect(function(result)
	shown = result.drawn or shown
	if shown == 0 then pen, whole, word.Text = nil, nil, "" end
	if not result.sang then return end
	pen, whole = { n = result.sang, at = os.clock() }, nil
	word.Text = Baked.strokes[result.sang].text
	sing(result.sang)
end)

local function color(n, side)
	if whole then return if side < 0 then inks.mint elseif side > 0 then inks.rose else inks.paper end
	return if pen and pen.n == n then inks.rose else inks.paper
end
RunService:BindToRenderStep("Butterfly", Enum.RenderPriority.Camera.Value + 3, function()
	local camera, now = workspace.CurrentCamera, os.clock()
	local high, wide = HIGH, HIGH * camera.ViewportSize.X / math.max(1, camera.ViewportSize.Y)
	-- One size is the height of the drawing. The syllable takes a quarter more.
	local small, large = math.min(high * 0.5, wide * 0.8), math.min(high * 1.28, wide * 1.7)
	local grown = if whole then math.clamp((now - whole) / 0.8, 0, 1) else 0
	grown = grown * grown * (3 - 2 * grown)
	local size = small + (large - small) * grown
	-- A wide screen has room for it at the side.
	local x, y = if wide > high then wide - small * 0.7 else 0, small - high
	local place = camera.CFrame * CFrame.new(x * (1 - grown), y * (1 - grown), -DEPTH)

	local flap = if whole and not still then Pen.flap(now - whole) else 0
	local parts, places, tip = {}, {}, nil
	for n, one in strokes do
		local drawing = pen and pen.n == n
		local pieces, done = {}, true
		if n <= shown then pieces, done = Pen.trace(one.stroke, if drawing and not still then now - pen.at else math.huge) end
		if drawing and done and n == #strokes and shown == #strokes and not whole then whole = now end
		local thick, side = one.line * size, one.stroke.side
		for i, part in one.parts do
			local piece = pieces[i]
			part.Transparency = if piece then 0 else 1
			if piece then
				local a, b = Vector3.new(Pen.bend(side, piece[1], piece[2], flap)) * size, Vector3.new(Pen.bend(side, piece[3], piece[4], flap)) * size
				local long = (b - a).Magnitude
				part.Size, part.Color = Vector3.new(thick, thick * 0.4, long + thick * 0.8), color(n, side)
				table.insert(parts, part)
				table.insert(places, place * (if long > 0.01 then CFrame.lookAt((a + b) / 2, b, Vector3.zAxis) else CFrame.new(a)))
				if not done then tip = b end
			end
		end
	end
	nib.Transparency = if tip then 0 else 1
	if tip then
		nib.Size = Vector3.one * size * 0.06
		table.insert(parts, nib)
		table.insert(places, place * CFrame.new(tip))
	end
	board.Size = UDim2.fromScale(size * 0.7, size * 0.2)
	table.insert(parts, foot)
	table.insert(places, place * CFrame.new(0, -size * 0.64, 0))
	workspace:BulkMoveTo(parts, places, Enum.BulkMoveMode.FireCFrameChanged)
end)
