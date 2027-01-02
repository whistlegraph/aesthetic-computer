-- Midlife: what is between dying and being back, as rax has it (rax/midlife.mjs, gib-place.mjs,
-- match.mjs respawn, world.mjs skyEntry). A body that dies is not put back at once. Its own screen
-- goes to the approach (client/Midlife.luau): a swim if the sea took it, a fall if anything
-- else did, toward a ring that is the "o" of "gib shop". Through the ring in time, it stands alive
-- in the Gib Shop, a gallery of three tables every shopper shares, and leaves by dropping through
-- the "o" of "rax bowl" in its floor. Missing the ring, or leaving the shop, it comes back to the
-- bowl out of the sky: 30 m over a place 5.4 m from the middle, at 22 m/s from the sea and 3 from the air.
--
-- WHERE THE SHOP IS (shared/Gib.luau has the whole of it): at rax's depth, its cube `0,-4,0`, 64 m under
-- the court, under a sea no eye sees through, and aside of the bowl. It is a closed room as rax's is
-- (gib-place.mjs:10 shopWalls; gib-showroom.mjs:124 gallery): four walls a metre thick, a floor, a ceiling,
-- and under the hole in its floor a well 18 m deep with a bottom (gib-showroom.mjs:177 apron). Nothing of
-- the sky or the sea shows from in it. The approach is the same place, as it is in rax (gib-place.mjs:1-2):
-- the ring is in the shop's front wall, so the eye that goes through it is in the shop already.
--
-- The walls are painted as rax paints them (gib-showroom.mjs:82 glass): no window is a window. Each pane is
-- a coloured horizon with hills in front of it. A face is drawn on a SurfaceGui the light does not touch,
-- since rax draws the room unlit, in its own colours; the two palettes (water and air, by what the shopper
-- died of) are both there, and each screen shows its own (client/Midlife.luau).
--
-- No body is seen out of place between lives: each new one is born where it is going, by its player's
-- RespawnLocation (the door of the shop, the sky over the bowl, or the court for a first arrival).
--
-- The times are rax's: 4 s to swim after the 1.25 s of sinking (which is not drawn here, so 5.25 s
-- in all), 1 s to fall with 0.96 s more while making for the ring, and in a round of waves 5, 7 or 9 s.
--
-- Not here: the shop's goods for sale (rax sells a printed shirt for money and a pop, sunglasses and
-- tees for bops, and this room has no bops) and their models (the three on the tables are plain blocks
-- under rax's names), the handle tees on the walls, the dressing mirror, the film of the death over the
-- exit, the ticker, the floor's inlaid arrows, the gun let go where its holder died (it is in the hand
-- again here), the pull down the well (a body falls it under the room's own gravity), and the return's
-- folding stones and filaments. The swim is the swimmer's own screen's to run, and the room takes its
-- word for the ring.
local Players = game:GetService("Players")
local Rax = game.ReplicatedStorage:WaitForChild("Rax")
local Stones, Gib = require(Rax.Stones), require(Rax.Gib)
local Shop = Gib.Shop
local R, A = Shop.room, Shop.approach
local Midlife = {}
local M = Gib.METRE
local hex = Color3.fromHex
Midlife.SHOP = Vector3.new(Gib.studs(0, 0, 0)) -- the middle of the shop's floor
local WELL = 18 -- metres down (gib-showroom.mjs:198)
local PULL = 11 * Shop.times.pull -- how far the sea's pull takes a body down the well: 17.6 m (midlife.mjs:31 pullPose)

local function at(x, y, z) return Vector3.new(Gib.studs(x, y, z)) end
-- A box by its corners, in the room's metres.
local function box(into, name, x0, x1, y0, y1, z0, z1, color, material)
	local p = Instance.new("Part")
	p.Name, p.Size, p.Position = name, Vector3.new(x1 - x0, y1 - y0, z1 - z0) * M, at((x0 + x1) / 2, (y0 + y1) / 2, (z0 + z1) / 2)
	p.Color, p.Material = hex(color), material or Enum.Material.SmoothPlastic
	p.Anchored, p.CastShadow, p.TopSurface, p.BottomSurface = true, false, Enum.SurfaceType.Smooth, Enum.SurfaceType.Smooth
	p.Parent = into
	return p
end
-- A face in rax's colours whatever the light. `name`: "water" or "air" for one palette's, "both" for every screen's.
-- → rect(u0, v0, u1, v1, top, bottom, turn): metres from the face's left and down from its top, as it is seen;
--   and ring(u, v, inner, outer, from, to, steps): a band round a point, its colour eased outward.
local function canvas(part, face, name, wide, high, ppm)
	local gui = Instance.new("SurfaceGui")
	gui.Name, gui.Face, gui.LightInfluence, gui.Enabled = name, face, 0, name ~= "air"
	gui.SizingMode, gui.CanvasSize, gui.ClipsDescendants = Enum.SurfaceGuiSizingMode.FixedSize, Vector2.new(wide * ppm, high * ppm), true
	gui.Parent = part
	local function rect(u0, v0, u1, v1, top, bottom, turn)
		local f = Instance.new("Frame")
		f.BorderSizePixel, f.AnchorPoint = 0, Vector2.new(0.5, 0.5)
		f.Position, f.Size = UDim2.fromOffset((u0 + u1) / 2 * ppm, (v0 + v1) / 2 * ppm), UDim2.fromOffset(math.abs(u1 - u0) * ppm, math.abs(v1 - v0) * ppm)
		f.Rotation = turn or 0
		if bottom and bottom ~= top then
			f.BackgroundColor3 = Color3.new(1, 1, 1)
			local fade = Instance.new("UIGradient")
			fade.Color, fade.Rotation, fade.Parent = ColorSequence.new(hex(top), hex(bottom)), 90, f
		else
			f.BackgroundColor3 = hex(top)
		end
		f.Parent = gui
		return f
	end
	local function ring(u, v, inner, outer, from, to, steps)
		for i = 1, steps do
			local a, b = inner + (outer - inner) * (i - 1) / steps, inner + (outer - inner) * i / steps
			local f, round, line = Instance.new("Frame"), Instance.new("UICorner"), Instance.new("UIStroke")
			f.BackgroundTransparency, f.BorderSizePixel, f.AnchorPoint = 1, 0, Vector2.new(0.5, 0.5)
			f.Position, f.Size = UDim2.fromOffset(u * ppm, v * ppm), UDim2.fromOffset(a * 2 * ppm, a * 2 * ppm)
			round.CornerRadius, round.Parent = UDim.new(0.5, 0), f
			-- (A hair over its width, so no seam shows between one band and the next.)
			line.Thickness, line.Color, line.Parent = (b - a) * ppm + 0.75, hex(from):Lerp(hex(to), (i - 0.5) / steps), f
			f.Parent = gui
		end
	end
	return gui, rect, ring
end
local function flat(part, face, color)
	local _, rect = canvas(part, face, "both", 1, 1, 8)
	rect(0, 0, 1, 1, color)
end

-- A side wall's inner face (gib-showroom.mjs:82 glass): a horizon behind aluminium frames. `side`: -1 the wall
-- at -x. Along the wall a face is seen left to right: toward the far end on the -x wall, from it on the other.
local function pane(part, face, side, name, ink)
	local long, tall = R.back - R.front, R.roof + 1
	local _, rect = canvas(part, face, name, long, tall, 40)
	local function u(z) return if side < 0 then z - R.front else R.back - z end -- (z: the room's)
	local function v(y) return A.ceiling - y end -- (y: the approach's, where the eye's level is 0)
	local function fill(z0, z1, y0, y1, top, bottom, turn) return rect(u(z0), v(y1), u(z1), v(y0), top, bottom, turn) end
	fill(R.front, R.back, A.floor, 0.38, ink.sky, ink.glass)
	fill(R.front, R.back, 0.38, A.ceiling, ink.accent, ink.sky)
	-- The hills (:94-99): a peak each 1.5 m, drawn here in six steps between one and the next.
	local function peak(t) return -0.44 + 0.39 * math.sin(t * 0.82 + side) + 0.23 * math.sin(t * 1.61) end
	local i = 0
	while R.front + i * 1.5 < R.back do
		local a = R.front + i * 1.5
		local b = math.min(R.back, a + 1.5)
		for k = 0, 5 do
			fill(a + (b - a) * k / 6, a + (b - a) * (k + 1) / 6, A.floor, peak(i) + (peak(i + 1) - peak(i)) * (k + 0.5) / 6, ink.glass, ink.shade)
		end
		i += 1
	end
	-- The frames, and the light across each pane (:100-107).
	local z = R.front + 0.08
	while z < R.back do
		if z + 2.2 < R.back then
			local lean = math.deg(math.atan2(1.69, A.ceiling - 0.31)) * (if side < 0 then -1 else 1)
			local glint = rect(u(z + 1.12) - 0.13, v(A.ceiling) - 0.2, u(z + 1.12) + 0.13, v(0.31) + 0.2, ink.glass, "e6f6fc", lean)
			glint.BackgroundTransparency = 0.35
		end
		fill(z - 0.0325, z + 0.0325, A.floor, A.ceiling, "bcc8d1")
		z += 2.2
	end
	fill(R.front, R.back, A.floor, A.floor + 0.36, "f2efeb", "dcdadb")
	fill(R.front, R.back, A.ceiling - 0.32, A.ceiling, "b2b8bd")
	fill(R.front, R.back, A.ceiling - 0.367, A.ceiling - 0.317, ink.accent)
end

-- The end wall (:159-171): pale, a coloured pillar in each corner, and rax's mark, which is the "rax" of "rax bowl".
local function ending(part, name, ink)
	local wide = (R.half + 1) * 2
	local _, rect = canvas(part, Enum.NormalId.Back, name, wide, R.roof + 1, 60)
	local function u(x) return x + R.half + 1 end
	local function v(y) return A.ceiling - y end
	rect(0, v(A.ceiling), wide, v(A.floor), "ffffff", "d1d2d1")
	for _, s in { -1, 1 } do
		rect(u(s * (R.half - 0.3)) - 0.265, v(A.ceiling), u(s * (R.half - 0.3)) + 0.265, v(A.floor), ink.accent)
		rect(u(s * (R.half - 0.63)) - 0.028, v(A.ceiling), u(s * (R.half - 0.63)) + 0.028, v(A.floor), ink.accent)
	end
	-- (The mark reads from the left as a sign does. Its shadow is the same pixels in grey, a little aside and down.)
	local mark = Shop.mark
	local unit = 3.4 / mark.wide
	for _, shadow in { true, false } do
		for _, p in mark.pixels do
			local x, y = (p[1] - mark.wide / 2) * unit, (if shadow then 0.28 else 0.32) + (mark.high / 2 - p[2]) * unit
			if shadow then x -= 0.024 end
			rect(u(x), v(y + unit), u(x + unit), v(y), if shadow then "afb3bc" else p[3])
		end
	end
	-- The arrow under it points down at the way out (:170-171).
	for _, s in { -1, 1 } do
		rect(u(s * 0.185) - 0.23, v(-0.815), u(s * 0.185) + 0.23, v(-0.975), ink.accent, nil, -s * math.deg(math.atan2(0.27, 0.37)))
	end
end

-- The rings round the hole in the floor (:180 bands), on a sheet of nothing laid over the stone.
local function rings(sheet, name, ink, span)
	local _, _, ring = canvas(sheet, Enum.NormalId.Top, name, span, span, 100)
	local r, bands = R.exit.radius, { { 0, "ffffff" }, { 0.07, ink.glow }, { 0.16, ink.accent }, { 0.28, ink.shade }, { 0.34, "abaeb0" }, { 0.6, "f3f3ed" }, { 0.98, "e6e7e5" } }
	for i = 1, #bands - 1 do
		ring(span / 2, span / 2, r + bands[i][1], r + bands[i + 1][1], bands[i][2], bands[i + 1][2], if i > 4 then 4 else 2)
	end
end

-- The well's wall (:196-199): lit at its lip, deep below, paling to the sky's colour at its foot, with six thin rings.
local function shaft(part, name, ink, wide)
	local _, rect = canvas(part, Enum.NormalId.Front, name, wide, WELL, 40)
	rect(0, 0, wide, 0.44, ink.glow, ink.accent)
	rect(0, 0.44, wide, 2.7, ink.shade, ink.deep)
	rect(0, 2.7, wide, WELL, ink.deep, ink.sky)
	for _, h in { 1.1, 2.1, 3.6, 5.4, 8.2, 12.6 } do rect(0, h, wide, h + 0.035, ink.glow, ink.accent) end
end

-- The gallery (rax/gib-place.mjs shopWalls): 11.1 m wide, 15.3 long, 4.8 high. Ahead is -z here.
local function gallery(Type)
	local shop = Instance.new("Folder")
	shop.Name = "GibShop"
	local palettes = { water = Shop.water, air = Shop.air }
	local W = R.walls
	local function wall(name, b, color) return box(shop, name, b[1], b[2], b[3], b[4], b[5], b[6], color) end
	local left, right = wall("Left", W[1], Shop.water.glass), wall("Right", W[2], Shop.water.glass)
	local front, back = wall("Front", W[3], Shop.water.glass), wall("Back", W[4], "d1d2d1")
	wall("Ceiling", W[5], "c9cfd1")
	for name, ink in palettes do
		pane(left, Enum.NormalId.Right, -1, name, ink)
		pane(right, Enum.NormalId.Left, 1, name, ink)
		ending(back, name, ink)
		-- Behind a body that is in, the ring is shut (:253 back): the sky's colour down to the glass's.
		local _, rect = canvas(front, Enum.NormalId.Front, name, (R.half + 1) * 2, R.roof + 1, 8)
		rect(0, 0, (R.half + 1) * 2, R.roof, ink.sky, ink.glass)
	end

	-- The floor (:128-141): stone under the aisle, oak under the real things, a lit grid under the virtual ones,
	-- up to the apron round the hole. Under the tiles, and a metre down as the walls go, the joints' grey.
	local apron = R.exit.z - 3.4
	box(shop, "Floor", -R.half - 1, R.half + 1, -1, -0.02, R.front - 1, apron, "babfc0")
	local deep = (apron - R.front) / 15
	for i = 0, 14 do
		for j = -3, 2 do
			local z, x = R.front + i * deep, j * R.half / 3
			local edge, inside, real, odd = j == -3 or j == 2, j == -1 or j == 0, j < 0, (i + j) % 2 == 1
			local ink = if inside then "f7f6f0" elseif real then (if edge then "d9b17f" else "e6c08e") elseif odd then "a9ecdd" else "c9f6ea"
			flat(box(shop, "Tile", x + 0.007, x + R.half / 3 - 0.007, -0.02, 0, z + 0.008, z + deep - 0.008, ink), Enum.NormalId.Top, ink)
		end
	end
	-- The apron, round a hole 3.6 m across: four stones and a corner piece in each angle, so the hole has eight sides.
	local e, r = R.exit, R.exit.radius
	for _, b in { { -R.half - 1, R.half + 1, apron, e.z - r }, { -R.half - 1, R.half + 1, e.z + r, R.back }, { -R.half - 1, e.x - r, e.z - r, e.z + r }, { e.x + r, R.half + 1, e.z - r, e.z + r } } do
		flat(box(shop, "Apron", b[1], b[2], -1, 0, b[3], b[4], "e6e7e5"), Enum.NormalId.Top, "e6e7e5")
	end
	local hole = at(e.x, 0, e.z)
	local side = 2 * r * math.tan(math.pi / 8)
	for k = 0, 7 do
		local turn = CFrame.Angles(0, k * math.pi / 4, 0)
		if k % 2 == 1 then
			local corner = box(shop, "Corner", 0, side, -1, -0.002, 0, 0.8, "f3f3ed")
			corner.CFrame = CFrame.new(hole) * turn * CFrame.new(0, -0.501 * M, -(r + 0.4) * M)
		end
		-- The well under it, down to its foot.
		local panel = box(shop, "Well", 0, side + 0.12, 0, WELL, 0, 0.2, Shop.water.deep)
		panel.CFrame = CFrame.new(hole) * turn * CFrame.new(0, -WELL / 2 * M, -(r + 0.1) * M) * CFrame.Angles(0, math.pi, 0)
		for name, ink in palettes do shaft(panel, name, ink, side + 0.12) end
	end
	local foot = box(shop, "Foot", e.x - r - 0.4, e.x + r + 0.4, -WELL - 0.5, -WELL, e.z - r - 0.4, e.z + r + 0.4, Shop.water.sky)
	foot.CanCollide = false -- (a body is taken back to the bowl before its foot: nothing stands here)
	local sheet = box(shop, "Rings", e.x - r - 1, e.x + r + 1, 0.004, 0.012, e.z - r - 1, e.z + r + 1, "ffffff")
	sheet.Transparency, sheet.CanCollide, sheet.CanQuery, sheet.CanTouch = 1, false, false, false
	for name, ink in palettes do
		rings(sheet, name, ink, (r + 1) * 2)
		local _, rect = canvas(foot, Enum.NormalId.Top, name, 1, 1, 8)
		rect(0, 0, 1, 1, ink.sky)
	end

	-- The ceiling (:143-152): white panels, and two rails of light the length of the room.
	local wide, long = R.half * 2 / 5, (R.back - R.front) / 10
	for j = -2, 2 do
		for i = 0, 9 do
			local x, z, ink = j * wide, R.front + i * long, if j == 0 or math.abs(j) == 2 then "f3f5f4" else "ffffff"
			local panel = box(shop, "Panel", x - wide / 2 + 0.036, x + wide / 2 - 0.036, R.roof - 0.018, R.roof, z + 0.041, z + long - 0.041, ink)
			panel.CanCollide = false
			flat(panel, Enum.NormalId.Bottom, ink)
		end
	end
	for _, s in { -1, 1 } do
		box(shop, "Rail", 1.08 * s - 0.028, 1.08 * s + 0.028, R.roof - 0.0515, R.roof - 0.0085, R.front, R.back, "acb1b3").CanCollide = false
		local strip = box(shop, "Light", 1.08 * s - 0.019, 1.08 * s + 0.019, R.roof - 0.0755, R.roof - 0.0485, R.front, R.back, "ffffff", Enum.Material.Neon)
		strip.CanCollide = false
		local glow = Instance.new("SurfaceLight")
		glow.Face, glow.Angle, glow.Range, glow.Brightness, glow.Color, glow.Shadows = Enum.NormalId.Bottom, 170, 40, 1.2, Color3.new(1, 1, 1), false
		glow.Parent = strip
	end
	-- (rax draws the room unlit. What is not painted, the bodies and the tables, is lit evenly from under the ceiling.)
	for _, z in { R.front + 2.5, 0, R.back - 2.5 } do
		local lamp = box(shop, "Lamp", -0.05, 0.05, R.roof - 1.2, R.roof - 1.1, z - 0.05, z + 0.05, "ffffff")
		lamp.Transparency, lamp.CanCollide, lamp.CanQuery = 1, false, false
		local light = Instance.new("PointLight")
		light.Range, light.Brightness, light.Color, light.Shadows = 45, 1, Color3.new(1, 1, 1), false
		light.Parent = lamp
	end

	-- A board over each side of the aisle (:115 sign): the real things on one side, the virtual on the other.
	for _, s in { -1, 1 } do
		local real = s < 0
		local x, y, z = s * 2.9, 3.2, R.front + 6.4
		local board = box(shop, "Sign", x - 1.25, x + 1.25, y - 0.31, y + 0.31, z + 0.005, z + 0.055, if real then "7a4a26" else "0d1225")
		board.CanCollide = false
		for _, rod in { -1, 1 } do box(shop, "Rod", x + rod * 0.9 - 0.015, x + rod * 0.9 + 0.015, y + 0.31, R.roof, z + 0.015, z + 0.045, "b0b8bd").CanCollide = false end
		local face = Instance.new("SurfaceGui")
		face.Name, face.Face, face.LightInfluence, face.CanvasSize, face.Parent = "both", Enum.NormalId.Back, 0, Vector2.new(500, 124), board
		local ink = hex(if real then "ffe9c9" else "9ef1d9")
		local name, across = Type.draw(face, if real then "Real" else "Virtual", ink, 6, "small")
		name.Position = UDim2.fromOffset(250 - across * 3, 22)
		local line, under = Type.draw(face, if real then "comes in a box" else "worn in rax", ink, 3, "small")
		line.Position = UDim2.fromOffset(250 - under * 1.5, 86)
	end

	-- Three tables (:52 top; midlife.mjs:5), and on each what rax shows there, under its name and price.
	local function words(on, text, color, high)
		local label = Instance.new("BillboardGui")
		label.Adornee, label.StudsOffset, label.LightInfluence, label.MaxDistance = on, Vector3.new(0, high, 0), 0, 90
		local letters, across = Type.draw(label, text, hex(color), 3, nil, true)
		label.Size, label.Parent = UDim2.fromOffset((across + 1) * 3, 33), on
		letters.Position = UDim2.fromOffset(0, 0)
	end
	for i, t in R.tables do
		local w, d, h = t.wide, t.deep, t.high
		for _, s in { -1, 1 } do box(shop, "Table" .. i, t.x + s * (w / 2 - 0.13) - 0.075, t.x + s * (w / 2 - 0.13) + 0.075, 0, 0.72, t.z - d / 2 + 0.125, t.z + d / 2 - 0.125, "d49c65", Enum.Material.Wood) end
		box(shop, "Table" .. i, t.x - w / 2 + 0.19, t.x + w / 2 - 0.19, h - 0.212, h - 0.12, t.z - d / 2 + 0.19, t.z + d / 2 - 0.19, "ae744a", Enum.Material.Wood)
		box(shop, "Table" .. i, t.x - w / 2, t.x + w / 2, h - 0.144, h, t.z - d / 2, t.z + d / 2, "e2ae75", Enum.Material.Wood)
		-- (rax's table is solid to a body all the way down: gib-place.mjs:16.)
		local solid = box(shop, "Table" .. i, t.x - w / 2, t.x + w / 2, 0, h, t.z - d / 2, t.z + d / 2, "e2ae75")
		solid.Transparency = 1
	end
	for _, show in { { 2, "Gib T $30", "01408d", Vector3.new(0.55, 0.7, 0.12) }, { 1, "Pop 8 bops", "f6374b", Vector3.new(0.14, 0.14, 0.14) }, { 3, "Sunglasses 16 bops", "0c0c0c", Vector3.new(0.36, 0.09, 0.05) } } do
		local t, size = R.tables[show[1]], show[4]
		local thing = box(shop, "Sample", t.x - size.X / 2, t.x + size.X / 2, t.high + 0.12, t.high + 0.12 + size.Y, t.z - size.Z / 2, t.z + size.Z / 2, show[3])
		thing.CanCollide = false
		words(thing, show[2], "ffdf87", 2.6)
	end
	local sign = box(shop, "Out", e.x - 0.05, e.x + 0.05, 0.05, 0.15, e.z - 0.05, e.z + 0.05, "ffffff")
	sign.Transparency, sign.CanCollide, sign.CanQuery = 1, false, false
	words(sign, "rax b wl", "ffffff", 5)
	shop.Parent = workspace
	return shop
end

-- Where a new body is born: nowhere a screen can see it out of place.
local function born(name, where)
	local spawn = Instance.new("SpawnLocation")
	spawn.Name, spawn.Anchored, spawn.CanCollide, spawn.CanQuery, spawn.Transparency = name, true, false, false, 1
	spawn.Neutral, spawn.Duration, spawn.Size, spawn.Position = true, 0, Vector3.new(4, 1, 4), where
	spawn.Parent = workspace
	return spawn
end

function Midlife.new(shared, arms, scheme)
	local Type = require(shared:WaitForChild("Type"))
	Players.CharacterAutoLoads = false
	-- (The shop and its well are under the height Roblox took fallen things at, -120 studs, so that height is
	-- under them now: -320, in default.project.json, which a script may read and not set.)
	if workspace.FallenPartsDestroyHeight > (Gib.AT.y - WELL - 2) * M then warn("the Gib Shop is under FallenPartsDestroyHeight: its shoppers will be taken") end
	local court = workspace:FindFirstChildOfClass("SpawnLocation") -- (the room's own, on the court: init.server.luau)
	gallery(Type)
	local door = Gib.spawn(0)
	local SKY = Stones.height(5.4) + 30
	local inShop, inSky = born("GibDoor", at(door.x, 0, door.z) - Vector3.new(0, 0.5, 0)), born("Sky", Vector3.new(0, SKY * M, 0))
	local event = Instance.new("RemoteEvent")
	event.Name, event.Parent = "Midlife", shared
	local state = setmetatable({}, { __mode = "k" }) -- player → { at, till, kind, held }

	-- Out of the sky over the bowl (world.mjs skyEntry).
	local Cameras = require(shared:WaitForChild("Cameras"))
	local function sky(player, drowned)
		if Cameras.is(player) then return end
		player:SetAttribute("Shop", nil)
		player:SetAttribute("Midlife", nil)
		state[player] = nil
		task.spawn(function()
			player.RespawnLocation = inSky
			player:LoadCharacter()
			local body = player.Character
			local root = body and body:WaitForChild("HumanoidRootPart", 5)
			if not root then return end
			local turn = math.random() * math.pi * 2
			local place = Vector3.new(math.sin(turn) * 5.4, SKY + 1.7, math.cos(turn) * 5.4) * M
			root.CFrame = CFrame.lookAt(place, Vector3.new(0, place.Y, 0))
			root.AssemblyLinearVelocity = Vector3.new(0, -(if drowned then 22 else 3) * M, 0)
		end)
	end
	-- Into the shop, where the body came through the ring and looking the way it looked (gib-place.mjs:37 shopEntry),
	-- or at the first of the door's places clear of the shoppers there (:23 openEntrance).
	local function shop(player, x, y, yaw, pitch)
		local crossed = Gib.crossing(x, y, yaw, pitch)
		local others = {}
		for _, other in Players:GetPlayers() do
			local root = other ~= player and other:GetAttribute("Shop") and other.Character and other.Character:FindFirstChild("HumanoidRootPart")
			if root then
				local p = (root.Position - Midlife.SHOP) / M
				table.insert(others, { x = p.X, z = -p.Z })
			end
		end
		local pose = Gib.open(Gib.entry(crossed), others)
		player:SetAttribute("Midlife", nil)
		player:SetAttribute("Shop", state[player] and state[player].kind or "air")
		state[player] = nil
		task.spawn(function()
			player.RespawnLocation = inShop
			player:LoadCharacter()
			local body = player.Character
			local root = body and body:WaitForChild("HumanoidRootPart", 5)
			if not root then return end
			-- (It stands as high as it was born standing, and as much higher as it crossed over the eye's level: midlife.mjs:116.)
			local feet = at(pose.x, 0, pose.z)
			root.CFrame = CFrame.new(feet.X, root.Position.Y + math.max(0, crossed.y) * M, feet.Z) * CFrame.Angles(0, Gib.turn(pose.yaw), 0)
			root.AssemblyLinearVelocity = Vector3.zero
		end)
	end

	local function died(player, body)
		local kind = if body:GetAttribute("Drowned") then "water" else "air"
		if player:GetAttribute("Shop") then return sky(player, player:GetAttribute("Shop") == "water") end
		local now = workspace:GetServerTimeNow()
		local wait = if kind == "water" then 5.25 else 1
		if scheme.id == "flying-heads" then wait = 5 + 2 * math.min(2, math.max(0, #Players:GetPlayers() - 1)) end
		if body:GetAttribute("Rox") then wait = math.max(wait, 3) end -- (🚀 ended by a rocket: time to see the shop. rax/match.mjs:4353)
		state[player] = { at = now, till = now + wait, kind = kind }
		player:SetAttribute("MidlifeAt", now)
		player:SetAttribute("MidlifeFor", if kind == "water" then 5.25 else wait)
		player:SetAttribute("Midlife", kind)
	end
	local function watch(player)
		-- 🎥 The room's own camera is nobody's body (shared/Cameras.luau): it is never given one.
		if require(shared:WaitForChild("Cameras")).is(player) then return end
		local function body(b)
			local human = b:WaitForChild("Humanoid", 10)
			if human then human.Died:Connect(function() died(player, b) end) end
		end
		player.CharacterAdded:Connect(body)
		if player.Character then
			task.spawn(body, player.Character)
		else
			task.spawn(function()
				player.RespawnLocation = court
				player:LoadCharacter()
			end)
		end
	end
	Players.PlayerAdded:Connect(watch)
	for _, player in Players:GetPlayers() do watch(player) end

	event.OnServerEvent:Connect(function(player, what, x, y, yaw, pitch)
		local s = state[player]
		if not s then return end
		local now = workspace:GetServerTimeNow()
		if what == "ring" and now <= s.till + 0.3 and now - s.at > 0.5 then shop(player, x, y, yaw, pitch)
		elseif what == "hold" and s.kind == "air" and not s.held then s.held, s.till = true, s.till + Shop.times.grace end
	end)

	task.spawn(function()
		local lost = setmetatable({}, { __mode = "k" })
		while task.wait(0.1) do
			local now = workspace:GetServerTimeNow()
			for _, player in Players:GetPlayers() do
				-- 🎥 The room's own camera is nobody's body: it is never given one, and one it has is taken away.
				if Cameras.is(player) then
					if player.Character then player.Character:Destroy() player.Character = nil end
					continue
				end
				local s, body = state[player], player.Character
				if s and now >= s.till then sky(player, s.kind == "water") end
				-- Down the shop's hole, and back to the bowl: the eye 4 m under the floor after any other death
				-- (midlife.mjs:128), and as far as the sea pulls after the sea (:31, 17.6 m).
				local root, kind = body and body:FindFirstChild("HumanoidRootPart"), player:GetAttribute("Shop")
				if kind and root and root.Position.Y < Midlife.SHOP.Y - (if kind == "water" then PULL else 4.65) * M then sky(player, kind == "water") end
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
