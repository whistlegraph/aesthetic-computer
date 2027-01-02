-- 👻 The people in rax on the web, drawn in this room as rax draws this room's people there
-- (rax/ghosts.mjs; rax/view.mjs:8372-8377): a ghost's head where the eye would be, the shadow a body
-- would cast, and nothing between. A ghost is not a character. It has no name, nothing meets it, and
-- it makes no sound.
--
-- The room hands over the web's bodies about four times a second (server/Ghosts.luau), 27 bytes each:
-- a number to tell one from the next, where its feet are and how fast it goes in rax's metres, and
-- its yaw. Between those each is drawn ahead along its velocity by the age of what was last heard,
-- counted from when it arrived here plus 0.1 s for the way, to 0.4 s and no further, and only a
-- rising body is moved in y (ghosts.mjs:128-135 `ahead`). What is drawn eases toward that at 14 a
-- second and is never snapped there, save the first time (ghosts.mjs:140-173 `Shades`). A body
-- unheard for 2 s is gone.
--
-- The head is rax's ghostHead (view.mjs:3177-3191), bar for bar: the twelve edges of a box 0.17 by
-- 0.21 by 0.19 m, a ring round its middle each way, the visor's two edges and two small lights for
-- eyes, 26 bars in all. rax draws them one flat colour; here they are neon, which light does not shade.
-- The shadow is cast by GHOST_BODY (ghosts.mjs:176), a box 0.5 by 1.8 by 0.3 m standing on the feet,
-- which rax does not draw. Roblox has no unseen thing that casts, so it is all but clear (SHADE).
--
-- A frame costs one pass over the ghosts there are (64 at most) and one CFrame each: a ghost's bars
-- are welded to its body box. Ghosts are made as they are first needed and kept for the next.
local Ghosts = {}

Ghosts.BODIES, Ghosts.GONE = 64, 2 -- (ghosts.mjs:31, :33: the most drawn, and the seconds unheard before one goes)
Ghosts.ALLOW, Ghosts.AHEAD, Ghosts.EASE = 0.1, 0.4, 14 -- (ghosts.mjs:35-36)
Ghosts.EYE = 1.7 -- m: the eye over the feet (world.mjs:501 eyeHeight)
Ghosts.BODY = { y = 0.9, w = 0.5, h = 1.8, d = 0.3 } -- (ghosts.mjs:176 GHOST_BODY)
Ghosts.STUD, Ghosts.ROW = 0.3, 27
local SHADE = 0.98 -- the body box's clearness

-- rax's ghostHead (view.mjs:3177-3191): each bar { x, y, z, w, h, d, colour }, in metres round the
-- eye, with rax's +z the way the head looks.
function Ghosts.head()
	local bars = {}
	local function box(x, y, z, w, h, d, color) table.insert(bars, { x, y, z, w, h, d, color }) end
	local w, h, d, t, pale, cz = 0.17, 0.21, 0.19, 0.012, "dfe6f5", -0.02
	for _, sy in { -1, 1 } do for _, sz in { -1, 1 } do box(0, sy * h / 2, cz + sz * d / 2, w + t, t, t, pale) end end
	for _, sx in { -1, 1 } do for _, sz in { -1, 1 } do box(sx * w / 2, 0, cz + sz * d / 2, t, h + t, t, pale) end end
	for _, sx in { -1, 1 } do for _, sy in { -1, 1 } do box(sx * w / 2, sy * h / 2, cz, t, t, d + t, pale) end end
	-- (A ring round its middle each way, so it reads as a cage and turns as one.)
	for _, sz in { -1, 1 } do box(0, 0, cz + sz * d / 2, w, t * 0.7, t * 0.7, pale) end
	for _, sx in { -1, 1 } do box(sx * w / 2, 0, cz, t * 0.7, t * 0.7, d, pale) end
	for _, sy in { -1, 1 } do
		box(0, sy * h / 2, cz, t * 0.7, t * 0.7, d, pale)
		box(0, sy * h / 2, cz, w, t * 0.7, t * 0.7, pale)
	end
	for _, sz in { -1, 1 } do box(0, 0, cz + sz * d / 2, t * 0.7, h, t * 0.7, pale) end
	for _, y in { 0.05, -0.01 } do box(0, y, 0.078, 0.165, 0.008, 0.008, "8b90a0") end -- the visor: its upper and lower edge only
	box(-0.04, 0.02, 0.08, 0.03, 0.02, 0.004, "51e3ee") -- two small lights for eyes
	box(0.04, 0.02, 0.08, 0.03, 0.02, 0.004, "51e3ee")
	return bars
end

-- What the room sent, read back: → { { id, x, y, z, vx, vy, vz, yaw }, … }, or nil when it is not
-- whole bodies, 64 at most, every number finite.
function Ghosts.unpack(b)
	if typeof(b) ~= "buffer" then return nil end
	local size = buffer.len(b)
	if size % Ghosts.ROW ~= 0 or size > Ghosts.BODIES * Ghosts.ROW then return nil end
	local rows = table.create(size / Ghosts.ROW)
	for i = 1, size / Ghosts.ROW do
		local at = (i - 1) * Ghosts.ROW
		local row = { buffer.readu8(b, at) }
		for k = 2, 7 do
			local n = buffer.readf32(b, at + 1 + (k - 2) * 4)
			if n ~= n or math.abs(n) == math.huge then return nil end
			row[k] = n
		end
		row[8] = buffer.readu16(b, at + 25)
		rows[i] = row
	end
	return rows
end

-- Where a body heard at (x, y, z) going (vx, vy, vz) is drawn `age` seconds on (ghosts.mjs:132-135).
function Ghosts.ahead(x, y, z, vx, vy, vz, age)
	local t = math.min(Ghosts.AHEAD, math.max(0, age))
	return x + vx * t, y + math.max(0, vy) * t, z + vz * t
end

local function turn360(yaw) return yaw % 360 end

-- The ghosts on this screen (ghosts.mjs:140-173 Shades). `take` is given the room's rows as they
-- arrive; `shown` gives each body to be drawn now, its `shown` the { x, y, z, yaw } it is drawn at,
-- in rax's metres at the feet. Every time is in seconds, off one clock.
function Ghosts.shades()
	local bodies, shades = {}, {}
	function shades.take(rows, now)
		if type(rows) ~= "table" then return end
		local told = {}
		for i = 1, math.min(#rows, Ghosts.BODIES) do
			local row = rows[i]
			local id = row[1]
			local kept = bodies[id] or { id = id }
			told[id] = true
			-- (Each telling is a sample new from the web, so its age starts when it got here.)
			kept.sample, kept.at = row, now
			bodies[id] = kept
		end
		-- (The rows are everyone there is: one who is not among them has left.)
		for id in bodies do
			if not told[id] then bodies[id] = nil end
		end
	end
	function shades.shown(now)
		local out = {}
		for id, b in bodies do
			if now - b.at >= Ghosts.GONE then
				bodies[id] = nil
				continue
			end
			local s = b.sample
			local x, y, z = Ghosts.ahead(s[2], s[3], s[4], s[5], s[6], s[7], now - b.at + Ghosts.ALLOW)
			if not b.shown then
				b.shown = { x, y, z, s[8] }
			else
				local k = 1 - math.exp(-Ghosts.EASE * math.min(0.25, math.max(0, now - b.last)))
				local shown = b.shown
				shown[1] += (x - shown[1]) * k
				shown[2] += (y - shown[2]) * k
				shown[3] += (z - shown[3]) * k
				shown[4] = turn360(shown[4] + ((s[8] - shown[4] + 540) % 360 - 180) * k) -- (the short way round)
			end
			b.last = now
			table.insert(out, b)
		end
		return out
	end
	return shades
end

-- A point at rax's (x, y, z) m and a yaw in degrees, in this room: → X, Y, Z in studs and the turn
-- about Y in radians. rax's z runs the other way, and a body at yaw looks along rax (sin, cos)
-- (world.mjs:1590-1594), which is this room's (sin, -cos): a turn of -yaw from looking along -Z.
function Ghosts.place(x, y, z, yaw)
	return x / Ghosts.STUD, y / Ghosts.STUD, -z / Ghosts.STUD, -math.rad(yaw)
end

function Ghosts.start(shared)
	local Run = game:GetService("RunService")
	local event = shared:WaitForChild("Ghosts")
	local M, B = 1 / Ghosts.STUD, Ghosts.BODY
	local bars = Ghosts.head()
	local function bare(p)
		p.CanCollide, p.CanQuery, p.CanTouch, p.Massless = false, false, false, true
		p.TopSurface, p.BottomSurface = Enum.SurfaceType.Smooth, Enum.SurfaceType.Smooth
	end
	-- One ghost: its body box, anchored, and the head's bars held to it.
	local function make()
		local body = Instance.new("Part")
		body.Name, body.Anchored, body.CastShadow, body.Transparency = "Ghost", true, true, SHADE
		body.Size, body.Color, body.Material = Vector3.new(B.w, B.h, B.d) * M, Color3.fromHex("dfe6f5"), Enum.Material.SmoothPlastic
		bare(body)
		for _, bar in bars do
			local p = Instance.new("Part")
			p.Anchored, p.CastShadow, p.Material, p.Color = false, false, Enum.Material.Neon, Color3.fromHex(bar[7])
			p.Size = Vector3.new(bar[4], bar[5], bar[6]) * M
			-- (The body box's middle is 0.9 m over the feet and the eye 1.7 m; the head's front is the box's -Z.)
			p.CFrame = CFrame.new(Vector3.new(bar[1], Ghosts.EYE - B.y + bar[2], -bar[3]) * M)
			bare(p)
			local weld = Instance.new("WeldConstraint")
			weld.Part0, weld.Part1, weld.Parent = body, p, p
			p.Parent = body
		end
		return body
	end

	local shades, spare, drawn, frame = Ghosts.shades(), {}, {}, 0
	event.OnClientEvent:Connect(function(packed)
		local rows = Ghosts.unpack(packed)
		if rows then shades.take(rows, os.clock()) end
	end)
	Run.RenderStepped:Connect(function()
		local shown = shades.shown(os.clock())
		if #shown == 0 and next(drawn) == nil then return end
		frame += 1
		for _, b in shown do
			local ghost = drawn[b.id]
			if not ghost then
				ghost = { body = table.remove(spare) or make() }
				drawn[b.id] = ghost
			end
			ghost.frame = frame
			local x, y, z, turn = Ghosts.place(b.shown[1], b.shown[2] + B.y, b.shown[3], b.shown[4])
			ghost.body.CFrame = CFrame.new(x, y, z) * CFrame.Angles(0, turn, 0)
			if not ghost.body.Parent then ghost.body.Parent = workspace end
		end
		-- One who has gone is put away for the next to use.
		for id, ghost in drawn do
			if ghost.frame ~= frame then
				ghost.body.Parent = nil
				table.insert(spare, ghost.body)
				drawn[id] = nil
			end
		end
	end)
end

return Ghosts
