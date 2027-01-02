-- 🎐 The five bells on the bowl's rail (rax/bell-grip.mjs, pool-view.mjs windChimes and drawChimes,
-- sfx.mjs windBell): furin, one note of the room's scale on each, G A B D E. Three hang past one end
-- of the walkway and two past the other. A bracket grows from the rail and reaches 0.45 m along it to
-- a pin; from the pin swing a heavy cup and, inside it, a clapper on a rod with a paper sail under it.
-- Only the clapper meeting the cup's rim makes a sound.
--
--   the swing    rax's own two pendulums, 60 times a second by the room's clock, so every screen
--                swings them alike: the cup and the sail each pulled by the wind and by their weight,
--                the sail's eddies setting its beat, the rim a stop 0.245 rad either side of the cup
--                (restitution 0.4, inertia ratio 0.18). A meeting faster than 0.13 rad/s rings, a
--                second apart at the soonest, or 0.09 s under a hand.
--   the wind     rax reads the weather over Los Angeles and the tub's course. This room has no
--                weather, so the air is still, and what crosses the rail is the tub's own way, 1.8 m/s
--                (client/Surface.luau). That alone rings nothing: along the rail it leaves them still.
--   the rocking  the rail carries each pin sideways as the tub rocks, and the light clapper is thrown
--                further than the cup (pool-view.mjs ROCK): in rax about a strike every six seconds
--                from the swell alone. The tub's rocking is worked out here as rax floats it
--                (bowl-ship.mjs floatAt: 24 columns of water under the hull, a breaker's blow and the
--                water it leaves on deck), on this room's own sea and tide. Only the bells feel it:
--                this room's deck is drawn level.
--   a hand       E, F or RT with empty hands, within 1.3 m of a bell nobody has: the body stands
--                where it is, and the way it leans on the stick and turns its look draws the cord
--                along the bell's swing, -1 to 1. The look picks the octave: over 22° up the one above,
--                over 22° down the one below. The same key again, a jump or X lets go. The room keeps
--                whose hand is on which bell (server/Bells.server.luau), so all see and hear it.
--   the sound    by the wind (bell0 … bell4): 0.012 + 0.026 · how hard. By a hand (bellHand*, and its
--                rim apart, bellRim*): 0.02 + 0.06 · hard^1.5, the rim at 0.24 + 0.14 · hard of that. A
--                bell rung again while it rings has what still rings eased to half; ten of a hand's
--                strikes ring at once at most, the oldest let down in a blink (sfx.mjs strike).
--   the key      a small keyboard over a bell as it is struck, its note lit in the bell's colour, for 1.1 s.
--
-- Not here: the weather's wind and gusts (air.mjs); the tub's drift and turn in the float, and the
-- deck's lean under the bells; a duck to let go; a touch screen's Use; the hand drawn on the cord; the
-- walkway's piano and its voice panel beside the bells.
local Players, Run, Input = game:GetService("Players"), game:GetService("RunService"), game:GetService("UserInputService")
local METRE = 1 / 0.3
-- A Roblox volume to one of rax's: what this room's other sounds were set by (0.9 for rax's 0.031).
local LOUD = 29
-- A sample is its partials together, as loud as a file can be (sounds.mjs wav): the most they reach, for a level of 1.
local PEAK_WIND, PEAK_HAND = 1.56, 1.356

-- Where they hang (bell-grip.mjs CHIME, mount; bowl-walk.mjs WALK). rax's metres, the court at 0.
local RAIL_AT, WALK_Y, RAIL = 16.15, 4.1, 1
local FAN, ARM, RISE, LIP, POSTS = math.pi / 5, 0.45, 1.14, 0.4, { 2.4, 3.4, 4.4, 28.1, 29.1 }
local NOTES, COLORS = { "G", "A", "B", "D", "E" }, { 0x26e4d2, 0xff6c88, 0x9ea0ff, 0xff913d, 0x92ed69 }
local GRIP = { hold = 0.62, reach = 1.3, tall = 1.1, swing = 0.7, ease = 0.5, high = 22 }
local function mounts()
	local out = {}
	for i, post in POSTS do
		local step = i - 1
		local yaw = post * math.pi / 32
		local tx, tz = math.cos(yaw), -math.sin(yaw)
		local swing = yaw + (step - 2) * FAN + FAN * 0.42
		out[i] = { x = -tz * RAIL_AT + tx * ARM, y = WALK_Y + RAIL + RISE, z = tx * RAIL_AT + tz * ARM, yaw = yaw, swing = swing,
			dx = math.cos(swing), dz = -math.sin(swing), step = step, size = 1.08 - 0.04 * step }
	end
	return out
end

-- 🛶 The tub afloat (bowl-ship.mjs pressure, floatAt), 15 times a second: how fast its deck is tipping.
local SWELLS = { { 0.77, 11, 0.28, 0.08 }, { 0.46, 7.3, 1.96, 0.12 }, { 0.82, 5.2, -0.39, 0.28 }, { 0.48, 3.95, 0.81, 0.29 }, { 0.29, 3.16, -1.28, 0.31 }, { 0.18, 2.56, 0.18, 0.32 } }
local SPEED, SEA, WATERLINE = 1.8, -1.4, 14.1 + 0.55 * 0.1 / 0.75 -- (the hull's radius at the sea's face: hullRadius)
local RATE, PAST = 15, 120
local TIDE = { epoch = 1797120000, period = 199, step = -math.pi * (3 - math.sqrt(5)), end_ = 58, drain = 42 }
local function smooth(x)
	x = math.clamp(x, 0, 1)
	return x * x * (3 - 2 * x)
end
local function float()
	local swells, columns = {}, {}
	for i, s in SWELLS do
		local w = 2 * math.pi / s[2]
		local k = w * w / 9.81
		swells[i] = { h = s[1], sharp = s[4], x = math.sin(s[3]), z = math.cos(s[3]), k = k, turn = w + k * math.cos(s[3]) * SPEED }
	end
	for i = 0, 23 do
		local a, r = i * math.pi / 12, WATERLINE * (if i % 2 == 1 then math.sqrt(0.75) else 0.5)
		local x, z, phase = r * math.sin(a), r * math.cos(a), {}
		for k, w in swells do phase[k] = w.k * (x * w.x + z * w.z) end
		columns[i + 1] = { x = x, z = z, draft = if i % 2 == 1 then 2.25 else 3.45, phase = phase }
	end
	local torque = 4 / (#columns * WATERLINE * WATERLINE)
	local pressures, poses = {}, {}
	-- The sea under each column at a tick, and the breaker: it lifts the side it strikes, and the water it leaves weighs the tub down.
	local function pressure(tick, shift)
		local kept = pressures[tick]
		if kept then return kept end
		local t = tick / RATE
		local sea, since = t % 86400, t - TIDE.epoch + shift -- (the sea's clock is client/Surface.luau's, the tide's shared/Tide.luau's)
		local heights = table.create(#columns)
		for c, col in columns do
			local height = 0
			for k, w in swells do
				local cos = math.cos(w.turn * sea + col.phase[k])
				height += w.h * (cos + w.sharp * (cos * cos - 0.5))
			end
			heights[c] = height
		end
		local age, bearing = since % TIDE.period, (math.floor(since / TIDE.period) * TIDE.step) % (2 * math.pi)
		local impact = math.exp(-((age - 4.83) ^ 2) / 0.85)
		local load = smooth((age - 5) / 2) * smooth((TIDE.end_ - age) / (TIDE.end_ - TIDE.drain))
		local tilt = 0.119 * impact - 0.012 * load
		kept = { heights = heights, impact = impact, load = load, tiltX = tilt * math.sin(bearing), tiltZ = tilt * math.cos(bearing) }
		pressures[tick] = kept
		return kept
	end
	-- A short damped history, rebuilt at any tick with nothing carried over. → how fast the deck tips along x and z
	local function at(tick, shift)
		local kept = poses[tick]
		if kept then return kept end
		local lift, sx, sz, vy, vx, vz = 0, 0, 0, 0, 0, 0
		for ago = PAST, 0, -1 do
			local p = pressure(tick - ago, shift)
			local force, mx, mz = 0, 0, 0
			for c, col in columns do
				-- A column clear of the water can lose only its own buoyancy.
				local depth = math.max(-col.draft, p.heights[c] - lift - sx * col.x - sz * col.z)
				force += depth
				mx += col.x * depth
				mz += col.z * depth
			end
			vy += (3.25 * (force / #columns + 1.08 * p.impact - 0.38 * p.load) - 2.12 * vy) / RATE
			vx += (4.7 * (mx * torque + p.tiltX) - 2.18 * vx) / RATE
			vz += (4.7 * (mz * torque + p.tiltZ) - 2.18 * vz) / RATE
			lift += vy / RATE
			sx += vx / RATE
			sz += vz / RATE
		end
		kept = { vx = vx, vz = vz }
		poses[tick] = kept
		for old in poses do
			if old < tick - 4 then poses[old] = nil end
		end
		for old in pressures do
			if old < tick - PAST - 8 then pressures[old] = nil end
		end
		return kept
	end
	return function(seconds, shift)
		local tick = math.floor(seconds * RATE)
		local f, a, b = seconds * RATE - tick, at(tick, shift), at(tick + 1, shift)
		return a.vx + f * (b.vx - a.vx), a.vz + f * (b.vz - a.vz)
	end
end

-- 🎐 The swing (pool-view.mjs windChimes). `ring(bell, step, hard, hand)` is called at a strike; `held[n]`
-- is { pull, oct } for a bell with a hand on its cord; `shift` is a test place's seconds on the tide.
local HZ, FLAP, SAIL, ROCK, CONTACT = 60, 3.9, 0.3, 2.2, math.asin((0.14 - 0.043) / LIP)
local function chimes()
	local bells, rates, tick = mounts(), float(), nil
	for _, b in bells do
		b.cross = -SPEED * b.dz -- (still air: what crosses the hinge is the tub's way, along rax's z)
		b.wind = math.tanh(b.cross / 1.65)
	end
	return bells, function(seconds, held, ring, shift)
		local now = math.floor(seconds * HZ)
		local reset = tick == nil or now < tick or now - tick > HZ
		if reset then
			-- Settle in silently after a join or a frame a second long.
			tick = now - HZ
			for _, b in bells do b.cup, b.sail, b.v, b.w, b.last, b.carried, b.shed = 0, 0, 0, 0, -math.huge, nil, 0 end
		end
		while tick < now do
			tick += 1
			local t = tick / HZ
			local rx, rz = rates(t, shift or 0)
			for n, b in bells do
				local carried = (b.y - SEA) * (rx * b.dx + rz * b.dz)
				local shove = if b.carried == nil then 0 else (carried - b.carried) * ROCK
				b.carried = carried
				b.v -= shove * 0.35 / b.size
				b.w -= shove / b.size
				b.shed += math.min(2 * math.pi * 0.15 * math.abs(b.cross) / (SAIL * b.size), FLAP + 0.1 * b.step) / HZ
				local flutter = math.sin(b.shed + b.step * 2.4)
				b.v += (1.5 * b.wind - 40 * math.sin(b.cup) / b.size - 2.2 * b.v) / HZ
				local hand = held and held[n - 1]
				if hand then
					b.w += (420 * (hand.pull * GRIP.swing - b.sail) - 28 * b.w) / HZ
				else
					b.w += ((1.65 + flutter) * b.wind - 18.2 * math.sin(b.sail) / b.size - 1.1 * b.w) / HZ
				end
				b.cup += b.v / HZ
				b.sail += b.w / HZ
				local gap = b.sail - b.cup
				if math.abs(gap) >= CONTACT then
					local side = math.sign(gap)
					local speed = (b.w - b.v) * side
					b.sail = b.cup + side * CONTACT
					if speed > 0 then
						local impulse = side * speed * 1.4 / 1.18
						b.w -= impulse
						b.v += 0.18 * impulse
						if speed > 0.13 and t - b.last > (if hand then 0.09 else 1) then
							b.last = t
							-- A slow frame still swings them. Its stale notes are dropped.
							if not reset and now - tick <= HZ / 4 then
								b.rang, b.oct = t, if hand then hand.oct or 0 else 0
								if ring then ring(b, b.step + 5 * b.oct, math.min(1, speed / (if hand then 2.4 else 1.25)), hand ~= nil) end
							end
						end
					end
				end
			end
		end
	end
end

-- 🧱 rax's models (paint.mjs model: box, quad, tri), as a mesh with a colour to a face. A point is rax's
-- own, from the pin; rax's z is Roblox's -z.
local function tint(color, light)
	local r, g, b = bit32.rshift(color, 16), bit32.band(bit32.rshift(color, 8), 255), bit32.band(color, 255)
	return bit32.lshift(math.round(r * light), 16) + bit32.lshift(math.round(g * light), 8) + math.round(b * light)
end
local function sculpt(name, scale, build)
	local Assets = game:GetService("AssetService")
	local mesh, inks, far = require(script.Parent:WaitForChild("Slim")).new(), {}, Vector3.zero
	local function ink(color)
		if not inks[color] then inks[color] = mesh:AddColor(Color3.fromRGB(bit32.rshift(color, 16), bit32.band(bit32.rshift(color, 8), 255), bit32.band(color, 255)), 1) end
		return inks[color]
	end
	local function point(p)
		local v = Vector3.new(p[1], p[2], -p[3]) * (scale * METRE)
		far = far:Max(v:Abs())
		return mesh:AddVertex(v)
	end
	local function tri(a, b, c, color)
		local k = ink(color)
		mesh:SetFaceColors(mesh:AddTriangle(point(a), point(b), point(c)), { k, k, k })
	end
	local function quad(a, b, c, d, color)
		tri(a, b, c, color)
		tri(a, c, d, color)
	end
	-- (Its front, its back a little darker, its sides, its top: paint.mjs box.)
	local function box(x, y, z, w, h, d, color, side, top)
		side, top = side or color, top or color
		local a, b, c, e, f, g = x - w / 2, x + w / 2, y - h / 2, y + h / 2, z - d / 2, z + d / 2
		quad({ a, c, f }, { b, c, f }, { b, e, f }, { a, e, f }, color)
		quad({ b, c, g }, { a, c, g }, { a, e, g }, { b, e, g }, tint(color, 0.94))
		quad({ a, c, g }, { a, c, f }, { a, e, f }, { a, e, g }, side)
		quad({ b, c, f }, { b, c, g }, { b, e, g }, { b, e, f }, side)
		quad({ a, e, f }, { b, e, f }, { b, e, g }, { a, e, g }, top)
		quad({ a, c, g }, { b, c, g }, { b, c, f }, { a, c, f }, side)
	end
	build(box, quad, tri)
	-- (Two points more keep its box even about the pin, so it turns and is culled about the pin.)
	mesh:AddVertex(far)
	mesh:AddVertex(-far)
	-- (A bell's shape never changes, so its mesh is handed over as plain content and the editable copy let go:
	-- the screen's budget for editable meshes is small, and twenty of these would spend the iris's and the wave's.)
	local content = Content.fromObject(mesh)
	local made, result, plain = pcall(function() return Assets:CreateDataModelContentAsync(content) end)
	local kept = made and result == Enum.CreateContentResult.Success
	if kept then content = plain end
	local part = Assets:CreateMeshPartAsync(content)
	if kept then mesh:Destroy() end
	part.Name, part.Anchored, part.CanCollide, part.CanQuery, part.CanTouch, part.CastShadow = name, true, false, false, false, false
	part.DoubleSided, part.Color, part.Material = true, Color3.new(1, 1, 1), Enum.Material.SmoothPlastic
	return part
end
-- A model's place as rax draws it: at a point, turned by `yaw`, then swung by `roll` about the pin.
local function placed(x, y, z, yaw, roll)
	return CFrame.new(x * METRE, y * METRE, -z * METRE) * CFrame.Angles(0, -yaw, 0) * CFrame.Angles(0, 0, roll or 0)
end
local function bracket(box)
	local iron, shade, edge = 0x35475b, 0x18293d, 0x738ba0
	box(-ARM, 0.045 - RISE, 0, 0.11, 0.09, 0.11, 0xc28546, 0x92542a, 0xffde85)
	box(-ARM, (0.09 - RISE) / 2, 0, 0.055, RISE - 0.09, 0.055, iron, shade, edge)
	box(-ARM / 2, 0.03, 0, ARM + 0.08, 0.06, 0.069, iron, shade, edge)
	box(-ARM, 0.087, 0, 0.08, 0.054, 0.08, 0xe9ab52, 0xba733c, 0xffebad)
	box(0, -0.023, 0, 0.056, 0.046, 0.056, 0xffcb5c, 0xaa6530, 0xffec98)
end
local function cup(color)
	return function(box, quad)
		box(0, -0.074, 0, 0.018, 0.056, 0.018, 0x593142, 0x2f263a)
		-- From the crown over the shoulder, across the rolled lip, then back up inside the hollow bell.
		local profile = { { 0, 0.102 }, { 0.057, 0.102, 0xffefad }, { 0.061, 0.146, 0xc27a32 }, { 0.112, 0.183, 0xffe599 }, { 0.135, 0.25, 0xffc34d }, { 0.136, 0.282, color },
			{ 0.141, 0.345, 0xe59a3a }, { 0.166, 0.376, 0xffdf7b }, { 0.166, LIP, 0xffb649 }, { 0.14, LIP, 0x975332 }, { 0.116, 0.24, 0x5d3432 }, { 0, 0.16, 0x3c2938 } }
		local light = { 1, 0.9, 0.66, 0.81, 1, 0.76, 0.62, 0.76, 0.93, 1, 0.7, 0.79 }
		local function point(i, p) return { math.sin(i * math.pi / 6) * p[1], -p[2], math.cos(i * math.pi / 6) * p[1] } end
		for i = 0, 11 do
			for j = 2, #profile do
				local a, b = profile[j - 1], profile[j]
				quad(point(i, a), point(i + 1, a), point(i + 1, b), point(i, b), tint(b[3], light[i + 1]))
			end
		end
	end
end
local function sail(color)
	return function(box, quad, tri)
		box(0, -0.39, 0, 0.009, 0.37, 0.009, 0x462332, 0x261e32)
		-- A brass clapper, and a cut paper strip to catch the breeze below it.
		local corners = { { 0.043, -LIP, 0 }, { 0, -LIP, 0.043 }, { -0.043, -LIP, 0 }, { 0, -LIP, -0.043 } }
		for i = 0, 3 do
			local a, b = corners[i + 1], corners[(i + 1) % 4 + 1]
			tri(a, b, { 0, 0.053 - LIP, 0 }, if i % 2 == 1 then 0xffdf7c else 0xdf8436)
			tri(b, a, { 0, -0.053 - LIP, 0 }, if i % 2 == 1 then 0xb7562b else 0xffb547)
		end
		box(0, -0.73, 0, 0.12, 0.31, 0.009, color, tint(color, 0.6), 0xffffe3)
		for _, z in { -0.005, 0.005 } do
			quad({ 0, -0.646, z }, { 0.042, -0.72, z }, { 0, -0.794, z }, { -0.042, -0.72, z }, 0xfff7c7)
			quad({ -0.06, -0.84, z }, { 0.06, -0.84, z }, { 0.06, -0.858, z }, { -0.06, -0.858, z }, 0x533556)
		end
	end
end
-- 🎹 The small keyboard shown over a struck bell (pool-view.mjs makePianos): its note's key lit and pressed.
local NOTE_SECONDS = 1.1
local function piano(color, note)
	return function(box)
		local lit, w = (string.find("CDEFGAB", note, 1, true) :: number) - 1, 0.034
		box(0, 0, -0.012, 7 * w + 0.02, 0.118, 0.012, 0x241c33, 0x17122a, 0x3a3050)
		for k = 0, 6 do
			local on = k == lit
			box((k - 3) * w, if on then -0.006 else 0, 0, w - 0.005, 0.1, 0.014, if on then color else 0xfff6e2, if on then tint(color, 0.7) else 0xd9cdb8, 0xffffff)
		end
		for _, k in { 0, 1, 3, 4, 5 } do box((k - 2.5) * w, 0.02, 0.01, 0.019, 0.06, 0.012, 0x1b1530, 0x0d0a1c, 0x3f3660) end
	end
end

return function(shared)
	local me = Players.LocalPlayer
	local Audio = require(script.Parent:WaitForChild("Audio"))
	local bells, step = chimes()
	local function spot(x, y, z) return Vector3.new(x, y, -z) * METRE end

	-- What is drawn. A machine that cannot carry the meshes still hears the bells.
	local folder = Instance.new("Folder")
	folder.Name, folder.Parent = "Bells", workspace
	task.spawn(pcall, function()
		for i, b in bells do
			local post = sculpt("Bracket", 1, bracket)
			post.CFrame, post.Parent = placed(b.x, b.y, b.z, b.yaw), folder
			b.cupPart, b.sailPart = sculpt("Cup", b.size, cup(COLORS[i])), sculpt("Sail", b.size, sail(COLORS[i]))
			b.cupPart.CFrame, b.sailPart.CFrame = placed(b.x, b.y, b.z, b.swing), placed(b.x, b.y, b.z, b.swing)
			b.cupPart.Parent, b.sailPart.Parent = folder, folder
			b.key = sculpt("Key", 1, piano(COLORS[i], NOTES[i]))
			b.keySize = b.key.Size
		end
	end)

	-- 🔔 The strikes. A hand's are kept, to be eased when the bell is rung again and when there are too many (sfx.mjs strike).
	local struck, STRUCK = {}, 10
	local Notes = require(script.Parent:WaitForChild("Notes"))
	local function ring(b, note, hard, hand, wait) -- (`wait`: seconds from now it begins at, for another's hand)
		local reach = math.sin(b.sail) * LIP * b.size
		local at = spot(b.x + b.dx * reach, b.y - math.cos(b.sail) * LIP * b.size, b.z + b.dz * reach)
		if not hand then
			-- (In the room's air, full to 5 m: sfx.mjs:1224.)
			Audio.play("bell" .. b.step, { at = at, ref = 5, lane = "environment", life = 3.4, volume = LOUD * (0.012 + 0.026 * hard) * PEAK_WIND })
			return
		end
		local now, same, others = os.clock(), {}, {}
		for _, s in struck do
			if not s.fading then
				if s.key == b.step then
					-- (The same bell struck again: what still rings of it is eased to half.)
					s.to *= 0.5
					s.tau = 0.045
					table.insert(same, s)
				end
			end
		end
		-- (All of the same bell but its newest go, and the oldest of the rest past nine.)
		local drop = {}
		for i = 1, #same - 1 do drop[same[i]] = true end
		for _, s in struck do
			if not s.fading and not drop[s] then table.insert(others, s) end
		end
		for i = 1, #others - (STRUCK - 1) do drop[others[i]] = true end
		for s in drop do s.fading, s.to, s.tau, s.ends = true, 0, 0.012, now + 0.07 end
		local octave = (note - b.step) / 5
		local name = (if octave > 0 then "High" elseif octave < 0 then "Low" else "") .. b.step
		local level = 0.02 + 0.06 * hard ^ 1.5
		-- (On the players' own lane, full to 5 m: sfx.mjs:1161.)
		local how = { at = at, ref = 5, lane = "instrument", life = 2.6, volume = LOUD * level * PEAK_HAND, wait = wait }
		local pair = Audio.play("bellHand" .. name, how)
		how.volume = LOUD * level * (0.24 + 0.14 * hard)
		local rim = Audio.play("bellRim" .. name, how)
		local tones = {}
		if pair then table.insert(tones, { s = pair, full = pair.level, stop = pair.stop }) end
		if rim then table.insert(tones, { s = rim, full = rim.level, stop = rim.stop }) end
		table.insert(struck, { key = b.step, tones = tones, gain = 1, to = 1, tau = 0.045, ends = now + 2.45 })
	end
	local function ease(dt)
		local now = os.clock()
		for i = #struck, 1, -1 do
			local s = struck[i]
			if s.ends <= now then
				for _, tone in s.tones do tone.stop() end
				table.remove(struck, i)
			elseif s.gain ~= s.to then
				s.gain = s.to + (s.gain - s.to) * math.exp(-dt / s.tau)
				if math.abs(s.gain - s.to) < 1e-4 then s.gain = s.to end
				for _, tone in s.tones do tone.s.volume(tone.full * s.gain) end
			end
		end
	end

	-- ✋ This player's hand (match.mjs:1709, bell-grip.mjs stepBell, canRing, bellNear).
	local event = nil -- (the room's side of it may come late, or not at all: the bells swing meanwhile)
	task.spawn(function() event = shared:WaitForChild("Bell", 120) end)
	local grip, held, stood, owed = nil, {}, nil, 0
	local function body()
		local model = me.Character
		local human, root, head = model and model:FindFirstChildOfClass("Humanoid"), model and model:FindFirstChild("HumanoidRootPart"), model and model:FindFirstChild("Head")
		if not human or not root or not head or human.Health <= 0 then return nil end
		return model, human, root, head
	end
	local function free()
		if stood and stood.Parent then stood.Anchored = false end
		stood = nil
	end
	local function letGo()
		if not grip then return end
		grip = nil
		free()
		if event then event:FireServer(nil) end
	end
	local function can(model, human)
		local state = human:GetState()
		return not model:FindFirstChildOfClass("Tool") and not human.PlatformStand and not model:GetAttribute("Riding") and not me:GetAttribute("Shop")
			and state ~= Enum.HumanoidStateType.Freefall and state ~= Enum.HumanoidStateType.Jumping and state ~= Enum.HumanoidStateType.Swimming
	end
	local function use()
		if grip then
			if grip.age > 0 then letGo() end
			return
		end
		local model, human, root, head = body()
		if not event or not model or not can(model, human) then return end
		local taken = {}
		for _, player in Players:GetPlayers() do
			local n = player:GetAttribute("Bell")
			if n then taken[n] = true end
		end
		local best, near = nil, GRIP.reach
		for n, b in bells do
			local d = math.sqrt((root.Position.X * 0.3 - b.x) ^ 2 + (-root.Position.Z * 0.3 - b.z) ^ 2)
			if d < near and math.abs(head.Position.Y * 0.3 - (b.y - GRIP.hold)) < GRIP.tall and not taken[n - 1] then best, near = n - 1, d end
		end
		if best then
			grip = { n = best, pull = 0, oct = 0, age = 0, asked = os.clock(), sent = 0 }
			event:FireServer(best, 0, 0)
		end
	end
	Input.InputBegan:Connect(function(input, taken)
		if taken then return end
		if input.KeyCode == Enum.KeyCode.E or input.KeyCode == Enum.KeyCode.F or input.KeyCode == Enum.KeyCode.ButtonR2 then
			use()
		elseif grip and (input.KeyCode == Enum.KeyCode.X or input.KeyCode == Enum.KeyCode.ButtonX) then
			letGo()
		end
	end)
	Input.JumpRequest:Connect(letGo)

	-- One tick of a hand on the cord, 60 a second (bell-grip.mjs stepBell).
	local function draw(human, b)
		local camera = workspace.CurrentCamera
		local look, move = camera.CFrame.LookVector, human.MoveDirection
		local flat = math.sqrt(look.X * look.X + look.Z * look.Z)
		local fx, fz = if flat > 1e-3 then look.X / flat else 0, if flat > 1e-3 then -look.Z / flat else 0
		local along = move.X * b.dx - move.Z * b.dz + 1.2 * (fx * b.dx + fz * b.dz)
		grip.age = math.min(2, grip.age + 1)
		grip.pull = math.round((grip.pull + (math.clamp(along, -1, 1) - grip.pull) * GRIP.ease) * 100) / 100
		local pitch = math.deg(math.asin(math.clamp(look.Y, -1, 1)))
		grip.oct = if pitch > GRIP.high then 1 elseif pitch < -GRIP.high then -1 else 0
	end

	-- 🎼 A strike of the swing. The wind's is each screen's own. This player's own hand's is heard at once and
	-- told to the room; another hand's is heard from that hand's own word of it, in its place in time
	-- (shared/Notes.luau), and this screen's swing of that bell is only seen. rax hears it from the hand it
	-- draws, on an even timeline (rax/client.mjs:11726). With no word passed it is heard from the swing, as before.
	local function swung(b, note, hard, hand)
		if not hand then return ring(b, note, hard, false) end
		local n = table.find(bells, b) - 1
		if grip and grip.got and grip.n == n then
			ring(b, note, hard, true)
			Notes.send("bell", n, math.round((note - b.step) / 5), hard)
		elseif not Notes.live() then
			ring(b, note, hard, true)
		end
	end
	Notes.on("bell", function(_, wait, n, oct, hard)
		local b = bells[n + 1]
		if b then ring(b, b.step + 5 * oct, hard, true, wait) end
	end, true)

	Run.Heartbeat:Connect(function(dt)
		local now = os.clock()
		if grip then
			local model, human, root = body()
			local mine = me:GetAttribute("Bell")
			-- (What would stop a hand taking a cord lets go of one, but for the air: a body held still is not asked where it stands.)
			if not model or model:FindFirstChildOfClass("Tool") or human.PlatformStand or me:GetAttribute("Shop") or (mine ~= grip.n and now - grip.asked > 1) then
				letGo()
			elseif mine == grip.n then
				if not grip.got then
					grip.got = true
					Audio.play("pickup", { volume = 0.5, life = 1 }) -- (a cord taken is heard as any thing taken in hand is: match.mjs:1715)
				end
				-- The body stands where it is until it lets go.
				if stood ~= root then
					free()
					stood, root.Anchored = root, true
				end
				owed = math.min(owed + dt, 0.25)
				while owed >= 1 / HZ do
					owed -= 1 / HZ
					draw(human, bells[grip.n + 1])
				end
				if (grip.pull ~= grip.toldPull or grip.oct ~= grip.toldOct) and now - grip.sent >= 0.05 then
					grip.sent, grip.toldPull, grip.toldOct = now, grip.pull, grip.oct
					event:FireServer(grip.n, grip.pull, grip.oct)
				end
			end
		elseif stood then
			free()
		end
		-- Whose hands are on which bells: this player's own as it is drawn here, the others' as the room has them.
		table.clear(held)
		for _, player in Players:GetPlayers() do
			local n = player:GetAttribute("Bell")
			if n and player ~= me then held[n] = { pull = player:GetAttribute("BellPull") or 0, oct = player:GetAttribute("BellOct") or 0 } end
		end
		if grip and grip.got then held[grip.n] = grip end
		local seconds = workspace:GetServerTimeNow()
		step(seconds, held, swung, workspace:GetAttribute("TideShift") or 0)
		ease(dt)
		local eye = workspace.CurrentCamera and workspace.CurrentCamera.CFrame.Position
		for _, b in bells do
			if b.cupPart and (b.cup ~= b.cupShown or b.sail ~= b.sailShown) then
				b.cupShown, b.sailShown = b.cup, b.sail
				b.cupPart.CFrame, b.sailPart.CFrame = placed(b.x, b.y, b.z, b.swing, b.cup), placed(b.x, b.y, b.z, b.swing, b.sail)
			end
			if b.key then
				local age = if b.rang then seconds - b.rang else -1
				if eye and age >= 0 and age < NOTE_SECONDS then
					local k = age / NOTE_SECONDS
					local size = math.min(1, age / 0.07) * (1 - k * k * k) * 1.5
					local x, z = eye.X * 0.3, -eye.Z * 0.3
					b.key.Size = b.keySize * math.max(size, 0.01)
					b.key.CFrame = placed(b.x, b.y + 0.3 + 0.16 * k + 0.14 * (b.oct or 0), b.z, math.atan2(x - b.x, z - b.z))
					b.key.Parent = folder
				elseif b.key.Parent then
					b.key.Parent = nil
				end
			end
		end
	end)
end
