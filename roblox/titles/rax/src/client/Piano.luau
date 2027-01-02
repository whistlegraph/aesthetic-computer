-- 🎹 The piano in the walkway's floor (rax/bell-grip.mjs:27 PAD, padMounts, padUnder; pool-view.mjs:173
-- musicPads; walkway-piano.mjs; glow-stones.mjs). The walkway is 56 slices of glass all the way round. The
-- half across the bowl from the voice pad is a piano: 29 white keys, C4 across the bowl rising each way
-- round to C6, so either way round is the same scale. Every number and colour is shared/PianoPlan.luau,
-- which ../../piano.mjs makes from rax's modules.
--
--   a key      its whole slice of the walkway, from the bowl's lip to the rail, under a standing body: its
--              head 0.7 to 2.4 m over the deck, not in the air (bell-grip.mjs:50 padUnder)
--   a note     begins as a foot comes on to a key from another or from off the piano, and is held for as
--              long as the foot is there. A body first seen standing on a key is not sounded. One foot, one
--              note: a body's new key lets its last go. Nobody letting go, it is let go after 7 s
--   how hard   1 for a foot that came out of the air, 0.55 for one that walked on: the note's velocity is
--              60 + 60 · that, of 127 (walkway-piano.mjs:41)
--   the sound  rax plays AC's General MIDI samples in the room's voice, and until a voice's samples have
--              come, AC's plain tone. This room has only the plain tone (sounds.mjs pianoTone): up in 3 ms,
--              down to 0.12 of its level in 0.3 s, held, and gone 0.3 s after it is let go. It is heard
--              from the key's own place, full to 2 m, not in the instruments' lane (sfx.mjs:1711 sampleOutput)
--   the light  a key is lit while a foot is on it and fades over 0.57 s after (glow-stones.mjs:66 padLevel):
--              the glass takes its note's colour and casts it up
--   the name   the note's letter, on the key while it is lit, turned to be read by whoever looks at it:
--              every body with the key in the cone of its look draws the letter's head away from itself,
--              nearer bodies and straighter looks more, and whoever stands on it reads it along their own
--              look (pool-view.mjs:207 noteFacing)
--
-- Each screen lights the keys from the bodies it sees, and sounds its own player's notes from them, at once
-- (client.mjs:11737). Another's note, and its letting go, are heard from that player's own word of them, in
-- their places in time (shared/Notes.luau): rax hears them from the body it draws, on a timeline that is even
-- (client.mjs:11726, presentation.mjs:84). With no word passed they are heard from the body seen, as before.
--
-- Not here: the 128 sampled voices, so the pad's number changes no sound yet (it is kept and shown: client/
-- MidiPad.luau); the glass's grain, bubbles and bevel, and the paint under it showing through and tinting
-- the light (a key is one plain colour, rax's own at its middle over the tile's mean grain); the still
-- glass of the other half of the walkway; the light's own falloff (a PointLight's, 2.35 m out, as bright
-- as seemed right: a guess); raxbear's feet.
local Players, Run = game:GetService("Players"), game:GetService("RunService")
local METRE = 1 / 0.3
-- A Roblox volume to one of rax's: what this room's other sounds were set by (client/Song.luau).
local LOUD = 29
local SUNK = 0.05 -- how far a key's glass goes down into the deck, so only its top is seen

local function hex(n) return Color3.fromRGB(bit32.rshift(n, 16), bit32.band(bit32.rshift(n, 8), 255), bit32.band(n, 255)) end
local function smooth(t)
	t = math.clamp(t, 0, 1)
	return t * t * (3 - 2 * t)
end

return function(shared)
	local Plan = require(shared:WaitForChild("PianoPlan"))
	local Audio = require(script.Parent:WaitForChild("Audio"))
	local W, P, T = Plan.walk, Plan.pad, Plan.tone
	local half = P.turn / 2
	local folder = Instance.new("Folder")
	folder.Name, folder.Parent = "Piano", workspace

	-- 🧱 A key's glass: its slice, 0.022 in from each edge, in two pieces either side of the inlaid band.
	-- One shape serves every key, turned to its bearing.
	local x1, x2 = W.inner + Plan.joint, W.outer - Plan.joint
	local b1, b2 = W.inner + Plan.bandAt - Plan.bandHalf, W.inner + Plan.bandAt + Plan.bandHalf
	local mid, high = (x1 + x2) / 2, Plan.top + SUNK
	local function wide(r) return r * math.tan(half) - Plan.joint / math.cos(half) end
	local function plain(part)
		part.Anchored, part.CanCollide, part.CanQuery, part.CanTouch, part.CastShadow = true, false, false, false, false
		part.Material = Enum.Material.SmoothPlastic
		return part
	end
	local function shape()
		local Assets = game:GetService("AssetService")
		local mesh = require(script.Parent:WaitForChild("Slim")).new()
		local function prism(from, to)
			local v = {}
			for _, r in { from, to } do
				for _, side in { -1, 1 } do
					for _, y in { -high / 2, high / 2 } do
						table.insert(v, mesh:AddVertex(Vector3.new(side * wide(r), y, -(r - mid)) * METRE))
					end
				end
			end
			-- (v: near left low, near left high, near right low, near right high, then the far four.)
			for _, f in { { 1, 2, 4, 3 }, { 5, 7, 8, 6 }, { 1, 5, 6, 2 }, { 3, 4, 8, 7 }, { 2, 6, 8, 4 }, { 1, 3, 7, 5 } } do
				mesh:AddTriangle(v[f[1]], v[f[2]], v[f[3]])
				mesh:AddTriangle(v[f[1]], v[f[3]], v[f[4]])
			end
		end
		prism(x1, b1)
		prism(b2, x2)
		-- (Handed over as plain content and the growing copy let go, as the bells are: client/Slim.luau.)
		local content = Content.fromObject(mesh)
		local made, result, fixed = pcall(function() return Assets:CreateDataModelContentAsync(content) end)
		local kept = made and result == Enum.CreateContentResult.Success
		if kept then content = fixed end
		local part = Assets:CreateMeshPartAsync(content)
		if kept then mesh:Destroy() end
		part.DoubleSided = true
		return plain(part)
	end
	local made, glass = pcall(shape)
	if not made then
		-- A machine that cannot carry the mesh has a plain slab, as wide as the key's near edge.
		glass = plain(Instance.new("Part"))
		glass.Size = Vector3.new(2 * wide(x1), high, x2 - x1) * METRE
	end

	-- Where a thing of a key lies: `r` out from the bowl's middle along the key's bearing, `y` over the deck.
	local function placed(key, r, y)
		local out = Vector3.new(math.sin(key.yaw), 0, -math.cos(key.yaw))
		local at = out * (r * METRE) + Vector3.new(0, (W.y + y) * METRE, 0)
		return CFrame.lookAt(at, at + out)
	end
	local pads, byK = {}, {}
	for i, key in Plan.keys do
		local pane = glass:Clone()
		pane.Name, pane.Color = "Key" .. key.midi, hex(key.rest)
		pane.CFrame, pane.Parent = placed(key, mid, Plan.top - high / 2), folder
		local r = W.inner + Plan.bandAt
		local band = plain(Instance.new("Part"))
		band.Name, band.Color = "Band", hex(key.band)
		-- (With the mesh the band lies in its own gap, level with the glass. Over the plain slab it is a hair proud.)
		band.Size = Vector3.new(2 * wide(r), if made then high else 0.004, 2 * Plan.bandHalf) * METRE
		band.CFrame, band.Parent = placed(key, r, if made then Plan.top - high / 2 else Plan.top + 0.002), folder
		local pad = { key = key, pane = pane, band = band, lit = -math.huge, held = 0, shown = 0,
			rest = hex(key.rest), glow = hex(key.lit), bandRest = hex(key.band), bandGlow = hex(key.bandLit) }
		pads[i], byK[key.k] = pad, pad
	end
	glass:Destroy()

	-- 🦶 Which key a body's feet are on, or nil (bell-grip.mjs:50 padUnder). `p` is rax's: its head, in metres.
	local function under(p)
		if not p.ground or not (p.y - W.y > 0.7 and p.y - W.y < 2.4) then return nil end
		local r = math.sqrt(p.x * p.x + p.z * p.z)
		if r < W.inner or r > W.outer then return nil end
		local k = math.round((math.atan2(p.x, p.z) - P.at) / P.turn + P.count / 2) % P.count
		return byK[k]
	end

	-- 🔊 The notes (walkway-piano.mjs; AC's lib/gm.mjs:276 scheduleNote, :380 playLoadingTone). One to a body.
	local notes, dying = {}, {}
	local function off(id)
		local note = notes[id]
		if not note then return end
		notes[id] = nil
		note.let, note.from = os.clock(), note.s.level
		table.insert(dying, note)
	end
	local function on(id, pad, strength, wait) -- (`wait`: seconds from now it begins at, for another's)
		off(id)
		local velocity = math.round(60 + 60 * math.min(1, strength))
		local peak = LOUD * T.gain * T.volume * velocity / 127 * T.peak
		local key = pad.key
		local s = Audio.loop("pianoTone", {
			at = Vector3.new(key.x, W.y + Plan.top, -key.z) * METRE, volume = 0,
			speed = 440 * 2 ^ ((key.midi - 69) / 12) / T.hz, wait = wait,
		})
		if s then notes[id] = { s = s, began = os.clock() + (wait or 0), peak = peak } end
	end
	local function envelopes(now)
		for id, note in notes do
			local t = now - note.began
			if t >= Plan.hold then
				off(id)
			else
				-- (Up, down to its rest, and held: each a straight line, as the tone's gain is ramped.)
				local level = if t < 0 then 0 elseif t < T.attack then t / T.attack elseif t < T.attack + T.decay then 1 - (1 - T.sustain) * (t - T.attack) / T.decay else T.sustain
				note.s.volume(note.peak * level)
			end
		end
		for i = #dying, 1, -1 do
			local note = dying[i]
			local t = (now - note.let) / Plan.release
			if t >= 1 then
				note.s.stop()
				table.remove(dying, i)
			else
				note.s.volume(note.from * (1 - t))
			end
		end
	end

	-- 🔤 The letter on a lit key (glow-stones.mjs:238 stonePixel): five pixels by seven of 0.13 m, its head
	-- along `face`. Made when its key is first played.
	local INK = hex(Plan.ink)
	local function letter(pad)
		local runs, list = Plan.letters[pad.key.letter], {}
		for i = 1, #runs, 3 do
			local dot = plain(Instance.new("Part"))
			dot.Name, dot.Color = "Ink", INK
			dot.Size = Vector3.new(runs[i + 2] * Plan.cell, 0.004, Plan.cell) * METRE
			table.insert(list, { part = dot, across = runs[i] + (runs[i + 2] - 1) / 2 - 2, up = 3 - runs[i + 1] })
		end
		return list
	end
	local function lay(pad)
		local key, face = pad.key, pad.face
		-- (rax's pixel (col, row) is `row` back from the head along the face and `col` along (-cos, sin) of it.)
		local fx, fz, cx, cz = math.sin(face), math.cos(face), -math.cos(face), math.sin(face)
		for _, dot in pad.letter do
			local x = key.x + (fx * dot.up + cx * dot.across) * Plan.cell
			local z = key.z + (fz * dot.up + cz * dot.across) * Plan.cell
			local at = Vector3.new(x, W.y + Plan.top + 0.003, -z) * METRE
			dot.part.CFrame = CFrame.fromMatrix(at, Vector3.new(cx, 0, -cz), Vector3.yAxis)
		end
		pad.laid = face
	end
	-- Which way a key's letter is drawn to be read (pool-view.mjs:209 noteFacing), or nil with nobody looking.
	local N = Plan.name
	local function facing(pad, bodies)
		local key, x, z = pad.key, 0, 0
		for _, b in bodies do
			local dx, dz = key.x - b.x, key.z - b.z
			local far = math.sqrt(dx * dx + dz * dz)
			if far > N.far then continue end
			if far < 0.9 then
				x += b.lx
				z += b.lz
				continue
			end
			local cone = (b.lx * dx + b.lz * dz) / far
			if cone <= N.cone then continue end
			local weight = (cone - N.cone) / (1 - N.cone) / (1 + far * 0.35)
			x += weight * dx / far
			z += weight * dz / far
		end
		return if math.sqrt(x * x + z * z) < 0.08 then nil else math.atan2(x, z)
	end

	local me, Notes = Players.LocalPlayer, require(script.Parent:WaitForChild("Notes"))
	Notes.on("key", function(user, wait, k, hard)
		local player, pad = Players:GetPlayerByUserId(user), byK[k]
		if player and pad then on(player, pad, hard, wait) end
	end, true)
	-- (Handed over as a key is, a frame before its time, so a foot's letting go of one key never comes after its next.)
	Notes.on("lift", function(user)
		local player = Players:GetPlayerByUserId(user)
		if player then off(player) end
	end, true)
	local standing, bodies = {}, {}
	Run.Heartbeat:Connect(function(dt)
		local now = os.clock()
		table.clear(bodies)
		for _, player in Players:GetPlayers() do
			local body = player.Character
			local human, head, root = body and body:FindFirstChildOfClass("Humanoid"), body and body:FindFirstChild("Head"), body and body:FindFirstChild("HumanoidRootPart")
			if not human or not head or not root or human.Health <= 0 then continue end
			local state, look = human:GetState(), root.CFrame.LookVector
			local flat = math.sqrt(look.X * look.X + look.Z * look.Z)
			bodies[player] = { x = head.Position.X * 0.3, y = head.Position.Y * 0.3, z = -head.Position.Z * 0.3,
				ground = state ~= Enum.HumanoidStateType.Freefall and state ~= Enum.HumanoidStateType.Jumping,
				lx = if flat > 1e-3 then look.X / flat else 0, lz = if flat > 1e-3 then -look.Z / flat else 1 }
		end
		-- (pool-view.mjs:177 step, in its own order.)
		for id, was in standing do
			if not bodies[id] then
				off(id)
				if was.pad and id == me then Notes.send("lift") end
				standing[id] = nil
			end
		end
		for _, pad in pads do
			if pad.held > 0 then pad.lit = now end
			pad.held = 0
		end
		for id, p in bodies do
			local pad, was = under(p), standing[id]
			if was and pad ~= was.pad then
				-- (Sounded here: this player's own, and anybody's while the room passes no word of them.)
				local own, hard = id == me or not Notes.live(), if was.air then 1 else 0.55
				if was.pad and own then off(id) end
				if was.pad and id == me then Notes.send("lift") end
				if pad then
					pad.lit = now
					if own then on(id, pad, hard) end
					if id == me then Notes.send("key", pad.key.k, hard) end
				end
			end
			if pad then pad.held += 1 end
			was = was or {}
			was.pad, was.air = pad, not p.ground
			standing[id] = was
		end
		envelopes(now)
		-- What is seen: only what has changed.
		for _, pad in pads do
			local age = now - pad.lit
			local level = if pad.held > 0 then 1 elseif age >= 0 and age < N.seconds then 1 - smooth(age / N.seconds) else 0
			if pad.held > 0 or age < N.seconds then
				local to = facing(pad, bodies)
				-- (Unread yet, it is laid to be read from the bowl's middle.)
				if pad.face == nil then
					pad.face = to or pad.key.yaw
				elseif to then
					local turn = math.atan2(math.sin(to - pad.face), math.cos(to - pad.face))
					pad.face += turn * (1 - math.exp(-N.turn * math.min(0.25, dt)))
				end
			else
				pad.face = nil
			end
			if level ~= pad.shown then
				pad.shown = level
				local bright = level >= 0.5
				pad.pane.Color, pad.band.Color = pad.rest:Lerp(pad.glow, level), pad.bandRest:Lerp(pad.bandGlow, level)
				pad.pane.Material = if bright then Enum.Material.Neon else Enum.Material.SmoothPlastic
				if level > 0 and not pad.light then
					local light = Instance.new("PointLight")
					light.Color, light.Range, light.Shadows, light.Parent = hex(pad.key.light), 2.35 * METRE, false, pad.pane
					pad.light = light
				end
				if pad.light then pad.light.Enabled, pad.light.Brightness = level > 0, level end
				if level > 0 and not pad.letter then pad.letter = letter(pad) end
				if pad.letter then
					for _, dot in pad.letter do
						dot.part.Transparency = 1 - level
						dot.part.Parent = if level > 0 then folder else nil
					end
				end
			end
			if level > 0 and pad.letter and pad.face and pad.laid ~= pad.face then lay(pad) end
		end
	end)
end
