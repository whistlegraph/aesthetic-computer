-- The bowl's stones sing (rax/stone-song.mjs). Every stone has a note that is its own for good:
-- higher the farther up the marble it lies. A foot that comes on to a stone strikes it, and it
-- glows, bright while the foot is on it and fading for 3.2 seconds after.
--
-- Each screen lights the stones from the bodies it sees, and hears its own player's feet from them, at once.
-- Another's strike is heard from its striker's own word of it, in its place in time (shared/Notes.luau):
-- rax hears it from the body it draws, on a timeline that is even (rax/client.mjs:11726, presentation.mjs:84),
-- and Roblox's timeline for another's body is not a script's to read. With no word passed, it is heard from
-- the body seen, as before.
-- A room cannot make a tone, so each of the 24 notes is a sample of its own (sounds.mjs stone0 … stone23),
-- played as it is: none is bent, and each dies away in its own time.
--
--   a strike   a foot that comes on to a stone from another, or from the air, within half a second and
--              4 m of where it was seen last: not the first sight of a body, and not a stone struck in
--              the last 0.115 s (stone-song.mjs step)
--   how hard   1 out of the air, or 0.54 and up to 0.24 more by the foot's speed over the ground, to 7 m/s
--   how loud   (0.012 + 0.019 · hard) · (1 − 0.45 · how high the note is), and 0.78 of it for another's foot (sfx.mjs stone)
--   at once    nine. A tenth takes the place of the oldest that is not this player's own (this player's
--              own strike may take its own oldest), which is let down with a time constant of 14 ms
--              and cut 70 ms on.
local Players, Run = game:GetService("Players"), game:GetService("RunService")
local METRE, MEMORY, VOICES = 1 / 0.3, 3.2, 9
-- A Roblox volume to one of rax's: what this room's other sounds were set by (0.9 for rax's 0.031).
local LOUD = 29
-- rax's level is each partial's own. A sample is the three together and as loud as a file can be
-- (sounds.mjs wav), so it is played at the level times the most the three reach together, by step.
local PEAK = { 1.465, 1.492, 1.489, 1.471, 1.413, 1.280, 1.262, 1.236, 1.182, 1.124, 1.078, 1.090, 1.090, 1.087, 1.091, 1.093, 1.084, 1.090, 1.093, 1.091, 1.088, 1.090, 1.090, 1.090 }

return function(shared)
	local Stones = require(shared:WaitForChild("Stones"))
	local heard = require(shared:WaitForChild("Baked")).sounds or {}
	local made = Stones.build()
	local me = Players.LocalPlayer
	local ringing, fading = {}, {} -- (`ringing`: oldest first)

	local Notes = require(script.Parent:WaitForChild("Notes"))
	local function ring(cell, strength, mine, wait) -- (`wait`: seconds from now it begins at, for another's)
		local name, now = "stone" .. cell.step, os.clock()
		if not heard[name] then return end
		for i = #ringing, 1, -1 do
			if ringing[i].ends <= now or not ringing[i].s.playing then table.remove(ringing, i) end
		end
		if #ringing >= VOICES then
			local pick = nil
			for i, note in ringing do
				if not note.mine then
					pick = i
					break
				end
			end
			if not pick and mine then pick = 1 end
			if not pick then return end
			local oldest = table.remove(ringing, pick)
			oldest.cut = now
			table.insert(fading, oldest)
		end
		local high = cell.step / 23
		local level = (0.012 + 0.019 * math.clamp(strength, 0, 1)) * (1 - 0.45 * high) * (if mine then 1 else 0.78)
		-- (Through rax's mixer, client/Audio.luau: a stone is in the instruments' lane, full to 4 m. rax/sfx.mjs:1182, 1192)
		local s = require(script.Parent:WaitForChild("Audio")).play(name, {
			at = Vector3.new(cell.x, cell.y, cell.z) * METRE, ref = 4, lane = "instrument", life = 2.1, wait = wait,
			volume = LOUD * level * PEAK[cell.step + 1],
		})
		if s then table.insert(ringing, { s = s, mine = mine, ends = now + 1.95 - 0.65 * high }) end
	end

	Notes.on("stone", function(_, wait, id, hard)
		local cell = made.cells[id]
		if cell then ring(cell, hard, false, wait) end
	end, true)
	local feet, lit, since = setmetatable({}, { __mode = "k" }), {}, 0
	Run.Heartbeat:Connect(function(dt)
		local now = os.clock()
		for _, cell in lit do cell.held = false end
		for i = #fading, 1, -1 do
			local note = fading[i]
			if now - note.cut >= 0.07 then
				note.s.stop()
				table.remove(fading, i)
			else
				note.s.volume(note.s.level * math.exp(-dt / 0.014))
			end
		end
		for _, player in Players:GetPlayers() do
			local body = player.Character
			local root, human = body and body:FindFirstChild("HumanoidRootPart"), body and body:FindFirstChildOfClass("Humanoid")
			if not root or not human or human.Health <= 0 then continue end
			local at = (root.Position - root.CFrame.UpVector * (human.HipHeight + root.Size.Y / 2)) * 0.3
			local r = math.sqrt(at.X * at.X + at.Z * at.Z)
			-- (A body in the air is on no stone. One on a board is not its own to stand, and is found by where it is.)
			local state = human:GetState()
			local aloft = state == Enum.HumanoidStateType.Freefall or state == Enum.HumanoidStateType.Jumping
			local on = not aloft and r < 14 and math.abs(at.Y - Stones.height(r)) <= 0.45 and Stones.under(at.X, at.Z) or nil
			local prev = feet[body]
			if on and prev and on ~= prev.cell and now - (on.struck or -math.huge) > 0.115 and now - prev.at < 0.5
				and math.sqrt((at.X - prev.x) ^ 2 + (at.Z - prev.z) ^ 2) < 4 then
				local v = root.AssemblyLinearVelocity
				on.struck = now
				local hard = if prev.air then 1 else 0.54 + 0.24 * math.min(1, math.sqrt(v.X * v.X + v.Z * v.Z) * 0.3 / 7)
				if player == me then
					ring(on, hard, true)
					Notes.send("stone", on.id, hard)
				elseif not Notes.live() then
					ring(on, hard, false)
				end
			end
			prev = prev or {}
			prev.cell, prev.x, prev.z, prev.at, prev.air = on, at.X, at.Z, now, aloft or (on == nil and human.PlatformStand and r < 14)
			feet[body] = prev
			-- (A stone that starts a thing has its note and no glow: rax lays no flagstone there to light, flagstones.mjs:197.)
			if on and not on.socket then
				on.held, on.lit = true, now
				lit[on.id] = on
			end
		end
		since += dt
		if since < 1 / 20 or not Stones.light then return end
		since = 0
		for id, cell in lit do
			local t = (now - cell.lit) / MEMORY
			local level = if cell.held then 1 elseif t < 1 then (1 - t) ^ 2 else 0
			if cell.shown ~= level then
				cell.shown = level
				pcall(Stones.light, cell, level)
			end
			if level == 0 then lit[id] = nil end
		end
	end)
	return made.stones
end
