-- ⚽ Raxball on this screen (rax/raxball-effects.mjs, soccer-panels.mjs, scheme-line.mjs ballObjective,
-- raxball-board.mjs, sfx.mjs:3106 soccer): the ball, the glass over the bowl, the board at the top and the
-- sounds. The serve itself is the room's (server/Raxball.luau); this reads it from workspace.Bowl and from the
-- room's words of the ball, and flies the ball on between them by rax's own step (shared/Raxball.luau `ahead`).
--
--   the ball    0.34 m, in rax's flame with its plum and mint ribbons from pole to pole (soccer-panels.mjs:51
--               raxBall), rolled by its own travel (:106 rollingBall). It is out of the stone from the pop to
--               the drop, and in the stone the rest of the time
--   the glass   the sphere that leaves the lip at the bank's own angle (skate-bowl.mjs:24 bowlDome), closing
--               from the lip up over 1.7 s with the count and coming down once the ball is home
--               (raxball-effects.mjs:37). It is solid to this screen's own body: a player stays in, a watcher
--               stays out and can stand on it. A player who comes back outside it is put inside (world.mjs:914
--               domeContact)
--   the board   RAX BALL, who is playing or watching, the count or the clock, the line under it and the goals
--               (scheme-line.mjs:135, raxball-board.mjs)
--   the sounds  the lid, the pop, a kick by how hard it was, the net, the goal, and the four notes for a scorer
--               (sfx.mjs:3106), each where it happened
--   the party   paper out of the stone for a goal somebody made (raxball-effects.mjs:226 confetti)
--
-- Nothing is built until a serve is on, all of it is plain parts, and all of it is destroyed when the glass is down.
--
-- Not here: the glass's ribs, its lit closing edge, the light under a ball that nears it, the score screens and
-- sky on its panes, and the sea running down it (raxball-effects.mjs domeMesh, wetDome); the arrows at the screen's
-- edge to the ball, the goal and the rivals (matchPointers); the sparks at a kick; the painting and the letters
-- on the ball; the bops' column; the announcer's voice. The glass here is 24 panes round and 7 up with a flat
-- crown, where rax's is 48 by 14.
local Players, Run = game:GetService("Players"), game:GetService("RunService")
local hex = Color3.fromHex
local M = 1 / 0.3
local AROUND, UP = 24, 8
local PARTY = { "ffcc42", "58ffda", "ff438e", "91aeff", "ff762d", "fff8bd" } -- (raxball-effects.mjs:8)
local WHITE, COOL = hex("f3f7ff"), hex("a5bbd9") -- (raxball-board.mjs:4)
local MINT, PINK, GOLD, VIOLET = hex("58ffda"), hex("ff74b6"), hex("ffd561"), hex("c498ff")
local LOUD = 8 -- (as client/Heads.luau: a sample is rendered at full level, and rax's own volume is put on it here)

return function(shared)
	local me = Players.LocalPlayer
	local Rules, Type = require(shared:WaitForChild("Raxball")), require(shared:WaitForChild("Type"))
	local Audio = require(script.Parent:WaitForChild("Audio"))
	local bowl = workspace:WaitForChild("Bowl")
	local S, DOME, R = Rules.stone, Rules.dome, Rules.ball.r
	local function ink(c) return Color3.fromRGB(c // 65536, c // 256 % 256, c % 256) end
	local function studs(x, y, z) return Vector3.new(x, y, -z) * M end
	local STONE = studs(S.x, S.y, S.z)

	local built -- { folder, ball = { parts … }, rows = { { panes … } … }, shown, turn, paper }
	local word -- the room's last word of the ball: { phase, x, y, z, vx, vy, vz, wash, at }
	shared:WaitForChild("RaxballAt").OnClientEvent:Connect(function(phase, x, y, z, vx, vy, vz, wash, at)
		if typeof(x) ~= "number" or typeof(at) ~= "number" then return end
		if word and at < word.at then return end
		word = { phase = phase, x = x, y = y, z = z, vx = vx, vy = vy, vz = vz, wash = wash, at = at }
	end)

	local function part(into, size, color, transparency)
		local p = Instance.new("Part")
		p.Size, p.Color, p.Material, p.Transparency = size, color, Enum.Material.SmoothPlastic, transparency or 0
		p.Anchored, p.CanCollide, p.CanQuery, p.CanTouch, p.CastShadow = true, false, false, false, false
		p.TopSurface, p.BottomSurface = Enum.SurfaceType.Smooth, Enum.SurfaceType.Smooth
		p.Parent = into
		return p
	end

	local function build()
		local folder = Instance.new("Folder")
		folder.Name = "Raxball"
		local made = { folder = folder, ball = {}, rows = {}, turn = CFrame.identity, count = 0 }
		-- The ball: the shell in flame, and two hoops through its poles, plum with mint laid in them
		-- (soccer-panels.mjs:53 cuts: of each quarter, 0.22 is plum with 0.11 of mint in it).
		local shell = part(folder, Vector3.one * 2 * R * M, ink(Rules.inks.flame))
		shell.Shape, shell.Name = Enum.PartType.Ball, "Ball"
		table.insert(made.ball, { shell, CFrame.identity })
		local quarter = R * math.pi / 2
		for turn = 0, 1 do
			for _, band in { { 0.22, Rules.inks.plum, 0.004 }, { 0.11, Rules.inks.mint, 0.008 } } do
				local hoop = part(folder, Vector3.new(band[1] * quarter, 2 * (R + band[3]), 2 * (R + band[3])) * M, ink(band[2]))
				hoop.Shape = Enum.PartType.Cylinder
				-- (A cylinder's axis is its X: the hoop stands through the ball's poles, which are on X, so its axis is Y or Z.)
				table.insert(made.ball, { hoop, CFrame.Angles(turn * math.pi / 2, 0, 0) * CFrame.Angles(0, 0, math.pi / 2) })
			end
		end
		-- 🔮 The glass: panes from the lip up (raxball-effects.mjs:45 DOME_FOOT, :47 domePoint), and a flat crown.
		local foot = math.atan2(DOME.lip - DOME.y, DOME.rim)
		local function lift(j) return foot + (math.pi / 2 - foot) * j / UP end
		for j = 0, UP - 1 do
			local row, low, high = {}, lift(j), lift(j + 1)
			if j == UP - 1 then
				local crown = part(folder, Vector3.new(0.05, 2 * DOME.radius * math.cos(low), 2 * DOME.radius * math.cos(low)) * M, hex("bfeaff"), 1)
				crown.Shape, crown.CFrame = Enum.PartType.Cylinder, CFrame.new(0, (DOME.y + DOME.radius * math.sin(low)) * M, 0) * CFrame.Angles(0, 0, math.pi / 2)
				table.insert(row, crown)
			else
				local mid, wide = (low + high) / 2, 2 * math.pi * DOME.radius * math.cos(low) / AROUND
				for i = 0, AROUND - 1 do
					local a = 2 * math.pi * (i + 0.5) / AROUND
					local out = Vector3.new(math.cos(mid) * math.cos(a), math.sin(mid), -math.cos(mid) * math.sin(a))
					local pane = part(folder, Vector3.new(wide + 0.02, DOME.radius * (high - low) + 0.02, 0.05) * M, if (i + j) % 2 == 1 then hex("bfeaff") else hex("a9dcf8"), 1)
					local at = Vector3.new(0, DOME.y * M, 0) + out * DOME.radius * M
					pane.CFrame = CFrame.lookAt(at, at + out, Vector3.yAxis)
					table.insert(row, pane)
				end
			end
			made.rows[j + 1] = row
		end
		-- 🎉 The paper: one burst a colour (raxball-effects.mjs:226: out of the stone, up and over the court).
		local spout = part(folder, Vector3.one * 0.2, WHITE, 1)
		spout.CFrame = CFrame.lookAt(STONE + Vector3.new(0.3 * M, 0, 0), STONE + Vector3.new(4, 6, 0))
		made.paper = {}
		for _, color in PARTY do
			local e = Instance.new("ParticleEmitter")
			e.Enabled, e.Rate, e.Color, e.LightEmission = false, 0, ColorSequence.new(hex(color)), 0.2
			e.Size, e.Lifetime, e.Speed = NumberSequence.new(0.085 * M), NumberRange.new(1.4, 2.4), NumberRange.new(4.5 * M, 10 * M)
			e.SpreadAngle, e.Acceleration, e.Rotation, e.RotSpeed = Vector2.new(38, 38), Vector3.new(0, -9.8 * M, 0), NumberRange.new(0, 360), NumberRange.new(-500, 500)
			e.EmissionDirection, e.Parent = Enum.NormalId.Front, spout
			table.insert(made.paper, e)
		end
		folder.Parent = workspace
		return made
	end
	local function clear()
		if built then built.folder:Destroy() end
		built, word = nil, nil
	end

	-- The board.
	local gui = Instance.new("ScreenGui")
	gui.Name, gui.ResetOnSpawn, gui.IgnoreGuiInset, gui.DisplayOrder = "RaxBall", false, true, 6
	gui.Parent = me:WaitForChild("PlayerGui")
	local unit = 3
	local panel = Instance.new("Frame")
	panel.BorderSizePixel, panel.AnchorPoint, panel.Position, panel.Visible = 0, Vector2.new(0.5, 0), UDim2.new(0.5, 0, 0, 40), false
	panel.Parent = gui
	local shown
	local function board(fill, lines)
		local key = fill:ToHex()
		for _, line in lines do
			for _, span in line do key ..= "|" .. span[1] .. span[2]:ToHex() end
			key ..= "\n"
		end
		if key == shown then return end
		shown = key
		panel:ClearAllChildren()
		panel.BackgroundColor3 = fill
		local drawn, widest = {}, 0
		for _, line in lines do
			local x, row = 0, {}
			for _, span in line do
				local letters, wide = Type.draw(panel, span[1], span[2], unit, nil, true)
				table.insert(row, { letters, x })
				x += wide + 6
			end
			widest = math.max(widest, x - 6)
			table.insert(drawn, { row, x - 6 })
		end
		panel.Size = UDim2.fromOffset((widest + 12) * unit, (#lines * 12 + 6) * unit)
		for n, line in drawn do
			for _, span in line[1] do
				span[1].Position = UDim2.fromOffset(((widest + 12 - line[2]) / 2 + span[2]) * unit, (4 + (n - 1) * 12) * unit)
			end
		end
	end
	local function named(id)
		local player = Players:GetPlayerByUserId(id)
		return if player then player.DisplayName else "P" .. tostring(id):sub(-2)
	end

	local function sound(name, loud, at, ref)
		Audio.play(name, { at = at, volume = math.min(10, loud * LOUD), ref = ref or 2, life = 3 })
	end
	shared:WaitForChild("RaxballCue").OnClientEvent:Connect(function(cue, at, speed, winner)
		if typeof(at) ~= "Vector3" then return end
		if cue == "kick" then
			-- (sfx.mjs:3113: a dribble stays light, a hard shot rings across the bowl. Rendered at none, half and all of it.)
			local hit = math.min(1, (tonumber(speed) or 0) / Rules.kick.strong)
			sound("raxballKick" .. math.clamp(math.floor(hit * 2 + 0.5), 0, 2), 0.11 + 0.137 * hit, at, 4)
		elseif cue == "open" then sound("raxballOpen", 0.13, STONE)
		elseif cue == "pop" then sound("raxballPop", 0.17, STONE)
		elseif cue == "net" then sound("raxballNet", 0.095, STONE)
		elseif cue == "goal" then
			sound("raxballGoal", 0.13, STONE)
			if winner then
				sound("raxballWin", 0.052) -- (heard in the head: sfx.mjs:3139 gives its four notes no place)
				if built then
					for _, e in built.paper do e:Emit(25) end
				end
			end
		end
	end)

	Run.RenderStepped:Connect(function(dt)
		local phase = bowl:GetAttribute("RaxballPhase")
		local start = bowl:GetAttribute("RaxballAt")
		if not phase or not start then
			if built then clear() end
			if panel.Visible then panel.Visible, shown = false, nil end
			return
		end
		if not built then
			local fine, made = pcall(build)
			if not fine then
				warn(made)
				return
			end
			built = made
		end
		local now = workspace:GetServerTimeNow()
		local elapsed, ended = now - start, bowl:GetAttribute("RaxballEnded")
		local winner, last = bowl:GetAttribute("RaxballWinner"), bowl:GetAttribute("RaxballLast")
		local done = phase == "drop" or phase == "close" or phase == "scored"

		-- The ball.
		local out = word and (phase == "pop" or phase == "play" or phase == "drop")
		local to
		if out then
			if word.phase == 3 and phase == "play" then to = studs(Rules.ahead(word, now - word.at))
			else to = studs(word.x, word.y, word.z) end
			local from = built.at or to
			local at = from:Lerp(to, 1 - math.exp(-dt * 40))
			local travel = at - from
			local flat = Vector3.new(travel.X, 0, travel.Z)
			if flat.Magnitude > 1e-4 then built.turn = CFrame.fromAxisAngle(Vector3.yAxis:Cross(flat.Unit), flat.Magnitude / (R * M)) * built.turn end
			built.at = at
			for _, piece in built.ball do
				piece[1].CFrame = CFrame.new(at) * built.turn * piece[2]
				piece[1].Transparency = 0
			end
		else
			built.at = nil
			for _, piece in built.ball do piece[1].Transparency = 1 end
		end

		-- The glass.
		local open = Rules.glass(elapsed, if done and ended then now - ended else nil, winner ~= nil)
		local count = math.ceil(UP * open - 1e-6)
		if count ~= built.count then
			built.count = count
			for j, row in built.rows do
				for _, pane in row do pane.Transparency, pane.CanCollide = if j <= count then 0.82 else 1, j <= count end
			end
		end
		-- A player who is outside the closed glass is put inside it (world.mjs:914 domeContact).
		local mine = false
		for id in string.gmatch(bowl:GetAttribute("RaxballPlayers") or "", "%d+") do mine = mine or tonumber(id) == me.UserId end
		local root = me.Character and me.Character:FindFirstChild("HumanoidRootPart")
		if mine and open > 0.999 and not done and root and not me:GetAttribute("Shop") then
			local at = root.Position / M
			local dy = math.max(0, at.Y - DOME.y)
			local far = math.sqrt(at.X * at.X + dy * dy + at.Z * at.Z)
			if far > DOME.radius + 0.5 and at.Y > DOME.lip then
				local k = (DOME.radius - 1.6) / far
				root.CFrame = root.CFrame.Rotation + Vector3.new(at.X * k, DOME.y + dy * k, at.Z * k) * M
				local v = root.AssemblyLinearVelocity
				root.AssemblyLinearVelocity = Vector3.new(v.X, math.min(v.Y, 0), v.Z)
			end
		end

		-- The board (scheme-line.mjs:135; raxball-board.mjs:56 accent and fill).
		local players, rows, seat = {}, {}, 0
		for id in string.gmatch(bowl:GetAttribute("RaxballPlayers") or "", "%d+") do players[tonumber(id)] = true end
		local goals = {}
		for id, n in string.gmatch(bowl:GetAttribute("RaxballScores") or "", "(%d+):(%d+)") do goals[tonumber(id)] = tonumber(n) end
		for _, player in Players:GetPlayers() do
			seat += 1
			if players[player.UserId] then table.insert(rows, { id = player.UserId, goals = goals[player.UserId] or 0, seat = seat }) end
		end
		Rules.ranks(rows)
		local progress, action = Rules.words(phase, players, last, winner, me.UserId, named)
		local remaining = if phase == "countdown" then math.max(0, math.ceil(Rules.times.lead - elapsed)) else 0
		local won = done and winner ~= nil
		local accent = if won then GOLD elseif done then PINK elseif remaining > 0 then VIOLET else MINT
		local fill = if won then hex("48321f") elseif done then hex("411633") elseif remaining > 0 then hex("302453") else hex("0d363f")
		local seconds = math.max(0, math.floor((if ended and done then ended - start else elapsed)))
		local clock = if remaining > 0 then tostring(remaining) else string.format("%d:%02d", seconds // 60, seconds % 60)
		local lines = { { { "RAX BALL", WHITE }, { progress, COOL }, { clock, accent } }, { { action, if won then GOLD else WHITE } } }
		for n = 1, math.min(#rows, 4) do
			local row = rows[n]
			table.insert(lines, { { tostring(row.rank), if row.rank == 1 and row.goals > 0 then GOLD else COOL }, { named(row.id), if row.id == me.UserId then hex("72baff") else WHITE }, { row.goals .. "G", MINT } })
		end
		board(fill, lines)
		panel.Visible = true
	end)
end
