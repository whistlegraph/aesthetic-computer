-- 🤸 rax's flips (rax/footwork.mjs prepareFootwork, landFootwork; INPUT.md "Movement tricks"), for this
-- player's own body, in rax's ticks of a sixtieth. A body is its own player's to throw, so the rule is here.
--
--   duck + a direction, in the air   a flip that way: ahead a frontflip, back a backflip, across a sideflip,
--                                    a diagonal in its own plane (footwork.mjs:246). One turn is 30 ticks, or
--                                    what is left of the flight, 12 at least (footwork.mjs:262)
--   both held through a turn         the next one, linked, if 30 ticks of flight are left (footwork.mjs:250)
--   duck let go in a turn            after 8 ticks of it the body opens out: a layout, the rest of the turn 1.8
--                                    times as long; with a direction held, a full twist (footwork.mjs:239)
--   a backflip thrown going ahead    at 3 m/s or more, a gainer (footwork.mjs:265)
--   a landing                        names it: "backflip", "double frontflip layout", "4x flip". A backflip
--                                    more than 4 ticks short of round is not named (footwork.mjs:344)
--   the floor, a wall or a ceiling   met in a turn, a self bop: a hop of 5.2 m/s and 4 m/s away from it, once
--                                    a turn. The floor counts with the head under 0.75 of upright
--                                    (footwork.mjs:317, world.mjs:1420)
--   duck alone in the air            a tuck (INPUT.md:443)
--   in the pool                      the same flips with no landing: the first turn not linked ends the run
--                                    (footwork.mjs:271)
--
-- Duck is rax's button 2 (client.mjs:11092): on the pad B, a switch on the ground and held in the air, on the
-- cloth and in the water; on the keys C, either Shift or Left Ctrl, held; on the glass Duck, held. Ducked, a
-- body goes at 5 m/s (lib/pmove.mjs:17).
--
-- What is said of them, over the sight (rax/view.mjs:12677, trick-hud.mjs, trick-calls.mjs), in the small face,
-- from max(12, 7% of the screen) + 4 over the middle and 12 apart:
--
--   x5          the bounces of this run on the cloth, gold as it throws and mint after (trick-hud.mjs:5)
--   x3 flips    the turns of this air, from the second (trick-calls.mjs:186)
--   backflip    a trick landed, for 1.6 s (trick-hud.mjs:110)
--   x4 bounces  a run of two or more that ended, for 4.2 s; "clean bounces" when only its clean ones are
--               counted (trick-calls.mjs:204, trick-hud.mjs:116). The room is told it, and when it has
--               placed it (server/Scores.luau) its place stands after two spaces: "#3", "new best #3" when
--               it beat this body's own longest, "new record" when it beat everyone's, and then the line is
--               gold. Under it the three longest, 10 apart, "1 name 12", the name cut at 18 letters, this
--               body's own row pale gold and the others grey (trick-hud.mjs:116 trickEndLines, view.mjs:12716)
--
-- In the bowl's own scheme the bounces are the big count (client/Count.luau), and the lines stand over it
-- (view.mjs:12689, :12697).
--
-- Every screen is told a flip (the way it turns, its ticks and when it began) and a duck, and poses that body
-- itself (client/Gait.luau). A board's flip is told the same way, and turned here under its rider.
--
-- Not here: the slide, the wall run and wall jump, lying flat and going limp, sitting (INPUT.md:441, 437, 112);
-- the harm of a hard landing (rax/landing.mjs); a bop banked for a self bop; the first-person
-- sight's spread in a turn. A wall and a ceiling are found by a ray along the body's way, where rax compares
-- the step with the same step in free air (world.mjs:1429).
-- (sound: rax sfx.mjs selfBop, not played here)
-- (sound: the announcer's counts, a landed trick's name and a run summed up, trick-voice.mjs: client/Calls.luau says them)
local Players, Run, Input = game:GetService("Players"), game:GetService("RunService"), game:GetService("UserInputService")
local METRE = 1 / 0.3
local FOOT = { turn = 30, short = 12, hold = 8, slow = 1.8, gainer = 3, lift = 5.2, kick = 4 } -- (footwork.mjs:6 FOOTWORK)
local SHOWN, ENDED = 1.6, 4.2 -- seconds (trick-hud.mjs:110 TRICK_SHOWN_MS, TRICK_END_MS)
local GRAVITY = 28
local hex = Color3.fromHex

local Flip = {}
local award -- (set by start: a trick's name, shown)

-- A trick landed somewhere else (a board's: client/Board.luau).
function Flip.award(name) if award then award(name) end end

function Flip.start(shared)
	local me = Players.LocalPlayer
	local Gait, Io = require(script.Parent:WaitForChild("Gait")), require(script.Parent:WaitForChild("Io"))
	local Type = require(shared:WaitForChild("Type"))
	local Calls = require(script.Parent:WaitForChild("Calls")) -- (🎙️ the announcer: what is shown here he says)
	task.spawn(Calls.start, shared)
	Io.start(shared)
	-- (Shift is duck here, INPUT.md:610, and not Roblox's mouse lock: the place turns that off, default.project.json.)
	local told = nil
	task.spawn(function() told = shared:WaitForChild("Trick", 30) end)
	local said = {}
	local function tell(what, value)
		if not told or said[what] == value then return end
		said[what] = value
		told:FireServer(what, value)
	end
	Flip.tell = tell

	-- The words over the sight.
	local gui = Instance.new("ScreenGui")
	gui.Name, gui.ResetOnSpawn, gui.IgnoreGuiInset, gui.DisplayOrder = "RaxTricks", false, true, 5
	gui.Parent = me:WaitForChild("PlayerGui")
	local lines, shown = {}, ""
	-- (`over`: how far over the middle the first line stands, when the big count is under them.)
	local function draw(rows, over)
		local key = ""
		for _, row in rows do key ..= row[1] .. row[2]:ToHex() .. "|" end
		local view = workspace.CurrentCamera.ViewportSize
		key ..= view.X .. "x" .. view.Y .. "^" .. (over or 0)
		if key == shown then return end
		shown = key
		for _, line in lines do line:Destroy() end
		table.clear(lines)
		local unit = math.max(2, math.floor(view.Y / 360))
		local up = over or math.max(12 * unit, math.round(view.Y * 0.07)) + 4 * unit
		for _, row in rows do
			local letters, wide = Type.draw(gui, row[1], row[2], unit, "small", true)
			letters.Position = UDim2.fromOffset(math.floor((view.X - wide * unit) / 2), math.floor(view.Y / 2) - up - 8 * unit)
			table.insert(lines, letters)
			up += (row[3] or 12) * unit
		end
	end

	local trick, ended = nil, nil -- { name, till }, { text, till }
	award = function(name)
		trick = { name = name, till = os.clock() + SHOWN }
		Calls.trick(name)
	end
	-- 🏅 A run that ended is said to the room, which answers with its place and the three longest (server/Scores.luau).
	local run = nil
	local function finish(text, name, count, clean)
		ended = { text = text, till = os.clock() + ENDED, game = name, count = count }
		Calls.ended(name, count, clean)
		if run then run:FireServer(name, count) end
	end
	task.spawn(function()
		run = shared:WaitForChild("Run", 30)
		if not run then return end
		run.OnClientEvent:Connect(function(name, count, rank, best, record, top, web)
			if not ended or ended.game ~= name or ended.count ~= count then return end
			-- (trick-hud.mjs:119)
			if typeof(rank) == "number" then ended.place = if record == true then "new record" elseif best == true then "new best #" .. rank else "#" .. rank end
			ended.record = record == true
			Calls.placed(name, best == true, record == true)
			ended.rows = {}
			for i, row in if typeof(top) == "table" then top else {} do
				if i > 3 or typeof(row) ~= "table" or typeof(row[1]) ~= "string" or typeof(row[2]) ~= "number" then break end
				local cut = utf8.offset(row[1], 19)
				table.insert(ended.rows, { i .. " " .. (if cut then row[1]:sub(1, cut - 1) else row[1]) .. " " .. row[2], if row[3] == true then hex("fff4bc") else hex("aebcc6") })
			end
			-- rax on the web's three longest, as counts with no names (server/Cross.luau; rax/trick-hud.mjs shows ours the same way).
			if typeof(web) == "table" and #web > 0 then
				local counts = {}
				for i = 1, math.min(#web, 3) do if typeof(web[i]) == "number" then table.insert(counts, tostring(web[i])) end end
				if #counts > 0 then table.insert(ended.rows, { "web " .. table.concat(counts, " "), hex("aebcc6") }) end
			end
		end)
	end)
	local Counter = require(script.Parent:WaitForChild("Count"))(gui)

	-- The flip: its name, frames turned, ticks a turn takes, the way it goes, and what it has become.
	local f = nil
	local series, bopped = nil, false
	local toggled, wasB, wasCrouch, wasGround, fell, hop = false, false, false, true, 0, 0
	local ran, bounce = 0, 0 -- (the cloth: the count last seen, and the clean run)
	local function named() return if f.name == "backflip" and f.gainer then "gainer" else f.name end
	local function opened() return if not f.open then "" elseif f.open.twist ~= 0 then " full twist" else " layout" end
	local function publish()
		if not f then
			Gait.look.turn, Gait.look.flip = nil, nil
			tell("Flip", nil)
			return
		end
		local o = f.open
		Gait.look.turn = { dx = f.way.X, dz = f.way.Z, ticks = f.ticks, start = f.start, at = if o then o.at else 0, t0 = if o then o.t0 else 0, twist = if o then o.twist else 0 }
		tell("Flip", string.format("%.3f %.3f %d %.3f %d %.3f %d", f.way.X, f.way.Z, f.ticks, f.start, if o then o.at else 0, if o then o.t0 else 0, if o then o.twist else 0))
	end
	local function drop()
		f, series, bopped = nil, nil, false
		publish()
	end
	-- (footwork.mjs:344 finishLanding)
	local function land()
		if not f then return end
		if series then
			local complete = f.frames >= f.ticks - 1
			local count = series.count + (if complete then 1 else 0)
			local kind = (if complete and series.kind ~= named() then "flip" else series.kind) .. opened()
			award((if count == 2 then "double " elseif count == 3 then "triple " elseif count > 3 then count .. "x " else "") .. kind) -- (rax writes "4× ": the small face here has no ×)
			-- (A run of two or more is a game of its own: trick-calls.mjs:228.)
			if count >= 2 then finish("x" .. count .. " flips", "flip", count) end
		elseif not (f.name == "backflip" and f.frames < f.ticks - 4) then
			award(named() .. opened())
		end
		drop()
	end

	local function ground(root, seat, body)
		local params = RaycastParams.new()
		params.FilterDescendantsInstances, params.IgnoreWater = { body }, true
		local hit = workspace:Raycast(root.Position, Vector3.new(0, -2000, 0), params)
		return if hit then math.max(0, (root.Position.Y - seat - hit.Position.Y) * 0.3) else 600
	end

	local clock = 0
	-- (⏩ Before the frame's physics, not after it: what a button begins in a frame moves the body in that frame's step.)
	Run.PreSimulation:Connect(function(dt)
		local body = me.Character
		local root, human = body and body:FindFirstChild("HumanoidRootPart"), body and body:FindFirstChildOfClass("Humanoid")
		local now = os.clock()
		local alive = root ~= nil and human ~= nil and human.Health > 0
		if not alive or body:GetAttribute("Riding") or me:GetAttribute("Shop") then
			if f then drop() end
			toggled, wasCrouch, wasGround = false, false, true
			Gait.look.duck = nil
			tell("Duck", nil)
		else
			clock = math.min(clock + dt, 0.1)
			while clock >= 1 / 60 do
				clock -= 1 / 60
				local swimming = me:GetAttribute("Swimming") == true
				local mat = Gait.look.mat == true
				local grounded = not swimming and (mat or human.FloorMaterial ~= Enum.Material.Air)
				-- (A self bop off the floor is in the air from its own tick, before Roblox has lifted the feet.)
				if hop > 0 then
					hop -= 1
					grounded = grounded and mat
				end
				-- 🦆 Duck. On the pad B is a switch on the ground, and held off it (client.mjs:11092).
				local pads = Input:GetConnectedGamepads()
				local b = #pads > 0 and Input:IsGamepadButtonDown(pads[1], Enum.KeyCode.ButtonB) and not Input:GetFocusedTextBox()
				local plain = grounded and not mat
				-- (Not a B that lets a lock go: that one is spent. INPUT.md:496, rax/client.mjs:10277; client/Lock.luau)
				local spent = me:GetAttribute("Locked") == true or os.clock() - (me:GetAttribute("LockLet") or -10) < 0.3
				if b and not wasB and plain and not spent then toggled = not toggled end
				if not plain then toggled = false end
				wasB = b
				local crouch = (Io.held("duck") and not b) or (if plain then toggled else b)
				local fwd, side = Io.move()
				local directed = math.sqrt(fwd * fwd + side * side) > 0.25
				local v = root.AssemblyLinearVelocity * 0.3
				local seat = human.HipHeight + root.Size.Y / 2
				if f then f.frames += 1 end

				if not grounded then
					local done = f ~= nil and f.frames >= f.ticks
					local function flight() -- ticks of this air left (footwork.mjs:231)
						if swimming then return math.huge end
						local high = ground(root, seat, body)
						return math.floor((v.Y + math.sqrt(v.Y * v.Y + 2 * GRAVITY * high)) / GRAVITY * 60) - 1
					end
					if f and not done and wasCrouch and not crouch and not f.open and f.frames >= FOOT.hold then
						local left = f.ticks - f.frames
						local stretched = math.max(left, math.min(flight() - 1, math.round(left * FOOT.slow)))
						f.open = { at = f.frames, t0 = f.frames / f.ticks, twist = if directed then (if side < 0 then -1 else 1) else 0 }
						f.ticks = f.frames + stretched
						publish()
					end
					if crouch and directed and (not f or done) then
						local left = flight()
						if not f or left >= FOOT.turn then
							if f then series = { count = (if series then series.count else 0) + 1, kind = if series and series.kind ~= named() then "flip" else named() } end
							local look = workspace.CurrentCamera.CFrame.LookVector * Vector3.new(1, 0, 1)
							look = if look.Magnitude < 0.01 then root.CFrame.LookVector else look.Unit
							local way = (look * fwd + Vector3.new(-look.Z, 0, look.X) * side).Unit
							local sideways = math.abs(side) > math.abs(fwd)
							f = { name = if sideways then "sideflip" elseif fwd > 0 then "frontflip" else "backflip", frames = 0, way = way,
								ticks = math.max(FOOT.short, math.min(FOOT.turn, left)), start = workspace:GetServerTimeNow() }
							f.gainer = f.name == "backflip" and v:Dot(look) >= FOOT.gainer
							bopped = false
							publish()
						end
					end
					if swimming then
						if done and not (crouch and directed) then land() end
					elseif f and not bopped and f.frames > 0 and f.frames < f.ticks and not mat then
						-- 💥 A wall or a ceiling met in a turn.
						local params = RaycastParams.new()
						params.FilterDescendantsInstances, params.IgnoreWater, params.RespectCanCollide = { body }, true, true
						local flat = Vector3.new(v.X, 0, v.Z)
						local wall = if flat.Magnitude > 0.5 then workspace:Raycast(root.Position, flat.Unit * (root.Size.X / 2 + 0.8 + flat.Magnitude * METRE / 60), params) else nil
						local roof = if v.Y > 0.5 then workspace:Raycast(root.Position, Vector3.new(0, root.Size.Y / 2 + 2.2 + v.Y * METRE / 60, 0), params) else nil
						if wall and math.abs(wall.Normal.Y) <= 0.6 and -flat:Dot(wall.Normal) > 0.5 then
							bopped = true
							local away = (wall.Normal * Vector3.new(1, 0, 1)).Unit
							root.AssemblyLinearVelocity = (Vector3.new(v.X, math.max(v.Y, FOOT.lift), v.Z) + away * FOOT.kick) * METRE
							award("self bop")
						elseif roof and roof.Normal.Y < -0.6 then
							bopped = true
							root.AssemblyLinearVelocity = Vector3.new(v.X, -FOOT.kick, v.Z) * METRE
							award("self bop")
						end
					end
					fell = math.min(fell, v.Y)
				else
					if not wasGround then
						-- Down. Head under in a turn, off the cloth, it is a self bop and not a landing (world.mjs:1423).
						local turning = f ~= nil and f.frames > 0 and f.frames < f.ticks
						local angle = if turning then Gait.turned(Gait.look.turn) else nil
						if turning and not bopped and not mat and fell < -0.5 and angle and math.cos(angle) < 0.75 then
							bopped = true
							root.AssemblyLinearVelocity = Vector3.new(v.X, FOOT.lift, v.Z) * METRE
							human:ChangeState(Enum.HumanoidStateType.Freefall)
							award("self bop")
							grounded, hop = false, 8
						elseif bopped and not series then
							drop() -- (the bop already named it: footwork.mjs:335)
						else
							land()
						end
					end
					if grounded then fell = 0 end
				end
				wasGround, wasCrouch = grounded, crouch
				Gait.look.duck = crouch or nil
				tell("Duck", if crouch then true else nil)
			end
		end

		-- 🎪 The cloth's count (client/Tramp.luau says it; trick-calls.mjs:204 watches it).
		local beat = Gait.look.bounce
		local count, streak = if alive and beat then beat.count else 0, if alive and beat then beat.streak else 0
		if streak < bounce and bounce >= 2 then
			local clean = count > 0 or ran ~= bounce
			finish("x" .. bounce .. (if clean then " clean bounces" else " bounces"), "bounce", bounce, clean)
		end
		ran, bounce = count, streak

		local rows, over = {}, nil
		local room = workspace:FindFirstChild("Bowl")
		if count > 0 and room and room:GetAttribute("Scheme") == "practice" then
			-- 🔢 In the bowl's own scheme the count is the big one, and the lines stand over it (view.mjs:12689).
			local view = workspace.CurrentCamera.ViewportSize
			over = Counter.show(count, beat, view, math.max(2, math.floor(view.Y / 360)))
		else
			Counter.hide()
			if count > 0 then table.insert(rows, { "x" .. count, if beat.rising then hex("ffd485") else hex("80fcd1") }) end
		end
		local turned = if f then (if series then series.count else 0) + (if f.frames >= f.ticks then 1 else 0) else 0
		if turned >= 2 then table.insert(rows, { "x" .. turned .. " flips", hex("ff9bd3") }) end
		Calls.step(count, turned)
		if trick and now < trick.till then table.insert(rows, { trick.name, hex("ffd485") }) else trick = nil end
		if ended and now < ended.till then
			-- (Read down from the run to the third place: view.mjs:12716.)
			local places = ended.rows or {}
			for i = #places, 1, -1 do table.insert(rows, { places[i][1], places[i][2], 10 }) end
			table.insert(rows, { ended.text .. (if ended.place then "  " .. ended.place else ""), if ended.record then hex("ffd485") else hex("80fcd1") })
		else
			ended = nil
		end
		draw(rows, over)
	end)

	-- 🛹 Another rider's board turns over under them as their own screen says (rax/skateboard-model.mjs:157).
	local rests = setmetatable({}, { __mode = "k" })
	Run.RenderStepped:Connect(function()
		for _, player in Players:GetPlayers() do
			local body = player.Character
			local joint = if player ~= me and body then body:FindFirstChild("Ride", true) else nil
			if joint and joint:IsA("Weld") then
				rests[joint] = rests[joint] or joint.C0
				joint.C0 = rests[joint] * Gait.kicked(body:GetAttribute("Kick"))
			end
		end
	end)
end

return setmetatable(Flip, { __call = function(_, shared) Flip.start(shared) end })
