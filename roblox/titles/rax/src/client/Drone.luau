-- 🎥 The room's drone camera (2027-01-01, @jeffrey: "whitelisting the … handle so it can be like a camera …
-- and then we can screen record that ui … for the drone cam … for the stream! … and it can work like our
-- existing stream cams"). This is the screen of an account the room has marked `Camera` (shared/Cameras.luau,
-- server/init.server.luau). On any other screen `start` does nothing.
--
-- It is rax's LIVE camera (toolchain/tv/rax-live/full-client.mjs), and its shots are that camera's own
-- (client/Shot.luau). Each frame, as rax/client.mjs:10714-10775 does with the operator's patches laid over it
-- (full-client.mjs:320-332, live-shot.mjs:447 preferCloseCamera):
--   who       the director's pick of the living (Shot.director)
--   a fall    a body that dies, comes back or drops in from the sky is held on, from behind, on a 42 mm
--             lens, until 1.2 s after it has landed (Shot.follow; preferCloseCamera's 42)
--   the sea   a body swimming, or out past the walkway, is filmed the same way on a 55 mm lens
--   a person  else the operator's ring round the body (Shot.live)
--   nobody    the tour of the empty bowl (Shot.tour)
-- And, since 2027-01-01 (@jeffrey: "can we make the camera zoom out sometimes", "take the first person view
-- of the player / players pov sometimes"), in place of the ring for part of every 36 s (Shot.attract, the
-- rotation of rax's unattended screen, rax/flyover.mjs:187):
--   the court   the whole of it from above, 6 s (Shot.overview)
--   its view    the filmed body's own first person, 5 s, its head not drawn (Shot.pov)
-- Between shots it cuts: rax's hop from one eye to the next is the guest's, and the operator has none
-- (rax/client.mjs:10659), nor has that rotation (rax/client.mjs:10691).
--
-- The screen is bare, as the operator's is (full-client.mjs:305 `bare: true`): no HUD of this room's, and
-- none of Roblox's. All that is drawn over the picture is the stream's sign (Shot.sign, Shot.call), and it
-- says no player's name or number: rax's sign has none. Under it, while the desk says the stream is live,
-- is rax's row of where and to how many (shared/Live.luau): it is up when the sign is, as on rax's stream.
--
-- The picture is made for an upright 9 by 16 cut from the middle of the window. The lens is fitted to that
-- column and the sign stands inside it, so the window itself may be any shape (Shot.fov, Shot.place).
--
-- Of rax's camera, not here: the host and everything that turns on one (the spoken close-up, the one-second
-- cut to the host's own eye, the wrist and zoom shots: live-shot.mjs:24, rax/flyover.mjs:44-160), for this room has no
-- host; a stroke of paint held in the shot, for a screen is not told where another's spray lands; the
-- paintings the tour visits (live-tour.mjs:10 reads the room's paint, which this screen does not hold), so
-- those takes are of the bank; the lens's focus and aperture, which Roblox has no like for (client/Post.luau
-- says why); the horizon held level as the ship rolls, for this bowl does not roll; the sung call
-- (live-call.mjs) and the comments read out; and the ear at the subject (this screen hears from its eye).
local Drone = {}

local Players, Run, Input = game:GetService("Players"), game:GetService("RunService"), game:GetService("UserInputService")
local hex = Color3.fromHex
local M = 0.3 -- metres to a stud
local SEA = -1.4 -- the sea's face, under the court (server/Bowl.luau:24)
local INK, SKY, PINK = hex("210c22"), hex("bde9ff"), hex("ff4679") -- (live-overlay.mjs:23)
local LAMPS = { PINK, hex("ffad37"), hex("ffeb61"), hex("45ffde"), hex("5dadff"), hex("f579ff") }

function Drone.start(shared)
	local player = Players.LocalPlayer
	-- The room says what this account is, once, as it comes in.
	local waited = 0
	while player:GetAttribute("Camera") == nil and waited < 20 do waited += task.wait(0.1) end
	if player:GetAttribute("Camera") ~= true then return end

	local Shot = require(script.Parent:WaitForChild("Shot"))
	local Stones, Tide = require(shared:WaitForChild("Stones")), require(shared:WaitForChild("Tide"))
	local Shapes, Type = require(shared:WaitForChild("Shapes")), require(shared:WaitForChild("Type"))
	local Live = require(shared:WaitForChild("Live"))
	local LiveChat = require(shared:WaitForChild("LiveChat"))
	local HALF = Shapes.bowl.half
	-- (rax/bowl-walk.mjs:19 WALK, rax/skate-bowl.mjs:5 BOWL_LIP)
	local WALK = { inner = HALF, outer = HALF + 2.4, y = Stones.height(HALF), lip = Shapes.bowl.lip }
	-- The bowl's height, as rax/skate-bowl.mjs:47 has it: nothing past the rim.
	local function high(r) return if r > HALF + 1e-9 then 0 else Stones.height(r) end
	local function floorR(r) return high(r) end
	local function floorXZ(x, z) return high(math.sqrt(x * x + z * z)) end
	local level = 0
	local function water(x, z) return if x * x + z * z < HALF * HALF then level else SEA end

	-- 🧹 The bare screen. Roblox's own: the top bar, the chat, the player list, the item bar, all of it.
	-- (SetCore is refused until Roblox's own screen has registered the word, however long that takes: it is
	-- asked twice a second until it is taken, and then said again every two seconds for as long as the camera
	-- runs, so nothing of Roblox's that comes up later, or turns the bar back on, stays.)
	task.spawn(function()
		local Starter = game:GetService("StarterGui")
		local taken = false
		while true do
			pcall(function() Starter:SetCoreGuiEnabled(Enum.CoreGuiType.All, false) end)
			local bar = pcall(function() Starter:SetCore("TopbarEnabled", false) end)
			pcall(function() Starter:SetCore("ChatActive", false) end)
			pcall(function() Input.MouseIconEnabled = false end)
			if bar and not taken then
				taken = true
				player:SetAttribute("CameraBar", "off") -- (for the desk: the bar's word was taken)
			end
			task.wait(if taken then 2 else 0.5)
		end
	end)
	-- And this room's: every screen of it is put away and kept away, whatever turns it on.
	local screens = player:WaitForChild("PlayerGui")
	local own = Instance.new("ScreenGui")
	own.Name, own.ResetOnSpawn, own.IgnoreGuiInset, own.DisplayOrder = "RaxStream", false, true, 20
	own.ZIndexBehavior = Enum.ZIndexBehavior.Sibling
	local function bare(screen)
		if screen == own or not screen:IsA("ScreenGui") then return end
		screen.Enabled = false
		screen:GetPropertyChangedSignal("Enabled"):Connect(function()
			if screen.Enabled then screen.Enabled = false end
		end)
	end
	screens.ChildAdded:Connect(bare)
	for _, screen in screens:GetChildren() do bare(screen) end
	own.Parent = screens

	-- 👥 The bodies in the room, in rax's metres and axes, a body's y at its eyes (its head's middle here).
	-- A camera is nobody, and so is a body in the Gib Shop, which is another place.
	local lives = setmetatable({}, { __mode = "k" }) -- a body → when it was first seen, and whether it has landed
	local function gather(now)
		local bodies, members = {}, {}
		for n, other in Players:GetPlayers() do
			if n > 64 then break end
			if other == player or other:GetAttribute("Camera") == true or other:GetAttribute("Shop") then continue end
			local body = other.Character
			local root, human = body and body:FindFirstChild("HumanoidRootPart"), body and body:FindFirstChildOfClass("Humanoid")
			if not root or not human then continue end
			local life = lives[body]
			if not life then
				life = { born = now, landed = false }
				lives[body] = life
			end
			local head = body:FindFirstChild("Head")
			local at, v, look = (head or root).Position, root.AssemblyLinearVelocity, root.CFrame.LookVector
			local alive = human.Health > 0
			local b = { x = at.X * M, y = at.Y * M, z = -at.Z * M, vx = v.X * M, vy = v.Y * M, vz = -v.Z * M,
				yaw = math.deg(math.atan2(look.X, -look.Z)), alive = alive, life = body }
			-- Out of the sky (server/Midlife.luau sky): a new body that is still coming down. Half a second
			-- in, one that is not falling has landed, or never fell.
			if not life.landed and now - life.born > 0.5 and b.vy > -0.5 then life.landed = true end
			b.skyEntry = alive and not life.landed and now - life.born < 10
			-- Swimming, as the room reads it (server/Oil.luau:37).
			local r = math.sqrt(b.x * b.x + b.z * b.z)
			local feet = (root.Position.Y - (human.HipHeight + root.Size.Y / 2)) * M
			b.swimming = r < 13.6 and level - Stones.height(math.min(r, 13.6)) >= Tide.SWIM and feet < level - 0.6
			if not Shot.body(b) then continue end -- (a body mid-spawn, or flung to nowhere, is nobody this frame)
			bodies[other.UserId] = b
			-- (live-director.mjs:20 eligible, rax/client.mjs:2798 liveSubject: in a seat and alive.)
			table.insert(members, { seat = other.UserId, eligible = alive and not other:GetAttribute("Midlife"), vx = b.vx, vy = b.vy, vz = b.vz })
		end
		return bodies, members
	end

	-- 🎬 The eye, after every other of this room's (Gun's, the Gib Shop's, a screen's: all of them stand down
	-- with no body to work for, and this is drawn last whatever they do).
	local pick, station, live, tour, follow, attract
	local function fresh()
		pick, station = Shot.director()
		live, follow, attract = Shot.live(), Shot.follow(), Shot.attract()
	end
	fresh()
	tour = Shot.tour()
	local touring, broke, brokeAt = false, 0, -math.huge
	-- This frame's shot of whoever is here. → a shot, its lens if the shot's own is not used, and the body
	-- whose own view it is, if it is one; or nil for nobody.
	local function subjectShot(now)
		local bodies, members = gather(now)
		local ghostOf = pick(members, now * 1000)
		station.subject = ghostOf
		-- (The rotation's clock runs through a fall or a swim, which are shown before it: flyover.mjs:187.)
		local cast = {}
		for _, m in members do cast[m.seat] = m.eligible and bodies[m.seat] ~= nil end
		local view, lead = attract(now * 1000, if bodies[ghostOf] then ghostOf else -1, cast)
		local kept = follow(now * 1000, ghostOf, bodies, WALK)
		if kept and kept.locked then
			station.subject = kept.seat
			return kept.shot, 42
		elseif kept and ghostOf ~= -1 then
			local actor = bodies[ghostOf]
			if actor and (actor.swimming or math.sqrt(actor.x * actor.x + actor.z * actor.z) > WALK.outer) then return kept.shot, 55 end
		end
		local subject = if ghostOf ~= -1 then bodies[ghostOf] else nil
		if not subject then return nil end
		-- The court from above, or the body's own view, when the rotation says (Shot.attract). Cut to and from.
		if view == "wide" then return Shot.overview(HALF) end
		if view == "pov" and bodies[lead] then
			station.subject = lead
			return Shot.pov(bodies[lead]), nil, bodies[lead].life
		end
		-- (The room's clock is the shot's, so two cameras ride the same ring: rax's worldClock. Kept small, within a day.)
		return live(subject, (workspace:GetServerTimeNow() - Tide.EPOCH) % 86400, HALF, floorR, nil, bodies, false, now, station)
	end
	-- 🙈 From a body's own view its head is not drawn, nor what is worn on it: the rest of the body is, whole,
	-- as on that player's own screen (client/Gun.luau:896, and rax draws the mirror as that seat's first
	-- person: rax/client.mjs:12289). Only on this screen. Said again each frame of the view, for what is put
	-- on mid-shot, and put back the frame the view is of another body, or of none.
	local blinded
	local function veil(body, by)
		for _, part in body:GetDescendants() do
			if part:IsA("BasePart") or part:IsA("Decal") then
				local onHead = part.Name == "Head" or (part.Parent and part.Parent.Name == "Head") or part:FindFirstAncestorOfClass("Accessory") ~= nil
				if onHead then part.LocalTransparencyModifier = by end
			end
		end
	end
	local function blind(body)
		if blinded and blinded ~= body then
			local was = blinded
			blinded = nil
			veil(was, 0)
		end
		if body then
			blinded = body
			veil(body, 1)
		end
	end
	Run:BindToRenderStep("RaxDrone", Enum.RenderPriority.Last.Value + 3, function()
		local camera, now = workspace.CurrentCamera, os.clock()
		if not camera then return end
		local _, age = Tide.now()
		level = Tide.level(age)
		if not Shot.finite(level) then level = 0 end
		-- A shot of a person that throws, or comes out as no shot, is not used: its makers are made again, so
		-- nothing bad is carried into the next frame, and the frame is the tour's. After three in ten seconds
		-- the people are left alone for ten, and the tour runs.
		local shot, lens, whose
		if now - brokeAt > 10 or broke < 3 then
			local ok, got, with, body = pcall(subjectShot, now)
			if ok and (got == nil or Shot.sane(got)) then
				shot, lens, whose = got, with, if got then body else nil
			else
				if now - brokeAt > 10 then broke = 0 end
				broke, brokeAt = broke + 1, now
				fresh()
				player:SetAttribute("CameraBroke", string.sub(tostring(if ok then "no shot" else got), 1, 120)) -- (for the desk)
			end
		end
		touring = shot == nil
		pcall(blind, whose) -- (before anything below can leave the frame: a head is never left hidden)
		if not shot then
			local ok, got = pcall(tour, now, HALF, floorXZ, nil, water)
			if not ok or not Shot.sane(got) then
				tour = Shot.tour()
				return
			end
			shot, lens = got, nil
		end
		local eye, at = Vector3.new(shot.x, shot.y, -shot.z) / M, Vector3.new(shot.lx, shot.ly, -shot.lz) / M
		local size = camera.ViewportSize
		camera.CameraType, camera.CFrame, camera.Focus = Enum.CameraType.Scriptable, CFrame.lookAt(eye, at), CFrame.new(at)
		-- 👁️ The room is told where its camera is, ten times a second (server/Eye.luau). Its own eye is not drawn here.
		local clock = os.clock()
		if clock - (Drone.told or 0) > 0.1 then
			Drone.told = clock
			local wire = shared:FindFirstChild("Eye")
			if wire then wire:FireServer(eye, at - eye) end
			for _, model in workspace:GetChildren() do
				if model.Name == "Eye" and model:GetAttribute("Of") == player.UserId then
					for _, part in model:GetChildren() do if part:IsA("BasePart") then part.LocalTransparencyModifier = 1 end end
				end
			end
		end
		camera.FieldOfView = Shot.fov(lens or shot.focalLength, size.X, size.Y)
	end)

	-- 🪧 The sign (Shot.sign). Built again when the window changes, and stepped eight times a second.
	local function wide(text) return Type.wide(text, "small") - 1 end
	local plan = Shot.sign(wide)
	local sign, said, lamps, star, u
	local row, rowSaid
	-- Ink on four sides and a shadow twice as far down and right, then the face (live-overlay.mjs:56 inked).
	local function write(text, x, y, s, color)
		local e, all = math.max(1, math.round(s * 0.45)), {}
		for _, d in { { -e, 0 }, { e, 0 }, { 0, e }, { 0, -e }, { e, 2 * e } } do
			local under = Type.draw(sign, text, INK, s * u, "small")
			under.Position = UDim2.fromOffset((x + d[1]) * u, (y + d[2]) * u)
			table.insert(all, under)
		end
		local face = Type.draw(sign, text, color, s * u, "small")
		face.Position, face.ZIndex = UDim2.fromOffset(x * u, y * u), 2
		table.insert(all, face)
		return face, all
	end
	local function build(size)
		if sign then sign:Destroy() end
		local left, top
		u, left, top = Shot.place(plan.W, size.X, size.Y)
		sign = Instance.new("Frame")
		sign.Name, sign.BackgroundTransparency, sign.BorderSizePixel, sign.Visible = "Sign", 1, 0, false
		sign.Position, sign.Size, sign.Parent = UDim2.fromOffset(left, top), UDim2.fromOffset(plan.W * u, plan.H * u), own
		-- The first row, both ways it can read, and its three dots: { its frames, which reading, which dot }.
		said = {}
		for n, text in Shot.SIGN.said do
			local x = plan.said.x + math.floor((plan.said.w - plan.span(text)) / 2)
			local _, all = write(text, x, plan.said.y, 2, SKY)
			table.insert(said, { all, n, 0 })
			for k = 1, 3 do
				_, all = write(".", x + (Type.wide(text, "small") + (k - 1) * Type.wide(".", "small")) * 2, plan.said.y, 2, SKY)
				table.insert(said, { all, n, k })
			end
		end
		-- The way in, a letter to a lamp.
		lamps = {}
		local x = plan.enter.x
		for _, code in utf8.codes(Shot.SIGN.enter) do
			local letter = utf8.char(code)
			table.insert(lamps, (write(letter, x, plan.enter.y, 4, LAMPS[1])))
			x += Type.wide(letter, "small") * 4
		end
		-- raX, its "!", and the star's place.
		write("raX", plan.mark.x, plan.mark.y, 5, PINK)
		write("!", plan.mark.x + plan.name + 10, plan.mark.y + 5, 5, PINK)
		-- (Each of its four sizes is made once here and shown in turn: nothing is made while it twinkles.)
		star = {}
		for r = 3, 6 do
			local one = Instance.new("Frame")
			one.Name, one.BackgroundTransparency, one.BorderSizePixel, one.ZIndex, one.Visible = "Star", 1, 0, 2, false
			one.Position, one.Parent = UDim2.fromOffset((plan.mark.x + plan.name + 10 + plan.bang + 6) * u, (plan.mark.y + 8) * u), sign
			for i = -r, r do
				local d = math.round(r * 0.56 * (1 - math.sqrt(math.abs(i / r))) ^ 2)
				local bar = Instance.new("Frame")
				bar.BorderSizePixel, bar.BackgroundColor3 = 0, if math.abs(i) < r * 0.32 then hex("ffffff") else hex("ffda59")
				bar.Position, bar.Size, bar.Parent = UDim2.fromOffset(-d * u, i * u), UDim2.fromOffset((2 * d + 1) * u, u), one
			end
			star[r] = one
		end
		row, rowSaid = nil, nil
	end
	-- 📡 The live row, two dots under the sign and in its middle (live-overlay.mjs:151-162): the red flag and
	-- the handle, then each service's mark, name and count. Its type has the sign's ink one dot right and down.
	local function live()
		local counts = Live.read(shared:GetAttribute("Live"), workspace:GetServerTimeNow())
		local art = Live.fit(counts, plan.W, wide)
		local key = ""
		for _, item in if art then art.items else {} do key ..= item.key .. item.word .. ";" end
		if key == rowSaid then return end
		rowSaid = key
		if row then row:Destroy() end
		row = nil
		if not art then return end
		row = Instance.new("Frame")
		row.Name, row.BackgroundTransparency, row.BorderSizePixel = "Live", 1, 0
		row.Position, row.Size = UDim2.fromOffset(math.floor((plan.W - art.w) / 2) * u, (plan.H + 2) * u), UDim2.fromOffset(art.w * u, art.h * u)
		local function rect(x, y, w, h, color)
			local dot = Instance.new("Frame")
			dot.BorderSizePixel, dot.BackgroundColor3 = 0, color
			dot.Position, dot.Size, dot.Parent = UDim2.fromOffset(x * u, y * u), UDim2.fromOffset(w * u, h * u), row
		end
		local function text(words, x, y, color)
			Type.draw(row, words, INK, u, "small").Position = UDim2.fromOffset((x + 1) * u, (y + 1) * u)
			local face = Type.draw(row, words, color, u, "small")
			face.Position, face.ZIndex = UDim2.fromOffset(x * u, y * u), 2
		end
		rect(art.flag.x, 0, art.flag.w, 12, hex(Live.FLAG))
		text("LIVE", art.live, 3, hex("ffffff"))
		text(Live.HANDLE, art.handle, 3, hex("ffffff"))
		for _, item in art.items do
			for r, line in Live.MARKS[item.key] do
				for c = 1, #line do
					local ch = line:sub(c, c)
					if ch ~= "." then rect(item.x + c - 1, 15 + r - 1, 1, 1, hex(Live.INKS[ch] or "ffffff")) end
				end
			end
			text(item.word, item.x + 13, 17, hex(item.ink))
		end
		row.Parent = sign
	end
	-- 💬 What the stream's watchers say (shared/LiveChat.luau). The room gives this screen each line, checked
	-- by Roblox's filter, and gives it to no other. They stand at the column's left, the newest lowest, on
	-- LiveChat.FOOT of the picture's height, and under the sign and its row while those are up. A line is its
	-- service's mark and the words, in the live row's type, with no name. It is made once, then only moved,
	-- and taken away when its time is up.
	local heard, lines, chatKey = {}, {}, nil
	task.spawn(function()
		local wire = shared:WaitForChild("LiveChat", 30)
		if not wire then return end
		wire.OnClientEvent:Connect(function(id, service, words)
			if type(id) ~= "string" or type(words) ~= "string" or not Live.MARKS[service] or #words > LiveChat.LONGEST then return end
			table.insert(heard, { id = id, service = service, text = words, at = os.clock() })
			if #heard > 2 * LiveChat.LINES then table.remove(heard, 1) end
		end)
	end)
	local function chat(size, up)
		local column = Shot.column(size.X, size.Y)
		local _, _, top = Shot.place(plan.W, size.X, size.Y)
		local left, foot = math.floor((size.X - column) / 2) + 4 * u, math.floor(size.Y * LiveChat.FOOT)
		if up then top += (plan.H + 2 + 29 + 4) * u end
		local stack = LiveChat.stack(heard, os.clock(), math.floor(column / u) - 8, math.floor((foot - top) / u), wide)
		local key = if stack then table.concat({ stack.key, stack.h, left, foot, u }, " ") else ""
		if key == chatKey then return end
		chatKey = key
		local keep = {}
		for _, line in if stack then stack.lines else {} do
			local made = lines[line.id]
			if made and made.u ~= u then
				made.frame:Destroy()
				made = nil
			end
			if not made then
				local frame = Instance.new("Frame")
				frame.Name, frame.BackgroundTransparency, frame.BorderSizePixel = "Said", 1, 0
				for r, art in Live.MARKS[line.service] do
					for c = 1, #art do
						local ch = art:sub(c, c)
						if ch ~= "." then
							local dot = Instance.new("Frame")
							dot.BorderSizePixel, dot.BackgroundColor3 = 0, hex(Live.INKS[ch] or "ffffff")
							dot.Position, dot.Size, dot.Parent = UDim2.fromOffset((c - 1) * u, (r - 1) * u), UDim2.fromOffset(u, u), frame
						end
					end
				end
				for r, words in line.rows do
					local x, y = LiveChat.MARK + LiveChat.SPACE, (r - 1) * LiveChat.PITCH + 1
					Type.draw(frame, words, INK, u, "small").Position = UDim2.fromOffset((x + 1) * u, (y + 1) * u)
					local face = Type.draw(frame, words, hex("ffffff"), u, "small")
					face.Position, face.ZIndex = UDim2.fromOffset(x * u, y * u), 2
				end
				made = { frame = frame, u = u }
				lines[line.id] = made
				frame.Parent = own
			end
			made.frame.Position = UDim2.fromOffset(left, foot - (stack.h - line.y) * u)
			keep[line.id] = true
		end
		for id, made in lines do
			if not keep[id] then
				made.frame:Destroy()
				lines[id] = nil
			end
		end
	end
	local lampAt, starAt, saidAt
	local function draw(tick, busy)
		-- The dots of "empty..." come one at a time. Over a player the row asks the watcher in.
		local row, count = if busy then 2 else 1, 1 + bit32.rshift(tick, 2) % 3
		if saidAt ~= row * 4 + count then
			saidAt = row * 4 + count
			for _, part in said do
				for _, frame in part[1] do frame.Visible = part[2] == row and part[3] <= count end
			end
		end
		local step = bit32.rshift(tick, 1)
		if lampAt ~= step then
			lampAt = step
			for i, face in lamps do Type.tint(face, LAMPS[(i - 1 - step) % 6 + 1]) end
		end
		-- The star (live-overlay.mjs:71): a diamond of rows, white through its middle.
		local r = math.clamp(3 + math.round(1.5 * (1 + math.sin(tick / 2.5))), 3, 6)
		if starAt ~= r then
			starAt = r
			for size, one in star do one.Visible = size == r end
		end
	end
	-- (The sign is made again only when where it stands has changed and the window has held still for a tick:
	-- a window being dragged is not a sign made eight times a second. A tick that throws is a tick missed.)
	task.spawn(function()
		local call, tick, seen, placed = Shot.call(os.clock() * 1000), 0, nil, nil
		while true do
			task.wait(Shot.CALL.tick / 1000)
			pcall(function()
				local camera = workspace.CurrentCamera
				local size = camera and camera.ViewportSize
				if not size or size.X < 2 or size.Y < 2 then return end
				local still = seen == size
				seen = size
				local where = table.concat({ Shot.place(plan.W, size.X, size.Y) }, " ")
				if not sign or (still and where ~= placed) then
					build(size)
					placed, lampAt, starAt, saidAt = where, nil, nil, nil
				end
				local up, busy = call(os.clock() * 1000, touring)
				if up then
					tick = (tick + 1) % 4800 -- (a whole number of every cycle the sign has: 12 ticks of dots and lamps)
					draw(tick, busy)
					live()
				end
				sign.Visible = up
				chat(size, up)
			end)
		end
	end)
end

return Drone
