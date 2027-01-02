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
-- Between shots it cuts: rax's hop from one eye to the next is the guest's, and the operator has none
-- (rax/client.mjs:10659).
--
-- The screen is bare, as the operator's is (full-client.mjs:305 `bare: true`): no HUD of this room's, and
-- none of Roblox's. All that is drawn over the picture is the stream's sign (Shot.sign, Shot.call), and it
-- says no player's name or number: rax's sign has none. Under it, while the desk says the stream is live,
-- is rax's row of where and to how many (shared/Live.luau): it is up when the sign is, as on rax's stream.
--
-- The picture is made for an upright 9 by 16 cut from the middle of the window. The lens is fitted to that
-- column and the sign stands inside it, so the window itself may be any shape (Shot.fov, Shot.place).
--
-- Of rax's camera, not here: the host and everything that turns on one (the spoken close-up, the cut to the
-- host's own eye, the wrist and zoom shots: live-shot.mjs:24, rax/flyover.mjs:44-160), for this room has no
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
	task.spawn(function()
		local Starter = game:GetService("StarterGui")
		for _ = 1, 60 do
			local all = pcall(function() Starter:SetCoreGuiEnabled(Enum.CoreGuiType.All, false) end)
			local bar = pcall(function() Starter:SetCore("TopbarEnabled", false) end)
			if all and bar then break end
			task.wait(0.5)
		end
	end)
	Input.MouseIconEnabled = false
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
		for _, other in Players:GetPlayers() do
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
			bodies[other.UserId] = b
			-- (live-director.mjs:20 eligible, rax/client.mjs:2798 liveSubject: in a seat and alive.)
			table.insert(members, { seat = other.UserId, eligible = alive and not other:GetAttribute("Midlife"), vx = b.vx, vy = b.vy, vz = b.vz })
		end
		return bodies, members
	end

	-- 🎬 The eye, after every other of this room's (Gun's, the Gib Shop's, a screen's: all of them stand down
	-- with no body to work for, and this is drawn last whatever they do).
	local pick, station = Shot.director()
	local live, tour, follow = Shot.live(), Shot.tour(), Shot.follow()
	local touring = false
	Run:BindToRenderStep("RaxDrone", Enum.RenderPriority.Last.Value + 3, function()
		local camera, now = workspace.CurrentCamera, os.clock()
		local _, age = Tide.now()
		level = Tide.level(age)
		local bodies, members = gather(now)
		local ghostOf = pick(members, now * 1000)
		station.subject = ghostOf
		local kept, shot, lens = follow(now * 1000, ghostOf, bodies, WALK), nil, nil
		if kept and kept.locked then
			ghostOf, shot, lens = kept.seat, kept.shot, 42
			station.subject = ghostOf
		elseif kept and ghostOf ~= -1 then
			local actor = bodies[ghostOf]
			if actor and (actor.swimming or math.sqrt(actor.x * actor.x + actor.z * actor.z) > WALK.outer) then shot, lens = kept.shot, 55 end
		end
		touring = false
		if not shot then
			local subject = if ghostOf ~= -1 then bodies[ghostOf] else nil
			if subject then
				-- (The room's clock is the shot's, so two cameras ride the same ring: rax's worldClock.)
				shot = live(subject, workspace:GetServerTimeNow() - Tide.EPOCH, HALF, floorR, nil, bodies, false, now, station)
			else
				shot, touring = tour(now, HALF, floorXZ, nil, water), true
			end
		end
		local eye, at = Vector3.new(shot.x, shot.y, -shot.z) / M, Vector3.new(shot.lx, shot.ly, -shot.lz) / M
		if (at - eye).Magnitude < 0.01 or eye ~= eye or at ~= at then return end
		local size = camera.ViewportSize
		camera.CameraType, camera.CFrame, camera.Focus = Enum.CameraType.Scriptable, CFrame.lookAt(eye, at), CFrame.new(at)
		camera.FieldOfView = Shot.fov(lens or shot.focalLength, size.X, size.Y)
	end)

	-- 🪧 The sign (Shot.sign). Built again when the window changes, and stepped eight times a second.
	local function wide(text) return Type.wide(text, "small") - 1 end
	local plan = Shot.sign(wide)
	local sign, said, lamps, star, u, built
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
		star = Instance.new("Frame")
		star.Name, star.BackgroundTransparency, star.BorderSizePixel, star.ZIndex = "Star", 1, 0, 2
		star.Position, star.Parent = UDim2.fromOffset((plan.mark.x + plan.name + 10 + plan.bang + 6) * u, (plan.mark.y + 8) * u), sign
		built, row, rowSaid = size, nil, nil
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
		local r = 3 + math.round(1.5 * (1 + math.sin(tick / 2.5)))
		if starAt ~= r then
			starAt = r
			star:ClearAllChildren()
			for i = -r, r do
				local d = math.round(r * 0.56 * (1 - math.sqrt(math.abs(i / r))) ^ 2)
				local bar = Instance.new("Frame")
				bar.BorderSizePixel, bar.BackgroundColor3 = 0, if math.abs(i) < r * 0.32 then hex("ffffff") else hex("ffda59")
				bar.Position, bar.Size, bar.Parent = UDim2.fromOffset(-d * u, i * u), UDim2.fromOffset((2 * d + 1) * u, u), star
			end
		end
	end
	task.spawn(function()
		local call, tick = Shot.call(os.clock() * 1000), 0
		while true do
			task.wait(Shot.CALL.tick / 1000)
			local size = workspace.CurrentCamera.ViewportSize
			if size.X < 2 or size.Y < 2 then continue end
			if built ~= size then
				build(size)
				lampAt, starAt, saidAt = nil, nil, nil
			end
			local up, busy = call(os.clock() * 1000, touring)
			if up then
				tick += 1
				draw(tick, busy)
				live()
			end
			sign.Visible = up
		end
	end)
end

return Drone
