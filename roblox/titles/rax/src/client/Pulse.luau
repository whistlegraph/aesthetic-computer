-- 💓 This screen's frame rate, counted here and told to the room (server/Pulse.luau has the whole of it).
--
-- A frame costs one count: its time goes in a row of half-millisecond bins, and a clock is read to tell
-- when a second has passed. Nothing is made and nothing else is looked at in a frame. Once a second the
-- second's rate is worked out, and if it is the worst yet the room is noted as it stands: the tide, the
-- zombies and heads, the scheme, and the view. About every thirty seconds (first after fifteen) the bins
-- become a summary, sent to the room, and the count starts again:
--   device, secs, frames     what is played on (shared/Wire.luau device), and the frames of that long
--   f33, f50                 the frames that took over 33 ms and over 50 ms
--   low                      the 1% low: the rate of the slowest hundredth of the frames
--   worst                    the rate of the worst second, and tide, zombies, heads, scheme, view at it
--   w, h, q                  the screen in pixels, and the graphics level (0: left to Roblox)
-- A stretch in which the window was not in front is thrown away: Roblox slows a window nobody looks at.
-- (Hud.luau's own fps is a mean of its last 14 frames for its meter, so it is not what is sent.)
local Pulse = {}

Pulse.FIRST, Pulse.EVERY, Pulse.SETTLE = 15, 30, 5 -- seconds: the first summary, the rest, and a wait before any
Pulse.BIN, Pulse.BINS = 0.0005, 201 -- a bin is half a millisecond wide; the last holds every frame over 100 ms

-- The bin of a frame that took `dt` seconds.
function Pulse.bin(dt) return math.clamp(math.ceil(dt / Pulse.BIN), 1, Pulse.BINS) end

-- The bins → frames, frames over 33 ms, frames over 50 ms, and the 1% low in frames a second.
-- `over`: the seconds spent in the last bin's frames, which have no width of their own.
function Pulse.sum(bins, over)
	local frames, f33, f50 = 0, 0, 0
	for i = 1, Pulse.BINS do
		local n = bins[i]
		frames += n
		if i > 66 then f33 += n end
		if i > 100 then f50 += n end
	end
	if frames == 0 then return 0, 0, 0, 0 end
	-- The slowest hundredth, from the slow end: a bin's frames are counted at its middle.
	local want, took, spent = math.max(1, math.ceil(frames / 100)), 0, 0
	for i = Pulse.BINS, 1, -1 do
		local n = math.min(bins[i], want - took)
		if n > 0 then
			spent += if i == Pulse.BINS then (over or 0) * n / bins[i] else (i - 0.5) * Pulse.BIN * n
			took += n
			if took >= want then break end
		end
	end
	return frames, f33, f50, if spent > 0 then took / spent else 0
end

-- The tide's word at `age` seconds into wave `cycle` (shared/Tide.luau; server/Oil.luau: every fourth
-- wave's lip is burning oil, in from 4.7 s).
function Pulse.tide(cycle, age, Tide)
	local word = if age < 4.7 or age >= Tide.END then "dry" elseif age < Tide.FULL then "in" elseif age < Tide.DRAIN then "full" else "out"
	return if word ~= "dry" and cycle % 4 == 2 then "oil-" .. word else word
end

function Pulse.start(shared)
	local Run, Input, Gui = game:GetService("RunService"), game:GetService("UserInputService"), game:GetService("GuiService")
	local player = game:GetService("Players").LocalPlayer
	local Wire, Tide, Feel = require(shared:WaitForChild("Wire")), require(shared:WaitForChild("Tide")), require(shared:WaitForChild("Feel"))
	local event = shared:WaitForChild("Pulse", 60)
	if not event then return end
	task.wait(Pulse.SETTLE)

	local bins, over = table.create(Pulse.BINS, 0), 0
	local span, began, secondAt, inSecond = Pulse.FIRST, os.clock(), os.clock(), 0
	local away, front = false, true
	local at = { worst = math.huge, tide = "dry", zombies = 0, heads = 0, scheme = "practice", view = "third" }
	Input.WindowFocusReleased:Connect(function() away, front = true, false end)
	Input.WindowFocused:Connect(function() front = true end)

	local function count(name)
		local folder = workspace:FindFirstChild(name)
		return if folder then math.min(#folder:GetChildren(), 999) else 0
	end
	-- The room as this screen has it now.
	local function note()
		local cycle, age = Tide.now()
		at.tide = Pulse.tide(cycle, age, Tide)
		at.zombies, at.heads = count("Horde"), count("Heads")
		local bowl = workspace:FindFirstChild("Bowl")
		local scheme = bowl and bowl:GetAttribute("Scheme")
		at.scheme = if type(scheme) == "string" then scheme:sub(1, 32) else "practice"
		local camera, head = workspace.CurrentCamera, player.Character and player.Character:FindFirstChild("Head")
		at.view = if camera and head and (camera.CFrame.Position - head.Position).Magnitude < (Feel.BOOM_NEAR or 3) then "first" else "third"
	end

	local function again(now)
		for i = 1, Pulse.BINS do bins[i] = 0 end
		over, began, away, span = 0, now, not front, Pulse.EVERY
		at.worst = math.huge
	end
	local function send(now)
		local secs = now - began
		local frames, f33, f50, low = Pulse.sum(bins, over)
		-- (A stretch with the window behind, or one that stopped and started, says nothing of the room.)
		if away or secs > span + 15 or frames == 0 or at.worst == math.huge then return again(now) end
		local size = workspace.CurrentCamera.ViewportSize
		local q = 0
		pcall(function() q = UserSettings():GetService("UserGameSettings").SavedQualityLevel.Value end)
		event:FireServer({
			device = Wire.device(Gui:IsTenFootInterface(), Input:GetStringForKeyCode(Enum.KeyCode.ButtonA) == "ButtonCross", Input.PreferredInput.Name),
			secs = secs, frames = frames, f33 = f33, f50 = f50, low = low, worst = at.worst,
			w = math.round(size.X), h = math.round(size.Y), q = q,
			tide = at.tide, zombies = at.zombies, heads = at.heads, scheme = at.scheme, view = at.view,
		})
		again(now)
	end
	-- A second has passed: its rate, the room if it is the worst yet, and a summary when one is due.
	local function second(now)
		local fps = inSecond / (now - secondAt)
		secondAt, inSecond = now, 0
		if fps < at.worst then
			at.worst = fps
			pcall(note)
		end
		if now - began >= span and not pcall(send, now) then again(now) end
	end

	Run.RenderStepped:Connect(function(dt)
		local i = math.ceil(dt / 0.0005)
		if i >= 201 then
			i = 201
			over += dt
		elseif i < 1 then
			i = 1
		end
		bins[i] += 1
		inSecond += 1
		local now = os.clock()
		if now - secondAt >= 1 then second(now) end
	end)
end

return Pulse
