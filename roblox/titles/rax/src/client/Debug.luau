-- rax's debug layer (rax/INPUT.md: hold L3 + R3 for 600 ms, or press backquote, to toggle it).
-- It shows the readings as rows under the place, each a label, a bar and its number, in the
-- colour of how near its limit it runs, and it draws a box round every body that can be hit.
local Players, Input, Run, Stats = game:GetService("Players"), game:GetService("UserInputService"), game:GetService("RunService"), game:GetService("Stats")
local hex = Color3.fromHex
local GOOD, WARN, BAD = hex("77dda2"), hex("ffcf69"), hex("ff8580")
local dim, ink, plate = hex("8b90a0"), hex("181818"), hex("1c222b")
local HOLD = 0.6 -- seconds both sticks are held in
local METRES = 0.3

local function grade(v) return if v < 0.6 then GOOD elseif v < 0.85 then WARN else BAD end

return function(shared)
	local player, Type = Players.LocalPlayer, require(shared:WaitForChild("Type"))
	local gui = Instance.new("ScreenGui")
	gui.Name, gui.ResetOnSpawn, gui.IgnoreGuiInset, gui.DisplayOrder, gui.Enabled = "RaxDebug", false, true, 6, false
	gui.Parent = player:WaitForChild("PlayerGui")
	local boxes = Instance.new("Folder")
	boxes.Name, boxes.Parent = "RaxBoxes", gui

	local on, heldAt, fired = false, nil, false
	local function toggle()
		on = not on
		gui.Enabled = on
		player:SetAttribute("Debug", on)
		if not on then boxes:ClearAllChildren() end
	end
	Input.InputBegan:Connect(function(input)
		if input.KeyCode == Enum.KeyCode.Backquote then toggle() end
	end)

	-- A box round each zombie and each other player, in the colour of what it is.
	local boxed = {}
	local function box(model, color)
		if boxed[model] then return end
		local b = Instance.new("SelectionBox")
		b.Adornee, b.LineThickness, b.Color3, b.SurfaceTransparency, b.Parent = model, 0.04, color, 1, boxes
		boxed[model] = b
		model.Destroying:Connect(function()
			boxed[model] = nil
			b:Destroy()
		end)
	end

	local frames, under, drawn, boxedAt = {}, 0, 0, 0
	Run.RenderStepped:Connect(function(dt)
		-- Both sticks in, held: once a hold. Let both go to arm it again.
		local pads, both = Input:GetConnectedGamepads(), false
		if #pads > 0 then both = Input:IsGamepadButtonDown(pads[1], Enum.KeyCode.ButtonL3) and Input:IsGamepadButtonDown(pads[1], Enum.KeyCode.ButtonR3) end
		local now = os.clock()
		if both then
			heldAt = heldAt or now
			if not fired and now - heldAt >= HOLD then
				fired = true
				toggle()
			end
		else
			heldAt, fired = nil, false
		end
		if not on then return end
		table.insert(frames, dt)
		if #frames > 60 then table.remove(frames, 1) end
		if dt > 1 / 58 then under += dt end
		if now - boxedAt > 0.5 then
			boxedAt = now
			if not next(boxed) then boxes:ClearAllChildren() end
			local horde = workspace:FindFirstChild("Horde")
			for _, zombie in if horde then horde:GetChildren() else {} do box(zombie, BAD) end
			for _, other in Players:GetPlayers() do
				if other.Character then box(other.Character, if other == player then dim else GOOD) end
			end
		end
		if now - drawn < 0.25 then return end
		drawn = now

		local view = workspace.CurrentCamera.ViewportSize
		local unit = math.max(2, math.floor(view.Y / 360))
		local safeX, safeY = math.max(8 * unit, math.floor(view.X * 0.04)), math.max(6 * unit, math.floor(view.Y * 0.04))
		local sum, worst = 0, 0
		for _, f in frames do sum += f; worst = math.max(worst, f) end
		local mean = sum / math.max(1, #frames)
		local body = player.Character
		local root, human = body and body:FindFirstChild("HumanoidRootPart"), body and body:FindFirstChildOfClass("Humanoid")
		local v = if root then root.AssemblyLinearVelocity * METRES else Vector3.zero
		local speed, ping = Vector3.new(v.X, 0, v.Z).Magnitude, player:GetNetworkPing() * 1000
		local grounded = human ~= nil and human.FloorMaterial ~= Enum.Material.Air
		local memory, parts = Stats:GetTotalMemoryUsageMb(), Stats.InstanceCount
		-- { group, label, share of its limit (or nil for no bar), text, colour }
		local rows = {
			{ "frame", "fps", math.min(1, (1 / mean) / 60), tostring(math.round(1 / mean)), grade(1.45 - math.min(1, (1 / mean) / 60)) },
			{ "frame", "slow", math.min(1, worst * 1000 / 50), math.round(worst * 1000) .. "ms", grade(worst * 1000 / 50) },
			{ "frame", "u60", math.min(1, under / 60), math.floor(under) .. "s", if under >= 1 then grade(0.6 + under / 150) else GOOD },
			{ "frame", "mem", math.min(1, memory / 2048), math.round(memory) .. "mb", grade(memory / 2048) },
			{ "frame", "inst", math.min(1, parts / 50000), tostring(parts), grade(parts / 50000) },
			{ "link", "echo", math.min(1, ping / 250), math.round(ping) .. "ms", grade(ping / 250) },
			{ "link", "in", math.min(1, Stats.DataReceiveKbps / 200), math.round(Stats.DataReceiveKbps) .. "kb", grade(Stats.DataReceiveKbps / 200) },
			{ "link", "out", math.min(1, Stats.DataSendKbps / 100), math.round(Stats.DataSendKbps) .. "kb", grade(Stats.DataSendKbps / 100) },
			{ "body", if grounded then "ground" else "air", math.min(1, speed / 12), string.format("%.1f", speed), hex("8fb8ff") },
			{ "body", "rise", math.min(1, math.abs(v.Y) / 12), string.format("%+.1f", v.Y), hex("8fb8ff") },
			{ "room", "ver", nil, "v" .. game.PlaceVersion, dim },
			{ "room", "here", nil, tostring(#Players:GetPlayers()), dim },
		}
		for _, child in gui:GetChildren() do
			if child ~= boxes then child:Destroy() end
		end
		local panel = Instance.new("Frame")
		panel.BackgroundTransparency, panel.BorderSizePixel, panel.Position, panel.Parent = 1, 0, UDim2.fromOffset(safeX, safeY + 26 * unit), gui
		local y, last = 0, nil
		local function dot(x, top, wide, tall, color)
			local d = Instance.new("Frame")
			d.BorderSizePixel, d.BackgroundColor3 = 0, color
			d.Position, d.Size, d.Parent = UDim2.fromOffset(x * unit, top * unit), UDim2.fromOffset(wide * unit, tall * unit), panel
		end
		for _, row in rows do
			local group, label, share, text, color = row[1], row[2], row[3], row[4], row[5]
			if group ~= last then
				if last then y += 3 end
				last = group
				Type.draw(panel, group, hex("cfe4ff"), unit, "small", true).Position = UDim2.fromOffset(0, y * unit)
				y += 9
			end
			Type.draw(panel, label, dim, unit, "small", true).Position = UDim2.fromOffset(0, y * unit)
			if share then
				dot(29, y + 3, 24, 3, ink)
				dot(28, y + 2, 24, 3, plate)
				dot(28, y + 2, math.round(share * 24), 3, color)
			end
			Type.draw(panel, text, color, unit, "small", true).Position = UDim2.fromOffset(56 * unit, y * unit)
			y += 9
		end
	end)
end
