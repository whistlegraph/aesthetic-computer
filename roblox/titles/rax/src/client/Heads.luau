-- Flying Heads on this screen (rax/heads-show.mjs headsPanel, heads-round.mjs headsCues): the panel
-- at the top, the reels while they spin, the six calls and the chimes. The round itself is the
-- server's (server/Scheme.luau); this reads it from workspace.Bowl.
--
-- A reel shows a kind as a square of its court colour with its first letter, not rax's portrait.
local Players, Run, SoundService = game:GetService("Players"), game:GetService("RunService"), game:GetService("SoundService")
local hex = Color3.fromHex
local FACES = { "head", "gnat", "kite", "head", "bell", "anvil" }
local TINT = { head = hex("ff3669"), kite = hex("c247ff"), gnat = hex("17d6ff"), anvil = hex("7561ff"), bell = hex("ff8f1f") }
local STOPS, LEAD, LOUD = { 0.85, 1.45, 2.05 }, 3, 8

return function(shared)
	local me = Players.LocalPlayer
	local Type, Feel = require(shared:WaitForChild("Type")), require(shared:WaitForChild("Feel"))
	local heard = require(shared:WaitForChild("Baked")).sounds or {}
	local bowl = workspace:WaitForChild("Bowl")
	local function sound(name, loud, at)
		if not heard[name] then return end
		local s = Instance.new("Sound")
		s.SoundId, s.Volume = heard[name], math.min(10, loud * LOUD)
		if at then
			local spot = Instance.new("Attachment")
			spot.WorldPosition, spot.Parent = at, workspace.Terrain
			s.RollOffMode, s.RollOffMaxDistance, s.RollOffMinDistance, s.Parent = Enum.RollOffMode.InverseTapered, 200, 20, spot
			game:GetService("Debris"):AddItem(spot, 2)
		else
			s.Parent = SoundService
			game:GetService("Debris"):AddItem(s, 2)
		end
		s:Play()
	end
	shared:WaitForChild("Heads").OnClientEvent:Connect(function(what, at, who)
		if what == "pop" then
			sound("headpop", 0.08, at)
			require(script.Parent:WaitForChild("Gore")).pop(at)
		elseif what == "bump" then sound("headbump", 0.12, at)
		elseif what == "warn" then
			if who == me then sound("bitewarn", 0.085) end
			-- The amber "!" over a head about to bite.
			local mark = Instance.new("Part")
			mark.Size, mark.Color, mark.Material = Vector3.new(0.4, 1.03, 0.4), hex("ffbc28"), Enum.Material.Neon
			mark.Anchored, mark.CanCollide, mark.CanQuery, mark.Position, mark.Parent = true, false, false, at + Vector3.new(0, 3.6, 0), workspace
			local dot = mark:Clone()
			dot.Size, dot.Position, dot.Parent = Vector3.new(0.4, 0.33, 0.4), at + Vector3.new(0, 2.7, 0), mark
			game:GetService("Debris"):AddItem(mark, 0.4)
		end
	end)

	local gui = Instance.new("ScreenGui")
	gui.Name, gui.ResetOnSpawn, gui.IgnoreGuiInset, gui.DisplayOrder = "RaxScheme", false, true, 6
	gui.Parent = me:WaitForChild("PlayerGui")
	local unit = 3
	local panel = Instance.new("Frame")
	panel.BackgroundColor3, panel.BorderSizePixel, panel.AnchorPoint, panel.Position, panel.Visible = hex("211931"), 0, Vector2.new(0.5, 0), UDim2.new(0.5, 0, 0, 40), false
	panel.Parent = gui
	local shown = nil
	local function show(text, color, reels)
		local key = text .. (if reels then table.concat(reels, ",") else "")
		if key == shown then return end
		shown = key
		panel:ClearAllChildren()
		local letters, wide = Type.draw(panel, text, color, unit, nil, true)
		local across = math.max(wide, if reels then 52 else 0) + 12
		local tall = if reels then 38 else 18
		panel.Size = UDim2.fromOffset(across * unit, tall * unit)
		letters.Position = UDim2.fromOffset((across - wide) / 2 * unit, 4 * unit)
		for i, reel in reels or {} do
			local kind, landed = reel:match("^(%l+)(!?)$")
			local rim = Instance.new("Frame")
			rim.BorderSizePixel, rim.BackgroundColor3 = 0, if landed == "!" then hex("ffd95d") else hex("8f79ca")
			rim.Size, rim.Position = UDim2.fromOffset(14 * unit, 14 * unit), UDim2.fromOffset(((across - 52) / 2 + (i - 1) * 19) * unit, 17 * unit)
			rim.Parent = panel
			local face = Instance.new("Frame")
			face.BorderSizePixel, face.BackgroundColor3 = 0, TINT[kind]:Lerp(hex("393056"), 0.25)
			face.Size, face.Position, face.Parent = UDim2.fromOffset(12 * unit, 12 * unit), UDim2.fromOffset(unit, unit), rim
			local letter, w = Type.draw(face, kind:sub(1, 1), hex("211931"), unit)
			letter.Position = UDim2.fromOffset((12 - w) / 2 * unit, unit)
			local tick = Instance.new("Frame")
			tick.BorderSizePixel, tick.BackgroundColor3 = 0, if landed == "!" then hex("a0ffea") else hex("574373")
			tick.Size, tick.Position, tick.Parent = UDim2.fromOffset(6 * unit, unit), UDim2.fromOffset(4 * unit, 16 * unit), rim
		end
	end

	local last, round, lastLeft, lastResult = -1, nil, nil, nil
	Run.Heartbeat:Connect(function()
		local result = bowl:GetAttribute("Result")
		if result ~= lastResult then
			lastResult = result
			if result then
				sound(if result == "won" then "call4" else "call5", 0.38)
				if result == "won" then sound("headsWin", 0.04) end
			end
		end
		if bowl:GetAttribute("Scheme") ~= "flying-heads" then
			round = nil
			panel.Visible = result ~= nil
			if result == "won" then show("All clear!", hex("8fffd1")) elseif result then show("Try again!", hex("ff9cb8")) end
			return
		end
		local start = bowl:GetAttribute("SchemeAt") or 0
		local t = workspace:GetServerTimeNow() - start
		-- (No call that was missed is said late: a screen that joins a round in progress starts from where it is.)
		if round ~= start then round, last, lastLeft = start, if t > 0.34 then t else -1, nil end
		local function crossed(at) return last < at and t >= at and t - at < 0.34 end
		local body = me.Character
		local armed = body ~= nil and body:FindFirstChild(Feel.GUN) ~= nil
		local left = bowl:GetAttribute("Left") or 0
		if crossed(0) then sound("call0", 0.38)
		elseif crossed(1.14) and not armed then sound("call1", 0.38)
		elseif crossed(LEAD) then sound("call2", 0.38)
		elseif lastLeft == 3 and left > 0 and left < 3 and t > LEAD + 1 then sound("call3", 0.38) end
		for i, stop in STOPS do
			if crossed(stop) then sound("reelStop" .. i - 1, 0.054) end
		end
		if t < STOPS[3] and math.floor(t * 10) > math.floor(last * 10) then sound("reelTick", 0.012) end
		last, lastLeft = t, left

		panel.Visible = true
		if t < LEAD then
			local lineup, reels = string.split(bowl:GetAttribute("Reels") or "head,head,head", ","), {}
			for i, kind in lineup do
				reels[i] = if t >= STOPS[i] then kind .. "!" else FACES[(math.floor(t * 12) + i * 2) % #FACES + 1]
			end
			show("Heads up!", hex("ffe480"), reels)
		elseif not armed then show("Get a gun", hex("ffe480"))
		else show(left .. " left", hex("ff9cb8")) end
	end)
end
