-- 🔴 On air, said to the room: a red LIVE flag and how many are watching, at the top of every player's
-- screen while the desk says the stream is live (shared/Live.luau, the attribute "Live"). It is the flag of
-- rax's live row (toolchain/tv/rax-live/live-overlay.mjs:151) and the sum of its counts, and no more: no
-- service is named and no handle is written, for the room points nobody anywhere else (the owner's word,
-- 2027-01-01: "yes to 2", the plain form). The camera's own screen has rax's whole row (client/Drone.luau).
local Players, Gui = game:GetService("Players"), game:GetService("GuiService")
local hex = Color3.fromHex

return function(shared)
	local player = Players.LocalPlayer
	if player:GetAttribute("Camera") then return end
	local Live, Type = require(shared:WaitForChild("Live")), require(shared:WaitForChild("Type"))
	local gui = Instance.new("ScreenGui")
	gui.Name, gui.ResetOnSpawn, gui.IgnoreGuiInset, gui.DisplayOrder = "OnAir", false, true, 5
	gui.Parent = player:WaitForChild("PlayerGui")
	local unit, said, row = 2, nil, nil
	local function draw()
		local counts = Live.read(shared:GetAttribute("Live"), workspace:GetServerTimeNow())
		local words = nil
		if counts then
			local sum, known = 0, false
			for _, n in counts do
				if type(n) == "number" then sum, known = sum + n, true end
			end
			words = if known then Live.count(sum) else ""
		end
		local view = workspace.CurrentCamera and workspace.CurrentCamera.ViewportSize or Vector2.new(1280, 720)
		local key = if words then words .. view.X else nil
		if key == said then return end
		said = key
		if row then row:Destroy() end
		row = nil
		if not words then return end
		local flagW = Type.wide("LIVE", "small") + 6
		local wide = flagW + (if words ~= "" then 4 + Type.wide(words, "small") else 0)
		row = Instance.new("Frame")
		row.Name, row.BackgroundTransparency, row.BorderSizePixel = "Row", 1, 0
		row.Size = UDim2.fromOffset(wide * unit, 12 * unit)
		row.Position = UDim2.fromOffset(math.floor((view.X - wide * unit) / 2), Gui.TopbarInset.Min.Y + Gui.TopbarInset.Height + 4 * unit)
		local flag = Instance.new("Frame")
		flag.BorderSizePixel, flag.BackgroundColor3 = 0, hex(Live.FLAG)
		flag.Size, flag.Parent = UDim2.fromOffset(flagW * unit, 12 * unit), row
		Type.draw(row, "LIVE", hex("ffffff"), unit, "small").Position = UDim2.fromOffset(3 * unit, 3 * unit)
		if words ~= "" then
			Type.draw(row, words, hex("210c22"), unit, "small").Position = UDim2.fromOffset((flagW + 5) * unit, 4 * unit)
			Type.draw(row, words, hex("ffffff"), unit, "small").Position = UDim2.fromOffset((flagW + 4) * unit, 3 * unit)
		end
		row.Parent = gui
	end
	shared:GetAttributeChangedSignal("Live"):Connect(draw)
	task.spawn(function()
		while true do
			pcall(draw) -- (the stamp is read again each time: a count is never shown stale)
			task.wait(5)
		end
	end)
end
