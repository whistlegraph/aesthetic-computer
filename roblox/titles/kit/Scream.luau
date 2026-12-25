-- AC's scream, for going over the edge: a steady red field and one word as large
-- as it fits, shaking. The colour never flashes.
local GuiService = game:GetService("GuiService")
local RunService = game:GetService("RunService")
local Scream = { hold = 1.35 }
local words = { "AHH!", "AHHH!", "AHHHH!", "AHHHHH!" }

function Scream.new(gui, Letters)
	local field = Instance.new("Frame")
	field.Size, field.BackgroundColor3, field.BorderSizePixel = UDim2.fromScale(1, 1), Color3.fromRGB(200, 0, 0), 0
	field.Visible, field.ZIndex, field.Name = false, 50, "Scream"
	local over = Instance.new("ScreenGui")
	over.Name, over.ResetOnSpawn, over.IgnoreGuiInset, over.DisplayOrder, over.ZIndexBehavior, over.Parent = "Scream", false, true, 20, Enum.ZIndexBehavior.Sibling, gui.Parent
	field.Parent = over
	local function line(size, y, color, edge)
		local l = Instance.new("TextLabel")
		l.Size, l.Position, l.AnchorPoint, l.BackgroundTransparency = size, UDim2.fromScale(0.5, y), Vector2.new(0.5, 0.5), 1
		l.TextColor3, l.Font, l.TextScaled, l.Text, l.Parent = color, Enum.Font.Code, true, "", field
		return Letters.label(l, edge)
	end
	local black = Color3.new()
	local word = line(UDim2.fromScale(0.94, 0.7), 0.46, Color3.fromRGB(255, 255, 0), black)
	local small = line(UDim2.fromScale(0.8, 0.05), 0.92, Color3.fromRGB(255, 190, 190), Color3.fromRGB(120, 0, 0))
	-- `note` is worth reading, so it is written larger: what the answer was.
	return function(note)
		local at, last, shaken = os.clock(), nil, 0
		small.Size, small.Text, field.Visible = UDim2.fromScale(0.8, if note then 0.1 else 0.05), note or "over the edge!", true
		local loop
		loop = RunService.RenderStepped:Connect(function()
			local t = os.clock() - at
			if t > Scream.hold then
				loop:Disconnect()
				field.Visible = false
				return
			end
			local n = math.min(#words, 1 + t // 0.3)
			if n ~= last then last, word.Text = n, words[n] end
			if os.clock() - shaken > 1 / 30 and not GuiService.ReducedMotionEnabled then
				shaken = os.clock()
				word.Position = UDim2.fromScale(0.5 + (math.random() - 0.5) * 0.025, 0.46 + (math.random() - 0.5) * 0.035)
			end
		end)
	end
end
return Scream
