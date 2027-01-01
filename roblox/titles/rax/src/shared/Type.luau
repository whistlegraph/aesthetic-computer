-- rax's three faces, drawn as pixels, all baked from rax's own files (export.mjs):
--   text   font_1, AC's own 6 by 10 face: names, the place, the keys
--   small  MatrixChunky8, 8 tall and as wide as each letter: every reading
--   bold   YWFT Processing Bold, 32 tall: a handle
local Baked = require(script.Parent.Baked)
local Type = {}
Type.HIGH = { text = 10, small = 8, bold = 32 } -- type pixels in a row of each face
Type.INK = Color3.fromRGB(24, 24, 24) -- the shadow under rax's type, one pixel right and down

-- → how far to step, where the pixels start, and the runs of pixels
local function glyph(face, char)
	if face == "bold" then
		local g = Baked.bold[char]
		if g then return g[1], g[2], g[3] end
		return 10, 0, nil
	elseif face == "small" then
		local g = Baked.small[char] or Baked.small["?"]
		return g[1], 0, g[2]
	end
	return 6, 0, Baked.font[char]
end

-- How wide `text` is, in type pixels.
function Type.wide(text, face)
	local wide = 0
	for _, code in utf8.codes(text) do wide += (glyph(face, utf8.char(code))) end
	return wide
end

-- → a frame of the text's pixels, `unit` screen pixels to a type pixel, and its width in type pixels.
-- With `shadow`, rax's ink lies under each pixel.
function Type.draw(parent, text, color, unit, face, shadow)
	local frame, x = Instance.new("Frame"), 0
	frame.BackgroundTransparency, frame.BorderSizePixel = 1, 0
	local function dots(ink, shift, name)
		local at = 0
		for _, code in utf8.codes(text) do
			local step, left, runs = glyph(face, utf8.char(code))
			for _, run in runs or {} do
				local dot = Instance.new("Frame")
				dot.Name, dot.BorderSizePixel, dot.BackgroundColor3 = name, 0, ink
				dot.Position = UDim2.fromOffset((at + left + run[1] + shift) * unit, (run[2] + shift) * unit)
				dot.Size, dot.Parent = UDim2.fromOffset(run[3] * unit, unit), frame
			end
			at += step
		end
		x = at
	end
	if shadow then dots(Type.INK, 1, "Shadow") end
	dots(color, 0, "Ink")
	frame.Size = UDim2.fromOffset(x * unit, Type.HIGH[face or "text"] * unit)
	frame.Parent = parent
	return frame, x
end

-- A KidLisp $code, in KidLisp's own colours (system lib/kidlisp.mjs, a loaded $code): the name lime,
-- and the $ turning yellow, hot pink and lime green, a step every 150 ms. The $ is tagged "RaxDollar"
-- and each screen turns it (Type.dollars).
-- → a frame holding both, and its width in type pixels
Type.DOLLAR = { Color3.fromHex("ffff00"), Color3.fromHex("ff69b4"), Color3.fromHex("32cd32") }
function Type.code(parent, text, unit, face, shadow)
	local holder = Instance.new("Frame")
	holder.BackgroundTransparency, holder.BorderSizePixel = 1, 0
	local dollar, first = Type.draw(holder, "$", Type.DOLLAR[3], unit, face, shadow)
	dollar.Name = "Dollar"
	dollar:AddTag("RaxDollar")
	local name, rest = Type.draw(holder, text:sub(2), Color3.fromHex("00ff00"), unit, face, shadow)
	name.Position = UDim2.fromOffset(first * unit, 0)
	holder.Size = UDim2.fromOffset((first + rest) * unit, Type.HIGH[face or "text"] * unit)
	holder.Parent = parent
	return holder, first + rest
end
-- (On a screen: every $ in the room, turned together.)
function Type.dollars()
	local Tags = game:GetService("CollectionService")
	task.spawn(function()
		local was
		while true do
			local frame = math.floor(os.clock() / 0.15) % 3 + 1
			if frame ~= was then
				was = frame
				for _, dollar in Tags:GetTagged("RaxDollar") do Type.tint(dollar, Type.DOLLAR[frame]) end
			end
			task.wait(0.05)
		end
	end)
end

function Type.tint(frame, color)
	for _, dot in frame:GetChildren() do
		if dot.Name == "Ink" then dot.BackgroundColor3 = color end
	end
end

return Type
