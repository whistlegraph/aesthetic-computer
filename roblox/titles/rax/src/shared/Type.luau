-- rax's two faces, drawn as pixels: font_1, AC's own 6 by 10 face, and YWFT
-- Processing Bold, 32 tall, the face of a handle. Both are baked from rax's
-- own files (export.mjs).
local Baked = require(script.Parent.Baked)
local Type = {}
Type.ROW, Type.BOLD = 10, 32 -- type pixels in a row of each face

-- How wide `text` is, in type pixels.
function Type.wide(text, bold)
	local wide = 0
	for _, code in utf8.codes(text) do
		local glyph = bold and Baked.bold[utf8.char(code)]
		wide += if bold then (if glyph then glyph[1] else 10) else 6
	end
	return wide
end

-- → a frame of the text's pixels, `unit` screen pixels to a type pixel, and its width in type pixels
function Type.draw(parent, text, color, unit, bold)
	local frame, x = Instance.new("Frame"), 0
	frame.BackgroundTransparency, frame.BorderSizePixel = 1, 0
	local function pixel(run, left)
		local dot = Instance.new("Frame")
		dot.BorderSizePixel, dot.BackgroundColor3 = 0, color
		dot.Position, dot.Size = UDim2.fromOffset((x + left + run[1]) * unit, run[2] * unit), UDim2.fromOffset(run[3] * unit, unit)
		dot.Parent = frame
	end
	for _, code in utf8.codes(text) do
		local char = utf8.char(code)
		if bold then
			local glyph = Baked.bold[char]
			if glyph then
				for _, run in glyph[3] do pixel(run, glyph[2]) end
			end
			x += if glyph then glyph[1] else 10
		else
			for _, run in Baked.font[char] or {} do pixel(run, 0) end
			x += 6
		end
	end
	frame.Size = UDim2.fromOffset(x * unit, (if bold then Type.BOLD else Type.ROW) * unit)
	frame.Parent = parent
	return frame, x
end

function Type.tint(frame, color)
	for _, dot in frame:GetChildren() do dot.BackgroundColor3 = color end
end

return Type
