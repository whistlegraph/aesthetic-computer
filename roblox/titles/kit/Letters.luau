-- AC's own pixel letters. Text, with the colour tags Ink writes, laid out as
-- runs of pixels; `Letters.label` draws them as frames at whatever size it is given.
local Letters = { wide = 6, high = 10 }
local Glyphs, Signs -- set by Letters.use, so the layout can be tested outside Roblox
function Letters.use(glyphs, signs) Glyphs, Signs = glyphs, signs return Letters end

-- → rows of { x, y, w, color }, columns, or nil when a letter has no drawing.
function Letters.lay(text)
	local out, column, color, i = {}, 0, nil, 1
	while i <= #text do
		local tag = text:match("^<[^>]*>", i)
		if tag and (tag:match("^</?font")) then
			color = tag:match('color="(#%x+)"')
			i += #tag
		else
			local c = text:match("^&%a+;", i)
			local drawn = if c then ({ ["&amp;"] = "&", ["&lt;"] = "<", ["&gt;"] = ">" })[c] else text:match("^[%z\1-\127\194-\244][\128-\191]*", i)
			local runs = drawn and (if drawn == " " then {} else Glyphs[drawn] or Signs[drawn])
			if not runs then return nil end
			-- A small power is three pixels wide and sits close to its number.
			local widest = 0
			for _, r in runs do
				table.insert(out, { x = column + r[1], y = r[2], w = r[3], color = color })
				widest = math.max(widest, r[1] + r[3])
			end
			column += if Signs[drawn] and widest <= 3 then 4 else math.max(Letters.wide, widest + 1)
			i += #(c or drawn)
		end
	end
	return out, math.max(1, column - 1)
end

-- A label with a Text, drawn in pixels with a dark edge. `like` is the TextLabel
-- it stands in for, and what shows if a letter has no drawing.
function Letters.label(like, edge)
	local sheet = Instance.new("Frame")
	sheet.Name, sheet.BackgroundTransparency, sheet.AnchorPoint = "Letters", 1, Vector2.new(0.5, 0.5)
	sheet.Position, sheet.Size, sheet.Parent = UDim2.fromScale(0.5, 0.5), UDim2.fromScale(1, 1), like
	local shape = Instance.new("UIAspectRatioConstraint")
	shape.Parent = sheet
	local pool, stroke = {}, like.TextStrokeTransparency
	local function draw()
		local runs, columns = Letters.lay(like.Text)
		like.TextTransparency, like.TextStrokeTransparency = if runs then 1 else 0, if runs then 1 else stroke
		local wide, high, used = (columns or 1) + 2, Letters.high + 1, 0
		shape.AspectRatio = wide / high
		local function box(x, y, w, h, color, z)
			used += 1
			local f = pool[used]
			if not f then
				f = Instance.new("Frame")
				f.BorderSizePixel, f.Parent = 0, sheet
				pool[used] = f
			end
			f.Position, f.Size = UDim2.fromScale(x / wide, y / high), UDim2.fromScale(w / wide, h / high)
			f.BackgroundColor3, f.ZIndex, f.Visible = color, z, true
		end
		for _, r in runs or {} do
			box(r.x, r.y - 0.5, r.w + 2, 3, edge, 1)
			-- A hair over, so no line shows between two rows.
			box(r.x + 1, r.y + 0.5, r.w + 0.04, 1.06, if r.color then Color3.fromHex(r.color) else like.TextColor3, 2)
		end
		for i = used + 1, #pool do pool[i].Visible = false end
	end
	local listening = like:GetPropertyChangedSignal("Text"):Connect(draw)
	-- Take the sheet away and the plain words come back.
	sheet.Destroying:Once(function()
		listening:Disconnect()
		like.TextTransparency, like.TextStrokeTransparency = 0, stroke
	end)
	draw()
	return like
end
return Letters
