-- Equations coloured like code, in rax's inks: the numbers take turns, the
-- signs between them are pink, and what is done to one number is gold.
-- line → rich text. White is left for whatever is not maths.
local MINT, BLUE, PINK, GOLD = "#64ffe0", "#8cc8ff", "#ff60b5", "#ffea68"
local signs = { ["+"] = true, ["−"] = true, ["×"] = true, ["÷"] = true, ["/"] = true, ["="] = true }
local marks = { ["√"] = true, ["∛"] = true, ["Σ"] = true, ["!"] = true }
for _, code in utf8.codes("⁰¹²³⁴⁵⁶⁷⁸⁹") do marks[utf8.char(code)] = true end

return function(line)
	local out, terms, inNumber, last = {}, 0, false, nil
	for _, code in utf8.codes(line) do
		local c, color = utf8.char(code), nil
		if c:match("^%d$") then
			if not inNumber then terms += 1 end
			inNumber, color = true, if terms % 2 == 1 then MINT else BLUE
		else
			inNumber = false
			color = if signs[c] then PINK elseif marks[c] then GOLD else nil
		end
		-- One tag to a run of a colour.
		if color ~= last then
			if last then table.insert(out, "</font>") end
			if color then table.insert(out, `<font color="{color}">`) end
			last = color
		end
		table.insert(out, if c == "&" then "&amp;" elseif c == "<" then "&lt;" elseif c == ">" then "&gt;" else c)
	end
	if last then table.insert(out, "</font>") end
	return table.concat(out)
end
