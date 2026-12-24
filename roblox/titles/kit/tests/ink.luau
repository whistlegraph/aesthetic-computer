local Ink = require("../Ink")
local tramp, jump = require("../../math-tramp/src/shared/Baked"), require("../../math-jump/src/shared/Baked")
local function plain(s) return (s:gsub("<[^>]+>", "")) end
local n = 0
local function whole(line)
	local s = Ink(line)
	assert(plain(s) == line, line .. " came out as " .. s)
	local _, open = s:gsub("<font", ""); local _, shut = s:gsub("</font>", "")
	assert(open == shut and open > 0, s)
	n += 1
end
for _, baked in { tramp, jump } do for _, q in baked.questions do whole(q.line); whole(q.line .. " = ?") end end
for _, pair in tramp.counts do for _, line in pair do whole(line) end end
assert(Ink("12+3") == '<font color="#64ffe0">12</font><font color="#ff60b5">+</font><font color="#8cc8ff">3</font>')
assert(Ink("4²") == '<font color="#64ffe0">4</font><font color="#ffea68">²</font>' and Ink("a<b") == "a&lt;b")
print("ok ink " .. n)
