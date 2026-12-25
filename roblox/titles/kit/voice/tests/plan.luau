-- For make.mjs: lines in, "at,from,length" cues out.
local Say, Voice = require("../Say"), require("../Voice")
for _, line in { ... } do
	local cues, word = Say.plan(Voice, Say.line(Voice, line))
	if not cues then print("missing " .. word) continue end
	local out = {}
	for _, c in cues do table.insert(out, `{c.at},{c.from},{c.length}`) end
	print(table.concat(out, " "))
end
