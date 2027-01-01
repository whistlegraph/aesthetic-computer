-- The lines traded with rax on the web (src/server/Cross.luau), with no Roblox objects: `luau tests/cross.luau`.
local Cross = require("../src/server/Cross")
local checks = 0
local function check(value, message) assert(value, message); checks += 1 end
local function same(a, b) return table.concat(a, " ") == table.concat(b, " ") end

check(Cross.line({ bounce = { 30, 41, 22, 9 }, flip = { 5 } }) == "bounce 41 30 22; flip 5", "the longer first, three a game")
check(Cross.line({ bounce = { { 1234, 41 }, { 99, 30 } }, flip = {} }) == "bounce 41 30", "of a row with a body in it, only the count")
check(Cross.line({ bounce = { 1, 1000, 2.5, "7", 0 / 0, 12 }, kills = { 9 } }) == "bounce 12", "only whole counts a run can be")
check(Cross.line({}) == "" and Cross.line(nil) == "", "nothing is an empty line")
local rows = Cross.read("bounce 41 30 22; flip 5")
check(same(rows.bounce, { 41, 30, 22 }) and same(rows.flip, { 5 }), "a line is read back")
rows = Cross.read("flip 4 9 3 8; bounce 07 -3 1e2 @ada 12; kills 9; flip 99")
check(same(rows.bounce, { 12 }) and same(rows.flip, { 9, 8, 4 }) and rows.kills == nil, "a name, a bad number, another game and a second line for a game are left out")
for _, bad in { "", "hello", string.rep("x", 300), "<b>bounce</b>", "bounce", "\255\255" } do
	local got = Cross.read(bad)
	check(#got.bounce == 0 and #got.flip == 0, "nothing read from: " .. bad)
end
check(#Cross.read(42).bounce == 0 and #Cross.read(nil).flip == 0, "only a string is a line")
check(Cross.read(Cross.line({ bounce = { 9, 7 }, flip = { 3 } })).bounce[2] == 7, "what is written is what is read")
-- With no room there is no map: nothing is shown and nothing breaks.
check(not Cross.WHERE:find("%.") and not Cross.WHERE:find("/"), "a row from the web is called by a word, not an address")
print(checks .. " checks")
