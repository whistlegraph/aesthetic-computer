-- The body that walks itself (src/client/Auto.luau), with no Roblox objects: `luau tests/auto.luau`.
local Auto = require("../src/client/Auto")
local checks = 0
local function check(value, message) assert(value, message); checks += 1 end
local function near(a, b) return math.abs(a - b) < 1e-6 end

local x, z = Auto.way(0, 0, 1)
check(near(x * x + z * z, 1), "from the very middle, some way")
x, z = Auto.way(3, 0, 1)
check(x > 0.5, "near the middle it heads out")
x, z = Auto.way(25, 0, 1)
check(near(x, 0) and near(z, 1), "between, it goes round")
x, z = Auto.way(25, 0, -1)
check(near(z, -1), "and the other way round when turned")
x, z = Auto.way(Auto.RING - 4, 0, 1)
check(x > 0 and z > 0, "short of the ring it leans out")
x, z = Auto.way(Auto.RING + 4, 0, 1)
check(x < 0 and z > 0, "past the ring it leans in")
x, z = Auto.way(Auto.RING, 0, 1)
check(near(x, 0) and near(z, 1), "on the ring it holds it")
for _, p in { { 1, 1 }, { -30, 12 }, { 0, -50 }, { 60, 60 } } do
	x, z = Auto.way(p[1], p[2], 1)
	check(near(x * x + z * z, 1), "always a unit way")
end
return checks
