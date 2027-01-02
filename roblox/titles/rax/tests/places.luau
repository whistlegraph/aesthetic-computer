-- 🪨 The room's places, held to rax's own (tests/places-cases.luau, which places.mjs makes from rax's modules):
-- every stone of the floor where rax lays it and singing rax's note, the stones that start a thing on the bank
-- where rax has them, and a press, a door and the oil answered as rax answers them.
local Places = require("../src/shared/Places")
local Stones = require("../src/shared/Stones")
local Bank = require("../src/shared/Bank")
local Shapes = require("../src/shared/Shapes")
local Cases = require("./places-cases")
local checks = 0
local function check(value, message) assert(value, message); checks += 1 end
local function near(a, b, by) return math.abs(a - b) <= (by or 1e-3) end

-- The floor: as many stones as rax, each in rax's order, its middle within a millimetre and its note the same.
local made = Stones.build()
check(#made.cells * 4 == #Cases.cells, `the floor has {#made.cells} stones and rax's has {#Cases.cells // 4}`)
local wrong, off = 0, 0
for i, cell in made.cells do
	local x, y, z, step = Cases.cells[i * 4 - 3], Cases.cells[i * 4 - 2], Cases.cells[i * 4 - 1], Cases.cells[i * 4]
	-- (A cell's z is the room's: rax's the other way.)
	if not (near(cell.x, x) and near(cell.y, y) and near(-cell.z, z)) then off += 1 end
	if cell.step ~= step then wrong += 1 end
end
check(off == 0, `{off} stones are not where rax lays them`)
check(wrong == 0, `{wrong} stones do not sing rax's note`)

-- A stone that starts a thing is its own cell of the floor, and a foot on its middle is on it.
local sockets = 0
for _, cell in made.cells do
	if cell.socket then sockets += 1 end
end
check(sockets == #Places.stones, "every stone that starts a thing has its cell")
for _, stone in Places.stones do
	local under = Stones.under(stone.x, -stone.z)
	check(under ~= nil and under.socket == stone, stone.id .. " is under a foot on it")
	check(near(stone.y, Stones.height(math.sqrt(stone.x ^ 2 + stone.z ^ 2)), 1e-4), stone.id .. " lies on the bank")
	check(Bank.stone(stone.id) == stone, stone.id .. " is found by its name")
	-- (Its seed is `seed` up the unrolled marble, but for Raxball's, which rax lays by hand: bowl-soccer.mjs:14.)
	if stone.id ~= "soccer" then check(near(math.sqrt(stone.u ^ 2 + stone.v ^ 2), Places.seed, 1e-4), stone.id .. " is seeded as far up the marble as the rest") end
end
check(Bank.stone("flying-heads").on and Bank.stone("obby").on and Bank.stone("soccer").on and Bank.stone("rocket").on and not Bank.stone("saber").on and Bank.stone("nothing") == nil, "the room runs the heads, the obby, Raxball and Rocket Fight")
check(Bank.stone("flying-heads").hatch ~= nil and Bank.stone("jungle").hatch == nil, "a gun comes out by the heads' stone")

-- A press and a door, as rax answers.
for i, case in Cases.presses do
	local stone = Places.stones[case[1]]
	check(Bank.at(stone, case[2], case[3], case[4], case[5], case[6]) == case[7], `press {i} at {stone.id}`)
	check(Bank.door(stone, case[2], case[3], case[4]) == case[8], `door {i} at {stone.id}`)
end
local heads = Bank.stone("flying-heads")
local up = Shapes.walk.y
check(not Bank.at(heads, heads.x * 1.12, up, heads.z * 1.12, -heads.x, -heads.z) and Bank.at(heads, heads.x * 1.05, Stones.height(math.sqrt(2) * heads.x * 1.05), heads.z * 1.05, -heads.x, -heads.z), "nobody on the walk presses a stone under it")
check(Bank.at(heads, heads.x, heads.y, heads.z) and not Bank.at(heads, heads.x - 2, Stones.height(math.sqrt((heads.x - 2) ^ 2 + heads.z ^ 2)), heads.z), "with no look, only someone on the stone presses it")

-- The oil.
for i, case in Cases.oil do
	check(Bank.oil(case[1], case[2], case[3], case[4]) == case[5], `oil {i}`)
end
check(Bank.burning(2) and Bank.burning(86214) and not Bank.burning(3) and not Bank.burning(0), "every fourth wave burns")

-- What a wave leaves, and when.
local tide = Places.tide
check(Bank.sprays(3 * tide.period + tide.wash) == 3 and Bank.sprays(3 * tide.period + tide.wash - 0.01) == 1, "cans come with an odd wave, as its things are left")
check(Bank.sprays(4 * tide.period + tide.wash + 50) == 3 and Bank.sprays(5 * tide.period + tide.wash) == 5, "and lie through the even one")
for _, slot in { 0, 3, 6 } do
	local x, z, a, radius = Bank.drop(86215, slot)
	check(near(math.sqrt(x * x + z * z), radius, 1e-9) and radius > Places.walk.inner and radius < Places.walk.railAt, "a can is left on the walk, inside the rail")
	check(near(math.atan2(x, z), math.atan2(math.sin(a), math.cos(a)), 1e-9), "at its bearing")
end

-- Where a body arrives: round the mat and off it, the first eight nearer.
check(#Places.spawns == 48, "sixteen seats")
for seat = 0, 15 do
	local x, z = Bank.spawn(seat)
	local r = math.sqrt(x * x + z * z)
	check(near(r, if seat < 8 then Places.spawn.near else Places.spawn.far, 2e-3) and r > Places.mat.half + Places.mat.ring, `seat {seat} stands off the mat`)
end
check(select(1, Bank.spawn(16)) == select(1, Bank.spawn(0)), "a seventeenth takes the first's place")

return checks
