-- 🪨 The rules of the raxbowl's places, as rax has them, over the numbers places.mjs takes from rax
-- (shared/Places.luau): whether a body presses a stone, where a wave leaves its things, where the burning
-- oil is, and where a body arrives. Pure numbers, in rax's metres and on rax's axes (its z is Roblox's -z),
-- so the room and the tests read one thing (tests/places.luau holds these to rax's own answers).
local Places = if script then require(script.Parent.Places) else require("./Places")
local Stones = if script then require(script.Parent.Stones) else require("./Stones")
local Shapes = if script then require(script.Parent.Shapes) else require("./Shapes")
local Bank = {}

-- The marble's height as rax's rules have it (skate-bowl.mjs:47 bowlHeight): nothing past the roof's edge, so
-- nobody on the walk is near the bank.
function Bank.floor(x, z)
	local r = math.sqrt(x * x + z * z)
	return if r > Shapes.bowl.half + 1e-9 then 0 else Stones.height(r)
end

-- A stone by its name in rax ("flying-heads", "obby", "soccer" …), or nil.
function Bank.stone(id)
	for _, stone in Places.stones do
		if stone.id == id then return stone end
	end
	return nil
end

-- Whether feet at (x, y, z) that look along (lx, lz) press a stone (bank-stone.mjs:19 atButton, :35 facesStone):
-- within its reach over the ground, within a metre of the marble (so not from the walk over it), and looking
-- its way, which nobody standing on it needs to.
function Bank.at(stone, x, y, z, lx, lz)
	local rule = Places.press
	local dx, dz = stone.x - x, stone.z - z
	local far = math.sqrt(dx * dx + dz * dz)
	if far >= rule.reach or math.abs(y - Bank.floor(x, z)) >= rule.near then return false end
	if far < rule.over then return true end
	if not lx or not lz then return false end
	return dx * lx + dz * lz > rule.facing * far * math.sqrt(lx * lx + lz * lz)
end

-- Whether feet are at a door stone, from the bank or from a full pool over it (bank-stone.mjs:27 atDoorStone).
function Bank.door(stone, x, y, z)
	local rule = Places.door
	return math.sqrt((x - stone.x) ^ 2 + (z - stone.z) ^ 2) < rule.reach and y > rule.low and y < stone.y + rule.high
end

-- Where a wave leaves the thing in a slot of the walk (match.mjs:179 rimDrop). → x, z, its bearing, its distance out
function Bank.drop(cycle, slot)
	local d = Places.drop
	local a = slot * math.pi / d.turn + d.sway * math.sin(cycle * d.beat + slot * d.skip)
	local radius = Places.walk.inner + d.out + d.wander * math.cos(cycle + slot * d.step)
	return math.sin(a) * radius, math.cos(a) * radius, a, radius
end

-- The wave whose spray cans lie on the walk, `since` seconds after the sea's first: a wave leaves its things
-- `wash` seconds into it (match.mjs:3346), cans on the odd waves and chalk on the even (match.mjs:687).
function Bank.sprays(since)
	local cycle = math.floor((since - Places.tide.wash) / Places.tide.period)
	return if cycle % 2 == 1 then cycle else cycle - 1
end

-- Whether the burning oil is on a place, `age` seconds into a wave (bowl-ship.mjs:36 oilWave, :227 oilFront,
-- :228 oilContact). It rides every fourth wave's lip, a line across the bowl at right angles to the wave's bearing.
local STEP = -math.pi * (3 - math.sqrt(5)) -- (bowl-ship.mjs:26 bearingStep: places.mjs fails if it is another)
function Bank.burning(cycle) return cycle % 4 == 2 end
function Bank.oil(cycle, age, x, z)
	local oil, outer = Places.oil, Places.walk.outer
	if age < oil.from or age > oil.to or not Bank.burning(cycle) or x * x + z * z > outer * outer then return false end
	local angle = cycle * STEP
	return math.abs(x * math.sin(angle) + z * math.cos(angle) - (outer - (age - oil.lead) * oil.speed)) < oil.near
end

-- Where a seat first stands, round the mat and facing in (world.mjs:623 spawnPoint): seats from 0. → x, z
function Bank.spawn(seat)
	local i = seat % (#Places.spawns // 3) * 3
	return Places.spawns[i + 1], Places.spawns[i + 2]
end

return Bank
