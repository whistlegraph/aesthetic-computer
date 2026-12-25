-- The spiral, in the words the trampoline engine uses.
local Baked = require(script.Parent:WaitForChild("Baked"))
local Spiral = require(script.Parent:WaitForChild("Spiral"))(Baked.stones)
local inks = Baked.inks
local Court = {}

-- `apart` is the longest gap between two tramps, middle to middle.
Court.length, Court.each, Court.apart, Court.netRadius = Spiral.length, Spiral.length, 67, Spiral.net
Court.roads, Court.first = 1, 1
Court.signs = { "🦋" }
Court.colors = { Color3.fromHex(inks.rose), Color3.fromHex(inks.mint), Color3.fromHex(inks.gold) }
Court.lost = { finish = "You drew the butterfly!" }
-- For the engine, once it asks: how far a launch throws, and less blur on the butterfly.
Court.carry, Court.blur = Spiral.carry, 0.1

function Court.centre(id) return Vector3.new(Spiral.at(id)) end
function Court.level(id) return (select(2, Spiral.at(id))) end
function Court.all()
	local list = { { 0, Color3.fromHex(inks.paper) } }
	for id, stone in Baked.stones do list[id + 1] = { id, Color3.fromHex(stone.ink) } end
	return list
end
function Court.place() return nil end

-- Only the start has a pad, on the side it leaves by. After that the whole mat counts.
function Court.pads(id) return if id == 0 then 1 else 0 end
function Court.padRadius() return 10 end
function Court.pad()
	local from, to = Court.centre(0), Court.centre(1)
	return from + Vector3.new(to.X - from.X, 0, to.Z - from.Z).Unit * 14
end
function Court.find(x, z, y)
	local id = Spiral.find(x, z, y)
	if id ~= 0 then return id, if id then 0 else nil end
	local pad = Court.pad()
	return 0, if (x - pad.X) ^ 2 + (z - pad.Z) ^ 2 <= Court.padRadius() ^ 2 then 1 else 0
end
return Court
