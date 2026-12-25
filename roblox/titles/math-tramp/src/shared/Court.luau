-- Where everything stands: a start in the middle and four roads of tramps out
-- of it, one for each sign. A tramp's id is its road × 1000 + how far along; the
-- start is 0.
local Court = {}
Court.roads, Court.length, Court.apart = 4, 30, 66
Court.top, Court.netRadius = 10, 27
Court.signs = { "+", "−", "×", "÷" }
Court.names = { "Adding", "Taking away", "Times", "Dividing" }
Court.ways = { Vector3.new(0, 0, -1), Vector3.new(-1, 0, 0), Vector3.new(1, 0, 0), Vector3.new(0, 0, 1) } -- up the screen, left, right, down
Court.colors = { Color3.fromRGB(255, 96, 181), Color3.fromRGB(100, 255, 224), Color3.fromRGB(255, 234, 104), Color3.fromRGB(140, 200, 255) }

function Court.id(road, n) return road * 1000 + n end
function Court.split(id) return id // 1000, id % 1000 end
function Court.centre(id)
	local road, n = Court.split(id)
	local start = Vector3.new(0, Court.top, 0)
	return if road == 0 then start else start + Court.ways[road] * (n * Court.apart)
end
function Court.level(id) return Court.top end
Court.first = Court.id(1, 1)
-- → every tramp and its colour, the start first.
function Court.all()
	local list = { { 0, Color3.fromRGB(255, 138, 60) } }
	for road = 1, Court.roads do for n = 1, Court.length do table.insert(list, { Court.id(road, n), Court.colors[road] }) end end
	return list
end
function Court.place(id)
	local road, n = Court.split(id)
	return if road > 0 then `{Court.names[road]} {n}/{Court.length}` else nil
end
Court.lost = { miss = "Back to the start!", fell = "Back to the start!", finish = "You finished the road!", stray = "This way!" }
-- The start has a pad for each road, on the side it leaves by. The rest have three answers.
function Court.pads(id) return if id == 0 then Court.roads else 3 end
function Court.padRadius(id) return if id == 0 then 7.5 else 9 end
function Court.pad(id, pad)
	if id == 0 then return Court.centre(0) + Court.ways[pad] * 17 end
	local turn = (pad - 1) / 3 * 2 * math.pi + math.pi / 2
	return Court.centre(id) + Vector3.new(math.cos(turn) * 13, 0, math.sin(turn) * 13)
end
-- → 1… on a pad, 0 on the net, nil off this tramp.
function Court.at(id, x, z)
	for pad = 1, Court.pads(id) do
		local p = Court.pad(id, pad)
		if math.sqrt((x - p.X) ^ 2 + (z - p.Z) ^ 2) <= Court.padRadius(id) then return pad end
	end
	local c = Court.centre(id)
	return if math.sqrt((x - c.X) ^ 2 + (z - c.Z) ^ 2) <= Court.netRadius then 0 else nil
end
-- → the tramp under a point and the pad on it, or nil.
function Court.find(x, z)
	local id = 0
	for road, way in Court.ways do
		local n = math.floor((x * way.X + z * way.Z) / Court.apart + 0.5)
		if n >= 1 and n <= Court.length and math.abs(x * way.Z) + math.abs(z * way.X) <= Court.netRadius then id = Court.id(road, n) end
	end
	local pad = Court.at(id, x, z)
	if pad then return id, pad end
	return nil
end
return Court
