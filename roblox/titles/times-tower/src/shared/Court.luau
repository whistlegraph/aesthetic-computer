-- A tower of tramps winding up, six to a turn. Each turn is one floor, and each
-- floor is one times table. A tramp's id is how many up it is; the start is 0.
local Court = {}
Court.floors, Court.each, Court.apart, Court.rise = 12, 6, 66, 30
Court.length = Court.floors * Court.each
Court.top, Court.netRadius = 10, 27
Court.roads, Court.first = 3, 1
Court.signs = { "×" }
Court.colors = { Color3.fromRGB(255, 96, 181), Color3.fromRGB(100, 255, 224), Color3.fromRGB(255, 234, 104) }
Court.lost = { finish = "You climbed the tower!", stray = "This way!" }
local TURN = Court.each * Court.rise

function Court.floor(id) return (id - 1) // Court.each + 1 end
function Court.level(id) return Court.top + id * Court.rise end
function Court.centre(id)
	local turn = id / Court.each * 2 * math.pi
	return Vector3.new(math.sin(turn) * Court.apart, Court.level(id), -math.cos(turn) * Court.apart)
end
function Court.all()
	local list = { { 0, Color3.fromRGB(255, 138, 60) } }
	for id = 1, Court.length do list[id + 1] = { id, Color3.fromHSV((Court.floor(id) * 0.38) % 1, 0.62, 1) } end
	return list
end
function Court.place(id) return if id > 0 then `×{Court.floor(id)}   {(id - 1) % Court.each + 1}/{Court.each}` else nil end

-- The start has one pad, on the side it leaves by. The rest have three answers.
function Court.pads(id) return if id == 0 then 1 else 3 end
function Court.padRadius(id) return 9 end
function Court.pad(id, pad)
	local c = Court.centre(id)
	if id == 0 then return c + (Court.centre(1) - c - Vector3.yAxis * Court.rise).Unit * 15 end
	local turn = (pad - 1) / 3 * 2 * math.pi + math.pi / 2
	return c + Vector3.new(math.cos(turn) * 13, 0, math.sin(turn) * 13)
end
local function within(a, x, z, reach) return (x - a.X) ^ 2 + (z - a.Z) ^ 2 <= reach * reach end
-- → the tramp under a point, on the floor nearest height `y`, and the pad on it
-- (0 for the net), or nil.
function Court.find(x, z, y)
	for column = 0, Court.each - 1 do
		if within(Court.centre(column), x, z, Court.netRadius) then
			local id = column + Court.each * math.floor((y - Court.level(column)) / TURN + 0.5)
			if id < 0 or id > Court.length then return nil end
			for pad = 1, Court.pads(id) do if within(Court.pad(id, pad), x, z, Court.padRadius(id)) then return id, pad end end
			return id, 0
		end
	end
	return nil
end
return Court
