-- Where everything stands: a ring of courts, three pads and a net on each.
local Court = {}
Court.count, Court.ring = 12, 150
Court.padRadius, Court.padOut, Court.netRadius = 9, 13, 27
Court.top = 10
Court.colors = { Color3.fromRGB(255, 96, 181), Color3.fromRGB(100, 255, 224), Color3.fromRGB(255, 234, 104) }

function Court.centre(seat)
	local turn = (seat - 1) / Court.count * 2 * math.pi
	return Vector3.new(math.cos(turn) * Court.ring, Court.top, math.sin(turn) * Court.ring)
end
function Court.pad(seat, pad)
	local turn = (pad - 1) / 3 * 2 * math.pi + math.pi / 2
	return Court.centre(seat) + Vector3.new(math.cos(turn) * Court.padOut, 0, math.sin(turn) * Court.padOut)
end
-- → 1…3 on a pad, 0 on the net, nil off the court. `slack` forgives lag.
function Court.at(seat, x, z, slack)
	slack = slack or 0
	for pad = 1, 3 do
		local p = Court.pad(seat, pad)
		if math.sqrt((x - p.X) ^ 2 + (z - p.Z) ^ 2) <= Court.padRadius + slack then return pad end
	end
	local c = Court.centre(seat)
	return if math.sqrt((x - c.X) ^ 2 + (z - c.Z) ^ 2) <= Court.netRadius + slack then 0 else nil
end

return Court
