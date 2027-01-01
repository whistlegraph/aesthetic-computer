-- The wire into the room, with no Roblox objects, so plain `luau` can test it.
-- A line comes in as "<sent, in ms> <id> <words>".
local Wire = {}

Wire.LONGEST = 200
Wire.devices = { PlayStation = true, Xbox = true, phone = true, gamepad = true, computer = true }

-- → { id, text, late } or nil. `late` is ms from the sender's clock to `now`.
function Wire.read(data, now)
	if type(data) ~= "string" then return nil end
	local sent, id, text = data:match("^(%d+) (%w+) (.+)$")
	local length = text and utf8.len(text)
	if not length then return nil end
	if length > Wire.LONGEST then text = text:sub(1, utf8.offset(text, Wire.LONGEST + 1) - 1) end
	return { id = id, text = text, late = math.max(0, now - tonumber(sent)) }
end

function Wire.late(ms) return string.format("%.2f s on the wire", ms / 1000) end

-- What the room answers with: the line's id, how late it was and how many saw it.
function Wire.heard(said, players) return string.format("%s %d %d", said.id, said.late, players) end

-- A console says so itself. Its pad tells PlayStation from Xbox: the bottom
-- button is a cross on one and an A on the other.
function Wire.device(console, cross, input)
	if console then return if cross then "PlayStation" else "Xbox" end
	if input == "Touch" then return "phone" end
	return if input == "Gamepad" then "gamepad" else "computer"
end

-- { PlayStation = 1, phone = 2 } → "PlayStation 1, phone 2". No names: only this leaves Roblox.
function Wire.count(devices)
	local out = {}
	for name, n in devices do table.insert(out, name .. " " .. n) end
	table.sort(out)
	return table.concat(out, ", ")
end

return Wire
