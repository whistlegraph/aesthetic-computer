local Wire = require("../src/shared/Wire")
local checks = 0
local function check(value, message) assert(value, message); checks += 1 end

local line = Wire.read("1000 a1b2 hello, room", 1420)
check(line.id == "a1b2" and line.text == "hello, room" and line.late == 420, "a line is read")
check(Wire.late(line.late) == "0.42 s on the wire", "its lateness is said in seconds")
check(Wire.heard(line, 3) == "a1b2 420 3", "the answer carries the id, the lateness and the crowd")
check(Wire.read("2000 a1b2 early", 1500).late == 0, "a clock that runs ahead is not a negative wait")
for _, bad in { "", "hello", "1000 a1b2", "x a1b2 hi", "1000 a-b hi", "1000 a1b2 \255\255" } do
	check(Wire.read(bad, 0) == nil, "refused: " .. bad)
end
check(Wire.read(42, 0) == nil and Wire.read(nil, 0) == nil, "only a string is a line")
local long = Wire.read("1 a " .. string.rep("é", 300), 1).text
check(utf8.len(long) == Wire.LONGEST, "a long line is cut on a whole letter")

check(Wire.device(true, true, "Gamepad") == "PlayStation" and Wire.device(true, false, "Gamepad") == "Xbox", "a console is named by its pad")
check(Wire.device(false, false, "Touch") == "phone" and Wire.device(false, true, "Gamepad") == "gamepad", "off a console")
check(Wire.device(false, false, "KeyboardAndMouse") == "computer" and Wire.device(false, false, nil) == "computer", "the rest are computers")
for _, name in { "PlayStation", "Xbox", "phone", "gamepad", "computer" } do check(Wire.devices[name], name) end
check(Wire.count({ phone = 2, PlayStation = 1 }) == "PlayStation 1, phone 2" and Wire.count({}) == "", "a count with no names")
print(checks .. " checks")
