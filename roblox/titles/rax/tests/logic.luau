local Wire = require("../src/shared/Wire")
local checks = 0
local function check(value, message) assert(value, message); checks += 1 end

local line = Wire.read("1000 a1b2 hello, room", 1420)
check(line.id == "a1b2" and line.text == "hello, room" and line.late == 420, "a line is read")
check(Wire.late(line.late) == "0.42 s on the wire", "its lateness is said in seconds")
check(Wire.heard(line, 3) == "a1b2 420 3 0 1", "the answer carries the id, the lateness and the crowd")
check(Wire.heard(line, 3, 5) == "a1b2 420 3 5 1" and Wire.heard(line, 1, 0, false) == "a1b2 420 1 0 0", "and what was built, and whether the words were shown")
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
local orders = "+" .. string.rep("block;", 200)
check(#Wire.read("1 a " .. orders, 1).text == 900, "a line of orders may be longer than the wall's")
check(Wire.newer("!version 6", 5) == 6 and Wire.newer("!version 5", 5) == nil and Wire.newer("version 6", 5) == nil and Wire.newer("!version six", 5) == nil, "only a newer room moves a server")

-- The building words.
local Build = require("../src/shared/Build")
check(Build.read("hello") == nil and Build.read(nil) == nil, "words with no + are for the wall")
local got, refused = Build.read("+block red 8 2 8 ahead 12; ramp; nonsense 4; word gold behind 5: Hello, you")
check(#got == 3 and refused == 1, "orders are read, and one not understood is counted")
local block, ramp, word = got[1], got[2], got[3]
check(block.verb == "block" and block.color == "ff4d4d" and block.size[1] == 8 and block.size[2] == 2 and block.size[3] == 8 and block.where.ahead == 12, "a block")
check(ramp.color == "ffffff" and ramp.size[3] == 12 and ramp.where.ahead == 12, "a ramp with nothing said is the usual one, a little way ahead")
check(word.words == "Hello, you" and word.color == "ffc83d" and word.where.ahead == -5, "a word keeps its letters as written")
local one = function(text) return (Build.read("+" .. text))[1] end
check(one("block 5").size[3] == 5 and one("block #00ff88").color == "00ff88", "one number is a cube, and a colour may be hex")
check(one("block 999 0 4").size[1] == 60 and one("block 999 0 4").size[2] == 0.5, "sizes stay in bounds")
check(one("ball blue 3 here").where.ahead == 0 and one("ball").size[1] == 4, "here is here")
check(one("block up 6").where.ahead == 12 and one("block up 6").where.up == 6, "up alone is still a little way ahead")
check(one("pad 120 left 4 right 1").where.right == -3 and one("pad 120").size[1] == 120, "steps add up")
local pool = one("water 24 at 0 30")
check(pool.size[1] == 24 and pool.size[2] == 8 and pool.size[3] == 24 and one("water").size[1] == 40 and one("water 1 1 999").size[3] == 220, "water: one number is its width and length")
check(one("zombies 12").size[1] == 12 and one("zombie").where.ahead == 40 and one("zombie 999 here").size[1] == 40 and one("zombie pink").color == "ff8ad8", "zombies: the number is how many, and they come from further off")
check(one("gun").verb == "gun" and one("gun now") == nil, "the gun is the room's to give")
check(one("sky pink").color == "ff8ad8" and one("time 21").hour == 21 and one("clear").verb == "clear" and one("undo").verb == "undo", "the room's own orders")
for _, bad in { "block 1 2", "block ahead", "block at 3", "word gold", "word:", "block: hi", "sky", "sky red blue", "time 30", "clear now", "fly", "light 4" } do
	check(one(bad) == nil, "not an order: " .. bad)
end
check(utf8.len(one("word: " .. string.rep("é", 90)).words) == Build.WORDS, "a sign's words are cut on a whole letter")

-- Where a thing goes, from someone at 10, 20 who faces +x.
local east = { x = 10, z = 20, fx = 1, fz = 0 }
local near = function(a, b) return math.abs(a - b) < 1e-6 end
local x, y, z, turn = Build.place(one("block ahead 5 right 2 up 3").where, east)
check(near(x, 15) and near(z, 22) and y == 3 and near(turn, -90), "ahead and right are theirs")
x, y, z, turn = Build.place(one("block at 4 -6 ahead 3 right 1").where, east)
check(near(x, 5) and near(z, -9) and near(turn, 0), "a place on the floor is the room's, and faces the wall")
x, y, z = Build.place(one("block ahead 999 up 999").where, east)
check(x == Build.EDGE and y == Build.HIGH, "nothing goes off the floor or out of the sky")
local north = { x = 0, z = 0, fx = 0, fz = -1 }
x, y, z, turn = Build.place(one("block right 4").where, north)
check(near(x, 4) and near(z, 0) and near(turn, 0), "facing the wall, right is +x")
checks += require("./weather") -- (🌧️ the weather, held to rax's own answers: tests/weather.luau)
checks += require("./light") -- (🌞 the light, held to rax's own sun, heading and sky: tests/light.luau)
checks += require("./pulse") -- (💓 the frame-rate summaries and their lines: tests/pulse.luau)
checks += require("./ghosts") -- (👻 the bodies traded with rax on the web, and how a ghost is drawn: tests/ghosts.luau)
checks += require("./room") -- (🏠 one room: which server is home, and who moves: tests/room.luau)
checks += require("./gib") -- (🛍️ the Gib Shop: where it is, the way in by the ring, the door and the hole: tests/gib.luau)
checks += require("./auto") -- (🤖 the body that walks itself: tests/auto.luau)
checks += require("./glass") -- (🪞 the bowl's glass held to rax's answers, and its mirror's arithmetic: tests/glass.luau)
checks += require("./wings") -- (🦋 the butterfly-wing bag held to rax's answers: tests/wings.luau)
checks += require("./places") -- (🪨 the stones, the presses, the oil and the seats, held to rax's own places: tests/places.luau)
checks += require("./drone") -- (🎥 the room's cameras, and the stream camera's shots: tests/drone.luau)
checks += require("./notes") -- (🎼 a note struck by one player, heard in time by the others: tests/notes.luau)
checks += require("./raxball") -- (⚽ Raxball held to rax's own ball, stone and whole serves: tests/raxball.luau)
checks += require("./calls") -- (🎙️ the trick announcer: which line for which trick, and how he does not talk over himself: tests/calls.luau)
checks += require("./pad") -- (🎮 the pad's sticks held to rax's own answers, and what a screen shows ahead of the room: tests/pad.luau)
checks += require("./pads") -- (🎮 which pad is in the hand, and a PlayStation pad's own marks: tests/pads.luau)
checks += require("./livechat") -- (💬 the stream's comments for the camera: a line read, met once, checked together, and laid in rows: tests/livechat.luau)
checks += require("./harm") -- (🔫 what a round does to a body, held to rax's rule: tests/harm.luau)
checks += require("./rox") -- (🚀 Rocket Fight held to rax's own blasts, launcher, fights and board: tests/rox.luau)
print(checks .. " checks")
