-- 👻 The bodies traded with rax on the web (src/server/Ghosts.luau, src/client/Ghosts.luau) with no
-- Roblox objects: `luau tests/ghosts.luau`. → how many checks passed (tests/logic.luau adds them to its own).
-- The numbers a ghost is drawn at are rax's own: its Shades (rax/ghosts.mjs), run in node over the same rows.
local Room = require("../src/server/Ghosts")
local Screen = require("../src/client/Ghosts")
local checks = 0
local function check(value, message) assert(value, message); checks += 1 end
local function near(a, b, by) return math.abs(a - b) < (by or 1e-9) end
local function same(a, b)
	if #a ~= #b then return false end
	for i = 1, #a do
		if a[i] ~= b[i] then return false end
	end
	return true
end

-- The yaw: 0 looks along rax +z, which is this room's -Z, and 90 along +x (world.mjs:1590-1594).
check(Room.yaw(0, -1) == 0 and Room.yaw(1, 0) == 90 and Room.yaw(0, 1) == 180 and Room.yaw(-1, 0) == 270, "the four winds")
check(Room.yaw(-0.001, -1) == 0 and Room.yaw(-0.02, -1) == 359 and Room.yaw(0.7071, -0.7071) == 45, "a whole degree from 0 to 359")
-- And back: a ghost at that yaw looks the way the body did. A turn of t about Y looks along (-sin t, -cos t).
for _, wind in { { 0, -1 }, { 1, 0 }, { 0, 1 }, { -1, 0 }, { 0.6, -0.8 } } do
	local _, _, _, turn = Screen.place(0, 0, 0, Room.yaw(wind[1], wind[2]))
	check(near(-math.sin(turn), wind[1], 0.01) and near(-math.cos(turn), wind[2], 0.01), "a yaw there and back")
end

-- A body: the feet, in metres, z the other way. A root 10 studs up whose middle is 3 over its feet.
local body = Room.body(7, 10, 10, -20, 5, -2, 30, 1, 0, 3)
check(same(body, { 7, 3, 2.1, 6, 1.5, -0.6, -9, 90 }), "studs to rax's metres at the feet, z turned about")
local X, Y, Z = Screen.place(body[2], body[3], body[4], body[8])
check(near(X, 10) and near(Y, 7) and near(Z, -20), "and back to studs")
check(Room.body(0, 0, 0, 0, 9999, -9999, 9999, 0, -1, 0)[5] == 200 and Room.body(0, 0, 0, 0, 9999, -9999, 9999, 0, -1, 0)[6] == -200 and Room.body(0, 0, 0, 0, 0, 0, 9999, 0, -1, 0)[7] == -200, "a speed past rax's is held at it")
check(Room.body(0, -2400, 1500, 0, 0, 0, 0, 0, -1, 3) == nil and Room.body(0, 0, 0, 1700, 0, 0, 0, 0, -1, 3) == nil, "the Gib Shop's far room is out of the world")
check(Room.body(0, 0 / 0, 0, 0, 0, 0, 0, 0, -1, 3) == nil and Room.body(0, 0, 0, 0, math.huge, 0, 0, 0, -1, 3) == nil, "nor is a number that is none")
check(Room.body(3, 0, 3, 0, 0, 0, 0, 0, -1, 3)[3] == 0 and tostring(Room.body(3, 0, 3, -0.001, 0, 0, 0, 0, -1, 3)[4]) == "0", "the court is 0, and no -0")

-- The post (ghosts.mjs:53-68 readPost: node reads this very text back as the same bodies).
local two = { { 3, 1.234, -0.006, 2, 3.456, 0, -4, 450.4 }, { 0, -499.99, 0, 500, -200, 0.5, 199.99, 359 } }
check(Room.post("0a1b2c3d", 1798845146070, two) == '{"server":"0a1b2c3d","at":1798845146070,"bodies":[[3,1.23,-0.01,2,3.46,0,-4,90],[0,-499.99,0,500,-200,0.5,199.99,359]]}', "a post, to the centimetre")
check(Room.post("0a1b2c3d", 5, {}) == '{"server":"0a1b2c3d","at":5,"bodies":[]}', "an empty room is a post")
local function row(slot) return { slot, 1, 0, 2, 3, 0, -4, 90 } end
local function many(n)
	local list = {}
	for i = 1, n do list[i] = { i - 1, -499.99, -499.99, -499.99, -199.99, -199.99, -199.99, 359 } end
	return list
end
local full = Room.post("ffffffff", 1798845146070, many(64))
check(full ~= nil and #full <= Room.POST and #full < 5000, "64 bodies are a post, under 5,000 bytes")
check(Room.post("ffffffff", 1, many(65)) == nil, "65 are none")
for _, bad in { "0A1B2C3D", "0a1b2c3", "0a1b2c3d0", "studio", "", "0a1b2c3g" } do
	check(Room.post(bad, 1, { row(0) }) == nil, "not a server's name: " .. bad)
end
check(Room.post(nil, 1, {}) == nil and Room.post("0a1b2c3d", -1, {}) == nil and Room.post("0a1b2c3d", 0 / 0, {}) == nil and Room.post("0a1b2c3d", "1", {}) == nil, "a name and a time, or no post")
check(Room.name(0, 0) == "00000000" and Room.name(65535, 2748) == "ffff0abc" and Room.post(Room.name(12, 40000), 1, {}) ~= nil, "eight lowercase hex")

-- Bodies are read whole or not at all, going out and coming in (ghosts.test.mjs: the same wrongs).
local wrong = {
	["a slot twice"] = { row(1), row(1) },
	["a slot that is not whole"] = { row(1.5) },
	["a slot past 255"] = { row(256) },
	["a slot under nothing"] = { row(-1) },
	["a short body"] = { { 0, 1, 2, 3 } },
	["a long body"] = { { 0, 1, 0, 2, 3, 0, -4, 90, 7 } },
	["a name in a body"] = { { 0, 1, 0, 2, 3, 0, -4, "@ada" } },
	["a number as text"] = { { 0, "1", 0, 2, 3, 0, -4, 90 } },
	["a name beside the numbers"] = { { 0, 1, 0, 2, 3, 0, -4, 90, name = "ada" } },
	["a name in place of one"] = { { 0, 1, 0, 2, 3, 0, -4, name = "ada" } },
	["a hole"] = { { 0, 1, 0, nil, 3, 0, -4, 90 } },
	["a place out of the world"] = { { 0, 501, 0, 2, 3, 0, -4, 90 } },
	["a height out of it"] = { { 0, 1, -501, 2, 3, 0, -4, 90 } },
	["a speed no body has"] = { { 0, 1, 0, 2, 3, 201, -4, 90 } },
	["a number that is none"] = { { 0, 1, 0, 2, 0 / 0, 0, -4, 90 } },
	["one without end"] = { { 0, 1, 0, 2, 3, 0, -math.huge, 90 } },
	["a body that is not a list"] = { "body" },
	["a word among the bodies"] = { row(0), name = "ada" },
	["one good and one bad"] = { row(0), { 1, 2 } },
}
for why, bad in wrong do
	check(Room.bodies(bad) == nil and Room.post("0a1b2c3d", 1, bad) == nil and Room.read({ at = 1, bodies = bad }) == nil, why)
end
check(Room.bodies(many(65)) == nil and Room.bodies("bodies") == nil and Room.bodies(nil) == nil, "too many, or no list")
check(same(Room.read({ at = 1798845146070, bodies = { { 3, 1.234, -0.006, 2, 3.456, 0, -4, 450.4 } } })[1], { 3, 1.23, -0.01, 2, 3.46, 0, -4, 90 }), "an answer's bodies, to the centimetre and the whole degree")
check(Room.read({ at = 1, bodies = { { 0, 0, 0, 0, 0, 0, 0, -0.2 } } })[1][8] == 0 and #Room.read({ at = 1, bodies = {} }) == 0, "a yaw just under 0 is 0, and nobody is an answer")
for _, bad in { false, 42, "bodies", {}, { bodies = {} }, { at = "1", bodies = {} }, { at = -1, bodies = {} }, { at = 0 / 0, bodies = {} }, { at = 1 }, { at = 1, bodies = "none" }, { at = 1, error = "Not the secret" } } do
	check(Room.read(bad) == nil, "not an answer")
end
check(Room.read(nil) == nil, "nothing is not an answer")

-- A slot: the lowest nobody has, and one given back lies unused for 2 s.
local slots = Room.slots()
local ada, bo, cy, di = {}, {}, {}, {}
check(slots.take(ada, 0) == 0 and slots.take(bo, 0) == 1 and slots.take(ada, 5) == 0, "a slot each, kept")
slots.give(ada, 10)
check(slots.take(cy, 10.5) == 2 and slots.take(di, 11.99) == 3, "one just given back is not given again")
slots.give(di, 12)
check(slots.take(di, 12) == 0, "after 2 s it is")
slots.give(ada, 12)
local crowd = Room.slots()
for i = 0, 255 do check(crowd.take({}, 0) == i, "slot " .. i) end
check(crowd.take({}, 0) == nil, "and no 257th")

-- The waits, and when the screens are told.
check(Room.wait(0.25, true) == 0.25 and Room.wait(30, true) == 0.25, "four a second while it works")
local wait, waits = 0.25, {}
for _ = 1, 9 do
	wait = Room.wait(wait, false)
	table.insert(waits, wait)
end
check(same(waits, { 0.5, 1, 2, 4, 8, 16, 30, 30, 30 }), "each failure doubles the wait, to 30 s")
local still, moving = { { 0, 1, 0, 2, 0, 0, 0, 90 } }, { { 0, 1, 0, 2, 3, 0, 0, 90 } }
check(Room.tell(nil, {}, 0) and not Room.tell({}, {}, 99) and Room.tell(still, {}, 0), "an empty room is told once")
check(Room.tell(nil, still, 0) and Room.tell({}, still, 0) and not Room.tell(still, { { 0, 1, 0, 2, 0, 0, 0, 90 } }, 0.25), "the still are not told again at once")
check(Room.tell(still, { { 0, 1, 0, 2, 0, 0, 0, 91 } }, 0.25) and Room.tell(still, { { 1, 1, 0, 2, 0, 0, 0, 90 } }, 0.25) and Room.tell(still, still, 1), "but when they turn, change, or a second has gone")
check(Room.tell(moving, moving, 0.25), "and the moving each time")

-- What the screens get: 27 bytes a body, and the same numbers out of them.
local packed = Room.pack({ { 255, -499.99, 0.5, 500, -200, 12.25, 199.99, 359 }, { 0, 0, 0, 0, 0, 0, 0, 0 } })
check(buffer.len(packed) == 54 and Room.ROW == Screen.ROW, "27 bytes each")
local rows = Screen.unpack(packed)
check(#rows == 2 and rows[1][1] == 255 and near(rows[1][2], -499.99, 1e-4) and rows[1][3] == 0.5 and rows[1][4] == 500 and rows[1][5] == -200 and rows[1][6] == 12.25 and near(rows[1][7], 199.99, 1e-4) and rows[1][8] == 359, "read back")
check(#Screen.unpack(Room.pack({})) == 0 and #Screen.unpack(Room.pack(many(64))) == 64, "nobody, and a full room")
check(Screen.unpack(buffer.create(26)) == nil and Screen.unpack(buffer.create(65 * 27)) == nil and Screen.unpack("rows") == nil and Screen.unpack(nil) == nil, "not whole bodies, too many, or no bytes")
local nan = buffer.create(27)
buffer.writef32(nan, 5, 0 / 0)
check(Screen.unpack(nan) == nil, "nor a number that is none")

-- Ahead (ghosts.test.mjs 'a body is drawn ahead along its velocity by its age').
local function ahead(...) return { Screen.ahead(...) } end
check(near(ahead(1, 0, 2, 3, 0, -4, 0.1)[1], 1.3) and near(ahead(1, 0, 2, 3, 0, -4, 0.1)[3], 1.6), "ahead by its age")
check(same(ahead(1, 0, 2, 3, 0, -4, -5), { 1, 0, 2 }) and near(ahead(0, 0, 0, 10, 0, 0, 3)[1], 4), "a clock that ran backwards moves nothing, and 0.4 s is the farthest")
check(ahead(0, 1, 0, 0, 5, 0, 0.2)[2] == 2 and ahead(0, 1, 0, 0, -5, 0, 0.2)[2] == 1, "a rising body rises, and a falling one waits")

-- The easing, against rax's Shades in node: take([[7,0,0,0,10,0,0,0,0]], 1000), shown at 1000 and
-- 1016 ms; take([[7,20,1,-3,0,5,-2,350,0]], 1116), shown at 1132, 1148, 1500 and 3115 ms; gone at 3116.
local shades = Screen.shades()
check(#shades.shown(0) == 0, "nobody yet")
local function at(ms, x, y, z, yaw)
	local shown = shades.shown(ms / 1000)
	if x == nil then return #shown == 0 end
	local s = shown[1].shown
	return #shown == 1 and shown[1].id == 7 and near(s[1], x, 1e-9) and near(s[2], y, 1e-9) and near(s[3], z, 1e-9) and near(s[4], yaw, 1e-9)
end
shades.take({ { 7, 0, 0, 0, 10, 0, 0, 0 } }, 1)
check(at(1000, 1, 0, 0, 0), "it starts where it should be: ahead by the allowance")
check(at(1016, 1.0321095785009016, 0, 0, 0), "and eases on")
shades.take({ { 7, 20, 1, -3, 0, 5, -2, 350 } }, 1.116)
check(at(1132, 16.261264054812848, 1.2685682771184612, -2.5949447288904217, 351.9710868536806), "toward a new sample, not onto it, turning the short way")
check(at(1148, 17.011571775601155, 1.3471226998285109, -2.7292139960725157, 351.57551955330337), "a frame on")
check(at(1500, 19.90975728707775, 2.9500874304166746, -3.7676650644761494, 350.04757656804054), "a long frame is eased as a quarter second")
check(at(3115, 19.997274906196818, 2.9984927709986993, -3.79902356955405, 350.001436687867), "held just under 2 s")
check(at(3116), "and gone at 2 s unheard")
shades.take({ { 7, 5, 0, 0, 0, 0, 0, 10 }, { 9, 1, 0, 0, 0, 0, 0, 0 } }, 4)
check(#shades.shown(4) == 2 and at(4000) == false, "back, it starts afresh, and another with it")
shades.take({ { 9, 1, 0, 0, 0, 0, 0, 0 } }, 4.1)
local left = shades.shown(4.1)
check(#left == 1 and left[1].id == 9, "one who is not among the rows has left")
shades.take({}, 4.2)
check(#shades.shown(4.2) == 0, "and nobody is nobody")

-- The head is rax's (view.mjs:3177-3191): twelve edges, ten more round its middle, a visor and two eyes.
local bars, pale = Screen.head(), 0
for _, bar in bars do
	if bar[7] == "dfe6f5" then pale += 1 end
end
check(#bars == 26 and pale == 22 and bars[23][7] == "8b90a0" and bars[26][7] == "51e3ee", "26 bars")
check(near(bars[1][4], 0.182) and near(bars[1][5], 0.012) and near(bars[1][2], -0.105) and near(bars[1][3], -0.115), "the first edge, as rax has it")
check(Screen.EYE == 1.7 and Screen.BODY.y == 0.9 and Screen.BODY.h == 1.8 and Screen.BODY.w == 0.5 and Screen.BODY.d == 0.3, "the eye's height and the body that casts (ghosts.mjs:176)")
return checks
