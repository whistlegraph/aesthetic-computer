-- One room (src/server/Room.luau), with no Roblox objects: `luau tests/room.luau`.
local Room = require("../src/server/Room")
local checks = 0
local function check(value, message) assert(value, message); checks += 1 end
local function r(build, people, id, kind) return { build = build, people = people, kind = kind or "job", id = id } end

local got = Room.read("59 3 job abc-12")
check(got and got.build == 59 and got.people == 3 and got.kind == "job" and got.id == "abc-12", "a line is read")
check(Room.read(Room.line(r(59, 3, "abc", "own"))).kind == "own", "a line is read back")
for _, bad in { "", "59 3 abc", "59 3 web abc", "x 3 job abc", "59 3 job a b", "59 3 job abc;", 12 } do check(Room.read(bad) == nil, "not a line") end

local me = r(59, 1, "m")
check(Room.pick({}, me, 24) == nil and Room.pick({ me }, me, 24) == nil, "alone in the list, stay")
check(Room.pick({ r(59, 3, "z") }, me, 24).id == "z", "the fuller room is home")
check(Room.pick({ r(59, 1, "a") }, me, 24).id == "a", "level, the lower name is home")
check(Room.pick({ r(59, 1, "z") }, me, 24) == nil, "level, and mine is the lower name: stay")
check(Room.pick({ r(60, 1, "z") }, me, 24).id == "z", "the newer build is home whatever its count")
check(Room.pick({ r(58, 20, "a") }, me, 24) == nil, "never back to an older build")
check(Room.pick({ r(59, 24, "a") }, me, 24) == nil and Room.pick({ r(59, 23, "a") }, me, 24).id == "a", "only where everybody fits")
check(Room.pick({ r(59, 0, "a") }, me, 24) == nil, "never to an empty room")
check(Room.pick({ r(59, 24, "a"), r(59, 5, "b"), r(59, 9, "c") }, me, 24).id == "c", "the fullest that fits")
-- two servers with the same list never choose each other
local a, b = r(59, 2, "a"), r(59, 2, "b")
check(Room.pick({ a, b }, a, 24) == nil and Room.pick({ a, b }, b, 24).id == "a", "one of two stays")
return checks
