-- The frame-rate summaries (src/client/Pulse.luau, src/server/Pulse.luau) with no Roblox objects:
-- `luau tests/pulse.luau`. → how many checks passed (tests/logic.luau adds them to its own).
local Count = require("../src/client/Pulse")
local Pulse = require("../src/server/Pulse")
local Tide = require("../src/shared/Tide")
local checks = 0
local function check(value, message) assert(value, message); checks += 1 end
local function near(a, b, by) return math.abs(a - b) < (by or 1e-9) end

-- The screen's half: a frame's bin, the bins' sums, and the tide's word.
check(Count.bin(1 / 60) == 34 and Count.bin(0.033) == 66 and Count.bin(0.0331) == 67 and Count.bin(0.0501) == 101, "a frame's bin is its half-milliseconds, rounded up")
check(Count.bin(0) == 1 and Count.bin(0.1) == 200 and Count.bin(0.1001) == 201 and Count.bin(9) == 201, "no frame is under the first bin or over the last")
local bins = table.create(Count.BINS, 0)
bins[Count.bin(1 / 60)] = 990
bins[Count.bin(0.040)] = 8
bins[Count.bin(0.060)] = 1
bins[Count.BINS] = 1
local frames, f33, f50, low = Count.sum(bins, 0.5)
check(frames == 1000 and f33 == 10 and f50 == 2, "the frames, those over 33 ms and those over 50 ms")
-- (The slowest ten: half a second, one of 59.75 ms, eight of 39.75 ms.)
check(near(low, 10 / (0.5 + 0.05975 + 8 * 0.03975), 1e-6), "the 1% low is the rate of the slowest hundredth")
bins = table.create(Count.BINS, 0)
bins[Count.bin(1 / 60)] = 50
frames, f33, f50, low = Count.sum(bins, 0)
check(frames == 50 and f33 == 0 and near(low, 1 / 0.01675, 1e-6), "of a few even frames, the low is their own rate")
check(select(1, Count.sum(table.create(Count.BINS, 0), 0)) == 0 and select(4, Count.sum(table.create(Count.BINS, 0), 0)) == 0, "no frames is no rate")
check(Count.tide(0, 2, Tide) == "dry" and Count.tide(0, 10, Tide) == "in" and Count.tide(0, 20, Tide) == "full" and Count.tide(0, 50, Tide) == "out" and Count.tide(0, 100, Tide) == "dry", "the tide's four words")
check(Count.tide(2, 6, Tide) == "oil-in" and Count.tide(6, 20, Tide) == "oil-full" and Count.tide(2, 100, Tide) == "dry" and Count.tide(3, 6, Tide) == "in", "every fourth wave is oil, while it is in the bowl")
local tides = {}
for _, word in Pulse.TIDES do tides[word] = true end
for age = 0, 198 do check(tides[Count.tide(2, age, Tide)] and tides[Count.tide(1, age, Tide)], "the room knows every word the screen has for the tide") end

-- The room's half. What a screen may send:
local function sent(with)
	local raw = { device = "PlayStation", secs = 30, frames = 1710, f33 = 40, f50 = 6, low = 38.26, worst = 31.04, w = 1920, h = 1080, q = 0,
		tide = "full", zombies = 7, heads = 0, scheme = "practice", view = "first" }
	for name, value in with or {} do raw[name] = if value == "none" then nil else value end
	return raw
end
local s = Pulse.check(sent())
check(s and s.mean == 57 and s.low == 38.3 and s.worst == 31 and s.device == "PlayStation", "a summary is taken, its mean worked out here, in tenths")
check(Pulse.check(sent({ low = 900, worst = 400 })).low == 57, "no low or worst second is over the mean")
check(Pulse.check(sent({ scheme = "dance" })).scheme == "other", "a scheme the room does not have is 'other'")
for name, bad in {
	device = { "Switch", "none", 4, "" }, tide = { "wet", "none", 2 }, view = { "second", "none" }, scheme = { "none", 7, string.rep("a", 33) },
	secs = { 4, 61, 0 / 0, "30", -30 }, frames = { 0, 1710.5, 1e9, math.huge, "none" }, f33 = { -1, 1711, 2.5 }, f50 = { 41, -1 },
	low = { -1, 0 / 0, math.huge, "38" }, worst = { -1, 0 / 0, 1001 }, w = { 10, 1e6, 1920.5 }, h = { 0, "none" }, q = { -1, 11, 2.5 },
	zombies = { -1, 1000, 1.5 }, heads = { 1000, "3" },
} do
	for _, value in bad do check(Pulse.check(sent({ [name] = value })) == nil, "refused: " .. name .. " " .. tostring(value)) end
end
check(Pulse.check(nil) == nil and Pulse.check("fast") == nil and Pulse.check(60) == nil and Pulse.check({}) == nil, "only a table of the right things is a summary")
check(Pulse.check(sent({ secs = 5, frames = 2401 })) == nil and Pulse.check(sent({ secs = 60, frames = 59, f33 = 0, f50 = 0 })) == nil, "no rate over 480 or under 1")

-- Bands, rooms and the analytics fields.
check(Pulse.band(12) == "under 20" and Pulse.band(20) == "20-29" and Pulse.band(44.9) == "30-44" and Pulse.band(59.9) == "45-59" and Pulse.band(60) == "60-89" and Pulse.band(119) == "90-119" and Pulse.band(240) == "120 up", "a rate's band")
check(Pulse.some(0) == 0 and Pulse.some(5) == 1 and Pulse.some(6) == 6 and Pulse.some(15) == 6 and Pulse.some(999) == 16, "a count's band")
check(Pulse.room(s, false) == "full+z7+h0+practice+first" and Pulse.room(s, true) == "full+z6+h0+practice+first", "the room as a word, with counts or bands")
check(Pulse.fell(s) and not Pulse.fell(Pulse.check(sent({ worst = 50 }))), "a summary fell if its worst second ran under three quarters of its mean")
local device, band, what = Pulse.fields(s)
check(device == "PlayStation" and band == "45-59" and what == "full crowd practice first", "the three fields of one that fell")
check(select(3, Pulse.fields(Pulse.check(sent({ worst = 50 })))) == "steady", "and of one that did not")

-- The sums and their line, there and back.
local sums = {}
Pulse.add(sums, s)
Pulse.add(sums, Pulse.check(sent({ frames = 1800, f33 = 0, f50 = 0, low = 55, worst = 54 })))
Pulse.add(sums, Pulse.check(sent({ zombies = 9 })))
Pulse.add(sums, Pulse.check(sent({ tide = "oil-in", view = "third", heads = 3, scheme = "flying-heads" })))
Pulse.add(sums, Pulse.check(sent({ device = "phone", frames = 900, f33 = 300, f50 = 20, low = 14.2, worst = 11, w = 844, h = 390, q = 3 })))
local line = Pulse.line(sums, 212, 1830000000, 1830000600)
check(line == "1 212 1830000000 1830000600; PlayStation 4 57.8 42.5 31.0 6930 120 18 3 full+z6+h0+practice+first 2 oil-in+z6+h1+flying-heads+third 1; phone 1 30.0 14.2 11.0 900 300 20 1 full+z6+h0+practice+first 1", "the line: " .. line)
local back = Pulse.read(line)
local ps, phone = back.devices.PlayStation, back.devices.phone
check(back.version == 212 and back.since == 1830000000 and back.at == 1830000600, "the line's head is read back")
check(ps.n == 4 and ps.mean == 57.8 and ps.low == 42.5 and ps.lowest == 31 and ps.frames == 6930 and ps.f33 == 120 and ps.f50 == 18 and ps.falls == 3, "a device's numbers are read back")
check(#ps.rooms == 2 and ps.rooms[1][1] == "full+z6+h0+practice+first" and ps.rooms[1][2] == 2 and phone.n == 1 and phone.rooms[1][2] == 1, "and the rooms it fell in")
check(not line:find("[^%w%.%-%+; ]"), "the line is numbers and the room's own words")
back = Pulse.read("1 9 5 6; PlayStation 1 60.0 50.0 40.0 1800 0 0 1 full+z0+h0+dance+first 1 @ada 2; Switch 1 60.0 50.0 40.0 1 0 0 0; phone x 1 1 1 1 1 1 1; Xbox 2 30.0 20.0 10.0 60 5 1 0")
check(#back.devices.PlayStation.rooms == 0 and back.devices.Switch == nil and back.devices.phone == nil and back.devices.Xbox.n == 2, "a word that is not the room's, another device and a bad number are left out")
for _, bad in { "", "hello", "2 9 5 6; phone 1 1.0 1.0 1.0 1 0 0 0", "1 9 5", string.rep("1 ", 1200), "\255\255" } do
	check(Pulse.read(bad) == nil, "no line read from: " .. bad:sub(1, 20))
end
check(Pulse.read(42) == nil and Pulse.read(nil) == nil, "only a string is a line")
-- No more rooms are counted for a device than ROOMS, whatever is sent.
local many = {}
for z = 0, 999, 1 do Pulse.add(many, Pulse.check(sent({ zombies = z, heads = z, tide = Pulse.TIDES[z % 7 + 1], scheme = Pulse.SCHEMES[z % 3 + 1], view = Pulse.VIEWS[z % 2 + 1] }))) end
check(many.PlayStation.kinds <= Pulse.ROOMS and many.PlayStation.n == 1000, "a device's rooms are bounded")

-- The owner's line, there and back, and carried on.
local kept = {}
for i = 1, 25 do table.insert(kept, Pulse.owned(1830000000 + i * 30, 212, s)) end
local own = Pulse.ownerLine(kept)
local read = Pulse.readOwner(own)
check(#read == Pulse.KEPT_OWNER and read[1].at == 1830000000 + 6 * 30 and read[20].at == 1830000000 + 25 * 30, "the owner's line keeps the last twenty, oldest first")
local one = read[20]
check(one.version == 212 and one.device == "PlayStation" and one.mean == 57 and one.low == 38.3 and one.worst == 31 and one.over33 == 23 and one.over50 == 4 and one.w == 1920 and one.h == 1080 and one.q == 0 and one.room == "full+z7+h0+practice+first", "each with its numbers and its room")
check(Pulse.ownerLine(read) == own, "what is read back writes the same line")
check(#own < 4000 and not own:find("[^%w%.%-%+; ]"), "it is numbers and the room's own words, and fits")
check(#Pulse.readOwner("1; 5 1 PlayStation 60.0 50.0 40.0 0 0 1920 1080 0 full+z0+h0+practice+first; 5 1 @ada 60.0 50.0 40.0 0 0 1 1 0 dry+z0+h0+practice+first; 6 1 phone 1 1 1") == 1, "a summary that is not whole is left out")
check(Pulse.readOwner("2; x") == nil and Pulse.readOwner(nil) == nil and #Pulse.readOwner("1") == 0, "another kind of line is not read")
for _, key in Pulse.KEYS do check(not key:find("[%./:]"), "an item is named by a word, not an address") end
print(checks .. " pulse checks")
return checks
