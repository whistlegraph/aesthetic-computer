-- The trick announcer (src/shared/Calls.luau) held to rax's own answers (tests/calls-cases.luau, made by calls.mjs
-- from rax/trick-calls.mjs, trick-voice.mjs and sfx.mjs), and his turn-taking, with no Roblox objects:
-- `luau tests/calls.luau`. → how many checks passed (tests/logic.luau adds them to its own).
local Calls = require("../src/shared/Calls")
local Cases = require("./calls-cases")
local checks = 0
local function check(value, message) assert(value, message); checks += 1 end

-- rax's numbers.
for kind, seconds in Cases.life do check(Calls.LIFE[kind] == seconds, "how long a " .. kind .. " may wait") end
for heat, volume in Cases.volume do check(Calls.VOLUME[heat] == volume, "how loud heat " .. heat - 1 .. " is") end
check(Calls.REF == Cases.ref and Calls.FAR == Cases.far and Calls.ROLLOFF == Cases.rolloff, "his distance law")
check(Calls.GAP == Cases.gap and Calls.REST == Cases.rest and Calls.MOST == Cases.most, "the breath, the rest and the highest count")
check(Calls.LEAST.bounce == Cases.least.bounce and Calls.LEAST.flip == Cases.least.flip, "the shortest run")

-- Which line for which trick.
for _, case in Cases.names do
	local name, count, base, key = table.unpack(case)
	local got, of = Calls.parts(name)
	if count == false then
		check(got == nil and Calls.trickKey(name) == nil, "not a trick he names: " .. name)
	else
		check(got == count and of == base and Calls.trickKey(name) == key, "named: " .. name)
	end
end
for _, case in Cases.keys do
	local key, kind, count, heat, text, game = table.unpack(case)
	local line = Calls.read(key)
	if kind == false then
		check(line == nil and Calls.text(key) == nil, "not a line: " .. key)
	else
		check(line ~= nil and line.kind == kind and line.count == count and line.heat == heat and (line.game or "") == game, "read: " .. key)
		check(Calls.text(key) == text, "said: " .. key)
	end
end
check(Calls.read(42) == nil and Calls.read(string.rep("n", 49)) == nil and Calls.parts(nil) == nil, "only a short string is a key")
check(Calls.countKey(7) == "n-7" and Calls.countKey(0) == nil and Calls.countKey(1000) == nil and Calls.countKey(2.5) == nil, "a count's key")
check(Calls.endKey("bounce", 7) == "e-bounce-7" and Calls.endKey("swim", 7) == nil, "a run's key")
check(Calls.sound("n-7", "bounce") == "vox-b-7" and Calls.sound("n-1", "bounce") == "vox-n-1" and Calls.sound("n-7", "flip") == "vox-n-7", "a bounce's count has the choir from the second")
check(Calls.sound("e-bounce-7", "bounce") == "vox-e-bounce-7" and Calls.sound("t-2x-backflip") == "vox-t-2x-backflip", "every other line is its key")

-- On the wire and back.
for _, call in { { kind = "count", game = "bounce", key = "n-1" }, { kind = "count", game = "bounce", key = "n-999" }, { kind = "count", game = "flip", key = "n-2" },
	{ kind = "trick", key = "t-backflip" }, { kind = "trick", key = "t-3x-gainer-layout" }, { kind = "trick", key = "t-self-bop" }, { kind = "trick", key = "t-2x-360-shove-it" },
	{ kind = "end", game = "bounce", key = "e-bounce-2" }, { kind = "end", game = "bounce", key = "best" }, { kind = "end", game = "flip", key = "record" } } do
	local back = Calls.unpack(Calls.pack(call))
	check(back ~= nil and back.kind == call.kind and back.game == call.game and back.key == call.key, "there and back: " .. call.key)
end
check(Calls.pack({ kind = "end", game = "flip", key = "e-flip-3" }) == nil and Calls.pack({ kind = "count", key = "nonsense" }) == nil, "a flip's run is not summed up, and only a line is sent")
for _, bad in { { 0, 1, 0 }, { 7, 1, 0 }, { 1, 0, 0 }, { 1, 1000, 0 }, { 1, 2.5, 0 }, { 2, 1, 0 }, { 3, 1, 0 }, { 3, 1, 99 }, { 3, 2, 1 }, { 3, 0, 14 }, { 4, 1, 0 }, { 5, 3, 0 }, { 6, 0, 0 }, { "1", 1, 0 } } do
	check(Calls.unpack(bad[1], bad[2], bad[3]) == nil, "not a call: " .. tostring(bad[1]) .. " " .. tostring(bad[2]) .. " " .. tostring(bad[3]))
end

-- This screen's own body, watched.
local w = Calls.watch()
check(Calls.turns(w, 0) == nil and Calls.turns(w, 1) == nil and Calls.turns(w, 2) == "n-2" and Calls.turns(w, 2) == nil and Calls.turns(w, 3) == "n-3", "an air's turns are counted from the second, once each")
check(Calls.turns(w, 0) == nil and Calls.turns(w, 2) == "n-2", "and again in the next air")
check(Calls.named(w, "backflip", 10) == "t-backflip" and Calls.named(w, "backflip", 14) == nil, "a plain trick is not named again at once")
check(Calls.named(w, "backflip", 21.9) == nil and Calls.named(w, "backflip", 29.9) == "t-backflip", "and is, 8 s after it was last done")
check(Calls.named(w, "double backflip", 30) == "t-2x-backflip" and Calls.named(w, "frontflip", 30) == "t-frontflip", "a linked trick, and another trick, are named")
check(Calls.named(w, "self bop", 31) == "t-self-bop" and Calls.named(w, "self bop", 31.1) == "t-self-bop", "a self bop always is")
check(Calls.named(w, "moonwalk", 32) == nil, "what rax does not award is not named")
check(Calls.ended("bounce", 5, false) == "e-bounce-5" and Calls.ended("bounce", 5, true) == nil and Calls.ended("bounce", 1, false) == nil and Calls.ended("flip", 3, false) == nil, "a run of bounces is summed up, unless only its clean ones count")
check(Calls.placed(true, true) == "record" and Calls.placed(true, false) == "best" and Calls.placed(false, false) == nil and Calls.placed(false, true) == nil, "a best, a record, or neither")

-- Which voice.
check(Calls.route({ kind = "count", game = "bounce" }, false, false) == "mat" and Calls.route({ kind = "trick" }, true, false) == "mat", "the cloth's rim says a bounce's line, and any line of a body on the cloth")
check(Calls.route({ kind = "trick" }, false, true) == "body" and Calls.route({ kind = "count", game = "flip" }, false, false) == "body", "a trick away from it is said from its body")
check(Calls.route({ kind = "count", game = "flip" }, false, true) == nil, "but no count of another's while this screen's own run is on")

-- Not talking over himself. A stand-in voice: what was played, when, and whether it was cut.
local heard = {}
local function play(line, where)
	local said = { key = line.key, sound = line.sound, where = where, cut = false }
	table.insert(heard, said)
	return { stop = function() said.cut = true end }, 0.4, 0.3
end
local function keys(from)
	local out = {}
	for i = from or 1, #heard do table.insert(out, heard[i].key) end
	return table.concat(out, " ")
end
local function count(n, body, game) return { kind = "count", game = game or "bounce", key = "n-" .. n, body = body } end

-- rax/test/trampoline-speaker.test.mjs: the rim speaks the displayed rebound through a broken streak.
local mat = Calls.voice("me")
for _, ride in { { 0, 2 }, { 3, 3 }, { 6, 4 }, { 6.5, 4 } } do
	Calls.bounce(mat, ride[2], ride[1], "rim")
	Calls.frame(mat, ride[1], play)
end
check(keys() == "n-2 n-3 n-4" and heard[3].sound == "vox-b-4" and heard[3].where == "rim", "each count once, as a bounce's, from the rim")
check(mat.run.said == true, "and the run knows its count was said")

-- One line at a time to a body, in order, a breath apart.
heard = {}
local body = Calls.voice(nil)
Calls.hear(body, { kind = "trick", key = "t-backflip", body = 7 }, 0)
Calls.hear(body, { kind = "end", game = "flip", key = "best", body = 7 }, 0)
Calls.frame(body, 0, play)
Calls.frame(body, 0.2, play)
check(keys() == "t-backflip", "the second line waits for the first")
Calls.frame(body, 0.41, play)
check(keys() == "t-backflip", "and for the breath after it")
Calls.frame(body, 0.43, play)
check(keys() == "t-backflip best", "then it is said")
-- Another body's line does not wait for this one's.
Calls.hear(body, { kind = "trick", key = "t-gainer", body = 8 }, 0.5)
Calls.frame(body, 0.5, play)
check(keys() == "t-backflip best t-gainer", "each body has a voice of its own")

-- A line that waits too long is not said; a new count takes the place of one still waiting.
heard = {}
body = Calls.voice(nil)
Calls.hear(body, { kind = "trick", key = "t-5x-flip", body = 7 }, 0)
Calls.frame(body, 0, play)
Calls.hear(body, count(2, 7, "flip"), 0.05)
Calls.hear(body, count(3, 7, "flip"), 0.1)
Calls.frame(body, 0.45, play)
check(keys() == "t-5x-flip n-3", "the newer count is the one said")
Calls.hear(body, { kind = "trick", key = "t-kickflip", body = 7 }, 0.5)
Calls.frame(body, 0.5, play)
Calls.frame(body, 0.5 + 1.51, function() error("a trick 1.5 s old is not said") end)
Calls.hear(body, count(4, 7, "flip"), 3)
Calls.frame(body, 3.81, function() error("a count 0.8 s old is not said") end)
Calls.hear(body, { kind = "end", game = "flip", key = "record", body = 7 }, 5)
Calls.frame(body, 9.1, play)
check(keys() == "t-5x-flip n-3 record", "a record may wait 4.2 s")
check(next(body.seats) ~= nil, "a body that is being spoken of is kept")
Calls.frame(body, 20, play)
check(next(body.seats) == nil, "and is let go when nothing is left to say of it")

-- A title with no such sound: the line is dropped and the next is said.
heard = {}
body = Calls.voice(nil)
Calls.hear(body, { kind = "trick", key = "t-12x-backflip", body = 7 }, 0)
Calls.hear(body, { kind = "end", game = "flip", key = "best", body = 7 }, 0)
Calls.frame(body, 0, function() return nil end)
Calls.frame(body, 0.01, play)
check(keys() == "best", "a line with no sound is passed over")

-- The rider hears one number: their own.
heard = {}
mat = Calls.voice("me")
Calls.hear(mat, count(5, "other"), 0, "rim")
Calls.hear(mat, { kind = "end", game = "bounce", key = "e-bounce-9", body = "third" }, 0, "rim")
Calls.hear(mat, { kind = "trick", key = "t-backflip", body = "me" }, 0, "rim")
Calls.frame(mat, 0, play)
check(#heard == 3 and not (heard[1].cut or heard[2].cut or heard[3].cut), "before a run, the cloth says everyone's lines, each body's in its own voice")
Calls.hear(mat, count(1, "me"), 0.1, "rim")
Calls.frame(mat, 0.1, play)
check(#heard == 3, "word of this screen's own count come back from the room is never said")
Calls.bounce(mat, 1, 0.2, "rim")
check(heard[1].cut and heard[2].cut and heard[3].cut, "the rider's first count stops the counts, the bounce lines and what was said of them")
Calls.frame(mat, 0.2, play)
check(keys(4) == "n-1" and heard[4].sound == "vox-n-1", "and is said at once")
Calls.hear(mat, count(6, "other"), 0.3, "rim")
Calls.hear(mat, { kind = "end", game = "bounce", key = "e-bounce-6", body = "other" }, 0.3, "rim")
Calls.hear(mat, count(2, "me", "flip"), 0.3, "rim")
Calls.hear(mat, { kind = "trick", key = "t-frontflip", body = "other" }, 0.3, "rim")
Calls.frame(mat, 0.3, play)
check(keys(5) == "t-frontflip", "in a run: no one else's counts or bounce lines, nor the turns of the rider's own air; a trick's name is")
-- The rider's own best after a broken streak waits for the run to be over.
Calls.hear(mat, { kind = "end", game = "bounce", key = "best", body = "me" }, 1, "rim")
Calls.frame(mat, 1, play)
check(#heard == 5, "a bounce line of the rider's own is held while the run goes on")
Calls.bounce(mat, 0, 1.5, "rim")
Calls.frame(mat, 1.5, play)
check(keys(6) == "best", "and said when it is over")
-- A count that did not rise is not said again (a broken streak shows the same number, or a lower one).
heard = {}
mat = Calls.voice("me")
Calls.bounce(mat, 3, 0, "rim")
Calls.frame(mat, 0, play)
Calls.bounce(mat, 2, 1, "rim")
Calls.frame(mat, 1, play)
Calls.bounce(mat, 3, 2, "rim")
Calls.frame(mat, 2, play)
Calls.bounce(mat, 4, 3, "rim")
Calls.frame(mat, 3, play)
check(keys() == "n-3 n-4", "only a count higher than the run has had is said")
-- The next count is not kept waiting by the silence at the end of the last take (0.3 s heard of 0.4).
heard = {}
mat = Calls.voice("me")
Calls.bounce(mat, 1, 0, "rim")
Calls.frame(mat, 0, play)
Calls.bounce(mat, 2, 0.1, "rim")
check(heard[1].cut, "a new count cuts the last")
Calls.frame(mat, 0.1, play)
check(keys() == "n-1 n-2", "and is said at once")
Calls.clear(mat)
check(heard[2].cut and mat.run == nil and next(mat.seats) == nil, "cleared: every voice stopped")
return checks
