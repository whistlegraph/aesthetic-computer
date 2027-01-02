-- 🎙️ rax's trick announcer, Pruttivox: what he says of a trick and when (rax/trick-calls.mjs, trick-voice.mjs,
-- trampoline-clock.mjs trampolineSpeaker, client.mjs:6065). No Roblox objects: `luau tests/calls.luau`.
--
-- What is said. Each line has a key, and only these keys are lines (trick-calls.mjs:113):
--   n-7              a count, "Seven!!": each bounce of a run on the cloth from the first, and the turns of one
--                    air from the second (trick-calls.mjs:196)
--   t-backflip       a landed trick by its name; t-2x-… "Double …!", t-3x-… "Triple …!", t-5x-… "Five …s!!"
--                    (trick-calls.mjs:96 SAID, :139)
--   e-bounce-7       a run of bounces summed up as it ends, "Seven bounces!!", two or more (trick-calls.mjs:266).
--                    Not said when only its clean bounces are counted (:206 cleanOnly), and never of flips: a
--                    flip's landing was just named
--   best, record     "New best!!", "NEW RECORD!!!", after a run the room has placed (trick-calls.mjs:269)
-- He is more worked up the higher the count, 0 to 3: from 3, from 5, from 8 (trick-calls.mjs:84 callHeat), and
-- louder with it: 0.3, 0.33, 0.37, 0.41 (trick-voice.mjs:11). A named trick is level unless it was linked.
-- The same plain trick is not named again inside 8 s; a self bop and a linked trick always are (trick-calls.mjs:201).
--
-- Who hears it. Everyone in the room, from where it is (server.mjs:877 tells every screen; sfx.mjs:1659 speech,
-- full at 6 m and fading by the inverse law, rolloff 1.2): a bounce's lines, and any line of a body on the
-- cloth, from the cloth's rim on the listener's side (trampoline-clock.mjs:92); every other line from the body
-- that did the trick (client.mjs:6069).
--
-- How he does not talk over himself (trick-voice.mjs trickVoice). There is one voice to a body, at the cloth
-- and away from it, and each says one line at a time:
--   a line waits its turn no longer than its kind may: a count 0.8 s, a trick 1.5 s, a run summed up 2.6 s,
--     a best or a record 4.2 s (:9 LIFE). Then it is not said
--   a new count takes the place of one still waiting (:62)
--   the next line begins 0.02 s after the last has ended (:186); a rider's own count gives way sooner, at its
--     last sound and not at the take's end (ball-calls.mjs:60)
--   a rider hears one number: their own. Their new count stops what the cloth's voice is saying of them, and
--     every count and bounce line of anyone's (:122); while their run goes on no one else's counts and bounce
--     lines are taken (:80, :81), nor the turns of their own air (:80), and a bounce line already waiting is
--     held until the run is over (:151)
--   a rider's own count is said on the screen that throws it, from the flight it sees, never from word of it
--     come back from the room (:76)
--
-- Not here, and rax has them: the math explained between counts (trick-calls.mjs:34 lessons: the room's cloth
-- shows no sum beside its count), the alphabet cloth, the switch that mutes the rim (client.mjs:826, K), and
-- his silence under other speech (client.mjs:4959 `available`: the room has no other spoken voice to wait for).
-- And the sung take's wait (trick-voice.mjs:10 SING) has nothing to wait for: a title's sound is sung already.
local Calls = {}
Calls.MOST = 999 -- (trick-calls.mjs:19)
Calls.LEAST = { bounce = 2, flip = 2 } -- (trick-calls.mjs:15)
Calls.LIFE = { count = 0.8, trick = 1.5, ["end"] = 2.6, best = 4.2, record = 4.2 } -- seconds (trick-voice.mjs:9)
Calls.VOLUME = { 0.3, 0.33, 0.37, 0.41 } -- by heat, 0 first (trick-voice.mjs:11)
Calls.REF, Calls.FAR, Calls.ROLLOFF = 6, 80, 1.2 -- metres (trick-voice.mjs:181, sfx.mjs:1668)
Calls.GAP, Calls.REST = 0.02, 8 -- seconds (trick-voice.mjs:186, trick-calls.mjs:201)

function Calls.heat(n) return if n >= 8 then 3 elseif n >= 5 then 2 elseif n >= 3 then 1 else 0 end

local ONES = { [0] = "zero", "one", "two", "three", "four", "five", "six", "seven", "eight", "nine", "ten", "eleven", "twelve",
	"thirteen", "fourteen", "fifteen", "sixteen", "seventeen", "eighteen", "nineteen" }
local TENS = { "", "twenty", "thirty", "forty", "fifty", "sixty", "seventy", "eighty", "ninety" }
function Calls.words(n)
	if type(n) ~= "number" or n % 1 ~= 0 or n < 0 or n > Calls.MOST then return nil end
	if n < 20 then return ONES[n] end
	if n < 100 then return TENS[n // 10] .. (if n % 10 > 0 then " " .. ONES[n % 10] else "") end
	return ONES[n // 100] .. " hundred" .. (if n % 100 > 0 then " " .. Calls.words(n % 100) else "")
end

-- The tricks the game awards, and each as it is said (trick-calls.mjs:96). Their order is the wire's.
local BASES, SAID, REPEATS = {}, {}, {}
for _, pair in { { "self bop" }, { "slide" }, { "wall run" }, { "wall jump" }, { "double jump" }, { "triple jump" }, { "180", "one eighty" }, { "360", "three sixty" }, { "side dash" },
	{ "kickflip" }, { "heelflip" }, { "360 shove-it", "three sixty shove it" }, { "360 flip", "three sixty flip" } } do
	table.insert(BASES, pair[1])
	SAID[pair[1]] = pair[2] or pair[1]
end
for _, flip in { "backflip", "frontflip", "sideflip", "gainer", "flip" } do
	for _, open in { "", " full twist", " layout" } do
		table.insert(BASES, flip .. open)
		SAID[flip .. open], REPEATS[flip .. open] = flip .. open, true
	end
end
for _, board in { "kickflip", "heelflip", "360 shove-it", "360 flip" } do REPEATS[board] = true end
local function slug(name) return (name:gsub("[^a-z0-9]+", "-")) end
local BY_SLUG, NUMBER = {}, {}
for i, base in BASES do BY_SLUG[slug(base)], NUMBER[base] = base, i end
Calls.BASES = BASES

-- An award's name → how many it was, and of what: "triple backflip layout", "5x flip" and a board's
-- "2x kickflip" read the same way. nil: not a trick he can name. (trick-calls.mjs:105 awardParts)
function Calls.parts(name)
	if type(name) ~= "string" then return nil end
	local text = name:lower():gsub("×", "x", 1):match("^%s*(.-)%s*$")
	if SAID[text] then return 1, text end -- ("double jump" is its own trick)
	local count, base = nil, nil
	if text:sub(1, 7) == "double " then count, base = 2, text:sub(8)
	elseif text:sub(1, 7) == "triple " then count, base = 3, text:sub(8)
	else
		local digits, rest = text:match("^(%d%d?%d?)x (.+)$")
		if digits then count, base = tonumber(digits), rest end
	end
	if not count or base == "" or not REPEATS[base] or count < 2 or count > Calls.MOST then return nil end
	return count, base
end

local function whole(n) return type(n) == "number" and n % 1 == 0 and n >= 1 and n <= Calls.MOST end
function Calls.countKey(n) return if whole(n) then "n-" .. n else nil end
function Calls.endKey(game, n) return if Calls.LEAST[game] and whole(n) then "e-" .. game .. "-" .. n else nil end
function Calls.trickKey(name)
	local count, base = Calls.parts(name)
	return if count then "t-" .. (if count > 1 then count .. "x-" else "") .. slug(base) else nil
end

local GAME_WORDS = { bounce = { "bounce", "bounces" }, flip = { "flip", "flips" } }
-- A key, read back. → { kind, count, heat, words, game, base } or nil for anything that is not a line. (trick-calls.mjs:125 readKey)
function Calls.read(key)
	if type(key) ~= "string" or #key > 48 then return nil end
	if key == "best" then return { kind = "best", count = 0, heat = 2, words = "new best" } end
	if key == "record" then return { kind = "record", count = 0, heat = 3, words = "new record" } end
	local n = key:match("^n%-([1-9]%d?%d?)$")
	if n then
		n = tonumber(n)
		return { kind = "count", count = n, heat = Calls.heat(n), words = Calls.words(n) }
	end
	local game, m = key:match("^e%-(%l+)%-([1-9]%d?%d?)$")
	if game and GAME_WORDS[game] then
		m = tonumber(m)
		return { kind = "end", game = game, count = m, heat = Calls.heat(m), words = Calls.words(m) .. " " .. GAME_WORDS[game][if m == 1 then 1 else 2] }
	end
	local many, rest = key:match("^t%-([1-9]%d?%d?)x%-([a-z0-9%-]+)$")
	local count = if many then tonumber(many) else 1
	local base = BY_SLUG[if many then rest else key:match("^t%-([a-z0-9%-]+)$") or ""]
	if not base or (many and (count == 1 or not REPEATS[base])) then return nil end
	local said = SAID[base]
	local words = if count == 1 then said elseif count == 2 then "double " .. said elseif count == 3 then "triple " .. said else Calls.words(count) .. " " .. said .. "s"
	-- A named trick is a level call; it warms up only when it was done over and over.
	return { kind = "trick", count = count, heat = if count > 1 then Calls.heat(count + 1) else 0, words = words, base = base }
end
-- The words as the voice is sent them (trick-calls.mjs:91 shout, :145 callLine).
function Calls.text(key)
	local line = Calls.read(key)
	if not line then return nil end
	local said = line.words:sub(1, 1):upper() .. line.words:sub(2)
	return if line.heat == 3 then said:upper() .. "!!!" elseif line.heat == 2 then said .. "!!" else said .. "!"
end

-- The title's sound for a line (calls.mjs renders them). A bounce's count from the second has the choir
-- that grows with the run in it; the turns of an air are counted plain (client.mjs:4958 bounceClip).
function Calls.sound(key, game)
	local n = if game == "bounce" then tonumber(key:match("^n%-(%d+)$")) else nil
	return if n and n >= 2 then "vox-b-" .. n else "vox-" .. key
end

-- 📨 A call on the wire (shared/Notes.luau "call"): three numbers, and back.
--   1 a bounce's count · 2 the count of an air's turns · 3 a trick: how many, and which (BASES)
--   4 a run of bounces summed up · 5 a best, 6 a record: of 1 bounces, 2 flips
-- A call is { kind, game, key, body }: `kind` is what gave rise to it (count, trick, end), as the room tells it in rax.
function Calls.pack(call)
	local line = Calls.read(call.key)
	if not line then return nil end
	if line.kind == "count" then return if call.game == "bounce" then 1 else 2, line.count, 0 end
	if line.kind == "trick" then return 3, line.count, NUMBER[line.base] end
	if line.kind == "end" then return if line.game == "bounce" then 4 else nil, line.count, 0 end
	return if line.kind == "best" then 5 else 6, if call.game == "bounce" then 1 else 2, 0
end
function Calls.unpack(a, b, c)
	if a == 1 or a == 2 then
		local game = if a == 1 then "bounce" else "flip"
		local key = Calls.countKey(b)
		return if key and (a == 1 or b >= 2) then { kind = "count", game = game, key = key } else nil
	elseif a == 3 then
		local base = type(c) == "number" and BASES[c]
		local key = if base and whole(b) then "t-" .. (if b > 1 then b .. "x-" else "") .. slug(base) else nil
		return if key and Calls.read(key) then { kind = "trick", key = key } else nil
	elseif a == 4 then
		local key = if whole(b) and b >= Calls.LEAST.bounce then Calls.endKey("bounce", b) else nil
		return if key then { kind = "end", game = "bounce", key = key } else nil
	elseif (a == 5 or a == 6) and (b == 1 or b == 2) then
		return { kind = "end", game = if b == 1 then "bounce" else "flip", key = if a == 5 then "best" else "record" }
	end
	return nil
end

-- 👀 This screen's own body, watched (trick-calls.mjs:202 seatWatch, with the room's own reading of a run: client/Flip.luau).
function Calls.watch() return { turned = 0, named = {} } end
-- The turns of this air, each frame → the count to say, or nil: from the second (trick-calls.mjs:222).
function Calls.turns(w, turned)
	local say = turned > w.turned and turned >= 2
	w.turned = turned
	return if say then Calls.countKey(turned) else nil
end
-- A trick landed → its key, or nil: not one he names, or a plain one named in the last 8 s (trick-calls.mjs:229).
function Calls.named(w, name, now)
	local count, base = Calls.parts(name)
	if not count then return nil end
	local rested = base == "self bop" or count > 1 or now - (w.named[base] or -math.huge) >= Calls.REST
	w.named[base] = now
	return if rested then Calls.trickKey(name) else nil
end
-- A run ended → the key that sums it up, or nil (trick-calls.mjs:266).
function Calls.ended(game, count, clean)
	return if game == "bounce" and not clean and whole(count) and count >= Calls.LEAST.bounce then Calls.endKey(game, count) else nil
end
-- The room placed it → "record", "best" or nil (trick-calls.mjs:269).
function Calls.placed(best, record) return if not best then nil elseif record then "record" else "best" end

-- 🔀 Which voice says a call, or neither (client.mjs:6067, trampoline-clock.mjs:126 hear):
--   "mat"    the cloth's rim: a bounce's line, and any line of a body on the cloth
--   "body"   the body that did it, but no count while this screen's own run is on
-- `over`: whether its body is on the cloth · `bouncing`: whether this screen's own body has a run going.
function Calls.route(call, over, bouncing)
	if call.game == "bounce" or over then return "mat" end
	return if call.kind == "count" and bouncing then nil else "body"
end

-- 🗣️ One voice to a body (trick-voice.mjs:44 trickVoice). `me`: this screen's own body, for the cloth's voice;
-- nil for the voice that follows a trick about. A body is any key; a voice is what `play` gave back: { stop }.
function Calls.voice(me) return { seats = {}, me = me, run = nil } end
local function matGame(game) return game == "bounce" end
local function stop(seat)
	if seat.voice then seat.voice.stop() end
	seat.voice, seat.playing, seat.till = nil, nil, 0
end
local function discard(seat, matches)
	if not seat then return end
	if seat.playing and matches(seat.playing) then stop(seat) end
	for i = #seat.waiting, 1, -1 do
		if matches(seat.waiting[i]) then table.remove(seat.waiting, i) end
	end
end
-- (trick-voice.mjs:56 queue. `where`: a function that says where the voice is now. `flight`: the run it is said in.)
function Calls.queue(v, call, now, where, flight)
	local line = Calls.read(call.key)
	if not line then return end
	local seat = v.seats[call.body]
	if not seat then
		seat = { waiting = {}, till = 0 }
		v.seats[call.body] = seat
	end
	seat.where = where
	if call.kind == "count" then
		for i = #seat.waiting, 1, -1 do
			if seat.waiting[i].kind == "count" then table.remove(seat.waiting, i) end
		end
	end
	table.insert(seat.waiting, { key = call.key, kind = line.kind, game = call.game, heat = line.heat, sound = Calls.sound(call.key, call.game), at = now, life = Calls.LIFE[line.kind], flight = flight })
end
-- Word of a call from the room (trick-voice.mjs:77 hear). A late word must never count this screen's cloth a second time.
function Calls.hear(v, call, now, where)
	if call.kind == "count" and (v.run or (matGame(call.game) and call.body == v.me)) then return end
	if v.run and matGame(call.game) and call.body ~= v.run.body then return end
	Calls.queue(v, call, now, where)
end
-- This screen's own count on the cloth, each frame (trick-voice.mjs:88 bounce). rax says it on the frame the count
-- is first shown rising; the room's cloth adds one as it throws (client/Tramp.luau), so that is the same frame.
function Calls.bounce(v, count, now, where)
	if v.run and count == 0 then
		discard(v.seats[v.run.body], function(line) return line.flight ~= nil end)
		v.run = nil
	end
	if count == 0 or (v.run and v.run.count == count) then return end
	local peak = if v.run then v.run.peak else 0
	v.run = { body = v.me, count = count, peak = math.max(peak, count) }
	-- The rider needs one number, even beside another jumper or while linking flips.
	for body, seat in v.seats do
		discard(seat, function(line) return body == v.me or line.kind == "count" or matGame(line.game) end)
	end
	if count > peak then
		local key = Calls.countKey(count)
		if key then Calls.queue(v, { body = v.me, kind = "count", game = "bounce", key = key }, now, where, v.run) end
	end
end
-- Each frame (trick-voice.mjs:132 frame). `play(line, where)` → a voice, its seconds, and the seconds of it that
-- are heard; or nil where the title has no such sound, and then the line is not said (:139).
function Calls.frame(v, now, play)
	for body, seat in v.seats do
		if seat.voice and now >= seat.till then seat.voice, seat.playing = nil, nil end
		for i = #seat.waiting, 1, -1 do
			if now - seat.waiting[i].at > seat.waiting[i].life then table.remove(seat.waiting, i) end
		end
		local line = seat.waiting[1]
		local held = line ~= nil and (if line.flight then line.flight ~= v.run else v.run ~= nil and matGame(line.game))
		if line and now >= seat.till and not held then
			table.remove(seat.waiting, 1)
			local voice, seconds, heard = play(line, seat.where)
			if voice then
				local own = line.flight ~= nil and line.kind == "count"
				if own then v.run.said = true end
				seat.voice, seat.playing = voice, line
				seat.till = now + (if own then heard or seconds else seconds) + Calls.GAP
			end
		end
		if #seat.waiting == 0 and not seat.voice then v.seats[body] = nil end
	end
end
-- Every voice stopped and every line forgotten (trick-voice.mjs:193 clear).
function Calls.clear(v)
	for _, seat in v.seats do stop(seat) end
	table.clear(v.seats)
	v.run = nil
end

return Calls
