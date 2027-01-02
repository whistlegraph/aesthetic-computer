-- 🎼 A note one player strikes, heard in time by the others. No Roblox objects: `luau tests/notes.luau`.
--
-- rax sends no notes. It sends bodies, a tick to each, and plays every body but this screen's own back on
-- one even timeline a little behind the newest word (rax/presentation.mjs:84 SnapshotClock, :267 SeatClocks);
-- a key, a stone or a bell sounds under the body that is seen on it (rax/client.mjs:11726). So what one
-- player plays evenly the others hear evenly, however unevenly it came.
--
-- Roblox draws other bodies on a timeline of its own, which a script cannot read or set. So the strike
-- itself is sent, stamped by its striker with the room's clock (workspace:GetServerTimeNow()), and each
-- listener keeps rax's clock for each striker and sounds a note when that clock comes to its stamp:
--
--   the trip   how long after its stamp a note came, by this screen's reading of the room's clock. The
--              quickest of the last thirty is the link at its best (rax/connection.mjs:50, :53, how rax
--              reads a clock off words that come one at a time), and a note's lateness is how much
--              longer than that it took (connection.mjs:89 snapshotLag)
--   behind     6 ticks of a sixtieth, 0.1 s (rax/world.mjs:47 INTERP_TICKS), and more on a link that
--              delivers in clumps: the worst lateness lately, to 30 ticks, 0.5 s, fading by 0.995 a
--              tick (presentation.mjs:100, :127)
--   the pace   the clock runs 1 + (how far it is from where it should be, in ticks) / 10, held between
--              0.9 and 1.1, so a correction bends the time and never skips it (presentation.mjs:147)
--   a cut      it is set where it should be, forward, after a frame a quarter of a second long or when
--              it is 20 ticks behind (presentation.mjs:144); and back, by a note that came after its time
--   too late   a note half a second old when it comes is never sounded (rax/obby-playback.mjs:106, :124:
--              no late attack on joining or catching up). One that comes after its time, but sooner
--              than that, sounds at once.
--
-- So a listener hears a note at: the quickest trip + 0.1 s after it was struck, and the spaces between
-- one striker's notes are the spaces they were struck with, while no note takes 0.1 s longer than the
-- quickest. Only the differences of one striker's trips are used, so two screens whose readings of the
-- room's clock differ a little still keep each other's time.
--
-- Not as rax's SnapshotClock is, and why:
--   where the clock should be is read off the quickest trip, not off the newest word. rax's bodies come
--     sixty times a second, and its pace evens their comings out over ten of them. Notes come one at a
--     time: following each as it came would pass half of its unevenness on to the ear.
--   the clock runs on between notes. rax's stops at the newest tick it has (presentation.mjs:155).
--   lateness fades by the time gone by, 0.995 for each sixtieth of a second, and not once a packet.
--   a trip no more than 0.1 s longer than the quickest is not counted as late: it is in time already.
--     Counted, as rax counts every tick of it, the frame a note happens to come on moved the clock, and
--     a steady player's notes with it, by some 7 ms.
--   the room's gate (Notes.gate): 40 notes a second from one player, 20 at once. A guard with no number
--     of rax's behind it; rax takes commands, not notes.
local Notes = {}
local HZ = 60
Notes.HZ = HZ
Notes.BASE, Notes.MOST, Notes.FADE = 6 / HZ, 30 / HZ, 0.995
Notes.GAIN, Notes.BEND = 0.1 * HZ, 0.1
Notes.JUMP, Notes.STALL = 20 / HZ, 0.25
Notes.TRIPS, Notes.TRIP_AGE = 30, 30 -- (rax's thirty come a second apart: connection.mjs:30)
Notes.STALE = 0.5
Notes.RATE, Notes.BURST = 40, 20
Notes.FORGET, Notes.FULL = 40, 256

-- What is said. `sure`: on the lane that loses nothing, for a note that is held and must be let go;
-- the rest go where a lost note is lost and a late one never waits for it. `always`: acted on however old.
--   stone   the stone's number, how hard (0 to 1)                       client/Song.luau
--   bell    the bell (0 to 4), its octave (-1, 0, 1), how hard          client/Bells.luau
--   key     the piano's key (its slice), how hard                       client/Piano.luau
--   lift    that player's foot is off its key
--   call    a line of the trick announcer's: what it is (1 to 6), how many, which (shared/Calls.luau pack)   client/Calls.luau
Notes.KINDS = { "stone", "bell", "key", "lift", "call" }
Notes.SURE = { key = true, lift = true }
Notes.ALWAYS = { lift = true }
Notes.CODE = {}
for code, kind in Notes.KINDS do Notes.CODE[kind] = code end

local function number(n) return type(n) == "number" and n == n and math.abs(n) ~= math.huge end
local function whole(n, from, to) return number(n) and n % 1 == 0 and n >= from and n <= to end
local function level(n) return number(n) and n >= 0 and n <= 1 end

-- Whether a note's numbers are ones its kind can have. `keys`: how many slices the piano's ring has.
function Notes.fits(kind, a, b, c, keys)
	if kind == "stone" then return whole(a, 1, 4096) and level(b)
	elseif kind == "bell" then return whole(a, 0, 4) and whole(b, -1, 1) and level(c)
	elseif kind == "key" then return whole(a, 0, (keys or 1) - 1) and level(b)
	elseif kind == "call" then return whole(a, 1, 6) and whole(b, 1, 999) and whole(c, 0, 64)
	elseif kind == "lift" then return true end
	return false
end

-- The stamp the room lets a note keep, `now` being the room's own clock: a stamp ahead of it by more
-- than a screen's reading can be wrong is the room's now, and one too old is nil, unless it is `always` heard.
function Notes.stamp(claimed, now, always)
	if not number(claimed) then return if always then now else nil end
	if claimed > now + Notes.BASE then return now end
	if now - claimed >= Notes.STALE then return if always then now - Notes.STALE else nil end
	return claimed
end

-- How long ago a thing was done by its stamp, for the room to space a player's acts by when they were
-- done and not by when word of them came: 0 to `most` seconds, and 0 for no stamp or a wrong one.
function Notes.age(claimed, now, most)
	if not number(claimed) then return 0 end
	return math.clamp(now - claimed, 0, most or Notes.BASE)
end

-- The room's gate: → whether one more note is let through. `g` is a player's own table, kept by the caller.
function Notes.gate(g, now)
	g.tokens = math.min(Notes.BURST, (g.tokens or Notes.BURST) + math.max(0, now - (g.at or now)) * Notes.RATE)
	g.at = now
	if g.tokens < 1 then return false end
	g.tokens -= 1
	return true
end

-- ⏱️ One striker's clock. `now` is this screen's reading of the room's clock, in seconds.
function Notes.clock() return { late = 0, trips = {} } end
function Notes.delay(c) return Notes.BASE + math.min(Notes.MOST, c.late) end
function Notes.hear(c, stamp, now)
	local trips = c.trips
	table.insert(trips, { trip = now - stamp, at = now })
	while #trips > Notes.TRIPS or now - trips[1].at > Notes.TRIP_AGE do table.remove(trips, 1) end
	local floor = math.huge
	for _, t in trips do floor = math.min(floor, t.trip) end
	local lag = now - stamp - floor
	c.late = math.max(c.late * Notes.FADE ^ (math.max(0, now - (c.at or now)) * HZ), if lag > Notes.BASE then lag else 0)
	c.floor, c.at = floor, now
	if not c.shown then c.shown, c.sampled, c.rate = now - floor - Notes.delay(c), now, 1 end
end
-- Where in its striker's time this screen is now, or nil before the first note.
function Notes.sample(c, now)
	if not c.shown then return nil end
	local elapsed = math.max(0, now - c.sampled)
	c.sampled = now
	local target = now - c.floor - Notes.delay(c)
	if elapsed > Notes.STALL or target - c.shown > Notes.JUMP then
		c.shown, c.rate = math.max(c.shown, target), 1
	else
		-- (How far it would be from its place at its own pace: rax measures before the frame is added, and so runs a frame ahead.)
		c.rate = 1 + math.clamp((target - c.shown - elapsed) * Notes.GAIN, -Notes.BEND, Notes.BEND)
		c.shown += elapsed * c.rate
	end
	return c.shown
end

-- 🎧 What one screen has heard and not yet sounded: a clock to each striker, and the notes in wait.
function Notes.line() return { clocks = {}, queue = {} } end
-- A note from `who`, come at `now`. `lead`: how much of a frame before its time it is handed over (1 for
-- what can be booked on the mixer's own clock, half for what sounds on the frame it is handed over in).
-- → whether it was kept.
function Notes.take(line, who, stamp, now, what, lead, always)
	if not number(stamp) or not number(now) then return false end
	if not always and (now - stamp >= Notes.STALE or #line.queue >= Notes.FULL) then return false end
	local c = line.clocks[who]
	if not c then
		c = Notes.clock()
		line.clocks[who] = c
	end
	-- (What is acted on however old, and is old, tells nothing of the link: the room has set its stamp.)
	local late = false -- (itself it sounds at once)
	if now - stamp < Notes.STALE then
		local was = c.shown
		Notes.hear(c, stamp, now)
		-- A note that came after its time: the clock is put back where it should be at once, so the next
		-- are in their places. (rax's never goes back, for a body seen cannot be unseen; a note not yet
		-- heard can wait. Slowed by a tenth instead, it was two seconds of notes come late for a quarter lost.)
		late = was ~= nil and stamp < was
		if late then c.shown = math.min(c.shown, now - c.floor - Notes.delay(c)) end
	elseif not c.shown then
		Notes.hear(c, now - Notes.BASE, now)
	end
	table.insert(line.queue, { who = who, stamp = stamp, what = what, lead = lead or 0.5, late = late })
	return true
end
-- The notes whose time has come by `now`, in the order they came; each has `wait`, the seconds still to
-- go (0 for one that is late). `frame`: how long a frame is.
function Notes.due(line, now, frame)
	local out, kept, shown = {}, {}, {}
	for who, c in line.clocks do shown[who] = Notes.sample(c, now) end
	for _, note in line.queue do
		local c = line.clocks[note.who]
		local wait = (note.stamp - shown[note.who]) / c.rate
		if note.late or wait <= frame * note.lead then
			note.wait = if note.late then 0 else math.max(0, wait)
			table.insert(out, note)
		else
			table.insert(kept, note)
			c.busy = true
		end
	end
	line.queue = kept
	for who, c in line.clocks do
		if not c.busy and now - c.at > Notes.FORGET then line.clocks[who] = nil end
		c.busy = nil
	end
	return out
end
-- A striker who has left: nothing of theirs is sounded after.
function Notes.leave(line, who)
	line.clocks[who] = nil
	for i = #line.queue, 1, -1 do
		if line.queue[i].who == who then table.remove(line.queue, i) end
	end
end

return Notes
