-- ⏩ What a screen shows of its own player's doing before the room has answered, with no Roblox objects, so
-- plain `luau` can test it (tests/pad.luau). rax's page runs a round trip ahead of its server the same way
-- (rax/client.mjs:1587, :9547 reconcile: what the page did is kept until the server's word on it comes, and
-- taken back when the word is no). The room is still the judge: nothing here hurts, scores or presses a stone.
--
--   the gun      a round is seen flying at once. The room answers every round asked of it, in the order asked:
--                yes with its number, or no. `Ahead.queue` keeps the rounds not yet answered. (How soon the next
--                may come is the room's, by each round's own stamp: server/Arms.luau fire, shared/Notes.luau)
--   the can      the painter's own stroke is laid as it is sprayed: `Ahead.join` is the room's rule for where a
--                stroke begins (server/Things.luau spray)
--   the board    stepped on to, it is ridden at once, and the room is asked for it: `Ahead.board` is the room's
--                reach for it (server/Things.luau step), with some over for a body the room sees a little behind
local Ahead = {}

Ahead.STALE = 2 -- seconds a round waits for its answer before this screen takes it back by itself
Ahead.BOARD = { 0.55, 0.7 } -- metres across and up from a board's place that feet step on to it (server/Things.luau step)
Ahead.BEHIND = 2 -- metres over, for the room asked by a screen: a body at a run is a metre on in a tenth of a second

-- The rounds a screen has shown and the room has not answered yet, oldest first. A round with nothing to show
-- is kept as `false`, so the answers still count out.
function Ahead.queue()
	local list, q = {}, {}
	function q.push(round, now) table.insert(list, { round = round, at = now }) end
	-- The room's next answer is for the oldest. → that round (false for one with nothing shown), or nil with none waiting
	function q.pop()
		local first = table.remove(list, 1)
		if first then return first.round end
		return nil
	end
	function q.count() return #list end
	-- → the rounds that have waited longer than `after` seconds, taken out
	function q.stale(now, after)
		local out = {}
		while list[1] and now - list[1].at > (after or Ahead.STALE) do table.insert(out, table.remove(list, 1).round) end
		return out
	end
	return q
end

-- Where a stroke of spray begins (server/Things.luau spray): at the last place sprayed, if that was within a
-- second and a metre and a half; else where it lands. Held still it lays paint eighteen times a second.
-- `tip`: { x, z, at } of the last, or nil. → { x0, z0, x1, z1 } or nil for nothing to lay, and the tip now
function Ahead.join(tip, x, z, now)
	x, z = math.round(x * 100) / 100, math.round(z * 100) / 100
	local far = if tip then math.sqrt((tip.x - x) ^ 2 + (tip.z - z) ^ 2) else 0
	local joined = tip ~= nil and now - tip.at < 1 and far < 1.5
	if joined and far < 0.035 and now - tip.at < 1 / 18 then return nil, tip end
	return { if joined then tip.x else x, if joined then tip.z else z, x, z }, { x = x, z = z, at = now }
end

-- Whether feet are on a board's place: both in studs. `over`: metres more, each way.
function Ahead.board(fx, fy, fz, bx, by, bz, over)
	over = over or 0
	local flat, tall = math.sqrt((bx - fx) ^ 2 + (bz - fz) ^ 2) * 0.3, math.abs(by - fy) * 0.3
	return flat < Ahead.BOARD[1] + over and tall < Ahead.BOARD[2] + over
end

return Ahead
