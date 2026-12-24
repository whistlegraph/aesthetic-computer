-- The saving rules, against a stand-in data store. titles.mjs puts Store.luau's
-- source after this prelude, so the real module is what runs.
local kept, board, down = {}, {}, false
local game = { GetService = function() return {
	GetDataStore = function() return {
		GetAsync = function(_, key) return kept[key] end,
		UpdateAsync = function(_, key, change)
			if down then error("down") end
			local new = change(kept[key])
			if new then kept[key] = new end
			return new
		end,
	} end,
	GetOrderedDataStore = function() return { SetAsync = function(_, key, n) board[key] = n end } end,
} end }
local warn = print
local Store = (function()
--STORE--
end)()
local store = Store.new("t")
assert(store:load(1).savers == 0, "a new player has nothing")
assert(store:save(1, { best = 5, right = 9 }) and board["1"] == 5, "a best is kept and ranked")
assert(store:save(1, { best = 3, right = 1 }) and kept.u1.best == 5 and kept.u1.right == 10 and board["1"] == 5, "a lower best changes nothing")
local ok, again = store:save(1, { savers = 1, receipt = "a" })
assert(ok and not again and kept.u1.savers == 1, "a purchase is kept")
ok, again = store:save(1, { savers = 1, receipt = "a" })
assert(ok and again and kept.u1.savers == 1, "the same receipt is granted once")
down = true
assert(not store:save(1, { savers = 1, receipt = "b" }), "a failed save is not a grant")
down = false
assert(store:save(1, { savers = -5 }) and kept.u1.savers == 0, "never below none")
print("ok store")
