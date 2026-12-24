-- A player's keepings, shared by every title. Everything is saved as a change
-- (a new best, so many more savers), so two servers cannot undo each other.
local DataStoreService = game:GetService("DataStoreService")
local Store = {}
Store.__index = Store

function Store.new(slug)
	local ok, data, board = pcall(function()
		return DataStoreService:GetDataStore(slug), DataStoreService:GetOrderedDataStore(slug .. "-best")
	end)
	if not ok then warn("Saving is off: " .. tostring(data)) end
	return setmetatable({ data = ok and data, board = ok and board, live = {} }, Store)
end

-- Fold a change into a saved record. Pure, so the tests can run it.
function Store.fold(saved, change)
	saved = saved or {}
	saved.best = math.max(saved.best or 0, change.best or 0)
	saved.right = (saved.right or 0) + (change.right or 0)
	saved.savers = math.max(0, (saved.savers or 0) + (change.savers or 0))
	saved.receipts = saved.receipts or {}
	if change.receipt then
		table.insert(saved.receipts, change.receipt)
		while #saved.receipts > 50 do table.remove(saved.receipts, 1) end
	end
	return saved
end

function Store:load(userId)
	local record = Store.fold(nil, {})
	if self.data then
		local ok, saved = pcall(self.data.GetAsync, self.data, "u" .. userId)
		if ok and saved then record = Store.fold(saved, {}) end
	end
	self.live[userId] = record
	return record
end

-- → saved, repeated: whether it is really kept, and whether this receipt was already.
function Store:save(userId, change)
	if not self.data then return false end
	local repeated = false
	local ok, saved = pcall(self.data.UpdateAsync, self.data, "u" .. userId, function(old)
		if change.receipt and old and old.receipts and table.find(old.receipts, change.receipt) then
			repeated = true
			return nil
		end
		return Store.fold(old, change)
	end)
	if not ok then return false end
	if saved and (change.best or 0) >= saved.best and saved.best > 0 and self.board then
		pcall(self.board.SetAsync, self.board, tostring(userId), saved.best)
	end
	return true, repeated
end

return Store
