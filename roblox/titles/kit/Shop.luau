-- Passes and products, shared by every title. An id of 0 is not on sale yet.
-- Nothing here is random, timed or sold on a countdown.
local MarketplaceService = game:GetService("MarketplaceService")
local Players = game:GetService("Players")
local Shop = {}

function Shop.owns(player, id)
	if id == 0 then return false end
	local ok, owned = pcall(MarketplaceService.UserOwnsGamePassAsync, MarketplaceService, player.UserId, id)
	return ok and owned
end

-- `grants[productId](player, receiptId)` returns true once the goods are saved.
-- Until then Roblox keeps the receipt and asks again.
function Shop.open(grants)
	MarketplaceService.ProcessReceipt = function(receipt)
		local player = Players:GetPlayerByUserId(receipt.PlayerId)
		local grant = grants[receipt.ProductId]
		if player and grant and grant(player, receipt.PurchaseId) then
			return Enum.ProductPurchaseDecision.PurchaseGranted
		end
		return Enum.ProductPurchaseDecision.NotProcessedYet
	end
end

return Shop
