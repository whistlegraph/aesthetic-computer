-- `count` different positive answers to a sum that comes to n. The wrong ones
-- are the slips people make: one or two off, ten off, or the digits turned round.
-- → the answers, and which one is right
return function(n, count, random, by)
	-- In a times table (`by`), the slip is the next one along.
	local near = if by then { n + by, n - by, n + 1, n - 1, n + 10, n + 2 * by } else { n + 1, n - 1, n + 2, n - 2, n + 10, n - 10 }
	if n > 11 and not by then table.insert(near, (n % 10) * 10 + n // 10) end
	local list, seen = {}, { [n] = true }
	while #list < count - 1 do
		local pick = table.remove(near, random:NextInteger(1, #near))
		if pick > 0 and not seen[pick] then
			seen[pick] = true
			table.insert(list, pick)
		end
	end
	local right = random:NextInteger(1, count)
	table.insert(list, right, n)
	return list, right
end
