-- The building words, with no Roblox objects in them. A line that starts with "+"
-- is orders for the room, ";" between them:
--   +block red 8 2 8 ahead 12; ramp 8 4 12 ahead 24 up 2; word gold ahead 20: hello
-- Where a thing goes is said from the one it is built for: ahead, behind, left,
-- right, up (studs), here, or "at x z" on the floor. "turn" is degrees.
local Build = {}
Build.MOST = 300 -- pieces the room keeps
Build.EDGE, Build.HIGH = 110, 150 -- as far out and as high as a thing may go
Build.WORDS = 60 -- letters on a sign
Build.colors = {
	red = "ff4d4d", orange = "ff9a3c", yellow = "ffe14d", green = "4dd964", mint = "8dffd0", lime = "beff78",
	blue = "4d8dff", purple = "a06bff", pink = "ff8ad8", rose = "ff5c8a", gold = "ffc83d", brown = "8a5a3c",
	white = "ffffff", gray = "8a8a99", black = "111118", night = "140e30",
}
-- A thing's colour if none is said, and the numbers it takes if none are.
local things = {
	block = { "white", 6, 6, 6 }, ramp = { "white", 8, 4, 12 }, ball = { "rose", 4 }, pad = { "lime", 80 },
	light = { "gold" }, word = { "white" }, water = { "blue", 40, 8, 40 }, zombie = { "green", 1 },
}
local limits = { block = { 0.5, 60 }, ramp = { 0.5, 60 }, ball = { 1, 30 }, pad = { 20, 300 }, water = { 4, 220 }, zombie = { 1, 40 } }
local steps = { ahead = { "ahead", 1 }, behind = { "ahead", -1 }, right = { "right", 1 }, left = { "right", -1 }, up = { "up", 1 } }

-- → six hex letters, or nil
function Build.color(word)
	if Build.colors[word] then return Build.colors[word] end
	return word:match("^#(%x%x%x%x%x%x)$")
end

-- One order's words. → { verb, color, size, where, words } or nil
function Build.order(piece)
	local head, words = piece:match("^(.-):%s*(.-)%s*$")
	local tokens = {}
	for token in (head or piece):gmatch("%S+") do table.insert(tokens, token:lower()) end
	local verb = table.remove(tokens, 1)
	if verb == "zombies" then verb = "zombie" end
	if verb == "clear" or verb == "undo" or verb == "gun" then return if #tokens == 0 and not head then { verb = verb } else nil end
	if verb == "sky" or verb == "floor" then
		local color = #tokens == 1 and not head and Build.color(tokens[1])
		return if color then { verb = verb, color = color } else nil
	end
	if verb == "time" then
		local hour = #tokens == 1 and not head and tonumber(tokens[1])
		return if hour and hour >= 0 and hour <= 24 then { verb = verb, hour = hour } else nil
	end
	local thing = things[verb]
	if not thing or (verb == "word") ~= (head ~= nil) then return nil end
	local order = { verb = verb, color = Build.colors[thing[1]], size = {}, where = { ahead = 0, right = 0, up = 0, turn = 0 } }
	local placed, i = false, 1
	while i <= #tokens do
		local token, step = tokens[i], steps[tokens[i]]
		if Build.color(token) then
			order.color = Build.color(token)
		elseif step or token == "turn" then
			local n = tonumber(tokens[i + 1])
			if not n then return nil end
			if step then order.where[step[1]] += n * step[2] else order.where.turn += n end
			placed, i = placed or (step ~= nil and step[1] ~= "up"), i + 1
		elseif token == "at" then
			local x, z = tonumber(tokens[i + 1]), tonumber(tokens[i + 2])
			if not x or not z then return nil end
			order.where.at, placed, i = { x, z }, true, i + 2
		elseif token == "here" then
			placed = true
		elseif tonumber(token) and #order.size < #thing - 1 then
			table.insert(order.size, tonumber(token))
		else
			return nil
		end
		i += 1
	end
	-- Nowhere said is a little way ahead, and further for zombies. Their number is how many.
	if not placed then order.where.ahead = if verb == "zombie" then 40 else 12 end
	-- One number for a block is a cube. No numbers is the usual size.
	-- One number for water is how wide and long it is, at the usual depth.
	if #order.size == 1 and verb == "water" then order.size = { order.size[1], thing[3], order.size[1] } end
	if #order.size == 1 and #thing == 4 then order.size = { order.size[1], order.size[1], order.size[1] } end
	if #order.size == 0 then order.size = { table.unpack(thing, 2) } end
	if #order.size ~= #thing - 1 then return nil end
	for k, n in order.size do order.size[k] = math.clamp(n, limits[verb][1], limits[verb][2]) end
	if verb == "word" then
		if words == "" or not utf8.len(words) then return nil end
		if utf8.len(words) > Build.WORDS then words = words:sub(1, utf8.offset(words, Build.WORDS + 1) - 1) end
		order.words = words
	end
	return order
end

-- → the orders of a build line and how many were not understood, or nil if it is not one
function Build.read(text)
	if type(text) ~= "string" or text:sub(1, 1) ~= "+" then return nil end
	local orders, refused = {}, 0
	for piece in (text:sub(2) .. ";"):gmatch("(.-);") do
		if piece:match("%S") then
			local order = Build.order(piece)
			if order then table.insert(orders, order) else refused += 1 end
		end
	end
	return orders, refused
end

-- anchor: { x, z, fx, fz }, where someone stands and the way they face (a unit).
-- A place "at x z" is the room's own, and faces the wall.
-- → x, y, z of the thing's foot, and the degrees to turn it so its front is away
function Build.place(where, anchor)
	local x, z, fx, fz = anchor.x, anchor.z, anchor.fx, anchor.fz
	if where.at then x, z, fx, fz = where.at[1], where.at[2], 0, -1 end
	x, z = x + fx * where.ahead - fz * where.right, z + fz * where.ahead + fx * where.right
	return math.clamp(x, -Build.EDGE, Build.EDGE), math.clamp(where.up, 0, Build.HIGH), math.clamp(z, -Build.EDGE, Build.EDGE),
		math.deg(math.atan2(-fx, -fz)) + where.turn
end

return Build
