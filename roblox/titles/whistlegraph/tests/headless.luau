-- Run on Roblox's own servers against the published place: builds the pages and
-- draws every song with a body that walks its lines, with no player there.
local server = game:GetService("ServerScriptService"):WaitForChild("Whistlegraph")
local Game, Pages = require(server.Game), require(server.Pages)
Game.PACE = 0.02
local play = Game.new(12)
assert(#play.pages == 12 and workspace.Pages:FindFirstChild("Floor"), "twelve pages on a floor")
local drawn = 0
local drawer = play:sit(play.pages[2], function() drawn += 1 end)
local page, out = drawer.page, {}
assert(page.title.Text == "I'm a Butterfly" and page.dot.Transparency < 1 and page.word.Text == "I'm", "the first mark waits")
for song = 1, #play.book.songs do
	local strokes, events = play.book.songs[song].strokes, {}
	assert(drawer.at.song == song, "song " .. song .. " is open")
	-- In the air over the first dot: nothing.
	local first = strokes[1].points[1]
	assert(play:tread(drawer, page:at(first[1], first[2], 12)) == nil and not drawer.at.down, "a jump keeps the pen up")
	for i, stroke in strokes do
		for k = 2, #stroke.points do
			local a, b = stroke.points[k - 1], stroke.points[k]
			local far = math.max(1e-6, math.sqrt((b[1] - a[1]) ^ 2 + (b[2] - a[2]) ^ 2))
			for n = 0, math.ceil(far / 2) + 2 do
				if drawer.at.stroke ~= i or drawer.busy then break end
				local f = n * 2 / far
				local event = play:tread(drawer, page:at(a[1] + (b[1] - a[1]) * f, a[2] + (b[2] - a[2]) * f, 3))
				if event then events[event] = (events[event] or 0) + 1 end
			end
		end
	end
	local inked = 0
	for _, parts in page.marks do for _, p in parts do if p.Transparency == 0 then inked += 1 end end end
	assert(events.whole == 1 and drawer.busy, "song " .. song .. " was drawn whole")
	assert(string.find(page.title.Text, "steady"), "and says how steady")
	local waited = 0
	while drawer.busy and waited < 20 do waited += task.wait(0.1) end
	assert(not drawer.busy and drawn == song, "it sang itself through and the page turned")
	table.insert(out, `{play.book.songs[song].name}: {#strokes} marks, {inked} pieces of ink, {events.done or 0} done`)
end
assert(drawer.at.song == 1, "after the last song, the first again")
local sounds = 0
for _, s in page.folder:GetDescendants() do if s:IsA("Sound") then sounds += 1 end end
play:rise(drawer)
assert(not page.taken and page.title.Text == "", "a page left is free again")
local parts = 0
for _, p in workspace.Pages:GetDescendants() do if p:IsA("BasePart") then parts += 1 end end
return table.concat(out, " | ") .. ` | {parts} parts, {sounds} sounds on the page`
