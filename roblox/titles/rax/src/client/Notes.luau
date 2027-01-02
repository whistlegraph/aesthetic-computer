-- 🎼 This screen's end of a note in time (shared/Notes.luau has the rule and rax's numbers).
--
--   Notes.send(kind, a, b, c)        this player has struck: stamped with the room's clock and sent. The
--                                    striker has heard it already; nothing here waits.
--   Notes.on(kind, heard, booked)    heard(user, wait, a, b, c) is called for another's note when its time
--                                    has come: `user` a UserId, `wait` the seconds still to go
--   Notes.book(who, stamp, heard, booked)   the same for a thing told by a remote of its own that carries
--                                    a stamp (the obby's landings, a gun's report): heard(wait)
--   Notes.live()                     whether the room relays notes. Until it does, and where it never does,
--                                    each instrument sounds from the bodies it sees, as it did.
--
-- `booked`: the listener can begin a sound `wait` seconds on (client/Audio.luau `wait`), so it is handed its
-- note a frame early and the sound begins on the sample. Without it a note is handed over on the frame
-- nearest its time, and `wait` is what is left of that frame.
local Players, Run = game:GetService("Players"), game:GetService("RunService")
local Shared = game.ReplicatedStorage:WaitForChild("Rax")
local Rules = require(Shared:WaitForChild("Notes"))
local me = Players.LocalPlayer
local Notes = {}

local line, handlers = Rules.line(), {}
local quick, sure, live = nil, nil, false
local function clock() return workspace:GetServerTimeNow() end

function Notes.live() return live end
function Notes.send(kind, a, b, c)
	local event = if Rules.SURE[kind] then sure else quick
	if live and event then event:FireServer(Rules.CODE[kind], clock(), a, b, c) end
end
function Notes.on(kind, heard, booked) handlers[kind] = { heard = heard, lead = if booked then 1 else 0.5 } end
function Notes.book(who, stamp, heard, booked)
	local key = if typeof(who) == "Instance" and who:IsA("Player") then who.UserId else "room"
	-- (With no stamp it is heard as it comes. One too old is not heard.)
	if typeof(stamp) ~= "number" or stamp ~= stamp then return task.spawn(heard, 0) end
	Rules.take(line, key, stamp, clock(), heard, if booked then 1 else 0.5)
end

local function hear(user, code, stamp, a, b, c)
	local kind = typeof(code) == "number" and Rules.KINDS[code]
	local handler = kind and handlers[kind]
	if not handler or typeof(user) ~= "number" or user == me.UserId or not Rules.fits(kind, a, b, c, 4096) then return end
	Rules.take(line, user, stamp, clock(), { heard = handler.heard, user = user, a = a, b = b, c = c }, handler.lead, Rules.ALWAYS[kind])
end
task.spawn(function()
	quick, sure = Shared:WaitForChild("Note", 120), Shared:WaitForChild("NoteSure", 120)
	if not quick or not sure then return end
	quick.OnClientEvent:Connect(hear)
	sure.OnClientEvent:Connect(hear)
	live = true
end)

Run.Heartbeat:Connect(function(dt)
	if #line.queue == 0 and next(line.clocks) == nil then return end
	for _, note in Rules.due(line, clock(), math.min(dt, 0.05)) do
		local what = note.what
		if type(what) == "function" then task.spawn(what, note.wait) else task.spawn(what.heard, what.user, note.wait, what.a, what.b, what.c) end
	end
end)
Players.PlayerRemoving:Connect(function(player) Rules.leave(line, player.UserId) end)

return Notes
