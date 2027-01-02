-- 🎙️ The trick announcer on this screen (shared/Calls.luau has his lines and his turn-taking, which are rax's:
-- rax/trick-calls.mjs, trick-voice.mjs). client/Flip.luau tells him what this body did; he says it here and
-- tells the room, and says what the room tells of the others.
--
--   Calls.step(count, turned)           each frame: this body's count on the cloth, and the turns of its air
--   Calls.trick(name)                   a trick of this body's landed, by its award's name
--   Calls.ended(game, count, clean)     a run of this body's ended
--   Calls.placed(game, best, record)    and the room has placed it (server/Scores.luau)
--
-- In rax the room watches every body and tells every screen each call (server.mjs:871 callTricks, :877). Here a
-- body's tricks are its own screen's to read (client/Flip.luau), so that screen tells the room each line as it
-- is said, as a note (shared/Notes.luau "call"), and the room passes it to the others in the striker's own time.
--
-- Where he is heard from (client.mjs:6065, trampoline-clock.mjs:92 grille): a bounce's lines, and any line of a
-- body on the cloth, from the cloth's rim on the listener's side, a hand's breadth over the stone; every other
-- line from the body that did the trick, and it goes with that body. Full at 6 m (trick-voice.mjs:181).
--
-- His sounds are the title's `vox-…` (calls.mjs makes them from rax's own takes and singer; shared/CallsBaked.luau
-- has each one's length and level). Until they are uploaded there is no voice, and nothing else here changes.
--
-- "On the cloth" is read as rax's `trampolineBeat || trampoline` (trampoline-clock.mjs:85) cannot be: this body
-- by its own count and contact, another's by standing over the cloth.
local Players, Run = game:GetService("Players"), game:GetService("RunService")
local METRE = 1 / 0.3
local RING = 0.14 -- the stone ring round the bowl's cloth, metres (rax/trampoline.mjs:8 BOWL_TRAMPOLINE.ring)

local Calls = {}
local step, trick, ended, placed

function Calls.step(count, turned) if step then step(count, turned) end end
function Calls.trick(name) if trick then trick(name) end end
function Calls.ended(game, count, clean) if ended then ended(game, count, clean) end end
function Calls.placed(game, best, record) if placed then placed(game, best, record) end end

function Calls.start(shared)
	if step then return end
	local me = Players.LocalPlayer
	local Rules, Baked = require(shared:WaitForChild("Calls")), require(shared:WaitForChild("CallsBaked"))
	local Audio, Notes, Gait = require(script.Parent:WaitForChild("Audio")), require(script.Parent:WaitForChild("Notes")), require(script.Parent:WaitForChild("Gait"))

	-- The cloth, in metres (server/Bowl.luau says it on workspace.Bowl, as client/Tramp.luau reads it).
	local mat = nil
	task.spawn(function()
		local bowl = workspace:WaitForChild("Bowl", 60)
		local x, y, z, half = string.match(bowl and bowl:GetAttribute("Mat") or "", "(%S+) (%S+) (%S+) (%S+)")
		if tonumber(half) then mat = { x = tonumber(x), y = tonumber(y), z = tonumber(z), half = tonumber(half) } end
	end)
	-- Its rim on the listener's side, blended across the middle so a crossing cannot flip the side in one frame
	-- (trampoline-clock.mjs:92 source).
	local function rim()
		if not mat then return nil end
		local ear = workspace.CurrentCamera.CFrame.Position * 0.3
		local dx, dz = ear.X - mat.x, ear.Z - mat.z
		local scale = (mat.half + RING / 2) / math.max(1.2, math.sqrt(dx * dx + dz * dz))
		return Vector3.new(mat.x + dx * scale, mat.y + 0.01, mat.z + dz * scale) * METRE
	end
	local function rootOf(player)
		local body = player and player.Character
		local root, human = body and body:FindFirstChild("HumanoidRootPart"), body and body:FindFirstChildOfClass("Humanoid")
		return if root and human and human.Health > 0 then root else nil
	end
	local function over(player)
		local root = rootOf(player)
		if not root or not mat then return false end
		local at = root.Position * 0.3
		return math.sqrt((at.X - mat.x) ^ 2 + (at.Z - mat.z) ^ 2) < mat.half and at.Y > mat.y - 1
	end

	local cloth, bodies = Rules.voice(me.UserId), Rules.voice(nil)
	local function play(line, where)
		local made = Baked[line.sound]
		if not made then return nil end
		local at = if where then where() else nil
		local voice = Audio.play(line.sound, { at = at, volume = Rules.VOLUME[line.heat + 1] * made.gain, ref = Rules.REF, rolloff = Rules.ROLLOFF, far = Rules.FAR, life = made.seconds + 1 })
		if not voice then return nil end
		return voice, made.seconds, made.heard
	end

	local bouncing = false
	-- A call, from this body or from word of another's, to the voice that says it (client.mjs:6065).
	local function deliver(call, player)
		local onCloth = if player == me then bouncing or Gait.look.mat == true or over(me) else over(player)
		local route = Rules.route(call, onCloth, bouncing)
		if route == "mat" then
			Rules.hear(cloth, call, os.clock(), rim)
		elseif route == "body" then
			Rules.hear(bodies, call, os.clock(), function() return rootOf(player) end)
		end
	end
	local function say(kind, game, key)
		if not key then return end
		local call = { kind = kind, game = game, key = key, body = me.UserId }
		deliver(call, me)
		local a, b, c = Rules.pack(call)
		if a then Notes.send("call", a, b, c) end
	end
	Notes.on("call", function(user, _, a, b, c)
		local call, player = Rules.unpack(a, b, c), Players:GetPlayerByUserId(user)
		if not call or not player then return end
		call.body = user
		deliver(call, player)
	end)

	local watch = Rules.watch()
	step = function(count, turned)
		local now = os.clock()
		-- This body's own count is said here, from the flight this screen sees, and the room is told it for the others.
		local before = if cloth.run then cloth.run.peak else 0
		bouncing = count > 0
		Rules.bounce(cloth, count, now, rim)
		if cloth.run and cloth.run.peak > before then
			local a, b, c = Rules.pack({ kind = "count", game = "bounce", key = Rules.countKey(count) })
			if a then Notes.send("call", a, b, c) end
		end
		say("count", "flip", Rules.turns(watch, turned))
	end
	trick = function(name) say("trick", nil, Rules.named(watch, name, os.clock())) end
	ended = function(game, count, clean) say("end", game, Rules.ended(game, count, clean)) end
	placed = function(game, best, record) say("end", game, Rules.placed(best, record)) end

	Run.Heartbeat:Connect(function()
		local now = os.clock()
		Rules.frame(cloth, now, play)
		Rules.frame(bodies, now, play)
	end)
end

return Calls
