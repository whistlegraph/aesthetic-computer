-- 🌊 The bowl's sea clock (rax/bowl-ship.mjs tide, bowlLevel; bowl-wash.mjs poolInks, dyePort, pipeInk).
-- It is the wall clock and nothing else, so every screen and the room agree without a word sent: a wave
-- every 199 s. The water rises from 9 s to 12 s into it, stands 2.55 m deep to 42 s, and is gone by 58 s.
-- Each wave has one dye, let in at a port that walks three eighths of a turn round the rim a wave.
local Tide = { EPOCH = 1797120000, PERIOD = 199, FLOOD = 9, FULL = 12, DRAIN = 42, END = 58, DYE = 12.15, DYE_X = 10.3, DEEP = 2.55, SWIM = 1.22 }
local function smooth(x)
	x = math.clamp(x, 0, 1)
	return x * x * (3 - 2 * x)
end
Tide.smooth = smooth
-- → the wave's number, and seconds into it
function Tide.now()
	-- (TideShift: seconds put on the clock in a test place, to look at a wave without waiting for it.)
	local since = workspace:GetServerTimeNow() - Tide.EPOCH + (workspace:GetAttribute("TideShift") or 0)
	return math.floor(since / Tide.PERIOD), since % Tide.PERIOD
end
function Tide.level(age) return Tide.DEEP * smooth((age - Tide.FLOOD) / (Tide.FULL - Tide.FLOOD)) * smooth((Tide.END - age) / (Tide.END - Tide.DRAIN)) end
function Tide.drain(age) return smooth((age - Tide.DRAIN) / 5) * smooth((Tide.END - age) / 2) end
Tide.INKS = { 0xff1493, 0x40e0d0, 0xff8c00, 0x8a2be2, 0x00ff7f, 0xff7f50, 0x1e90ff, 0xffd700, 0xba55d3, 0x7fff00, 0xdc143c, 0x00bfff }
function Tide.ink(cycle) return Tide.INKS[cycle % 12 + 1] end
-- (On this room's axes: rax's port is (cos a, sin a) on its own x and z, bowl-wash.mjs:41, and its z is this room's -Z.)
function Tide.port(cycle)
	local a = (cycle % 8) * 2 * math.pi * 3 / 8
	return math.cos(a), -math.sin(a)
end
-- How much of the wave's dye is in the water at a place (pipeInk's k), 0 to 0.88.
function Tide.dye(cycle, age, x, z)
	local t = age - Tide.DYE
	if t <= 0 or age >= Tide.END then return 0 end
	local spin = math.max(age - Tide.DRAIN, 0) * 9 / (3 + x * x + z * z)
	local px, pz = Tide.port(cycle)
	local u = math.cos(spin) * x + math.sin(spin) * z - Tide.DYE_X * px
	local v = math.cos(spin) * z - math.sin(spin) * x - Tide.DYE_X * pz
	return 0.88 * smooth(t / 0.35) * smooth((t * 1.55 - math.sqrt(u * u + v * v) + 1) / 2) * smooth((Tide.END - age) / 5)
end
return Tide
