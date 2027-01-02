-- 🌞 rax's light, as the room works it out (rax/sky.mjs, lens-host.mjs sunlit, bowl-light.mjs, view.mjs).
-- rax lights its world by one lamp and the sky: the sun while it is up and the moon, straight across from it
-- and half as strong, while it is down (view.mjs:5450, :7256). This says, for an hour of rax's sky, where that
-- lamp is and what each thing Roblox lights by should be. Pure numbers: client/Light.luau sets them.
-- rax's numbers are in shared/LightBaked.luau, made by light.mjs. Lengths and directions are rax's (its z is
-- Roblox's -z) until `Light.look`, whose colours are Roblox's own 0 to 1.
--
--   the sun      sky.mjs:59-62. It rises in the east (+x) at 0.25, crosses the south and sets in the west at 0.75.
--   the raft     the bowl sails a great circle and its deck is the room (bowl-ship.mjs:12-19), so the sun is
--                where a deck on the raft's heading sees it (bowl-ship.mjs:518 fromDeck; view.mjs:5404).
--   the lamp     lens-host.mjs:107. Its colour goes from a low sun's orange to nearly white well up, its
--                strength is its power squared times 2.3, and it comes on over the first of its height.
--   the sky      lens-host.mjs:121-122, :126. Half the horizon's colour and half the zenith's is the light from
--                above, never less than a dusk's worth; the ground gives a sixth of what lands on it back up.
--                A soft face takes 0.62 of the sky's and the rest of the ground's, and that is the one ambient
--                colour Roblox has for the open air. Under cover it has the ground's alone.
--   the film     lens-host.mjs:127. rax scales its light by 0.78 before the film's curve. Roblox has a curve of
--                its own, and an exposure in stops before it: log2 of 0.78.
--   the night    bowl-light.mjs:70. The stone loses 0.31 of its red, 0.25 of its green and 0.085 of its blue
--                at midnight, which is a tint over the whole picture here.
--
-- What is not rax's: Roblox's units. A Brightness of 2.3 is not known to be rax's 2.3, nor its moon rax's.
local Baked = if script then require(script.Parent.LightBaked) else require("./LightBaked")
local Light = { STEPS = Baked.steps, RIM = Baked.rim, NIGHT = Baked.night, MUZZLE = Baked.muzzle, FOOT = Baked.foot }
local TURN = 2 * math.pi

local function smooth(a, b, v)
	local t = math.clamp((v - a) / (b - a), 0, 1)
	return t * t * (3 - 2 * t)
end
local function rgb(n) return bit32.rshift(n, 16) / 255, bit32.band(bit32.rshift(n, 8), 255) / 255, bit32.band(n, 255) / 255 end

-- Where the sun is at an hour of the sky, 0 to 1 (sky.mjs:59-62).
function Light.sun(t)
	local angle = TURN * (t - 0.25)
	local x, y, z = math.cos(angle), math.sin(angle) * 0.85, -math.sin(angle) * 0.5
	local long = math.sqrt(x * x + y * y + z * z)
	return x / long, y / long, z / long
end

-- The raft's heading at a second since 1970, in degrees (bowl-ship.mjs:16-19 voyage).
function Light.heading(seconds)
	local angle = ((seconds - Baked.voyage.epoch) * Baked.voyage.speed / Baked.voyage.radius) % TURN
	return math.deg(math.atan2(math.sqrt(0.75), 0.5 * math.cos(angle)))
end

-- A direction of the sky as a level deck on a heading sees it (bowl-ship.mjs:518-520 fromDeck).
function Light.deck(x, y, z, heading)
	local a = -math.rad(heading)
	local c, s = math.cos(a), math.sin(a)
	return x * c + z * s, y, z * c - x * s
end

-- The lamp for a sun: the sun itself while it is up, the moon across from it while it is down, and its power
-- (view.mjs:5450, :7256).
function Light.lamp(x, y, z)
	if y >= 0 then return x, y, z, Baked.power.sun end
	return -x, -y, -z, Baked.power.moon
end

-- A picture of the sky: overhead, part-way down, the horizon and the sun's colour (as 0xrrggbb), how far into
-- the night it is and how many stars (sky.mjs:53 skyAt; under snow, :82 overcast).
function Light.row(step, snowing)
	local row = Baked.rows[step % Baked.steps + 1]
	if not snowing then return row[1], row[2], row[3], row[4], row[5], row[6] end
	local veiled = Baked.snow[step % Baked.steps + 1]
	return veiled[1], veiled[2], veiled[3], veiled[4], row[5], row[6]
end

-- The lamp's light on a face turned to it: red, green, blue, in rax's light before its film (lens-host.mjs:107).
-- `high`: the lamp's height, its y.
function Light.direct(high, power)
	local d = Baked.direct
	local k = smooth(d.from, d.to, math.clamp(high, 0, 1))
	local strength = power * power * d.gain * smooth(d.rise[1], d.rise[2], high)
	return (d.low[1] + (d.high[1] - d.low[1]) * k) * strength, (d.low[2] + (d.high[2] - d.low[2]) * k) * strength, (d.low[3] + (d.high[3] - d.low[3]) * k) * strength
end

-- The light from above and from below (lens-host.mjs:121-122): six numbers, in rax's light before its film.
function Light.ambient(horizon, zenith, power, high, dr, dg, db)
	local a, b = Baked.above, Baked.below
	local hr, hg, hb = rgb(horizon)
	local zr, zg, zb = rgb(zenith)
	local gain = a.least + a.more * power
	local function above(h, z, floor) return math.max((h + (z - h) * a.zenith) ^ a.gamma * gain, floor) end
	local ar, ag, ab = above(hr, zr, a.floor[1]), above(hg, zg, a.floor[2]), above(hb, zb, a.floor[3])
	high = math.clamp(high, 0, 1)
	return ar, ag, ab, b.tint[1] * (dr * high + ar * b.sky), b.tint[2] * (dg * high + ag * b.sky), b.tint[3] * (db * high + ab * b.sky)
end

-- What Roblox lights by, for a picture of the sky, the sun's height (its y, where the deck sees it) and whether
-- snow is falling. Colours are { r, g, b }, 0 to 1, as a screen shows them.
--   brightness, shift      Lighting.Brightness and ColorShift_Top: the lamp's strength and its colour
--   outdoor, ambient       Lighting.OutdoorAmbient and Ambient
--   exposure               Lighting.ExposureCompensation, in stops
--   tint, night            the grade's TintColor, and how far into the night it is (0 to 1)
--   near, far, glare       an Atmosphere's Color (toward the sun), Decay (away from it) and Glare
function Light.look(step, sunY, snowing)
	local zenith, _, horizon, sunColor, midnight = Light.row(step, snowing)
	local high, power = math.abs(sunY), if sunY >= 0 then Baked.power.sun else Baked.power.moon
	local dr, dg, db = Light.direct(high, power)
	local ar, ag, ab, br, bg, bb = Light.ambient(horizon, zenith, power, high, dr, dg, db)
	local strength = math.max(dr, dg, db)
	local function show(v) return math.clamp(v, 0, 1) ^ (1 / Baked.above.gamma) end
	local m = Baked.matte
	local outdoor = { show(br + (ar - br) * m), show(bg + (ag - bg) * m), show(bb + (ab - bb) * m) }
	local t, g = Baked.night.tint, Baked.glow
	-- The glow round the sun (sky.mjs:97-102): none through a snow sky.
	local up, lit = math.clamp(sunY / g.up, 0, 1), math.clamp((sunY + g.under) / g.over, 0, 1)
	local glare = if snowing then 0 else (g.wide + g.low * (1 - up)) * lit
	local hr, hg, hb = rgb(horizon)
	local sr, sg, sb = rgb(sunColor)
	return {
		brightness = strength,
		shift = if strength > 0 then { show(dr / strength), show(dg / strength), show(db / strength) } else { 1, 1, 1 },
		outdoor = outdoor,
		ambient = { math.min(show(br), outdoor[1]), math.min(show(bg), outdoor[2]), math.min(show(bb), outdoor[3]) },
		exposure = math.log(Baked.exposure, 2),
		tint = { 1 - t[1] * midnight, 1 - t[2] * midnight, 1 - t[3] * midnight }, night = midnight,
		near = { hr + (sr - hr) * glare, hg + (sg - hg) * glare, hb + (sb - hb) * glare }, far = { hr, hg, hb }, glare = glare,
	}
end

-- The hour and the latitude at which a sun stands in a direction. Roblox has no sun to point: it has an hour and
-- a latitude, and says where they put its sun. `probe(hour, latitude)` → that sun's x, y, z; here it is asked
-- until the answer is the direction wanted, so nothing is supposed about how the engine turns one into the other.
-- `hour`, `latitude`: where the last search ended, to start from. → hour, latitude, and how many degrees off.
function Light.aim(x, y, z, probe, hour, latitude)
	local function off(h, l)
		local px, py, pz = probe(h % 24, l)
		return math.acos(math.clamp(px * x + py * y + pz * z, -1, 1))
	end
	local best = if hour then off(hour, latitude) else math.huge
	local wide = best > math.rad(3)
	if wide then
		for h = 0, 23.5, 0.5 do
			for l = -90, 90, 10 do
				local miss = off(h, l)
				if miss < best then best, hour, latitude = miss, h, l end
			end
		end
	end
	local dh, dl = if wide then 0.25 else 0.05, if wide then 5 else 0.75
	for _ = 1, 60 do
		if best < 2e-4 or dh < 1e-5 then break end
		local moved = false
		for _, way in { { dh, 0 }, { -dh, 0 }, { 0, dl }, { 0, -dl }, { dh, dl }, { -dh, -dl }, { dh, -dl }, { -dh, dl } } do
			local h, l = hour + way[1], math.clamp(latitude + way[2], -180, 180)
			local miss = off(h, l)
			if miss < best then best, hour, latitude, moved = miss, h, l, true end
		end
		if not moved then dh, dl = dh / 2, dl / 2 end
	end
	return hour % 24, latitude, math.deg(best)
end

-- How much of the light a screen is given: 0 the sky, the lamp and the strips; 1 the eight lamps of the court
-- too; 2 the short lights as well (a muzzle's, a lit stone's). `saved`: the graphics level a player has set, 1 to
-- 10, or 0 where it is left to Roblox. `device`: shared/Wire.luau device.
function Light.tier(saved, device)
	if saved >= 1 and saved <= 3 then return 0 end
	if saved >= 4 and saved <= 6 then return 1 end
	if saved >= 7 then return 2 end
	return if device == "phone" then 1 else 2
end

return Light
