-- The butterfly-wing bag (src/shared/WingsFly.luau) held to rax's own answers (tests/wings-cases.luau, made by
-- wings.mjs from rax/wings.mjs), with no Roblox objects: `luau tests/wings.luau`.
-- → how many checks passed (tests/logic.luau adds them to its own).
local Fly = require("../src/shared/WingsFly")
local Baked = require("../src/shared/WingsBaked")
local Cases = require("./wings-cases")
local checks = 0
local function check(value, message) assert(value, message); checks += 1 end
local function near(a, b, slack) return a == b or math.abs(a - b) < (slack or 2e-5) end

check(Baked.hp == 3 and #Baked.lifts == 5 and Baked.bins == 8 and Baked.code == "5g3", "rax's bag: three hits, five flaps, eight colours")
check(#Baked.wings == 16 and #Baked.pack == 6, "two wings a side, whole and torn three ways, and the bag's six boxes")
for _, wing in Baked.wings do
	local corners = #wing.points / 3
	check(corners % 3 == 0 and #wing.inks == corners * 6 and #wing.bins == Baked.bins, "a wing's corners each have a colour")
	for _, row in wing.bins do check(#row == #wing.moving * 6, "and a colour in every bin for those that change") end
end

-- One mesh a wing, and a tint for each of its colours (WingsFly.tints): the tint never brightens, the brightest
-- corner is as rax has it, and over a wing's corners a tinted colour is rax's to within a tenth.
do
	local off, count = 0, 0
	for _, wing in Baked.wings do
		local ref, tints, flat = Fly.tints(wing)
		check(#ref == #wing.moving and #tints == Baked.bins and #flat == Baked.bins, "a tint and a flat colour to a bin")
		local bright = true
		for i, row in wing.bins do
			for j = 1, 3 do bright = bright and tints[i][j] >= 0 and tints[i][j] <= 1 + 1e-9 and flat[i][j] >= 0 and flat[i][j] <= 1 end
			for k = 1, #wing.moving do
				local c = tonumber(row:sub(k * 6 - 5, k * 6), 16)
				local rgb = { c // 65536, c // 256 % 256, c % 256 }
				for j = 1, 3 do
					bright = bright and rgb[j] <= ref[k][j]
					off += math.abs(ref[k][j] * tints[i][j] - rgb[j]) / 255
					count += 1
				end
			end
		end
		check(bright, "no corner is ever brighter than the mesh has it, and a tint only darkens")
	end
	check(off / count < 0.1, "a tinted wing is rax's colour to within a tenth, over its corners: " .. off / count)
end

-- Times in the air, a step at a time, as rax's room takes them.
for i, run in Cases.runs do
	local hits, rise, keys, seen = run[1], run[2], run[3], run[4]
	local p, was, y, at = { wings = hits, vy = rise }, false, 0, 1
	for t = 0, #keys - 1 do
		local down = keys:sub(t + 1, t + 1) == "1"
		local gravity = Fly.step(p, down, down and not was)
		was = down
		p.vy -= gravity / Fly.HZ
		y += p.vy / Fly.HZ
		local want = seen[at]
		if want and want[1] == t then
			at += 1
			check(near(p.vy, want[2]) and near(y, want[3], 2e-4), `run {i}, tick {t}: the rise and the height`)
			check((p.flaps or 0) == want[4] and (p.glide and 1 or 0) == want[5], `run {i}, tick {t}: flaps spent, and gliding`)
			check(near(Fly.level(p), want[6]) and near(gravity, want[7]), `run {i}, tick {t}: the flutter and the gravity`)
		end
	end
	check(at == #seen + 1, `run {i}: every answer was met`)
	Fly.land(p)
	check(p.flaps == nil and p.glide == nil and p.flutterT == nil and p.floating == nil, "down, the count starts over")
end
-- What the rules are for, said plainly.
do
	local p = { wings = 3, vy = -9 }
	check(Fly.flap(p, { hz = 60 }) and p.vy == 4 and p.flaps == 1 and p.floating == 30, "a flap out of a fall starts from no worse than -1, and floats half a second")
	p = { wings = 3, vy = 14 }
	Fly.flap(p, { hz = 60 })
	check(near(p.vy, 14 + 5 * 0.35), "a flap on a rise past the most still adds a little")
	p = { wings = 3, vy = 0, flaps = 5 }
	check(not Fly.flap(p, { hz = 60 }) and not Fly.flap({ wings = 0, vy = 0 }, { hz = 60 }), "no sixth flap, and none with ruined wings")
	check(Fly.fall({ wings = 3 }) == 1 and Fly.fall({ wings = 1 }) == 4 and Fly.fall({ wings = 0 }) == math.huge, "a torn wing lets the body down faster")
	check(Fly.lift({ wings = 2 }, 0) == 3.75 and Fly.lift({ wings = 3 }, 5) == 0, "and lifts less")
end

-- Rounds at a body's wings.
for i, shot in Cases.shots do
	local px, py, pz, yaw, wings, fx, fy, fz, dx, dy, dz, travel, want = table.unpack(shot)
	check(near(Fly.hit(wings, px, py, pz, yaw, fx, fy, fz, dx, dy, dz, travel), want), "round " .. i)
end

-- The prize's way out of the stone.
check(Fly.POP.ticks == 114 and Fly.POP.spit == 31 and #Fly.POP.flight == 115, "1.9 s out of the stone, spat at 0.52 s")
local x, y, z, t = Fly.drop(0, 5, 1, 9, 0.5, 0)
check(x == 5 and y == 1 and z == 9 and t == 0, "it starts in the stone")
x, y, z, t = Fly.drop(Fly.POP.ticks, 5, 1, 9, 0.5, 0)
check(near(x, 5 - 5.2 * math.sin(0.5)) and near(z, 9 - 5.2 * math.cos(0.5)) and y == 0 and t == 1, "and lands 5.2 m in, on the floor")
x, y, z, t = Fly.drop(Fly.POP.ticks, 5, 1, 9, 0.5, 2.51)
check(y == 2.51, "or on the water")
local _, high = Fly.drop(72, 5, 1, 9, 0.5, 0)
check(high > 3.5, "over an arc")
check(Fly.reach(0, 0, 0, 1.8, 0.5, 0) and not Fly.reach(0, 0, 0, 1.9, 0, 0) and not Fly.reach(0, 0, 0, 1, 1.4, 0), "taken from within 1.85 m, at about its height")

-- How the wings are held.
local w = {}
local fold, lift, shimmer
for _ = 1, 20 do fold, lift, shimmer = Fly.pose(w, { wings = 3, ground = true }, 0, 0.1) end
check(near(fold, 1.05) and near(lift, 0.22) and not shimmer, "folded on the ground")
for _ = 1, 40 do fold = Fly.pose(w, { wings = 3 }, 0, 1 / 60) end
check(near(fold, 0.35, 0.01), "spread in the air")
fold, lift, shimmer = Fly.pose(w, { wings = 3, flaps = 1 }, 0, 1 / 60)
check(shimmer and w.beat == 0, "a flap begins a beat")
for _ = 1, 9 do fold, lift = Fly.pose(w, { wings = 3, flaps = 1 }, 0, 1 / 60) end
check(fold > 0.9 and lift > 0.6, "back and out, its tips kicked up")
local shut = {}
for _ = 1, 20 do fold, lift, shimmer = Fly.pose(shut, { wings = 0, ground = true }, 0, 0.1) end
check(near(fold, 1.4) and lift == -0.45 and not shimmer, "ruined, it hangs shut")
check(Fly.bin(0) == 0 and Fly.bin(1) == 7 and Fly.bin(-0.5) == 4, "a wing's colour goes by how face-on it is seen")
return checks
