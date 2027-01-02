-- 🎬 The stream camera's shots: who it films, from where, and through what lens. Pure numbers, ported from
-- the camera rax's own LIVE is filmed with (toolchain/tv/rax-live), so the Roblox room is filmed by the same
-- rules. client/Drone.luau is the screen that uses them.
--
--   Shot.director()   who is filmed           toolchain/tv/rax-live/live-director.mjs:3 installDirector
--   Shot.live()       the shot of a person    toolchain/tv/rax-live/live-shot.mjs:18 installLiveShot, liveShot
--   Shot.tour()       the empty bowl          toolchain/tv/rax-live/live-tour.mjs:3 installArtTour, liveTour
--   Shot.follow()     a fall, a death, a swim rax/flyover.mjs:418 liveFollowDirector
--   Shot.overview()   the whole court         rax/flyover.mjs:274 guestShot 'overview'
--   Shot.pov()        a body's own view       rax/client.mjs:10760 (the mirror)
--   Shot.attract()    when those two are cut to   rax/flyover.mjs:187 tvAttractDirector
--   Shot.fov()        the lens as a field    rax/view.mjs:5989 (a 24 mm gate on the frame's short side)
--   Shot.call()       when the sign is up     toolchain/tv/rax-live/live-overlay.mjs:200 (the sign's clock)
--
-- Everything is in rax's metres and rax's axes (yaw 0 looks along +z and 90 along +x, rax/world.mjs:1590
-- direction), with a body's y at its eyes. A shot is { x, y, z, lx, ly, lz, focalLength … }: where the eye
-- stands, what it looks at, and its lens in millimetres.
local Shot = {}

local sin, cos, atan2, exp, sqrt, pi = math.sin, math.cos, math.atan2, math.exp, math.sqrt, math.pi
local min, max, abs, floor, rad, deg = math.min, math.max, math.abs, math.floor, math.rad, math.deg
-- (As rax clamps, with max and min: math.clamp throws when its bounds are not in order, which a bound that is
-- not a number never is, and a shot must never throw.)
local function clamp(n, low, high) return max(low, min(high, n)) end
local function hypot(a, b, c) return sqrt(a * a + b * b + (c or 0) ^ 2) end
local function angle(n) return atan2(sin(n), cos(n)) end
local function smooth(x)
	local a = clamp(x, 0, 1)
	return a * a * (3 - 2 * a)
end
local function direction(yaw) return sin(rad(yaw)), cos(rad(yaw)) end

-- 🎬 Who is filmed (live-director.mjs:3-87). `members` is a list, each { seat, eligible, vx, vy, vz,
-- painting, glide, leapt }: a seat is any value that names one body. `now` is milliseconds off one clock.
-- → a function (members, now) → the seat to film, or -1; and its `station` (busy, activeSeats, subject).
-- Re-scored five times a second. The busiest tier is filmed (painting, then moving, then still), a guest
-- before the host. A shot holds 4.5 s at the least and gives way only to a score a whole point higher; it
-- loses 0.8 a second past its ninth, and a body gains for each ten seconds it has gone unfilmed.
function Shot.director()
	local current, since, due = -1, 0, 0
	local lastShot, activity = {}, {}
	local challenger, challengedAt = -1, 0
	local station = { host = -1, speakingUntil = 0, busy = false, activeSeats = {}, subject = -1 }
	return function(members, now)
		local here = false
		for _, m in members do
			if m.seat == current and m.eligible then here = true end
		end
		if now < due and current ~= -1 and here then return current end
		due = now + 200
		-- A pause between adjacent strokes isn't a cue to cut away.
		local active, order = {}, {}
		for _, m in members do
			if m.eligible then
				local state = activity[m.seat] or { paintUntil = 0, moveUntil = 0 }
				local speed = hypot(m.vx or 0, m.vz or 0, m.vy or 0)
				if m.painting then state.paintUntil = now + 700 end
				if speed > 0.65 or m.glide or m.leapt then state.moveUntil = now + 350 end
				state.tier = if now < state.paintUntil then 2 elseif now < state.moveUntil then 1 else 0
				state.motion = min(3, speed / 2.5) + (if m.glide or m.leapt then 1 else 0)
				active[m.seat] = state
				table.insert(order, m.seat)
			end
		end
		activity = active
		-- Rotation and host close-ups only break ties within the busiest tier.
		local tier = 0
		for _, state in active do tier = max(tier, state.tier) end
		station.busy = tier > 0
		station.activeSeats = {}
		local held = now - since
		local best, high, incumbent = -1, -math.huge, -math.huge
		for _, i in order do
			local state = active[i]
			if state.tier == tier then
				table.insert(station.activeSeats, i)
				local guest = i ~= station.host
				local score = state.motion + (if guest then 1.5 elseif now < station.speakingUntil then 12 else 0)
				if i == current then
					score -= max(0, held / 1000 - (if guest then 9 else 5)) * 0.8
					incumbent = score
				else
					score += min(2.5, (now - (lastShot[i] or 0)) / 10000)
				end
				if score > high then best, high = i, score end
			end
		end
		if challenger ~= best then challenger, challengedAt = best, now end
		if active[current] and current ~= best then
			if incumbent == -math.huge then
				-- Let a sustained action interrupt the normal minimum shot length.
				if held < 4500 and now - challengedAt < 300 then return current end
			elseif not (best == station.host and now < station.speakingUntil) and (held < 4500 or high < incumbent + 1) then
				return current
			end
		end
		if current ~= best then
			if current ~= -1 then lastShot[current] = now end
			current, since = best, now
		end
		return current
	end, station
end

-- Cubic Bézier in the artist's frame. Bend around the shoulder, dip to brush height, then lift to reveal
-- the floor past the artist. (live-shot.mjs:5 shoulderMove)
local function shoulderMove(u)
	local v = 1 - u
	local function curve(a, b, c, d) return v ^ 3 * a + 3 * v * v * u * b + 3 * v * u * u * c + u ^ 3 * d end
	return {
		bearing = curve(0.66, 0.44, 0.29, 0.51),
		radius = curve(3.25, 1.95, 2.08, 3.1),
		rise = curve(1.72, 0.52, 0.92, 2.15),
		lead = curve(0.72, 1.28, 2.15, 1.45),
	}
end

-- 🎥 The shot of one person (live-shot.mjs:18-441 liveShot, line for line). → a function
--   (p, t, half, floor, held, players, speaking, frameTime, station) → a shot
--   p          the body: x, y (its eyes), z, vx, vz, yaw, and if it has them lookYaw, lookPitch, prone, proneT
--   t          the room's clock, in seconds; frameTime is this screen's own
--   floor      (r, 0, half) → the bowl's height that far from its middle (rax/skate-bowl.mjs:47 bowlHeight)
--   held       what is in its hand, if that has a sprayTip or a chalkTip (a point, with `air` off a surface)
--   players    seat → { x, y, z, alive }, for a partner to keep in the frame
--   station    the director's: subject, busy, activeSeats
-- The eye rides a ring round the body, 0.24 radians of phase a second: the face through a three-quarter
-- arc, a long pass over the right shoulder, the level scan from behind, the return on the left. Near the
-- bank it keeps to the open side, and it clears the marble between itself and the body.
-- One thing of rax's is not here: its last line shortens the lens to 0.42 in a frame wider than it is
-- tall (live-shot.mjs:404 `widen`). This room's picture is always the upright column (Shot.fov).
function Shot.live()
	local prev
	return function(p, t, half, floorAt, held, players, speaking, frameTime, station)
		frameTime = frameTime or t
		station = station or {}
		local subject = station.subject
		local mark = held and (held.sprayTip or held.chalkTip) or nil
		-- A spoken line can wait for the end of the stroke.
		speaking = (speaking and not mark and not station.busy) == true
		if prev and subject ~= prev.subject then prev = nil end
		-- Use the local frame interval for motion. Network clock corrections
		-- can otherwise send the orbit backwards and cause a hard cut.
		local dt = if prev then frameTime - prev.frameTime else 0
		local reset = not prev or (speaking and not prev.speaking) or dt < 0 or dt > 0.5 or hypot(p.x - prev.x, p.z - prev.z) > 4
		local was = prev or {}
		local function ease(a, b, rate)
			if reset or a == nil then return b end
			return b + (a - b) * exp(-rate * dt)
		end
		if not reset then
			local following = prev.t + dt
			t = following + clamp(t - following, -dt * 0.08, dt * 0.08)
		end
		-- Float the eye past small pose corrections. Limit the lag at speed,
		-- and keep the actual body pose available to the renderer and audio.
		local raw = p
		local function follow(a, b, rate, limit) return b + clamp(ease(a, b, rate) - b, -limit, limit) end
		local X = follow(was.anchorX, raw.x, 15, 0.32)
		local Y = follow(was.anchorY, raw.y, 12, 0.24)
		local Z = follow(was.anchorZ, raw.z, 15, 0.32)
		-- Keep the last contact briefly across network gaps. Airborne spray
		-- still counts as action but has no surface for the lens to track.
		local function near(point) return point ~= nil and not point.air and hypot(point.x - raw.x, point.y - raw.y, point.z - raw.z) < 5 end
		local contact = near(mark)
		local lastContact = if contact then frameTime elseif reset then -math.huge else was.lastContact
		local tip = nil
		if contact then tip = { x = mark.x, y = mark.y, z = mark.z }
		elseif frameTime - lastContact < 0.28 and near(was.tip) then tip = was.tip end
		local painting = tip ~= nil
		local ink = ease(was.ink, if painting then 1 else 0, if painting then 4 else 2.6)
		local speed = hypot(raw.vx or 0, raw.vz or 0)
		local run = ease(was.run, clamp(speed / 7, 0, 1), 3)
		local vx = ease(was.vx, raw.vx or 0, 6)
		local vz = ease(was.vz, raw.vz or 0, 6)
		local facing = rad(raw.lookYaw or raw.yaw or 0)
		local phase = (t * 0.24) % (2 * pi)
		-- Track the face through a three-quarter arc. A spoken line cuts in
		-- immediately. Pull back around the shoulder for a stable scan pass.
		local front = min(smooth((1.42 - phase) / 0.65) + smooth((phase - 5.1) / 1.12), 1)
		local face = ease(was.face, if raw.prone then 0 elseif speaking then 1 else front * (1 - ink) * (1 - run), 5)
		local scan = smooth((phase - 3.72) / 0.48) * smooth((5.35 - phase) / 0.42)
		local back = scan * (1 - ink) * (1 - run) * (1 - face)
		-- Long right shoulder pass, then return on the left around the
		-- level scan. Let a stroke hold the shot beyond either window.
		local returning = phase > 3.2
		local start = if returning then 3.36 else 0.91
		local finish = if returning then 5.66 else 2.99
		local progress = smooth((phase - start) / (finish - start))
		local rail = shoulderMove(progress)
		local windowWeight = smooth((phase - start) / 0.48) * smooth((finish - phase) / 0.4)
		local prone = ease(was.prone, raw.proneT or (if raw.prone then 1 else 0), 6)
		local shoulder = max(ink, windowWeight) * (1 - face) * (1 - back) * (1 - prone)
		-- During an ensemble shot keep nearby live players in the frame.
		-- Track the same partner while they remain close to avoid whip pans.
		local partner, best = -1, math.huge
		for _, i in station.activeSeats or {} do
			local q = players and players[i]
			if i ~= subject and q and q.alive then
				local gap = hypot(q.x - X, q.z - Z, q.y - Y)
				local score = gap - (if i == was.partner then 1.6 else 0)
				if gap < 8 and score < best then best, partner = score, i end
			end
		end
		local q = players and players[partner]
		local ensemble = not painting and not speaking and not raw.prone and q ~= nil and phase >= 2.82 and phase < 3.54
		local together = ease(was.together, if ensemble then 1 else 0, 3.8)
		local track = shoulder * (1 - together)
		-- Expand the pair's bounds for a cluster, but never let a distant
		-- bystander force a room-wide zoom. Keep the lens on the action.
		local minX, maxX, minZ, maxZ, minY, maxY = 0, 0, 0, 0, 0, 0
		if ensemble then
			local function include(body)
				local x, y, z = body.x - X, body.y - Y, body.z - Z
				local x0, x1 = min(minX, x), max(maxX, x)
				local z0, z1 = min(minZ, z), max(maxZ, z)
				local y0, y1 = min(minY, y), max(maxY, y)
				if hypot(x1 - x0, z1 - z0, y1 - y0) > 8 then return end
				minX, maxX, minZ, maxZ, minY, maxY = x0, x1, z0, z1, y0, y1
			end
			include(q)
			for _, i in station.activeSeats do
				if i ~= subject and i ~= partner and players[i] and players[i].alive then include(players[i]) end
			end
		end
		local panX = ease(was.panX, (minX + maxX) / 2, 4)
		local panZ = ease(was.panZ, (minZ + maxZ) / 2, 4)
		local panY = ease(was.panY, (minY + maxY) / 2, 4)
		local span = ease(was.span, hypot(maxX - minX, maxZ - minZ) / 2, 4)
		local verticalSpan = ease(was.verticalSpan, (maxY - minY) / 2, 4)
		local side = sin(phase * 2) * 0.53
		local orbit = facing + (pi - 1.24 + side + 0.5 * ink) * (1 - face) * (1 - back) + side * face * 0.68 + pi * back
		-- Follow the direction of travel through quick head turns. For a
		-- stroke, settle over the shoulder on the artist-to-contact axis.
		local stride = hypot(vx, vz)
		local chase = smooth((stride - 1) / 5) * (1 - ink) * (1 - face)
		orbit += angle(atan2(vx, vz) + 2.45 + 0.18 * side - orbit) * chase
		local heading = facing + angle(atan2(vx, vz) - facing) * chase
		local behind = heading + pi + (if returning then 1 else -1) * rail.bearing
		orbit += angle(behind - orbit) * track
		if painting then
			local tx, tz = tip.x - X, tip.z - Z
			orbit += angle(atan2(tx, tz) + 2.65 + 0.12 * side - orbit) * ink * smooth(hypot(tx, tz) / 0.9)
		end
		if hypot(panX, panZ) > 0.1 then
			local axis = atan2(panX, panZ)
			local sideView = axis + (if sin(facing - axis) >= 0 then 1 else -1) * 1.03
			orbit += angle(sideView - orbit) * together
		end
		local inward = atan2(-X, -Z)
		local rim = clamp((hypot(X, Z) / half - 0.35) / 0.4, 0, 1)
		local freedom = pi - (if raw.prone then 2.86 else 2.28) * rim * rim * (3 - 2 * rim)
		local desired = clamp(angle(orbit - inward), -freedom, freedom)
		-- Near the bank, taking the shortest arc between the two shoulders
		-- can put the lens behind the wall. Travel through the open side.
		local current = if reset then desired else angle(prev.az - inward)
		local turn = if rim > 0.55 then desired - current else angle(desired - current)
		local rate = 1.1 + rim * 1.2 + 0.65 * face + 0.45 * max(ink, run)
		local targetRate = clamp(turn * 2.8, -rate, rate)
		local turnRate = if reset then 0 else ease(prev.turnRate, targetRate, 9)
		local offset = current + turnRate * dt
		local limit = min(pi, freedom + 0.5)
		local az = inward + (if limit == pi then offset else clamp(offset, -limit, limit))
		-- A prone artist's back faces the sky, even on the lip of the bowl.
		-- Move the solo camera in. Leave the group, overhead and paint
		-- positions free to clear the bank and frame the full action.
		local close = (1 - together) * (1 - prone) * (1 - ink)
		local orbitRadius = (4.1 + 0.4 * cos(t * 0.39) + run * 0.55 - 1.45 * face + span * 1.18) * (1 - 0.57 * prone) * (1 - 0.25 * close * (1 - 0.6 * face))
		local glide = windowWeight * (1 - face) * (1 - back) * (1 - prone) * (1 - together) * (1 - ink)
		-- Only crop to a shoulder when the bank leaves us room behind it.
		-- The return pass, group and fast action keep the wider framing.
		local shoulderRoom = smooth((cos(az - behind) - 0.75) / 0.22)
		local room = shoulderRoom * (1 - smooth(run / 0.32)) * (1 - smooth(rim / 0.5))
		local steady = ease(was.steady, room, 4)
		local inset = if returning then 0 else glide * steady * smooth(progress / 0.32) * smooth((1 - progress) / 0.35)
		local stroke = ink * windowWeight * (1 - prone) * (1 - rim) * (1 - run)
		local radius = orbitRadius + (rail.radius + run * 0.82 - orbitRadius) * glide - 0.85 * inset - 0.96 * stroke
		local x, z = X + panX + radius * sin(az), Z + panZ + radius * cos(az)
		local chest = Y - 0.67 + 0.56 * prone
		local high = (1 - back) * (1 - face) * (1 + 1.15 * sin(t * 0.31)) + 0.69 * face + ink * 2.45 * (1 - face) + run * 0.75 + span * 0.91 + panY
		local rise = high + (rail.rise + 0.54 * run - high) * glide - 1.55 * stroke
		local clearance = 0.38 - chest
		for i = 1, 8 do
			local k = i / 8
			local r = hypot(X + (x - X) * k, Z + (z - Z) * k)
			clearance = max(clearance, (floorAt(min(half, r), 0, half) + 0.38 - chest) / k)
		end
		local height = max(clearance, ease(was.height, rise * (1 - prone) + 3.8 * prone, 4))
		local y = chest + height
		-- Follow the mark without letting a distant spray hit steal the frame.
		local ax = if painting then tip.x - X else 0
		local ay = if painting then tip.y - chest else 0
		local azTip = if painting then tip.z - Z else 0
		local pull = min(0.5, 1.55 / max(0.01, hypot(ax, ay, azTip)))
		local dx = ease(was.dx, if painting then ax * pull else clamp(vx * 0.1, -0.72, 0.72), 5)
		local dy = ease(was.dy, ay * pull, 5)
		local dz = ease(was.dz, if painting then azTip * pull else clamp(vz * 0.1, -0.72, 0.72), 5)
		-- Lead into the open half of the portrait. Follow the smoothed
		-- camera bearing through rapid reversals instead of snapping the aim.
		local sight = az - pi - (if returning then 1 else -1) * rail.bearing
		local tilt = ease(was.tilt, clamp(rad(raw.lookPitch or raw.pitch or 0), -0.62, 0.36), 3)
		-- On a sprint the existing motion lead already looks down the path.
		-- Rack only after the first-person cut, once the rail has settled.
		local lead = rail.lead * glide * (1 - 0.72 * run) * (1 - 0.29 * inset)
		local gaze = glide * smooth((progress - 0.51) / 0.29) * (1 - run)
		local lx = X + panX + dx * (1 - together) * (1 - face) + sin(sight) * lead
		local ly = chest + panY + 0.3 * face + dy * (1 - together) * (1 - face) + (0.27 + sin(tilt) * rail.lead * 0.55) * glide + 0.23 * inset - 0.55 * gaze
		local lz = Z + panZ + dz * (1 - together) * (1 - face) + cos(sight) * lead
		local distance = hypot(lx - x, ly - y, lz - z)
		local yaw = atan2(lx - x, lz - z)
		local pitch = atan2(ly - y, hypot(lx - x, lz - z))
		-- Focus is distance along the optical axis. Moving the aim point
		-- between two objects does not bring either surface into focus.
		local function depth(px, py, pz) return ((px - x) * (lx - x) + (py - y) * (ly - y) + (pz - z) * (lz - z)) / distance end
		local artist = depth(X, chest + 0.52 * face, Z) - max(prone, back) * 0.15
		local base = artist + (distance - artist) * together
		local target = if painting then depth(tip.x, tip.y, tip.z) else base
		-- Ease the change of subject independently of the moving dolly.
		local pullTarget = ease(was.pullTarget, target - base, 12)
		local rack = ease(was.rack, pullTarget, 9)
		local focusDistance = max(0.35, base + rack)
		-- Pull past the shoulder onto the painted bank, then return to the
		-- artist. A real brush contact always takes precedence.
		local ahead = 3.2 + 1.1 * sin(tilt)
		local fx, fz = X + sin(sight) * ahead, Z + cos(sight) * ahead
		local bank = depth(fx, floorAt(min(half, hypot(fx, fz)), 0, half), fz)
		local reveal = gaze * smooth((bank - base) / 1.2)
		local normalLens = min(
			(distance * 24) / (1.63 - 0.35 * close + 2.65 * span + verticalSpan),
			clamp(distance * (11.9 + 3.8 * close + 2.45 * face + 2.55 * max(prone, back) + 1.45 * prone
				+ 0.95 * (1 - max(prone, back)) * sin(t * 0.47) - 2.7 * run - 1.6 * ink), 26, 68))
		-- Fit both ends of a stroke in portrait. A mark passing close to the
		-- lens should ease into frame rather than snapping to an ultrawide.
		local framing = normalLens * (1 + 0.14 * inset)
		local limitLens = framing
		-- On close tracking passes protect the head and feet through a turn.
		if painting or close > 0 then
			local function fit(px, py, pz, pad)
				local d = depth(px, py, pz)
				if d < 0.35 then return end
				local across = (px - x) * cos(yaw) - (pz - z) * sin(yaw)
				local up = (py - y) * cos(pitch) - ((px - x) * sin(yaw) + (pz - z) * cos(yaw)) * sin(pitch)
				limitLens = min(limitLens, (10.5 * d) / (abs(across) + pad), (18.5 * d) / (abs(up) + pad))
			end
			if painting then
				fit(raw.x, raw.y, raw.z, 0.32)
				fit(raw.x, raw.y - 1.45 * (1 - prone), raw.z, 0.32)
				fit(tip.x, tip.y, tip.z, 0.14)
			else
				fit(raw.x, raw.y + 0.1, raw.z, 0.19)
				fit(raw.x, raw.y - (1.58 - 1.12 * inset) * (1 - prone), raw.z, 0.19)
			end
		end
		local crop = limitLens / framing
		local zoomTarget = ease(was.zoomTarget, max(0.38, crop), 10)
		local zoom = ease(was.zoom, zoomTarget, if was.zoom and zoomTarget < was.zoom then 9 else 3)
		prev = {
			subject = subject, speaking = speaking, face = face, partner = partner, span = span, verticalSpan = verticalSpan,
			together = together, panX = panX, panY = panY, panZ = panZ, t = t, frameTime = frameTime, turnRate = turnRate,
			x = raw.x, z = raw.z, anchorX = X, anchorY = Y, anchorZ = Z, az = az, height = height, tilt = tilt, steady = steady,
			prone = prone, ink = ink, run = run, dx = dx, dy = dy, dz = dz, tip = tip, lastContact = lastContact,
			pullTarget = pullTarget, rack = rack, zoomTarget = zoomTarget, zoom = zoom, vx = vx, vz = vz,
		}
		-- Rax's film lens interpolates focus in dioptres. Its focal length
		-- drives the renderer's field of view through the 24 mm film gate.
		-- (rax/film/camera.mjs:95 pose, a still shot read `reveal` of the way to its To ends, linear.)
		local lens = 0.88 * framing * (if painting then zoom else min(zoom, crop))
		local k = clamp(reveal, 0, 1)
		local aperture = 1.6 + 2.4 * max(prone, back) + 0.6 * run + 4 * together - 0.45 * track + 0.15 * ink
		local dioptres = 1 / focusDistance + (1 / max(0.35, bank) - 1 / focusDistance) * k
		return {
			x = x, y = y, z = z, lx = lx, ly = ly, lz = lz, faceWeight = face,
			yaw = (deg(yaw) + 360) % 360, pitch = deg(pitch),
			focusDistance = 1 / max(0.005, dioptres),
			focalLength = lens + (lens * 0.91 - lens) * k,
			aperture = aperture + (2.8 - aperture) * k,
		}
	end
end

-- 🌊 The empty bowl (live-tour.mjs:3-194 liveTour). Ten takes of eight seconds, cut between and glided
-- within: a painting, the pull back over the rail, the pan to the horizon, a run along the swell, the
-- screen's bank, a second painting wide, the drain, the whole deck from the air, a third painting skimmed,
-- the mirror's bank. → a function (now, half, floor, paint, water) → a shot, with its `stop`.
--   now      seconds off one clock. A gap of more than a second starts the tour again
--   floor    (x, z, half) → the bowl's height there (rax/skate-bowl.mjs:47)
--   paint    (half) → the paintings worth a look, best first, each { x, z }, or nil. With none, a painting's
--            take is of a place on the bank that walks round (live-tour.mjs:79)
--   water    (x, z) → the water's face there (rax/bowl-ship.mjs:601 waterSurface)
local ROUTE = { "art", "pullback", "horizon", "swell", "screen", "wide", "drain", "aerial", "detail", "mirror" }
local ARTWORK = { art = 0, wide = 1, detail = 2 }
Shot.ROUTE, Shot.TAKE = ROUTE, 8
function Shot.tour()
	local function ease(v) return (1 - cos(pi * clamp(v, 0, 1))) / 2 end
	local last, start, shot, marks, target
	return function(now, half, floorAt, paint, water)
		-- Cut between locations, glide continuously within each take. Don't
		-- chase changing paint rankings or jump when the ship clock adjusts.
		if last == nil or now < last or now - last > 1 then start, shot = now, nil end
		last = now
		local elapsed = now - start
		local index = floor(elapsed / 8)
		local u = elapsed / 8 - index
		local lap = floor(index / #ROUTE)
		local stop = ROUTE[index % #ROUTE + 1]
		local pick = ARTWORK[stop] or -1
		if shot ~= index then
			shot = index
			if pick == 0 or (pick >= 0 and not (marks and #marks > 0)) then marks = (paint and paint(half)) or {} end
			target = if pick >= 0 and pick < #marks then marks[(lap * 3 + pick) % #marks + 1] else nil
			if not target and pick >= 0 then
				local a = (lap * 1.3 + (pick * 2) / 3) * pi + 0.9
				target = { x = half * 0.86 * sin(a), z = half * 0.86 * cos(a) }
			end
		end
		local sweep, push = 2 * ease(u) - 1, sin(pi * u) ^ 2
		local side = if lap % 2 == 1 then -1 else 1
		local x, z, y, lx, lz, ly, focalLength
		local bearing = lap * 2.39996 + 0.55
		if stop == "pullback" or stop == "horizon" then
			-- Back over the rail, frame the raft in the open sea, then pan
			-- past it to the distant horizon without a cut or a zoom jump.
			local t = (if stop == "pullback" then u else 1 + u) / 2
			local reveal = ease(t / 0.65)
			local pan = ease((t - 0.49) / 0.51)
			local a = bearing + side * (0.8 * t + 0.22 * sin(pi * t))
			local r = 9 + 78 * ease(t)
			x, z = r * sin(a), r * cos(a)
			y = 10 + 14 * reveal - 14 * pan
			local heading = a + pi + side * 1.48 * pan
			local distance = r + 140 * pan
			lx, lz = x + distance * sin(heading), z + distance * cos(heading)
			ly = 1.6 - 19 * pan
			focalLength = 25 + 4 * reveal + 10 * pan
		elseif stop == "swell" then
			-- Run along a swell outside the breaker, then crane up toward
			-- the rim. Change the side of the pass on alternate circuits.
			local a = bearing + side * (1.45 - 0.72 * u)
			local r = 65 - 18 * ease(u)
			x, z = r * sin(a), r * cos(a)
			y = 3.6 + 12 * ease(u) + 0.4 * sin(2 * pi * u)
			lx, lz = 4 * sweep * cos(a), -4 * sweep * sin(a)
			ly = 1.6
			focalLength = 36 - 10 * ease(u)
		elseif stop == "aerial" then
			-- Climb high enough to see the entire circular deck and wake.
			local a = bearing - side * u * 1.25
			local r = 11 + 5 * push
			x, z = r * sin(a), r * cos(a)
			y = 30 + 30 * push
			lx, lz, ly = 0, 0, 0
			focalLength = 23 + 8 * push
		elseif target then
			-- Track inward from the court, always looking into the stroke.
			-- Vary the direction on successive passes over a flat painting.
			lx, lz = target.x, target.z
			ly = floorAt(lx, lz, half)
			local bank = hypot(lx, lz) > half * 0.7
			-- Open wide on the second painting before pushing in. On the
			-- third, skim across the texture rather than repeating the dive.
			local wide = if stop == "wide" then 1 - ease(u) else 0
			local glide = if stop == "detail" then ease(u) else push
			local a = (if bank then atan2(lx, lz) else index * 2.4) + side * sweep * (if bank then 0.42 else 0.95)
			local run = (if bank then 4.3 else 2.5) - 1.25 * glide + wide * (if bank then 3 else 1)
			x, z = lx - run * sin(a), lz - run * cos(a)
			y = ly + (if bank then 4.7 else 5.6) - 2 * glide + 8 * wide
			focalLength = 34 + 7 * glide - 10 * wide
		elseif stop == "screen" or stop == "mirror" then
			-- Opposite banks: the rotating screen and silvered tiles.
			local sign = if stop == "screen" then -1 else 1
			lx, lz, ly = 0, sign * half * 0.925, 1.85
			x = side * sign * 3.2 * sweep
			z = sign * (half * 0.49 + 1.35 * push)
			y = 7.3 - 1.5 * push
			focalLength = 34 + 4 * push
		else
			-- Descend along the whirlpool, then lift back out over the court.
			local a = side * (lap * 2 + u * pi * 0.65)
			local r = 5.5 - 3.5 * push
			x, z = r * sin(a), r * cos(a)
			y = 19 - 13 * push
			lx, lz, ly = 0, 0, 0
			focalLength = 22 + 11 * push
		end
		-- Stay clear of the bank and rise with the wash. Pull focus up to
		-- the water as it covers a painting, then back to the exposed paint.
		-- A distant look point is a direction, not a spot on the deck.
		-- Sampling a tilted sea plane there would lift the eye by metres.
		local marine = stop == "pullback" or stop == "horizon" or stop == "swell"
		local rise = if marine then 0 else max(0, water(lx, lz) - ly)
		ly += rise
		-- Beyond the rail the renderer already compensates for ship motion.
		if not marine then y = max(y + rise, floorAt(x, z, half) + 1.1, water(x, z) + 1.1) end
		local dx, dy, dz = lx - x, ly - y, lz - z
		return {
			x = x, y = y, z = z, lx = lx, ly = ly, lz = lz, stop = stop,
			yaw = deg(atan2(dx, dz)), pitch = deg(atan2(dy, hypot(dx, dz))),
			focusDistance = hypot(dx, dy, dz), focalLength = focalLength, aperture = 4,
		}
	end
end

-- 🪂 The operator normally picks a living player. Keep the last subject through the plunge, death, new
-- life and landing, even if the picker has moved on (rax/flyover.mjs:418-484 liveFollowDirector).
-- → a function (now, pick, bodies, walk) → { seat, shot, locked }, or nil
--   now      milliseconds
--   pick     the director's seat, or -1
--   bodies   seat → { x, y, z, vx, vz, yaw, lookYaw, alive, skyEntry, seaTicks, life, prone, swimming }
--            for every body in the room, the dead too. `life` is any value that changes with a new life
--   walk     { inner, outer, y, lip }: the walkway's two radii and its height, and the lip's radius
--            (rax/bowl-walk.mjs:19 WALK, rax/skate-bowl.mjs:5 BOWL_LIP)
-- The eye is 6.5 m behind and to one side, 2.5 m up, on a 23 mm lens, and stays `locked` for 1.2 s after
-- the body has stopped changing.
function Shot.follow()
	local last
	local function changing(p) return p ~= nil and (not p.alive or p.skyEntry or p.seaTicks) and true or false end
	return function(now, pick, bodies, walk)
		local same = last and bodies[last.seat]
		local keep = same and (changing(same) or same.life ~= last.life or now < last.till)
		local seat = if keep then last.seat else pick
		local p = bodies[seat]
		if not p then
			last = nil
			return nil
		end
		local previous = if same and seat == last.seat then last else nil
		local fresh = previous ~= nil and p.life ~= previous.life
		local hold = changing(p) or fresh
		local till = if hold then now + 1200 elseif previous then previous.till else 0

		-- Keep a three-quarter silhouette and leave space in front. At speed,
		-- follow the path of travel. At rest, follow the head. Ease short turns
		-- through north but cut straight to a new life or subject.
		local speed = hypot(p.vx or 0, p.vz or 0)
		local heading = if speed > 1.5 then deg(atan2(p.vx or 0, p.vz or 0)) else p.lookYaw or p.yaw or 0
		local dt = if previous then now - previous.at else math.huge
		local turned = if fresh or dt > 500 or dt < 0 then heading
			else previous.angle + (((heading - previous.angle) % 360 + 540) % 360 - 180) * (1 - exp(-dt / 180))
		last = { seat = seat, at = now, angle = turned, life = p.life, till = till }

		local fwdX, fwdZ = direction(turned)
		local backX, backZ = direction(turned + 150)
		local radius = hypot(p.x, p.z)
		local x, z, y = p.x + backX * 6.5, p.z + backZ * 6.5, p.y + 2.5
		if radius > walk.outer and p.y < walk.y then
			-- Stay outside the hull when the swimmer is facing out to sea.
			local dot = (backX * p.x + backZ * p.z) / radius
			if dot < 0 then
				local side = if backX * p.z - backZ * p.x < 0 then -1 else 1
				x = p.x + side * 6.5 * p.z / radius
				z = p.z - side * 6.5 * p.x / radius
			end
		else
			-- Raise the boom as it crosses the coping and rail.
			local bank = clamp((hypot(x, z) / walk.inner - 0.64) / 0.36, 0, 1)
			y = max(y, (walk.y + 3.8) * bank * bank)
			-- Pivot up if the lip would hide the player. Keep the camera at the
			-- same distance instead of pulling far away on the steepest bank.
			if radius < walk.lip and hypot(x, z) > walk.lip then
				local along = p.x * backX + p.z * backZ
				local run = sqrt(along * along + walk.lip ^ 2 - radius ^ 2) - along
				local base, rise = p.y - 1.3, walk.y + 0.1 - (p.y - 1.3)
				if rise * 6.5 > (y - base) * run then
					local k = hypot(6.5, y - base) / hypot(run, rise)
					x, z, y = p.x + backX * run * k, p.z + backZ * run * k, base + rise * k
				end
			end
		end
		local lead = if p.alive and not p.skyEntry then 1.6 else 0
		local lx, lz = p.x + fwdX * lead, p.z + fwdZ * lead
		local ly = p.y - (if p.prone or p.swimming then 0.15 elseif p.alive then 0.65 else 1.25)
		return {
			seat = seat, locked = now < till,
			shot = { x = x, y = y, z = z, lx = lx, ly = ly, lz = lz, liveFollow = true, focalLength = 23,
				yaw = deg(atan2(lx - x, lz - z)), pitch = deg(atan2(ly - y, hypot(lx - x, lz - z))) },
		}
	end
end

-- 🔭 The whole court from above (rax/flyover.mjs:274-280 guestShot's 'overview', and :306 lookAt): over the
-- middle at 1.72 of the bowl's half, 0.62 of it back, looking at a point 2 m over the drain on a 14 mm lens.
-- "The short side of the lens contains the rim, even on a tall phone."
function Shot.overview(half)
	local x, y, z, lx, ly, lz = 0, half * 1.72, -half * 0.62, 0, 2, 0
	return { x = x, y = y, z = z, lx = lx, ly = ly, lz = lz, focalLength = 14, overview = true,
		yaw = deg(atan2(lx - x, lz - z)), pitch = deg(atan2(ly - y, hypot(lx - x, lz - z))) }
end

-- 👁️ A body's own view (rax/client.mjs:10760-10765, the mirror: the eye is put at the body's x, y, z, and
-- turned to its yaw and pitch, and rax/client.mjs:12289-12341 then draws the room as that seat's own first
-- person, so its head is not in its own way). The look is a point 8 m along it (rax/world.mjs:1590
-- direction; 8 as rax/flyover.mjs:208 has for an eye's). The lens is the player's open view, 85 degrees on
-- the frame's short side (shared/Feel.luau FOV), as a focal length on rax's 24 mm gate.
-- A body with no pitch looks level: rax's mirror has the pitch off the wire, and where a room is not told
-- how far up or down another's head is turned, rax's shots take 0 (live-shot.mjs:295 `lookPitch ?? pitch ?? 0`).
Shot.POV_LENS = 12 / math.tan(rad(85) / 2)
function Shot.pov(p)
	local yaw, pitch = rad(p.yaw or 0), p.lookPitch or p.pitch or 0
	if not Shot.finite(pitch) then pitch = 0 end
	pitch = rad(clamp(pitch, -89, 89))
	local dx, dy, dz = sin(yaw) * cos(pitch), sin(pitch), cos(yaw) * cos(pitch)
	return { x = p.x, y = p.y, z = p.z, lx = p.x + dx * 8, ly = p.y + dy * 8, lz = p.z + dz * 8, pov = true,
		focalLength = Shot.POV_LENS, yaw = (deg(yaw) % 360 + 360) % 360, pitch = deg(pitch) }
end

-- 🗓️ When the eye leaves the operator's ring (rax/flyover.mjs:187-222 tvAttractDirector: the rotation rax's
-- own unattended screen runs over the people in the bowl). A lap is 36 s off a clock that starts when there
-- is somebody to film. Its first 12 s are the ordinary shot; then four slots, cut to and cut from:
--   12–18 s   rax: the stream's eye, or the follow shot        here: the ring
--   18–23 s   rax: 'pov', the view of whoever was filmed at the cut   here: the same (Shot.pov)
--   23–30 s   rax: the group shot                               here: the ring
--   30–36 s   rax: the bowl from outside and above (bowlTour 'wide')   here: the court from above (Shot.overview)
-- "Only borrow an eye at a cut. If it vanishes, finish the shot over the bowl instead of cutting back and
-- forth": the body whose view is taken is fixed at the cut, and if it dies or goes, the rest of that slot is
-- the overview.
-- This room's own, at the owner's asking of 2027-01-01 ("zoom out sometimes", "the players pov sometimes"):
-- that the operator's camera runs this rotation at all (on rax it is the signed-out screen's; rax's operator
-- has no wide view, and cuts to a first person only for its host, a second at a time: live-shot.mjs:23);
-- that the two slots this room has no shot for stay on the ring; and that the wide slot is guestShot's
-- overview, which is made for an upright frame, where rax's is its tour's wide pass.
-- → a function (now, seat, cast) → nil for the ring, or "pov" and whose, or "wide"
--   now    milliseconds
--   seat   who is filmed, or -1 for nobody (the clock starts again)
--   cast   seat → whether that body can still be filmed
Shot.ATTRACT = { lap = 36000, first = 12000, pov = 18000, group = 23000, wide = 30000 }
function Shot.attract()
	local A = Shot.ATTRACT
	local start, cut, source, lead
	return function(now, seat, cast)
		if seat == nil or seat == -1 then
			start, cut = nil, nil
			return nil
		end
		start = start or now
		local elapsed = now - start
		local lap, time = floor(elapsed / A.lap), elapsed % A.lap
		if not (elapsed >= 0) or time < A.first then
			cut = nil
			return nil
		end
		local slot = if time < A.pov then 0 elseif time < A.group then 1 elseif time < A.wide then 2 else 3
		if cut ~= lap * 4 + slot then
			cut = lap * 4 + slot
			lead = seat
			source = if slot == 1 then "pov" elseif slot == 3 then "wide" else nil
		end
		if source == "pov" then
			if lead ~= -1 and cast and cast[lead] then return "pov", lead end
			source = "wide"
		end
		return source
	end
end

-- 🧯 Whether a number, a body or a shot can be used: every number of it finite and within FAR metres of the
-- bowl's middle. One bad number eased into a shot stays in it for good (an ease of NaN is NaN), and a camera
-- set to one is an engine's to choke on: a body that fails this is not filmed that frame, and a shot that
-- fails it is thrown away with the state that made it (client/Drone.luau).
Shot.FAR = 5000
function Shot.finite(n) return type(n) == "number" and n == n and n > -Shot.FAR and n < Shot.FAR end
function Shot.body(b)
	if type(b) ~= "table" then return false end
	for _, key in { "x", "y", "z", "vx", "vy", "vz", "yaw" } do
		if not Shot.finite(b[key]) then return false end
	end
	return true
end
function Shot.sane(shot)
	if type(shot) ~= "table" then return false end
	for _, key in { "x", "y", "z", "lx", "ly", "lz", "focalLength" } do
		if not Shot.finite(shot[key]) then return false end
	end
	return shot.focalLength > 0 and hypot(shot.lx - shot.x, shot.ly - shot.y, shot.lz - shot.z) > 0.01
end

-- 🔭 The stream's picture is an upright 9 by 16, cut from the middle of whatever window it is filmed in.
-- → how wide that column is in a window of `wide` by `high`, in the window's own pixels.
function Shot.column(wide, high) return min(wide, high * 9 / 16) end

-- A lens in millimetres as Roblox's field of view, which is the angle top to bottom. rax fits a 24 mm gate
-- to the frame's short side (rax/view.mjs:5989, 5997: 2·atan(12 / focalLength)), and the stream's frame is
-- the column, whose short side is its width: so the column is that angle across, whatever the window.
function Shot.fov(focalLength, wide, high)
	if not (Shot.finite(focalLength) and Shot.finite(wide) and Shot.finite(high)) or wide < 1 or high < 1 then return 70 end
	local across = 12 / max(1, focalLength)
	return clamp(deg(2 * math.atan(across * high / max(1, Shot.column(wide, high)))), 1, 120)
end

-- 📣 When the sign is up (live-overlay.mjs:200-221; the camera's own numbers, full-client.mjs:212).
-- The camera tours while it has nobody to film. Three seconds of that is an empty bowl, and the sign stays
-- up for as long as it is. Over a player it comes up to call the watchers in: 15 s in every 120, the first
-- 40 s on. → a function (now, touring) → up, busy. Times are milliseconds; it is asked eight times a second.
--   touring   the camera took a tour's shot this frame
--   busy      the sign is up over a player, and says "come and play"
Shot.CALL = { every = 120000, show = 15000, first = 40000, vacant = 3000, lapse = 400, tick = 125 }
function Shot.call(began)
	local C = Shot.CALL
	local toured, since, untilAt = -math.huge, nil, -math.huge
	local due = (began or 0) + C.first
	return function(now, touring)
		if touring then toured = now end
		local empty = now - toured < C.lapse
		since = if empty then since or now else nil
		local vacant = empty and now - since >= C.vacant
		if now >= due and (vacant or not empty) then
			due = now + C.every
			untilAt = now + C.show
		end
		return vacant or now < untilAt, not vacant
	end
end

-- 🪧 The sign (live-overlay.mjs:19-200): type set across the frame with no ground behind it, every letter
-- inked round and dropped a hard shadow. Its rows, top down, in the sign's own dots:
--   "bowl is empty" with its dots coming one at a time, or over a player "come and play"   2 dots to a pixel
--   the way in, a letter to a lamp colour and stepping                                      4
--   raX and its "!" in pink, and the star                                                   5
-- Two things of rax's sign cannot be here. Its way in is "scan to enter", a code to scan and the address
-- spelt out, and all three lead to rax on the web, not to this room: the row says where this room is, and
-- the code and the address are left off. And its mark is rax's drawn one (rax-mark.mjs), which this room has
-- not baked: it is set in type, as the sign itself does when the mark cannot load (live-overlay.mjs:137).
-- `wide(text)` is a line's width in the small face, less its last gap (live-overlay.mjs:43).
-- → W, H and each row's { x, y, w, h }, in dots.
-- Over a player the first row tells the stream's watchers where the way in is: "link in bio" (the owner's
-- word, 2027-01-01). It names no site, service or handle. rax's own row there is "come and play".
Shot.SIGN = { said = { "bowl is empty", "link in bio to play" }, enter = "play on roblox", edge = 4 }
function Shot.sign(wide)
	local S = Shot.SIGN
	local function span(text) return wide(text .. "...") * 2 end
	local name, bang = wide("raX") * 5, wide("!") * 5
	local said = { w = max(span(S.said[1]), span(S.said[2])), h = 16, lead = 6 }
	local enter = { w = wide(S.enter) * 4, h = 32, lead = 10 }
	local mark = { w = name + 10 + bang + 3 + 7, h = 40, lead = 0 }
	local inner, y = max(said.w, enter.w, mark.w), S.edge
	for _, row in { said, enter, mark } do
		row.x, row.y = S.edge + floor((inner - row.w) / 2), y
		y += row.h + row.lead
	end
	return { W = inner + 2 * S.edge, H = y + S.edge, said = said, enter = enter, mark = mark, name = name, bang = bang, span = span }
end

-- Where the sign stands in a window: whole screen pixels to a dot, filling the stream's column side to
-- side at 240 dots across, 13% down, below the host row TikTok draws (live-overlay.mjs:166-176).
-- (rax's least is 2 pixels to a dot, in a frame that is the whole picture. Here the column can be the
-- narrow middle of a wide window, so the least is 1.) → pixels to a dot, left, top
function Shot.place(W, wide, high)
	local u = max(1, floor(Shot.column(wide, high) / 240))
	return u, floor((wide - W * u) / 2), math.round(high * 0.13)
end

return Shot
