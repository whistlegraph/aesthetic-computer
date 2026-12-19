import { pose } from "../../../rax/film/camera.mjs";

// Cubic Bézier in the artist's frame. Bend around the shoulder, dip to
// brush height, then lift to reveal the floor past the artist.
function shoulderMove(u) {
  const v = 1 - u;
  const curve = (a, b, c, d) =>
    v ** 3 * a + 3 * v * v * u * b + 3 * v * u * u * c + u ** 3 * d;
  return {
    bearing: curve(0.66, 0.44, 0.29, 0.51),
    radius: curve(3.25, 1.95, 2.08, 3.1),
    rise: curve(1.72, 0.52, 0.92, 2.15),
    lead: curve(0.72, 1.28, 2.15, 1.45),
  };
}

// Installed only in the TV browser. Positions are metres, time is in seconds.
export function installLiveShot(scope = globalThis) {
  const clamp = (n, min, max) => Math.max(min, Math.min(max, n));
  const angle = (n) => Math.atan2(Math.sin(n), Math.cos(n));
  const deg = 180 / Math.PI;
  // Cut to the game's own mirror camera between the orbit and rear pass.
  scope.liveFirstPerson = (t) => {
    if (scope.station?.busy) return false;
    const phase = (t * 0.24) % (2 * Math.PI);
    return phase >= 1.82 && phase < 2.08;
  };
  let prev;
  scope.liveShot = (
    p,
    t,
    half,
    floor,
    held,
    players,
    speaking = false,
    frameTime = t,
  ) => {
    const subject = scope.station?.subject;
    const mark = held?.sprayTip || held?.chalkTip;
    // A spoken line can wait for the end of the stroke.
    speaking = speaking && !mark && !scope.station?.busy;
    if (subject !== prev?.subject) prev = undefined;
    // Use the local frame interval for motion. Network clock corrections
    // can otherwise send the orbit backwards and cause a hard cut.
    const dt = prev ? frameTime - prev.frameTime : 0;
    const reset =
      !prev ||
      (speaking && !prev.speaking) ||
      dt < 0 ||
      dt > 0.5 ||
      Math.hypot(p.x - prev.x, p.z - prev.z) > 4;
    const ease = (a, b, rate) =>
      reset ? b : b + (a - b) * Math.exp(-rate * dt);
    if (!reset) {
      const next = prev.t + dt;
      t = next + clamp(t - next, -dt * 0.08, dt * 0.08);
    }
    // Float the eye past small pose corrections. Limit the lag at speed,
    // and keep the actual body pose available to the renderer and audio.
    const raw = p;
    const follow = (a, b, rate, limit) =>
      b + clamp(ease(a, b, rate) - b, -limit, limit);
    p = {
      ...p,
      x: follow(prev?.anchorX, raw.x, 15, 0.32),
      y: follow(prev?.anchorY, raw.y, 12, 0.24),
      z: follow(prev?.anchorZ, raw.z, 15, 0.32),
    };
    // Keep the last contact briefly across network gaps. Airborne spray
    // still counts as action but has no surface for the lens to track.
    const near = (point) =>
      point &&
      !point.air &&
      Math.hypot(point.x - raw.x, point.y - raw.y, point.z - raw.z) < 5;
    const contact = near(mark);
    const lastContact = contact
      ? frameTime
      : reset
        ? -Infinity
        : prev.lastContact;
    const tip = contact
      ? { ...mark }
      : frameTime - lastContact < 0.28 && near(prev?.tip)
        ? prev.tip
        : null;
    const painting = !!tip;
    const ink = ease(prev?.ink, painting ? 1 : 0, painting ? 4 : 2.6);
    const speed = Math.hypot(p.vx || 0, p.vz || 0);
    const run = ease(prev?.run, clamp(speed / 7, 0, 1), 3);
    const vx = ease(prev?.vx, p.vx || 0, 6);
    const vz = ease(prev?.vz, p.vz || 0, 6);
    const facing = (p.lookYaw ?? p.yaw ?? 0) / deg;
    const phase = (t * 0.24) % (2 * Math.PI);
    const smooth = (x) => {
      const a = clamp(x, 0, 1);
      return a * a * (3 - 2 * a);
    };
    // Track the face through a three-quarter arc. A spoken line cuts in
    // immediately. Pull back around the shoulder for a stable scan pass.
    const front = Math.min(
      smooth((1.42 - phase) / 0.65) + smooth((phase - 5.1) / 1.12),
      1,
    );
    const face = ease(
      prev?.face,
      p.prone ? 0 : speaking ? 1 : front * (1 - ink) * (1 - run),
      5,
    );
    const scan = smooth((phase - 3.72) / 0.48) * smooth((5.35 - phase) / 0.42);
    const back = scan * (1 - ink) * (1 - run) * (1 - face);
    // Long right shoulder pass, then return on the left around the
    // level scan. Let a stroke hold the shot beyond either window.
    const returning = phase > 3.2;
    const start = returning ? 3.36 : 0.91;
    const end = returning ? 5.66 : 2.99;
    const progress = smooth((phase - start) / (end - start));
    const rail = shoulderMove(progress);
    const windowWeight = smooth((phase - start) / 0.48) *
      smooth((end - phase) / 0.4);
    const prone = ease(prev?.prone, p.proneT ?? (p.prone ? 1 : 0), 6);
    const shoulder = Math.max(ink, windowWeight) * (1 - face) *
      (1 - back) * (1 - prone);
    // During an ensemble shot keep nearby live players in the frame.
    // Track the same partner while they remain close to avoid whip pans.
    let partner = -1,
      best = Infinity;
    for (const i of scope.station?.activeSeats || []) {
      const q = players?.[i];
      if (i === subject || !q?.alive) continue;
      const gap = Math.hypot(q.x - p.x, q.z - p.z, q.y - p.y);
      const score = gap - (i === prev?.partner ? 1.6 : 0);
      if (gap < 8 && score < best) {
        best = score;
        partner = i;
      }
    }
    const q = players?.[partner];
    const ensemble =
      !painting && !speaking && !p.prone && q && phase >= 2.82 && phase < 3.54;
    const together = ease(prev?.together, ensemble ? 1 : 0, 3.8);
    const track = shoulder * (1 - together);
    // Expand the pair's bounds for a cluster, but never let a distant
    // bystander force a room-wide zoom. Keep the lens on the action.
    let minX = 0,
      maxX = 0,
      minZ = 0,
      maxZ = 0,
      minY = 0,
      maxY = 0;
    if (ensemble) {
      const include = (body) => {
        const x = body.x - p.x,
          y = body.y - p.y,
          z = body.z - p.z;
        const x0 = Math.min(minX, x),
          x1 = Math.max(maxX, x);
        const z0 = Math.min(minZ, z),
          z1 = Math.max(maxZ, z);
        const y0 = Math.min(minY, y),
          y1 = Math.max(maxY, y);
        if (Math.hypot(x1 - x0, z1 - z0, y1 - y0) > 8) return;
        minX = x0;
        maxX = x1;
        minZ = z0;
        maxZ = z1;
        minY = y0;
        maxY = y1;
      };
      include(q);
      for (const i of scope.station.activeSeats) {
        if (i !== subject && i !== partner && players[i]?.alive)
          include(players[i]);
      }
    }
    const panX = ease(prev?.panX, (minX + maxX) / 2, 4);
    const panZ = ease(prev?.panZ, (minZ + maxZ) / 2, 4);
    const panY = ease(prev?.panY, (minY + maxY) / 2, 4);
    const span = ease(prev?.span, Math.hypot(maxX - minX, maxZ - minZ) / 2, 4);
    const verticalSpan = ease(prev?.verticalSpan, (maxY - minY) / 2, 4);
    const side = Math.sin(phase * 2) * 0.53;
    let orbit =
      facing +
      (Math.PI - 1.24 + side + 0.5 * ink) * (1 - face) * (1 - back) +
      side * face * 0.68 +
      Math.PI * back;
    // Follow the direction of travel through quick head turns. For a
    // stroke, settle over the shoulder on the artist-to-contact axis.
    const stride = Math.hypot(vx, vz);
    const chase = smooth((stride - 1) / 5) * (1 - ink) * (1 - face);
    orbit += angle(Math.atan2(vx, vz) + 2.45 + 0.18 * side - orbit) * chase;
    const heading = facing + angle(Math.atan2(vx, vz) - facing) * chase;
    const behind = heading + Math.PI + (returning ? 1 : -1) * rail.bearing;
    orbit += angle(behind - orbit) * track;
    if (painting) {
      const tx = tip.x - p.x,
        tz = tip.z - p.z;
      orbit +=
        angle(Math.atan2(tx, tz) + 2.65 + 0.12 * side - orbit) *
        ink *
        smooth(Math.hypot(tx, tz) / 0.9);
    }
    if (Math.hypot(panX, panZ) > 0.1) {
      const axis = Math.atan2(panX, panZ);
      const sideView = axis + (Math.sin(facing - axis) >= 0 ? 1 : -1) * 1.03;
      orbit += angle(sideView - orbit) * together;
    }
    const inward = Math.atan2(-p.x, -p.z);
    const rim = clamp((Math.hypot(p.x, p.z) / half - 0.35) / 0.4, 0, 1);
    const freedom =
      Math.PI - (p.prone ? 2.86 : 2.28) * rim * rim * (3 - 2 * rim);
    const desired = clamp(angle(orbit - inward), -freedom, freedom);
    // Near the bank, taking the shortest arc between the two shoulders
    // can put the lens behind the wall. Travel through the open side.
    const current = reset ? desired : angle(prev.az - inward);
    const turn = rim > 0.55 ? desired - current : angle(desired - current);
    const rate = 1.1 + rim * 1.2 + 0.65 * face + 0.45 * Math.max(ink, run);
    const targetRate = clamp(turn * 2.8, -rate, rate);
    const turnRate = reset ? 0 : ease(prev.turnRate, targetRate, 9);
    const offset = current + turnRate * dt;
    const limit = Math.min(Math.PI, freedom + 0.5);
    const az =
      inward + (limit === Math.PI ? offset : clamp(offset, -limit, limit));
    // A prone artist's back faces the sky, even on the lip of the bowl.
    // Move the solo camera in. Leave the group, overhead and paint
    // positions free to clear the bank and frame the full action.
    const close = (1 - together) * (1 - prone) * (1 - ink);
    const orbitRadius =
      (4.1 +
        0.4 * Math.cos(t * 0.39) +
        run * 0.55 -
        1.45 * face +
        span * 1.18) *
      (1 - 0.57 * prone) *
      (1 - 0.25 * close * (1 - 0.6 * face));
    const glide = windowWeight * (1 - face) * (1 - back) *
      (1 - prone) * (1 - together) * (1 - ink);
    // Only crop to a shoulder when the bank leaves us room behind it.
    // The return pass, group and fast action keep the wider framing.
    const shoulderRoom = smooth((Math.cos(az - behind) - 0.75) / 0.22);
    const room = shoulderRoom * (1 - smooth(run / 0.32)) * (1 - smooth(rim / 0.5));
    const steady = ease(prev?.steady, room, 4);
    const inset = returning ? 0 : glide * steady *
      smooth(progress / 0.32) * smooth((1 - progress) / 0.35);
    const stroke = ink * windowWeight * (1 - prone) * (1 - rim) * (1 - run);
    const radius = orbitRadius + (rail.radius + run * 0.82 - orbitRadius) * glide -
      0.85 * inset - 0.96 * stroke;
    const x = p.x + panX + radius * Math.sin(az),
      z = p.z + panZ + radius * Math.cos(az);
    const chest = p.y - 0.67 + 0.56 * prone;
    const high =
      (1 - back) * (1 - face) * (1 + 1.15 * Math.sin(t * 0.31)) +
      0.69 * face +
      ink * 2.45 * (1 - face) +
      run * 0.75 +
      span * 0.91 +
      panY;
    const rise = high + (rail.rise + 0.54 * run - high) * glide - 1.55 * stroke;
    let clearance = 0.38 - chest;
    for (let i = 1; i <= 8; i++) {
      const k = i / 8;
      const r = Math.hypot(p.x + (x - p.x) * k, p.z + (z - p.z) * k);
      clearance = Math.max(
        clearance,
        (floor(Math.min(half, r), 0, half) + 0.38 - chest) / k,
      );
    }
    const height = Math.max(
      clearance,
      ease(prev?.height, rise * (1 - prone) + 3.8 * prone, 4),
    );
    const y = chest + height;
    // Follow the mark without letting a distant spray hit steal the frame.
    const ax = painting ? tip.x - p.x : 0,
      ay = painting ? tip.y - chest : 0;
    const azTip = painting ? tip.z - p.z : 0;
    const pull = Math.min(
      0.5,
      1.55 / Math.max(0.01, Math.hypot(ax, ay, azTip)),
    );
    const dx = ease(
      prev?.dx,
      painting ? ax * pull : clamp(vx * 0.1, -0.72, 0.72),
      5,
    );
    const dy = ease(prev?.dy, ay * pull, 5);
    const dz = ease(
      prev?.dz,
      painting ? azTip * pull : clamp(vz * 0.1, -0.72, 0.72),
      5,
    );
    // Lead into the open half of the portrait. Follow the smoothed
    // camera bearing through rapid reversals instead of snapping the aim.
    const sight = az - Math.PI - (returning ? 1 : -1) * rail.bearing;
    const tilt = ease(prev?.tilt, clamp((p.lookPitch ?? p.pitch ?? 0) / deg, -0.62, 0.36), 3);
    // On a sprint the existing motion lead already looks down the path.
    // Rack only after the first-person cut, once the rail has settled.
    const lead = rail.lead * glide * (1 - 0.72 * run) * (1 - 0.29 * inset);
    const gaze = glide * smooth((progress - 0.51) / 0.29) * (1 - run);
    const lx = p.x + panX + dx * (1 - together) * (1 - face) + Math.sin(sight) * lead,
      ly = chest + panY + 0.3 * face + dy * (1 - together) * (1 - face) +
        (0.27 + Math.sin(tilt) * rail.lead * 0.55) * glide + 0.23 * inset - 0.55 * gaze,
      lz = p.z + panZ + dz * (1 - together) * (1 - face) + Math.cos(sight) * lead;
    const distance = Math.hypot(lx - x, ly - y, lz - z);
    const yaw = Math.atan2(lx - x, lz - z);
    const pitch = Math.atan2(ly - y, Math.hypot(lx - x, lz - z));
    // Focus is distance along the optical axis. Moving the aim point
    // between two objects does not bring either surface into focus.
    const depth = (px, py, pz) =>
      ((px - x) * (lx - x) + (py - y) * (ly - y) + (pz - z) * (lz - z)) /
      distance;
    const artist =
      depth(p.x, chest + 0.52 * face, p.z) - Math.max(prone, back) * 0.15;
    const base = artist + (distance - artist) * together;
    const target = painting ? depth(tip.x, tip.y, tip.z) : base;
    // Ease the change of subject independently of the moving dolly.
    const pullTarget = ease(prev?.pullTarget, target - base, 12);
    const rack = ease(prev?.rack, pullTarget, 9);
    const focusDistance = Math.max(0.35, base + rack);
    // Pull past the shoulder onto the painted bank, then return to the
    // artist. A real brush contact always takes precedence.
    const ahead = 3.2 + 1.1 * Math.sin(tilt);
    const fx = p.x + Math.sin(sight) * ahead, fz = p.z + Math.cos(sight) * ahead;
    const bank = depth(fx, floor(Math.min(half, Math.hypot(fx, fz)), 0, half), fz);
    const reveal = gaze * smooth((bank - base) / 1.2);
    const normalLens = Math.min(
      (distance * 24) / (1.63 - 0.35 * close + 2.65 * span + verticalSpan),
      clamp(
        distance *
          (11.9 +
            3.8 * close +
            2.45 * face +
            2.55 * Math.max(prone, back) +
            1.45 * prone +
            0.95 * (1 - Math.max(prone, back)) * Math.sin(t * 0.47) -
            2.7 * run -
            1.6 * ink),
        26,
        68,
      ),
    );
    // Fit both ends of a stroke in portrait. A mark passing close to the
    // lens should ease into frame rather than snapping to an ultrawide.
    const framing = normalLens * (1 + 0.14 * inset);
    let limitLens = framing;
    // On close tracking passes protect the head and feet through a turn.
    if (painting || close > 0) {
      const fit = (px, py, pz, pad) => {
        const d = depth(px, py, pz);
        if (d < 0.35) return;
        const across = (px - x) * Math.cos(yaw) - (pz - z) * Math.sin(yaw);
        const up =
          (py - y) * Math.cos(pitch) -
          ((px - x) * Math.sin(yaw) + (pz - z) * Math.cos(yaw)) *
            Math.sin(pitch);
        limitLens = Math.min(
          limitLens,
          (10.5 * d) / (Math.abs(across) + pad),
          (18.5 * d) / (Math.abs(up) + pad),
        );
      };
      if (painting) {
        fit(raw.x, raw.y, raw.z, 0.32);
        fit(raw.x, raw.y - 1.45 * (1 - prone), raw.z, 0.32);
        fit(tip.x, tip.y, tip.z, 0.14);
      } else {
        fit(raw.x, raw.y + 0.1, raw.z, 0.19);
        fit(raw.x, raw.y - (1.58 - 1.12 * inset) * (1 - prone), raw.z, 0.19);
      }
    }
    const crop = limitLens / framing;
    const zoomTarget = ease(prev?.zoomTarget, Math.max(0.38, crop), 10);
    const zoom = ease(prev?.zoom, zoomTarget, zoomTarget < prev?.zoom ? 9 : 3);
    prev = {
      subject,
      speaking,
      face,
      partner,
      span,
      verticalSpan,
      together,
      panX,
      panY,
      panZ,
      t,
      frameTime,
      turnRate,
      x: raw.x,
      z: raw.z,
      anchorX: p.x,
      anchorY: p.y,
      anchorZ: p.z,
      az,
      height,
      tilt,
      steady,
      prone,
      ink,
      run,
      dx,
      dy,
      dz,
      tip,
      lastContact,
      pullTarget,
      rack,
      zoomTarget,
      zoom,
      vx,
      vz,
    };
    // Rax's film lens interpolates focus in dioptres. Its focal length
    // drives the renderer's field of view through the 24 mm film gate.
    // The gate is fitted to the frame's width. A landscape frame would cut
    // the same shot at the head and knees, so its lens is shorter.
    const widen = scope.innerWidth > scope.innerHeight ? 0.42 : 1;
    const lens = 0.88 * framing * widen * (painting ? zoom : Math.min(zoom, crop));
    const camera = pose({
      kind: "still", at: { x, y, z }, look: { x: lx, y: ly, z: lz },
      focusDistance, focusDistanceTo: Math.max(0.35, bank),
      focalLength: lens, focalLengthTo: lens * 0.91,
      aperture: 1.6 + 2.4 * Math.max(prone, back) + 0.6 * run +
        4 * together - 0.45 * track + 0.15 * ink,
      apertureTo: 2.8,
      seconds: 1, ease: "linear",
    }, reveal);
    return {
      x,
      y,
      z,
      lx,
      ly,
      lz,
      // The game's camera.face describes a docked screen with dimensions.
      // A numeric close-up weight there makes the projector scale undefined.
      faceWeight: face,
      yaw: camera.yaw,
      pitch: camera.pitch,
      focusDistance: camera.focusDistance,
      focalLength: camera.focalLength,
      aperture: camera.aperture,
    };
  };
}

// The game also has an all-player view that otherwise replaces every
// operator shot. Let the close camera frame the stage, retaining the game's
// wrist, plunge, open-water, and landing cameras.
export function preferCloseCamera(source) {
  return source
    // A landing must not interrupt the player-free standby recording.
    .replace("if (follow?.locked) {", "if (onAir && follow?.locked) {")
    .replace("groupShot = follow.shot;", "groupShot = { ...follow.shot, focalLength: 42 };")
    .replace(
      /const cast = members\.filter\(liveSubject\);\s*groupShot = liveGroup\([^;]+;\s*groupShot \?\?= follow\?\.shot;/,
      `const actor = snapshot.players[ghostOf];
      if (follow?.shot && (actor?.swimming || Math.hypot(actor?.x, actor?.z) > WALK.outer)) {
        groupShot = { ...follow.shot, focalLength: 55 };
      }`,
    );
}
