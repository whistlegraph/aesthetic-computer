// The perimeter stays pinned to the frame. Each interior node has a vertical
// spring and shares tension with its four neighbours. Distance is in metres.
const MAX_IMPACT = 42;
export const TRAMPOLINE = Object.freeze({ x: 3.6, z: 3.6, half: 2.7, height: 2.55, size: 7 });
export const TOWER_TRAMPOLINE = Object.freeze({ x: 0, z: 0, half: 14, height: 2.55, size: 7, round: true });
// 🤸 The bowl's mat (2026-12-06, @jeffrey: "lets put a trampoline in center of bowl right now … it should be built into the bowl so you can skate over it"): sunk in the middle of the court, its rest surface the court's own floor. `flush`: level with the deck. `pit`: clearance for the sprung cloth (world.mjs move; a wheel rolls over the court as if no mat were there). `ring`: the width of the pad drawn round it, level with the stone. `dip`: how far the cloth can go down, short of the pit's floor.
// 🫧 Twice as wide and one smooth sheet (2026-12-19, @jeffrey: "can the tramp be smooth shaded now … so it looks really cool when u bounce … like twice the current diameter"). `smooth`: the disk is laid on the lattice without the old creases along its diagonals, and the cloth between nodes is a curve through them where a mat's is flat cells (gridPoint, trampolineHeight), so the feet ride the same rounded dent the light is worked out on (trampoline-props.mjs bowlTrampolineMat).
export const BOWL_TRAMPOLINE = Object.freeze({ x: 0, z: 0, half: 3.6, springs: .09, height: 0, size: 7, round: true, smooth: true, flush: true, pit: 0.44, ring: 0.14, dip: 0.42,
  // 🌀 Its spring (2026-12-07, @jeffrey: "can we improve the spring on the tamp … longer springiness … more dynmaic wooomp"): softer and less damped than a mat's (Trampoline.step: `tension` between nodes, `stiffness` back to rest, `damping`), a landing that throws the cloth harder (`thump`), and a body that rides it down for longer before it goes (`release` ticks, where a mat's is TRAMPOLINE_TIMING's).
  tension: 72, stiffness: 46, damping: 2.2, thump: 1.5, release: 18,
  // Extra takeoff speed (m/s) fades toward the rail. The return builds on
  // the incoming speed, up to the fastest impact the cloth can register.
  startBoost: 7, returnBoost: 3, maxLaunch: MAX_IMPACT });
export const trampolineGeometry = (mode, bare) => bare ? (mode === 'practice' ? BOWL_TRAMPOLINE : null) : mode === 'tower-trampoline' ? TOWER_TRAMPOLINE : TRAMPOLINE;
const { x: cx, z: cz, half, height, size } = TRAMPOLINE;
// Fixed simulation ticks since the feet first loaded the bed.
export const TRAMPOLINE_TIMING = Object.freeze({ release: 16 });
const tread = 0.36,
  rim = half + 0.22;
export const TRAMPOLINE_STEPS = Array.from({ length: 10 }, (_, i) => {
  const xMax = cx - half - (9 - i) * tread,
    yMax = ((i + 1) * height) / 10;
  return {
    type: 'box',
    fixture: 'trampolineStep',
    stair: true,
    xMin: xMax - tread,
    xMax,
    yMin: yMax - 0.075,
    yMax,
    zMin: cz - 0.5,
    zMax: cz + 0.5,
  };
});
export const TRAMPOLINE_POSTS = [-1, 1].flatMap((sx) =>
  [-1, 1].map((sz) => {
    const x = cx + sx * (rim - 0.15),
      z = cz + sz * (rim - 0.15);
    return {
      type: 'box',
      fixture: 'trampolinePost',
      xMin: x - 0.06,
      xMax: x + 0.06,
      yMin: 0,
      yMax: height - 0.13,
      zMin: z - 0.06,
      zMax: z + 0.06,
    };
  }),
);
const clamp = (v, lo, hi) => Math.max(lo, Math.min(hi, v));
function radiusAt(g, x, z) {
  const dx = x - g.x, dz = z - g.z;
  return g.round ? Math.hypot(dx, dz) : Math.max(Math.abs(dx), Math.abs(dz));
}
// Map each ray of the disk onto the pinned square lattice perimeter. This
// keeps the ring fixed at every angle and uses the same compact wire format.
function gridPoint(g, x, z) {
  const dx = x - g.x, dz = z - g.z, side = Math.max(Math.abs(dx), Math.abs(dz));
  if (g.smooth) {
    // (The elliptical map of a disk onto a square: the same pinned rim at every angle, round in the middle, and no fold anywhere inside.)
    const far = Math.max(g.half, Math.hypot(dx, dz)), u = dx / far, v = dz / far, mid = (size - 1) / 2;
    const arm = (a, b) => (Math.sqrt(Math.max(0, 2 + a*a - b*b + 2*Math.SQRT2*a)) - Math.sqrt(Math.max(0, 2 + a*a - b*b - 2*Math.SQRT2*a))) / 2;
    return [clamp(mid + mid * arm(u, v), 0, size-1), clamp(mid + mid * arm(v, u), 0, size-1)];
  }
  const scale = (g.round && side ? Math.hypot(dx, dz) / side : 1) * (size - 1) / (2 * g.half);
  const mid = (size - 1) / 2;
  return [clamp(mid + dx * scale, 0, size-1), clamp(mid + dz * scale, 0, size-1)];
}

// The wire carries only the internal 5×5 nodes, in alternating millimetres
// and centimetres per second. [] represents a still, unloaded bed.
function displacement(state, i, j) {
  if (!state || i <= 0 || j <= 0 || i >= size - 1 || j >= size - 1) return 0;
  return state.heights ? state.heights[j * size + i] : (state[((j - 1) * (size - 2) + i - 1) * 2] || 0) / 1000;
}
// (Catmull-Rom: the curve through four nodes in a row, between the middle two.)
const curve = (p, q, r, s, t) => q + .5 * t * (r - p + t * (2*p - 5*q + 4*r - s + t * (3*(q - r) + s - p)));
// 🧵 A place on the cloth, worked out once (2026-12-24, @jeffrey: "see if we
// can get this bounce loop rendering smooth"). The cloth's height at a place
// is the same sum of its nodes every frame, with only the nodes moving, and a
// bouncing bed asked for it five times a point through sixteen node lookups
// each: 1.6 ms of every frame in Chrome and more in the Mac app. `clothSample`
// keeps the nodes and their shares; `clothHeights` lays the nodes out once a
// frame; `sampledHeight` is then sixteen multiplications. It agrees with
// `trampolineHeight` to the last few bits (test/trampoline.test.mjs).
const cubic = (t) => [.5 * t * (-1 + t * (2 - t)), 1 + .5 * t * t * (-5 + 3 * t), .5 * t * (1 + t * (4 - 3 * t)), .5 * t * t * (t - 1)];
const pinned = (i, j) => i <= 0 || j <= 0 || i >= size - 1 || j >= size - 1;
export function clothSample(geometry, x, z) {
  const [u, v] = gridPoint(geometry, x, z), i = Math.floor(u), j = Math.floor(v), a = u - i, b = v - j;
  const nodes = [], shares = [];
  const add = (m, n, share) => { if (share && !pinned(m, n)) { nodes.push(n * size + m); shares.push(share); } };
  if (geometry.smooth) {
    const wa = cubic(a), wb = cubic(b);
    for (let n = 0; n < 4; n++) for (let m = 0; m < 4; m++) add(i - 1 + m, j - 1 + n, wa[m] * wb[n]);
    return { nodes: Int16Array.from(nodes), shares: Float64Array.from(shares), base: geometry.height, low: -geometry.dip, high: .42 };
  }
  add(i, j, (1 - a) * (1 - b)); add(i + 1, j, a * (1 - b)); add(i, j + 1, (1 - a) * b); add(i + 1, j + 1, a * b);
  return { nodes: Int16Array.from(nodes), shares: Float64Array.from(shares), base: geometry.height, low: -Infinity, high: Infinity };
}
// (Every node of the lattice in metres, the pinned edge at 0, from a live bed or its wire form.)
export function clothHeights(state, into = new Float64Array(size * size)) {
  for (let j = 0; j < size; j++) for (let i = 0; i < size; i++) into[j * size + i] = displacement(state, i, j);
  return into;
}
export function sampledHeight(heights, sample) {
  const { nodes, shares } = sample;
  let h = 0;
  for (let k = 0; k < nodes.length; k++) h += heights[nodes[k]] * shares[k];
  return sample.base + (h < sample.low ? sample.low : h > sample.high ? sample.high : h);
}
export function trampolineHeight(state, x, z, geometry = state?.geometry || TRAMPOLINE) {
  const [u, v] = gridPoint(geometry, x, z),
    i = Math.floor(u),
    j = Math.floor(v),
    a = u - i,
    b = v - j;
  if (geometry.smooth) {
    const row = (n) => curve(displacement(state, i-1, n), displacement(state, i, n), displacement(state, i+1, n), displacement(state, i+2, n), a);
    return geometry.height + clamp(curve(row(j-1), row(j), row(j+1), row(j+2), b), -geometry.dip, 0.42);
  }
  return (
    geometry.height +
    (1 - b) * ((1 - a) * displacement(state, i, j) + a * displacement(state, i + 1, j)) +
    b * ((1 - a) * displacement(state, i, j + 1) + a * displacement(state, i + 1, j + 1))
  );
}

// A spectator watches remote bodies on the interpolation clock. Use those same
// two authoritative ticks for the cloth beneath them; never cross a scheme change.
export function sampleTrampoline(history, tick, field = 'trampoline') {
  if (!history.length) return null;
  let i = history.length - 1;
  while (i > 0 && history[i].tick > tick) i--;
  const a = history[i],
    b = history[i + 1];
  const from = a[field], to = b?.[field];
  if (!from || !to || a.stageScheme !== b.stageScheme || tick <= a.tick) return from;
  if (!from.length && !to.length) return from;
  const t = (tick - a.tick) / (b.tick - a.tick);
  const length = Math.max(from.length, to.length);
  return Array.from({ length }, (_, k) => (from[k] || 0) * (1 - t) + (to[k] || 0) * t);
}

export class Trampoline {
  constructor(packed = [], geometry = TRAMPOLINE) {
    this.geometry = geometry;
    this.heights = new Float64Array(size * size);
    this.velocities = new Float64Array(size * size);
    this.forces = new Float64Array(size * size);
    this.active = packed.length > 0;
    for (let j = 1, n = 0; j < size - 1; j++)
      for (let i = 1; i < size - 1; i++) {
        this.heights[j * size + i] = (packed[n++] || 0) / 1000;
        this.velocities[j * size + i] = (packed[n++] || 0) / 100;
      }
  }
  // Find the first downward crossing of the cloth within a rocket step.
  // A flush bed shares the court's collision plane when the cloth dips.
  rocketContact(from, dir, distance, floor = 0) {
    if (dir.y >= 0) return null;
    const g = this.geometry;
    const gap = t => {
      const x = from.x + dir.x * t, z = from.z + dir.z * t;
      const top = trampolineHeight(this, x, z);
      return from.y + dir.y * t - floor - (g.flush ? Math.max(g.height, top) : top);
    };
    if (gap(0) < 0) return null;
    let lo = 0;
    for (let i = 1; i <= 4; i++) {
      let hi = distance * i / 4;
      if (gap(hi) > 1e-8) { lo = hi; continue; }
      for (let k = 0; k < 14; k++) {
        const mid = (lo + hi) / 2;
        if (gap(mid) > 0) lo = mid;
        else hi = mid;
      }
      const x = from.x + dir.x * hi, z = from.z + dir.z * hi;
      return radiusAt(g, x, z) < g.half ? hi : null;
    }
    return null;
  }
  // A footprint loads several nodes; at the edge the pinned rail takes a
  // progressively larger share. Force sums from every player before stepping.
  press(x, z, force) {
    const [u, v] = gridPoint(this.geometry, x, z);
    for (let j = 1; j < size - 1; j++)
      for (let i = 1; i < size - 1; i++) {
        const weight = Math.max(0, 1 - Math.hypot(u - i, v - j) / 1.85);
        this.forces[j * size + i] += weight * force;
      }
    this.active = true;
  }
  load(p) {
    if (!p?.alive || !p.trampoline || p.bike || p.balloon) return;
    // Two beds can have riders in the same room on the same tick.
    if (radiusAt(this.geometry, p.x, p.z) >= this.geometry.half) return;
    const push = p.trampolineBeat?.load || 0;
    this.press(p.x, p.z, -25 - 20 * p.trampoline.charge - 38 * push);
  }
  step(players, dt, local) {
    for (const p of players) if (!local || p?.seat !== local.seat) this.load(p);
    if (local) this.load(local);
    if (!this.active) return;
    const h = this.heights,
      v = this.velocities;
    const { tension = 98, stiffness = 85, damping = 3.8 } = this.geometry;
    for (let j = 1; j < size - 1; j++)
      for (let i = 1; i < size - 1; i++) {
        const k = j * size + i;
        const lap = h[k - 1] + h[k + 1] + h[k - size] + h[k + size] - 4 * h[k];
        v[k] += dt * (tension * lap - stiffness * h[k] - damping * v[k] + this.forces[k]);
      }
    this.forces.fill(0);
    let moving = false;
    const low = -(this.geometry.dip ?? 0.78);
    for (let k = 0; k < h.length; k++) {
      h[k] += v[k] * dt;
      if (h[k] < low || h[k] > 0.42) {
        h[k] = clamp(h[k], low, 0.42);
        v[k] *= -0.2;
      }
      if (Math.abs(h[k]) > 0.00045 || Math.abs(v[k]) > 0.004) moving = true;
    }
    this.active = moving;
    if (!moving) {
      h.fill(0);
      v.fill(0);
    }
  }
  snapshot() {
    if (!this.active) return [];
    const data = [];
    for (let j = 1; j < size - 1; j++)
      for (let i = 1; i < size - 1; i++) {
        const k = j * size + i;
        data.push(Math.round(this.heights[k] * 1000) || 0, Math.round(this.velocities[k] * 100) || 0);
      }
    return data;
  }
}

// Contact is resolved after the body's ordinary swept movement. Capture the
// incoming velocity before roof collision can zero it. The foot stays on the
// cloth through compression and releases as the moving bed turns back up.
const timing = TRAMPOLINE_TIMING;
function releaseSpeed(impact, spring, charge, result, streak) {
  if (result === 'start' || result === 'charged') return 9 + 5 * spring + charge * (7 + 5 * spring);
  if (result === 'good') return impact * (0.76 + 0.17 * spring) + 3 + 2.4 * spring + Math.min(streak, 6) * 0.6;
  return impact * (0.55 + 0.32 * spring);
}
export function trampolineContact(bed, prev, next, cmd, oldEye, eye, dt, roomTick, floor = 0) {
  delete next.trampoline;
  delete next.trampolineBeat;
  if (!bed || !next.alive || next.bike || next.balloon || radiusAt(bed.geometry, next.x, next.z) >= bed.geometry.half) return;
  const top = floor + trampolineHeight(bed, next.x, next.z),
    feet = prev.y - oldEye;
  const prior = prev.trampoline,
    last = prev.trampolineBeat,
    rebounds = last?.rebounds ?? 0;
  const held = cmd.noInput ? !!(prior?.held ?? last?.held) : !!(cmd.buttons & 1);
  const stepOn = prev.onGround && radiusAt(bed.geometry, prev.x, prev.z) >= bed.geometry.half && feet >= top - 0.29 && feet <= top + 0.03;
  const stood = prev.onGround && Math.abs(feet - top) < 0.015;
  // (Under a sunk mat there is nowhere to be: a body found below its cloth is on it.)
  if (!prior && !stepOn && !stood && (prev.vy > 0 || (feet < top - 0.08 && !bed.geometry.flush) || next.y - eye > top + 0.012)) {
    // Beneath the bed a whole upright body fits. A rising head can lift the
    // fabric, but cannot pass through it or acquire a rider contact from below.
    const underside = top - 0.04,
      head = 0.18;
    if (next.vy > 0 && prev.y + head <= underside + 0.02 && next.y + head >= underside) {
      bed.press(next.x, next.z, Math.min(5, next.vy * 0.22) / dt);
      next.y = underside - head;
      next.vy = -next.vy * 0.1;
      next.onGround = false;
      return;
    }
    // The cloth can spring above the old foot position while the server
    // waits for more input. A rider already launched is still in flight.
    if (!last || next.onGround || (last.phase !== 'rise' && feet < top - 0.08)) return;
    const rising = next.vy > 0,
      launch = last.launch || 1;
    next.trampolineBeat = {
      phase: rising ? 'rise' : 'fall',
      progress: clamp(rising ? 1 - next.vy / launch : -next.vy / launch, 0, 1),
      result:last.result, streak:last.streak, rebounds, held, launch, load:last.load,
    };
    return;
  }

  let impact = prior?.impact || 0;
  if (!prior) {
    impact = clamp(-Math.min(prev.vy, next.vy), 0, MAX_IMPACT);
    if (impact > 0) bed.press(next.x, next.z, -Math.min(8, impact * 0.42) * (bed.geometry.thump ?? 1) / dt);
  }
  const bouncing = impact > 3;
  const origin = prior?.origin ?? (bouncing || held ? roomTick : null);
  const ticks = origin == null ? 0 : (prior?.ticks || 0) + 1;
  // (A body sat on the sunk mat, as it arrives in the middle of the bowl, winds nothing up: standing is not a launch.)
  const crouch = !!(cmd.buttons & 2) && !(bed.geometry.flush && next.sitting);
  const charge = clamp((prior?.charge || 0) + (crouch ? dt * 2 : 0), 0, 1);
  const spring = clamp(1 - radiusAt(bed.geometry, next.x, next.z) / bed.geometry.half, 0, 1);
  const pump = !bouncing && !held && !cmd.noInput && !crouch && charge > 0.12;
  const clothSpeed = prior ? (top - prior.top) / dt : 0;
  const sharedLift = !bouncing && origin == null && clothSpeed > 1.65;
  // 🎯 The bed releases itself, and how much it gives back is where you landed: the nearer the middle, the higher (`aim`, 1 within the inner sixth or so, nothing at the rim). No button is held through a bounce, so a run of bounces is about turning in the air and coming down in the middle (2026-12-04, @jeffrey: "instead of holding a its closest to center and it automatically bounces u higher … then it becomes about flipping and landing"). Held, A only starts a bounce from standing.
  const pushTicks = held ? (prior?.pushTicks || 0) + 1 : 0;
  // The small bowl mat returns full energy over the inner fifth of its
  // radius, tapering to a passive bounce in the outer 15%.
  const aim = bed.geometry === BOWL_TRAMPOLINE
    ? clamp((spring - 0.15) / 0.65, 0, 1)
    : clamp((spring - (bed.geometry.aimEdge ?? .25)) / (bed.geometry.aimSpan ?? .6), 0, 1);
  const release = bouncing ? bed.geometry.release ?? timing.release : timing.release; // (how long the cloth carries a landing body down; a jump from standing still winds up in a mat's own time)
  const load = bouncing ? aim * aim * (3 - 2 * aim) : Math.min(1, pushTicks / (timing.release - 2));
  next.y = top + eye;
  if (ticks >= release || pump || sharedLift) {
    const result = pump ? 'charged' : load >= 0.85 ? 'good' : load > 0 ? 'partial' : 'miss';
    const streak = result === 'good' ? (last?.streak || 0) + 1 : 0;
    const passive = releaseSpeed(impact, spring, charge, 'miss', 0);
    const full = releaseSpeed(impact, spring, charge, 'good', streak) + (bed.geometry.returnBoost ?? 0);
    const startSpeed = releaseSpeed(0, spring, charge, 'start', 0);
    const kick = sharedLift ? clothSpeed * 1.15 : bouncing ? passive + (full - passive) * load
      : startSpeed * (pump ? 1 : .65 + .35 * load) + spring * (bed.geometry.startBoost ?? 0);
    next.vy = clamp(kick, 1, bed.geometry.maxLaunch ?? 36);
    next.onGround = false;
    bed.press(next.x, next.z, -next.vy * .16 / dt);
    next.trampolineBeat = { phase: 'rise', progress: 0, result, streak,
      rebounds: Math.min(Number.MAX_SAFE_INTEGER, rebounds + 1), load, held, launch: next.vy };
    return;
  }
  next.vy = 0;
  next.onGround = true;
  next.trampoline = {impact: bouncing ? impact : 0, ticks, charge, top, held, origin, pushTicks};
  next.trampolineBeat = {phase: origin == null ? 'ready' : 'compress', progress: ticks / release, load,
    rebounds: origin == null ? 0 : rebounds,
    result: last?.result || null, streak: last?.streak || 0, launch: last?.launch || 0};
}
