// The perimeter stays pinned to the frame. Each interior node has a vertical
// spring and shares tension with its four neighbours. Distance is in metres.
export const TRAMPOLINE = Object.freeze({ x: 3.6, z: 3.6, half: 2.7, height: 2.55, size: 7 });
const { x: cx, z: cz, half, height, size } = TRAMPOLINE;
// Fixed simulation ticks since the feet first loaded the bed.
export const TRAMPOLINE_TIMING = Object.freeze({ open: 8, close: 18, release: 27 });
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
const spacing = (2 * half) / (size - 1);
const clamp = (v, lo, hi) => Math.max(lo, Math.min(hi, v));
const inside = (x, z) => Math.abs(x - cx) < half && Math.abs(z - cz) < half;
const gridX = (x) => clamp((x - cx + half) / spacing, 0, size - 1);
const gridZ = (z) => clamp((z - cz + half) / spacing, 0, size - 1);

// The wire carries only the internal 5×5 nodes, in alternating millimetres
// and centimetres per second. [] represents a still, unloaded bed.
function displacement(state, i, j) {
  if (!state || i <= 0 || j <= 0 || i >= size - 1 || j >= size - 1) return 0;
  return state.heights ? state.heights[j * size + i] : (state[((j - 1) * (size - 2) + i - 1) * 2] || 0) / 1000;
}
export function trampolineHeight(state, x, z) {
  const u = gridX(x),
    v = gridZ(z),
    i = Math.floor(u),
    j = Math.floor(v),
    a = u - i,
    b = v - j;
  return (
    height +
    (1 - b) * ((1 - a) * displacement(state, i, j) + a * displacement(state, i + 1, j)) +
    b * ((1 - a) * displacement(state, i, j + 1) + a * displacement(state, i + 1, j + 1))
  );
}

// A spectator watches remote bodies on the interpolation clock. Use those same
// two authoritative ticks for the cloth beneath them; never cross a scheme change.
export function sampleTrampoline(history, tick) {
  if (!history.length) return null;
  let i = history.length - 1;
  while (i > 0 && history[i].tick > tick) i--;
  const a = history[i],
    b = history[i + 1];
  if (!a.trampoline || !b?.trampoline || tick <= a.tick) return a.trampoline;
  if (!a.trampoline.length && !b.trampoline.length) return a.trampoline;
  const t = (tick - a.tick) / (b.tick - a.tick);
  const length = Math.max(a.trampoline.length, b.trampoline.length);
  return Array.from({ length }, (_, k) => (a.trampoline[k] || 0) * (1 - t) + (b.trampoline[k] || 0) * t);
}

export class Trampoline {
  constructor(packed = []) {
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
  // A footprint loads several nodes; at the edge the pinned rail takes a
  // progressively larger share. Force sums from every player before stepping.
  press(x, z, force) {
    const u = gridX(x),
      v = gridZ(z);
    for (let j = 1; j < size - 1; j++)
      for (let i = 1; i < size - 1; i++) {
        const weight = Math.max(0, 1 - Math.hypot(u - i, v - j) / 1.85);
        this.forces[j * size + i] += weight * force;
      }
    this.active = true;
  }
  load(p) {
    if (p?.alive && p.trampoline && !p.bike && !p.balloon) this.press(p.x, p.z, -25 - 20 * p.trampoline.charge - (p.trampoline.held ? 18 : 0));
  }
  step(players, dt, local) {
    for (const p of players) if (!local || p?.seat !== local.seat) this.load(p);
    if (local) this.load(local);
    if (!this.active) return;
    const h = this.heights,
      v = this.velocities;
    for (let j = 1; j < size - 1; j++)
      for (let i = 1; i < size - 1; i++) {
        const k = j * size + i;
        const lap = h[k - 1] + h[k + 1] + h[k - size] + h[k + size] - 4 * h[k];
        v[k] += dt * (98 * lap - 85 * h[k] - 3.8 * v[k] + this.forces[k]);
      }
    this.forces.fill(0);
    let moving = false;
    for (let k = 0; k < h.length; k++) {
      h[k] += v[k] * dt;
      if (h[k] < -0.6 || h[k] > 0.35) {
        h[k] = clamp(h[k], -0.6, 0.35);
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
  if (result === 'early' || result === 'late') return impact * (0.44 + 0.17 * spring);
  return impact * (0.55 + 0.32 * spring);
}
function timingOf(ticks) {
  return ticks < timing.open ? 'compress' : ticks <= timing.close ? 'push' : 'release';
}
export function trampolineContact(bed, prev, next, cmd, oldEye, eye, dt, roomTick) {
  delete next.trampoline;
  delete next.trampolineBeat;
  if (!bed || !next.alive || next.bike || next.balloon || !inside(next.x, next.z)) return;
  const top = trampolineHeight(bed, next.x, next.z),
    feet = prev.y - oldEye;
  const prior = prev.trampoline,
    last = prev.trampolineBeat;
  const held = cmd.noInput ? !!prior?.held : !!(cmd.buttons & 1);
  const stepOn = prev.onGround && !inside(prev.x, prev.z) && feet >= top - 0.29 && feet <= top + 0.03;
  const stood = prev.onGround && Math.abs(feet - top) < 0.015;
  if (!prior && !stepOn && !stood && (prev.vy > 0 || feet < top - 0.08 || next.y - eye > top + 0.012)) {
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
    if (feet < top - 0.08 || next.onGround || !last) return;
    const rising = next.vy > 0,
      launch = last.launch || 1;
    next.trampolineBeat = {
      phase: rising ? 'rise' : 'fall',
      progress: clamp(rising ? 1 - next.vy / launch : -next.vy / launch, 0, 1),
      result:last.result, streak:last.streak, launch,
    };
    return;
  }

  let impact = prior?.impact || 0;
  if (!prior) {
    impact = clamp(-Math.min(prev.vy, next.vy), 0, 42);
    if (impact > 0) bed.press(next.x, next.z, -Math.min(8, impact * 0.42) / dt);
  }
  const bouncing = impact > 3;
  const origin = prior?.origin ?? (bouncing || held ? roomTick : null);
  const ticks = origin == null ? 0 : (prior?.ticks || 0) + 1;
  const crouch = !!(cmd.buttons & 2);
  const charge = clamp((prior?.charge || 0) + (crouch ? dt * 2 : 0), 0, 1);
  const spring = clamp(1 - Math.max(Math.abs(next.x - cx), Math.abs(next.z - cz)) / half, 0, 1);
  const pump = !bouncing && !held && !cmd.noInput && !crouch && charge > 0.12;
  const clothSpeed = prior ? (top - prior.top) / dt : 0;
  const sharedLift = !bouncing && origin == null && clothSpeed > 1.65;
  // A missing command keeps the grip. Only a held-to-up edge on this contact scores.
  const released = prior?.held && !held && !cmd.noInput;
  next.y = top + eye;
  if (released || ticks >= timing.release || pump || sharedLift) {
    let result = held ? 'late' : 'miss';
    if (released) {
      const age = Number.isFinite(cmd.matReleaseTick) ? cmd.matReleaseTick - origin + 1 : ticks;
      result = age < timing.open ? 'early' : age <= timing.close ? 'good' : 'late';
    } else if (pump) result = 'charged';
    const streak = result === 'good' ? (last?.streak || 0) + 1 : 0;
    const startSpeed = releaseSpeed(0, spring, charge, 'start', 0);
    const kick = sharedLift ? clothSpeed * 1.15 : bouncing ? releaseSpeed(impact, spring, charge, result, streak)
      : startSpeed * (result === 'good' || pump ? 1 : .65);
    next.vy = clamp(kick, 1, 36);
    next.onGround = false;
    bed.press(next.x, next.z, -next.vy * .16 / dt);
    next.trampolineBeat = { phase: 'rise', progress: 0, result, streak, launch: next.vy };
    return;
  }
  next.vy = 0;
  next.onGround = true;
  next.trampoline = {impact: bouncing ? impact : 0, ticks, charge, top, held, origin};
  next.trampolineBeat = {phase: origin == null ? 'ready' : timingOf(ticks), progress: ticks / timing.release,
    result: last?.result || null, streak: last?.streak || 0, launch: last?.launch || 0};
}
