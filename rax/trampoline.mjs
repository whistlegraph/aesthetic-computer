// The perimeter stays pinned to the frame. Each interior node has a vertical
// spring and shares tension with its four neighbours. Distance is in metres.
export const TRAMPOLINE = Object.freeze({ x: 4.2, z: 4.5, half: 1.65, height: 0.72, size: 7 });
const { x: cx, z: cz, half, height, size } = TRAMPOLINE;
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
    if (p?.alive && p.trampoline && !p.bike && !p.balloon) this.press(p.x, p.z, -25 - 20 * p.trampoline.charge);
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
export function trampolineContact(bed, prev, next, cmd, oldEye, eye, dt) {
  delete next.trampoline;
  if (!bed || !next.alive || next.bike || next.balloon || !inside(next.x, next.z)) return;
  const top = trampolineHeight(bed, next.x, next.z),
    feet = prev.y - oldEye;
  const prior = prev.trampoline;
  // A grounded stride crossing the perimeter steps onto the padded edge.
  const stepOn = prev.onGround && !inside(prev.x, prev.z) && feet >= -0.03 && feet <= top + 0.03;
  const stood = prev.onGround && Math.abs(feet - top) < 0.015;
  if (!prior && !stepOn && !stood && (prev.vy > 0 || feet < top - 0.07 || next.y - eye > top + 0.012)) return;
  let impact = prior?.impact || 0,
    ticks = (prior?.ticks || 0) + 1;
  if (!prior) {
    impact = clamp(-Math.min(prev.vy, next.vy), 0, 28);
    if (impact > 0) bed.press(next.x, next.z, -Math.min(7.5, impact * 0.42) / dt);
  }
  const crouch = !!(cmd.buttons & 2);
  const charge = clamp((prior?.charge || 0) + (crouch ? dt * 2 : 0), 0, 1);
  const spring = clamp(1 - Math.max(Math.abs(next.x - cx), Math.abs(next.z - cz)) / half, 0, 1);
  const bounce = impact > 3 && ticks >= 6 && (top > (prior?.top ?? top) + 0.001 || ticks >= 16);
  const jump = !!(cmd.buttons & 1) && (cmd.jumpPressed ?? !prev.trampoline?.jump);
  const pump = !!prior && !crouch && !cmd.noInput && charge > 0.12;
  // One landing also lifts a settled neighbour when the cloth beneath their
  // feet rebounds faster than they can follow it under their own weight.
  const clothSpeed = prior ? (top - prior.top) / dt : 0;
  const sharedLift = prior && prior.ticks >= 6 && !impact && clothSpeed > 1.65;
  next.y = top + eye;
  if (bounce || jump || pump || sharedLift) {
    const assisted = jump || pump || (bounce && cmd.buttons & 1);
    const returned = impact * (0.48 + 0.43 * spring);
    const kick = assisted
      ? 8 + 4 * spring + charge * (7 + 5 * spring) + returned * 0.36
      : sharedLift
        ? clothSpeed * 1.15
        : returned;
    next.vy = clamp(kick, 1, 26);
    next.onGround = false;
    bed.press(next.x, next.z, (-next.vy * 0.16) / dt);
    return;
  }
  next.vy = 0;
  next.onGround = true;
  next.trampoline = {
    impact: impact > 3 ? impact : 0,
    ticks: Math.min(ticks, 16),
    charge,
    jump: !!(cmd.buttons & 1),
    top,
  };
}
