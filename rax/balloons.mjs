// Shared stage toy. The server advances lift, rider load and rope constraints
// once per world tick; clients draw the same knot positions from its snapshot.
import { airAt, sun } from './air.mjs';
import { clock, skyOf } from './sky.mjs';
import { CFG, DT, HZ, direction } from './world.mjs';

export const BALLOON_NOZZLE = Object.freeze({ x: 0, y: 1, z: 9 });
const RADIUS = 1.05,
  LINKS = 8,
  LENGTH = 2.8,
  CUT = 6 * HZ,
  MAX_BALLOONS = 5;
const limit = (x, lo, hi) => Math.max(lo, Math.min(hi, x));
const round = (n) => Math.round(n * 1000) / 1000;
const xyz = (p) => ({ x: p.x, y: p.y, z: p.z });

// Entry along a unit ray, including starting inside the envelope.
export function rayBalloon(from, dir, b, far) {
  const x = from.x - b.x,
    y = from.y - b.y,
    z = from.z - b.z;
  const outside = x * x + y * y + z * z - b.r * b.r;
  if (outside <= 0) return 0;
  const along = -(x * dir.x + y * dir.y + z * dir.z);
  const discriminant = along * along - outside;
  if (along < 0 || discriminant < 0) return Infinity;
  const entry = along - Math.sqrt(discriminant);
  return entry <= far ? entry : Infinity;
}

function makeBalloon(id, tick, nozzle) {
  const rope = Array.from({ length: LINKS + 1 }, (_, i) => {
    const p = { ...nozzle, y: nozzle.y + 0.08 * (1 - i / LINKS) };
    return { ...p, old: { ...p } };
  });
  return {
    id,
    born: tick,
    x: nozzle.x,
    y: nozzle.y + 0.21,
    z: nozzle.z,
    vx: 0,
    vy: 0,
    vz: 0,
    r: 0.13,
    tethered: true,
    rope,
  };
}

function stepRope(b, nozzle, wind, length, seats) {
  const rope = b.rope,
    tip = rope[LINKS],
    knot = rope[0];
  Object.assign(knot, { x: b.x, y: b.y - b.r, z: b.z });
  for (let i = 1; i <= LINKS; i++) {
    const p = rope[i],
      prev = xyz(p);
    if (i === LINKS && b.tethered) Object.assign(p, nozzle);
    else {
      p.x += (p.x - p.old.x) * 0.976 + wind.x * 0.6 * DT * DT;
      p.y += (p.y - p.old.y) * 0.976 - 9.81 * DT * DT;
      p.z += (p.z - p.old.z) * 0.976 + wind.z * 0.6 * DT * DT;
    }
    p.old = prev;
  }
  // A hand pulls the particular segment it grips, even in a crosswind.
  for (const s of seats) {
    const p = s?.player;
    if (p?.alive && p.balloon === b.id && p.balloonGrip > 0) {
      const i = Math.max(1, Math.round(p.balloonGrip));
      if (i !== LINKS || !b.tethered) rope[i].y -= 20 * DT * DT;
    }
  }
  for (let pass = 0; pass < 8; pass++)
    for (let i = 1; i <= LINKS; i++) {
      const a = rope[i - 1],
        c = rope[i];
      const dx = c.x - a.x,
        dy = c.y - a.y,
        dz = c.z - a.z;
      const dist = Math.hypot(dx, dy, dz) || 1e-6;
      const change = (dist - length / LINKS) / dist;
      const wa = a === knot ? 0 : 1,
        wc = c === tip && b.tethered ? 0 : 1;
      const pull = change / (wa + wc);
      a.x += dx * pull * wa;
      a.y += dy * pull * wa;
      a.z += dz * pull * wa;
      c.x -= dx * pull * wc;
      c.y -= dy * pull * wc;
      c.z -= dz * pull * wc;
      if (wc) c.y = Math.max(0.04, c.y);
    }
}

function ropePoint(b, grip) {
  const u = limit(grip, 0, LINKS),
    i = Math.min(LINKS - 1, Math.floor(u)),
    f = u - i;
  const a = b.rope[i],
    c = b.rope[i + 1];
  return { x: a.x + (c.x - a.x) * f, y: a.y + (c.y - a.y) * f, z: a.z + (c.z - a.z) * f };
}

// A springy contact between envelopes. Resolve once per pair, before the
// tethers pull tight and before riders follow the final positions.
function bumpBalloons(balls) {
  for (let i = 0; i < balls.length; i++)
    for (let j = i + 1; j < balls.length; j++) {
      const a = balls[i],
        b = balls[j];
      const dx = b.x - a.x,
        dy = b.y - a.y,
        dz = b.z - a.z;
      const distance = Math.hypot(dx, dy, dz);
      const overlap = a.r + b.r - distance;
      if (overlap <= 0) continue;
      const nx = distance ? dx / distance : 1,
        ny = distance ? dy / distance : 0,
        nz = distance ? dz / distance : 0;
      const ma = 0.25 + a.r ** 3,
        mb = 0.25 + b.r ** 3;
      const aShare = mb / (ma + mb),
        bShare = 1 - aShare;
      const speed = (b.vx - a.vx) * nx + (b.vy - a.vy) * ny + (b.vz - a.vz) * nz;
      const impulse = Math.max(0, -1.35 * speed);
      a.x -= nx * overlap * aShare;
      a.y -= ny * overlap * aShare;
      a.z -= nz * overlap * aShare;
      b.x += nx * overlap * bShare;
      b.y += ny * overlap * bShare;
      b.z += nz * overlap * bShare;
      a.vx -= nx * impulse * aShare;
      a.vy -= ny * impulse * aShare;
      a.vz -= nz * impulse * aShare;
      b.vx += nx * impulse * bShare;
      b.vy += ny * impulse * bShare;
      b.vz += nz * impulse * bShare;
    }
}

export class BalloonDispenser {
  constructor(nozzle = BALLOON_NOZZLE) {
    this.nozzle = nozzle;
    this.balls = [];
    this.serial = 0;
    this.next = 0;
  }

  pop(b, seats, tick, emit, attacker = -1) {
    const i = this.balls.indexOf(b);
    if (i < 0) return;
    this.balls.splice(i, 1);
    for (const s of seats) if (s?.player.balloon === b.id) this.release(s.player, b);
    if (b.tethered) this.next = tick + Math.round(0.35 * HZ);
    emit('balloonpop', { balloon: b.id, at: xyz(b), attacker });
  }

  release(p, b) {
    delete p.balloon;
    delete p.balloonGrip;
    delete p.balloonVault;
    Object.assign(p, { onGround: false, vx: b.vx, vy: b.vy, vz: b.vz });
  }

  // A jump press catches the nearest segment within arm's reach. With the hand
  // near the knot a second jump vaults onto the balloon; on top it jumps off.
  control(s, p, c, fresh) {
    if (!p.alive || p.bike) return false;
    const held = !!(c.buttons & 1);
    const jump = fresh && held && !s.balloonJump;
    if (fresh) s.balloonJump = held;
    let b = this.balls.find((b) => b.id === p.balloon);
    if (!b && p.balloon) {
      delete p.balloon;
      delete p.balloonGrip;
    }
    if (!b) {
      if (jump) s.balloonCatch = Math.round(HZ * 0.45);
      if (!s.balloonCatch || s.balloonGrace) return false;
      let reach = 0.96,
        best = null;
      for (const candidate of this.balls) {
        if (candidate.r < 0.45) continue;
        for (let i = 0; i <= LINKS; i++) {
          const q = candidate.rope[i];
          const d = Math.hypot(p.x - q.x, p.y + 0.15 - q.y, p.z - q.z);
          if (d < reach) {
            reach = d;
            best = { b: candidate, grip: Math.max(0.15, i) };
          }
        }
      }
      if (!best) return false;
      s.balloonCatch = 0;
      p.balloon = best.b.id;
      p.balloonGrip = best.grip;
      p.onGround = false;
      return true;
    }
    p.yaw = c.yaw ?? p.yaw;
    p.pitch = c.pitch ?? p.pitch;
    if (jump) {
      if (p.balloonGrip > 0 && p.balloonGrip <= 1.2) {
        p.balloonGrip = 0;
        p.balloonVault = 1;
      } else {
        this.release(p, b);
        p.vy += 6.2;
        const f = direction(p.yaw);
        p.vx += 2.0 * f.x;
        p.vz += 2.0 * f.z;
        s.balloonGrace = 18;
        return true;
      }
    }
    if (!p.balloonVault && p.balloonGrip > 0)
      p.balloonGrip = limit(p.balloonGrip - (c.fwd || 0) * 4.5 * DT, 0.15, LINKS);
    else if (!p.balloonVault && (c.duck || (c.buttons & 2))) {
      p.balloonGrip = 0.3;
      p.balloonVault = -1;
    }
    const ahead = direction(p.yaw),
      right = direction(p.yaw - 90);
    const forward = p.balloonGrip === 0 ? c.fwd || 0 : 0;
    b.vx += 2.4 * DT * ((c.right || 0) * right.x + forward * ahead.x);
    b.vz += 2.4 * DT * ((c.right || 0) * right.z + forward * ahead.z);
    return true;
  }

  step(tick, seats, weather, emit, seconds = tick * DT) {
    if (tick >= this.next && !this.balls.some((b) => b.tethered) && this.balls.length < MAX_BALLOONS) {
      this.balls.push(makeBalloon(++this.serial, tick, this.nozzle));
    }
    for (const s of seats) {
      if (s?.balloonGrace) s.balloonGrace--;
      if (s?.balloonCatch) s.balloonCatch--;
    }
    const day = sun(skyOf(clock(seconds * 1000), weather?.rise, weather?.set));
    bumpBalloons(this.balls);
    for (const b of [...this.balls]) {
      const age = tick - b.born;
      b.r = 0.13 + (RADIUS - 0.13) * Math.min(1, age / (2.8 * HZ));
      const length = Math.min(LENGTH, 0.08 + age * DT * 0.74);
      if (b.tethered && age >= CUT) {
        b.tethered = false;
        this.next = tick + Math.round(1.1 * HZ);
        emit('ballooncut', { balloon: b.id, at: xyz(this.nozzle) });
      }
      const wind = airAt(weather, b.x, b.y, b.z, seconds, { day });
      let load = 0;
      for (const s of seats) if (s?.player.alive && s.player.balloon === b.id) load++;
      b.vx += (wind.x * 0.62 - b.vx) * 0.62 * DT;
      b.vz += (wind.z * 0.62 - b.vz) * 0.62 * DT;
      b.vy += (2.85 * (b.r / RADIUS) ** 3 - load * 1.85 + wind.y * 0.5 - 0.8 * b.vy) * DT;
      b.x += b.vx * DT;
      b.y += b.vy * DT;
      b.z += b.vz * DT;
      b.y = Math.max(b.r + 0.12, b.y);
      if (b.tethered) {
        const dx = b.x - this.nozzle.x,
          dy = b.y - b.r - this.nozzle.y,
          dz = b.z - this.nozzle.z;
        const dist = Math.hypot(dx, dy, dz);
        if (dist > length) {
          const n = [dx / dist, dy / dist, dz / dist],
            over = dist - length;
          const separating = Math.max(0, n[0] * b.vx + n[1] * b.vy + n[2] * b.vz);
          b.x -= n[0] * over;
          b.y -= n[1] * over;
          b.z -= n[2] * over;
          b.vx -= n[0] * separating;
          b.vy -= n[1] * separating;
          b.vz -= n[2] * separating;
        }
      }
      stepRope(b, this.nozzle, wind, length, seats);
      for (const s of seats) {
        const p = s?.player;
        if (!p?.alive || p.bike || (p.balloon && p.balloon !== b.id)) continue;
        if (!p.balloon && !s.balloonGrace) {
          const feet = p.y - CFG.eyeHeight,
            top = b.y + b.r;
          const dx = p.x - b.x,
            dz = p.z - b.z,
            flat = Math.hypot(dx, dz);
          if (
            b.r > 0.55 &&
            flat < b.r * 0.8 &&
            p.vy <= b.vy &&
            feet >= top - 0.22 &&
            feet <= top + 0.12
          ) {
            p.balloon = b.id;
            p.balloonGrip = 0;
          } else {
            const dy = limit(b.y, feet + 0.15, p.y) - b.y,
              dist = Math.hypot(dx, dy, dz);
            if (dist < b.r + 0.25 && dist > 0.001) {
              const shove = Math.min(18, (b.r + 0.25 - dist) * 22);
              b.vx -= (dx / dist) * shove * DT;
              b.vy -= (dy / dist) * shove * DT;
              b.vz -= (dz / dist) * shove * DT;
            }
          }
        }
        if (p.balloon !== b.id) continue;
        const top = p.balloonGrip === 0,
          q = top ? b : ropePoint(b, p.balloonGrip);
        const old = xyz(p);
        Object.assign(p, {
          x: q.x,
          y: Math.max(CFG.eyeHeight, q.y + (top ? b.r + CFG.eyeHeight : -0.15)),
          z: q.z,
          onGround: top,
        });
        // Swing around the skin from the knot onto the crown.
        if (p.balloonVault) {
          const sign = Math.sign(p.balloonVault);
          const fraction = sign > 0 ? 1 - p.balloonVault : -p.balloonVault;
          const angle = Math.PI * fraction;
          const away = direction(p.yaw + 180);
          const offset = Math.sin(angle) * (b.r + 0.35);
          p.x = b.x + away.x * offset;
          p.z = b.z + away.z * offset;
          p.y = Math.max(
            CFG.eyeHeight,
            b.y - Math.cos(angle) * b.r + fraction * CFG.eyeHeight - (1 - fraction) * 0.15,
          );
          p.onGround = false;
          p.balloonVault -= sign * DT / 0.48;
          if (p.balloonVault * sign <= 0) delete p.balloonVault;
        }
        p.vx = limit((p.x - old.x) / DT, -12, 12);
        p.vy = limit((p.y - old.y) / DT, -12, 12);
        p.vz = limit((p.z - old.z) / DT, -12, 12);
      }
      if (b.y > 28 || Math.hypot(b.x, b.z) > 24 || age > HZ * 60) this.pop(b, seats, tick, emit);
    }
  }

  snapshot() {
    return this.balls.map((b) => ({
      id: b.id,
      x: round(b.x),
      y: round(b.y),
      z: round(b.z),
      r: round(b.r),
      tethered: b.tethered,
      rope: b.rope.map((p) => [round(p.x), round(p.y), round(p.z)]),
    }));
  }
}
