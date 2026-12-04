// Shared stage toy. The server advances lift, rider load and rope constraints
// once per world tick; clients draw the same knot positions from its snapshot.
import { airAt, sun } from './air.mjs';
import { clock, skyOf } from './sky.mjs';
import { CFG, DT, HZ, direction, eyeHeightOf } from './world.mjs';
import { endWings } from './wings.mjs';

import { BALLOON_NOZZLE } from './stage-furniture.mjs';
export { BALLOON_NOZZLE };
const RADIUS = 1.05,
  LINKS = 8,
  LENGTH = 2.8,
  CUT = 6 * HZ,
  MAX_BALLOONS = 5;
const limit = (x, lo, hi) => Math.max(lo, Math.min(hi, x));
const round = (n) => Math.round(n * 1000) / 1000;
const xyz = (p) => ({ x: p.x, y: p.y, z: p.z });

// Compress the vertical axis and conserve the gas volume by widening both others.
export function balloonRadii(b) {
  const height = 1 - limit(b.squash || 0, -0.2, 0.43);
  return { horizontal: b.r / Math.sqrt(height), vertical: b.r * height };
}

// Scale the ray into the unit sphere. Its parameter still measures world metres.
export function rayBalloon(from, dir, b, far, padding = 0) {
  const { horizontal, vertical } = balloonRadii(b);
  const h = horizontal + padding, v = vertical + padding;
  const x = (from.x - b.x) / h, y = (from.y - b.y) / v, z = (from.z - b.z) / h;
  const dx = dir.x / h, dy = dir.y / v, dz = dir.z / h;
  const outside = x * x + y * y + z * z - 1;
  if (outside <= 0) return 0;
  const along = -(x * dx + y * dy + z * dz);
  const speed = dx * dx + dy * dy + dz * dz;
  const disc = along * along - speed * outside;
  if (along <= 0 || disc < 0) return Infinity;
  const entry = outside / (along + Math.sqrt(disc));
  return entry <= far ? entry : Infinity;
}

function radiusAlong(b, ny) {
  const { horizontal, vertical } = balloonRadii(b);
  return 1 / Math.sqrt((1 - ny * ny) / horizontal ** 2 + ny * ny / vertical ** 2);
}

function exciteSkin(b, speed, ny) {
  // A pole strike flattens the envelope. A side strike stretches it upward.
  b.squashSpeed += limit(speed, 0, 12) * (1.15 * ny * ny - 0.32);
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
    floatY: nozzle.y + 0.21,
    floatVy: 0,
    squash: 0,
    squashSpeed: 0,
    tethered: true,
    rope,
  };
}

function stepRope(b, nozzle, wind, length, seats) {
  const rope = b.rope,
    tip = rope[LINKS],
    knot = rope[0];
  Object.assign(knot, { x: b.x, y: b.y - balloonRadii(b).vertical, z: b.z });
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
      const nx = distance ? dx / distance : 1,
        ny = distance ? dy / distance : 0,
        nz = distance ? dz / distance : 0;
      const overlap = radiusAlong(a, ny) + radiusAlong(b, ny) - distance;
      if (overlap <= 0) continue;
      const ma = 0.25 + a.r ** 3,
        mb = 0.25 + b.r ** 3;
      const aShare = mb / (ma + mb),
        bShare = 1 - aShare;
      const speed = (b.vx - a.vx) * nx + (b.vy - a.vy) * ny + (b.vz - a.vz) * nz;
      const impulse = Math.max(0, -1.35 * speed);
      exciteSkin(a, impulse * aShare, ny);
      exciteSkin(b, impulse * bShare, ny);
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

// The carrier height follows lift, drag and the mass actually hanging from it.
// The envelope can overshoot that moving height after an impact or change of load.
function floatBalloon(b, seats, wind, age) {
  let load = 0, compression = 0;
  for (const s of seats) {
    const p = s?.player;
    if (!p?.alive || p.balloon !== b.id) continue;
    const crown = !p.balloonGrip && !p.balloonVault;
    const crouch = p.crouchT || 0;
    p.crouchT = crouch + ((crown && s.balloonDuck ? 1 : 0) - crouch) * CFG.crouchLerp;
    const squat = p.crouchT - crouch;
    if (crown) {
      compression += 0.135 + p.crouchT * 0.165;
      b.vy -= squat * 1.55;
      b.squashSpeed += squat * 2.6;
      load++;
    } else {
      // Feet on the floor carry some of a hanging rider's weight. As the rope
      // rises clear of the floor their full weight transfers to the envelope.
      const hand = ropePoint(b, p.balloonGrip);
      const supported = p.balloonVault ? 1 : limit((hand.y - 0.15 - eyeHeightOf(p)) / 0.4, 0.14, 1);
      compression -= 0.055 * supported;
      load += supported;
    }
  }
  b.squashSpeed += (84 * (limit(compression, -0.15, 0.36) - b.squash) - 5.8 * b.squashSpeed) * DT;
  b.squash += b.squashSpeed * DT;
  if (b.squash < -0.2 || b.squash > 0.43) {
    b.squash = limit(b.squash, -0.2, 0.43);
    b.squashSpeed *= -0.2;
  }
  const volume = (b.r / RADIUS) ** 3;
  // Above the range, free balloons settle into a wind-borne hover.
  const lift = 2.85 * volume - 0.58 * Math.max(0, b.floatY - 7) - 5.2 * load
    + wind.y * 0.5 - 1.25 * b.floatVy;
  b.floatVy += lift * DT;
  b.floatY += b.floatVy * DT;
  const wake = Math.sin(age * DT * 3.5 + b.id * 2.4) * volume * (b.tethered ? 0.45 : 1.55);
  b.vy += (lift + 12 * (b.floatY - b.y) + 2.05 * (b.floatVy - b.vy) + wake) * DT;
}

function contactPlayer(b, s, p) {
  const { horizontal: h, vertical: v } = balloonRadii(b);
  const feet = p.y - eyeHeightOf(p);
  const dx = p.x - b.x, dz = p.z - b.z;
  const radial = (dx * dx + dz * dz) / (h * h);
  const relativeVy = p.vy - b.vy;
  if (b.r > 0.55 && radial < 0.82 ** 2 && relativeVy <= 0) {
    const surface = b.y + v * Math.sqrt(1 - radial);
    if (feet <= surface + 0.07 && feet - relativeVy * DT >= surface - 0.14) {
      b.vy += relativeVy * 0.47;
      exciteSkin(b, -relativeVy, 1);
      p.balloon = b.id;
      p.balloonGrip = 0;
      s.crownX = dx / h;
      s.crownZ = dz / h;
      endWings(p);
      return;
    }
  }
  // A capsule around the torso makes an upward head bump compress the pole
  // and transfers a running player's horizontal speed to the sidewall.
  const dy = limit(b.y, feet + 0.15, p.y) - b.y;
  const distance = Math.hypot(dx, dy, dz);
  if (distance < 1e-6) return;
  const nx = dx / distance, ny = dy / distance, nz = dz / distance;
  const overlap = radiusAlong(b, ny) + 0.23 - distance;
  if (overlap <= 0) return;
  const closing = Math.max(0, (b.vx - p.vx) * nx + (b.vy - p.vy) * ny + (b.vz - p.vz) * nz);
  const impulse = Math.min(12, closing * 0.56 + Math.min(18, overlap * 22) * DT);
  b.vx -= nx * impulse;
  b.vy -= ny * impulse;
  b.vz -= nz * impulse;
  p.vx += nx * closing * 0.25;
  p.vy += ny * closing * 0.25;
  p.vz += nz * closing * 0.25;
  exciteSkin(b, impulse, ny);
}

export class BalloonDispenser {
  constructor(nozzle = BALLOON_NOZZLE) {
    this.nozzle = nozzle;
    this.balls = [];
    this.serial = 0;
    this.flight = new WeakMap();
    this.next = 0;
  }

  // The page reports its flying eye, never a balloon id or an impact. Require
  // two consecutive plausible segments on this socket before applying contact.
  // Camera cuts, warps, long gaps and jumps in position break the flight path.
  droneContact(pilot, to, flight, pop) {
    if (flight !== 'fly' && flight !== 'boost') {
      this.flight.delete(pilot);
      return;
    }
    const from = this.flight.get(pilot);
    const sample = { ...xyz(to), at: to.at, continuous: false };
    this.flight.set(pilot, sample);
    if (!from) return;
    const dt = (to.at - from.at) / 1000;
    if (dt < 0.035 || dt > 0.35) return;
    const vx = (to.x - from.x) / dt, vy = (to.y - from.y) / dt, vz = (to.z - from.z) / dt;
    const speed = Math.hypot(vx, vy, vz);
    if (speed > 22) return; // normal flight tops out at 16 m/s, plus wind and sample jitter
    sample.continuous = true;
    if (!from.continuous) return;

    const rotor = 0.35;
    let first = null, earliest = Infinity;
    for (const b of this.balls) {
      // Work in the moving envelope's frame so the sweep also catches a balloon
      // drifting into a slow drone between the two position reports.
      const x = vx - b.vx, y = vy - b.vy, z = vz - b.vz;
      const relative = Math.hypot(x, y, z);
      if (relative < 0.01) continue;
      const dir = { x: x / relative, y: y / relative, z: z / relative };
      const start = { x: from.x + b.vx * dt, y: from.y + b.vy * dt, z: from.z + b.vz * dt };
      const entry = rayBalloon(start, dir, b, relative * dt, rotor);
      const when = entry / relative;
      if (when >= earliest) continue;
      const { horizontal, vertical } = balloonRadii(b);
      const nx = (start.x + dir.x * entry - b.x) / (horizontal + rotor) ** 2;
      const ny = (start.y + dir.y * entry - b.y) / (vertical + rotor) ** 2;
      const nz = (start.z + dir.z * entry - b.z) / (horizontal + rotor) ** 2;
      const length = Math.hypot(nx, ny, nz);
      if (!length) continue;
      const closing = -(x * nx + y * ny + z * nz) / length;
      if (closing <= 0) continue;
      earliest = when;
      first = { b, closing, nx: nx / length, ny: ny / length, nz: nz / length };
    }
    if (!first) return;
    const { b, closing, nx, ny, nz } = first;
    if (flight === 'boost' && speed >= 8 && closing >= 5) {
      pop(b);
      return;
    }
    const push = Math.min(4, closing * 0.55);
    b.vx -= nx * push;
    b.vy -= ny * push;
    b.vz -= nz * push;
    exciteSkin(b, push, ny);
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
    if (fresh) {
      s.balloonJump = held;
      s.balloonDuck = !!(c.duck || (c.buttons & 2));
    }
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
        const bottom = candidate.y - balloonRadii(candidate).vertical;
        const headGap = bottom - p.y;
        if ((p.vy > 2 || (p.onGround && jump)) && headGap >= -0.12 && headGap < 0.50 &&
            Math.hypot(p.x - candidate.x, p.z - candidate.z) < 0.48) {
          s.balloonCatch = 0;
          return false; // Jump directly into the underside. Catch the trailing rope from farther down.
        }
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
      s.crownX = 0;
      s.crownZ = 0;
      p.balloon = best.b.id;
      p.balloonGrip = best.grip;
      endWings(p);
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
        b.vy -= 1.7;
        exciteSkin(b, 2.3, 1);
        const f = direction(p.yaw);
        p.vx += 2.0 * f.x;
        p.vz += 2.0 * f.z;
        s.balloonGrace = 18;
        return true;
      }
    }
    if (!p.balloonVault && p.balloonGrip > 0)
      p.balloonGrip = limit(p.balloonGrip - (c.fwd || 0) * 4.5 * DT, 0.15, LINKS);
    else if (!p.balloonVault && s.balloonDuck && c.fwd < -0.4) {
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
      floatBalloon(b, seats, wind, age);
      const { horizontal, vertical } = balloonRadii(b);
      b.vx += (wind.x * 0.66 - b.vx) * 0.62 * DT;
      b.vz += (wind.z * 0.66 - b.vz) * 0.62 * DT;
      b.x += b.vx * DT;
      b.y += b.vy * DT;
      b.z += b.vz * DT;
      const floor = vertical + 0.12;
      if (b.y <= floor) {
        exciteSkin(b, -b.vy, 1);
        b.y = floor;
        b.vy = Math.max(b.vy, -0.35 * b.vy);
      }
      if (b.floatY < floor) {
        b.floatY = floor;
        b.floatVy = Math.max(0, b.floatVy);
      }
      if (b.tethered) {
        const dx = b.x - this.nozzle.x,
          dy = b.y - vertical - this.nozzle.y,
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
          if (b.floatY > b.y) {
            b.floatY = b.y;
            b.floatVy = Math.min(b.vy, b.floatVy);
          }
        }
      }
      stepRope(b, this.nozzle, wind, length, seats);
      for (const s of seats) {
        const p = s?.player;
        if (!p?.alive || p.bike || (p.balloon && p.balloon !== b.id)) continue;
        if (!p.balloon && !s.balloonGrace) contactPlayer(b, s, p);
        if (p.balloon !== b.id) continue;
        const top = p.balloonGrip === 0;
        const u = s.crownX || 0, w = s.crownZ || 0;
        const q = top
          ? { x: b.x + horizontal * u, y: b.y + vertical * Math.sqrt(1 - u * u - w * w), z: b.z + horizontal * w }
          : ropePoint(b, p.balloonGrip);
        const eye = eyeHeightOf(p);
        const old = xyz(p);
        Object.assign(p, {
          x: q.x, y: Math.max(eye, q.y + (top ? eye : -0.15)), z: q.z, onGround: top,
        });
        // Swing around the skin from the knot onto the crown.
        if (p.balloonVault) {
          const sign = Math.sign(p.balloonVault);
          const fraction = sign > 0 ? 1 - p.balloonVault : -p.balloonVault;
          const angle = Math.PI * fraction;
          const away = direction(p.yaw + 180);
          const offset = Math.sin(angle) * (horizontal + 0.35);
          p.x = b.x + away.x * offset;
          p.z = b.z + away.z * offset;
          p.y = Math.max(
            eye,
            b.y - Math.cos(angle) * vertical + fraction * eye - (1 - fraction) * 0.15,
          );
          p.onGround = false;
          p.balloonVault -= sign * DT / 0.48;
          if (p.balloonVault * sign <= 0) {
            delete p.balloonVault;
            if (sign > 0) {
              endWings(p);
              b.vy -= 1.25;
              exciteSkin(b, 2, 1);
            }
          }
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
      squash: round(b.squash),
      tethered: b.tethered,
      rope: b.rope.map((p) => [round(p.x), round(p.y), round(p.z)]),
    }));
  }
}
