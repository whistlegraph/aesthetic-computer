// ⚽ The ball
// A dispensed football belongs to no room: the world's clock
// rolls it, and a room only lends it what stands there (walls, builds,
// bodies). At a block's line it goes on into the next block at the same
// speed, the same way a walker does, and where no block is open it comes
// back off the line. Everyone within a block of it is told where it is, in
// their own room's metres, so it is seen rolling over a seam from both sides.
import { BOWL_COURT, bowlHeight, bowlDome, footing } from './skate-bowl.mjs';
import { boardWaterline, tide } from './bowl-ship.mjs';
import { DT, CFG, reflect, STAGE, STAGE_HALF } from './world.mjs';
import { SPAN } from './park.mjs';
import { carDoor, rideEase, shutTicks, aloft } from './elevator.mjs';

export const BALL = { r: 0.34, room: 'lobby', x: 3, z: -5 };
export const DISPENSER = { x: BALL.x, z: BALL.z, width: 1, depth: 0.8, height: 1.3 };
export const DISPENSER_WALL = {
  type: 'box', xMin: DISPENSER.x - DISPENSER.width / 2, xMax: DISPENSER.x + DISPENSER.width / 2,
  zMin: DISPENSER.z - DISPENSER.depth / 2, zMax: DISPENSER.z + DISPENSER.depth / 2,
  yMin: 0, yMax: DISPENSER.height,
};
// The west-facing chute opens onto the walk, clear of the benches to the south.
const chute = { room: BALL.room, x: DISPENSER_WALL.xMin - BALL.r - 0.04, z: BALL.z };
export const MAX_BALLS = 12;

// Each approach trips the chute once. At capacity, reuse a resting ball.
export function createDispenser(world) {
  const make = () => createBall({ ...world, start: chute });
  const balls = [make()];
  let nearby = new Set(), next = 0;
  return {
    balls, make,
    step() {
      const visitors = new Set();
      for (const p of world.bodies(BALL.room)) {
        if (Math.abs(p.y - CFG.eyeHeight) < 1 && Math.hypot(p.x - BALL.x, p.z - BALL.z) <= 1.55)
          visitors.add(p.seat);
      }
      for (const seat of visitors) {
        if (nearby.has(seat)) continue;
        let slot = balls.find(b => b.still() && b.ball.room === chute.room &&
          Math.hypot(b.ball.x - chute.x, b.ball.z - chute.z) < 0.1);
        if (!slot && balls.length < MAX_BALLS) { slot = make(); balls.push(slot); }
        if (!slot) {
          // Only a ball nobody is with is called back, and one left up the
          // tower or in the cellar last of all: none is taken from under a foot.
          let found = -1;
          for (let i = 0; i < balls.length; i++) {
            const index = (next + i) % balls.length, b = balls[index];
            if (!b.still() || b.ball.ride || world.bodies(b.ball.room).length) continue;
            if (!aloft(b.ball.room) && b.ball.room !== 'basement') { found = index; break; }
            if (found < 0) found = index;
          }
          if (found >= 0) { slot = balls[found]; next = (found + 1) % balls.length; }
        }
        if (slot) Object.assign(slot.ball, chute, { y: 0.65, vx: -3, vy: 1.4, vz: 0 });
      }
      nearby = visitors;
      let moved = false;
      for (const sim of balls) if (sim.step()) moved = true;
      return moved;
    },
  };
}

export const KICK_REACH = 0.4 + BALL.r;
export const FLIGHT_TICKS = 4; // 15 Hz on the unordered channel
const G = 22, BOUNCE = 0.55, ROLL = 0.6, KICK = 1.5, LOFT = 0.35;
const SIDES = [['east', 'x', 1], ['west', 'x', -1], ['north', 'z', 1], ['south', 'z', -1]];

// The roof has one shared ball. The coping returns it to the court.
export function createBowlBall(match) {
  return createBall({ neighbours: () => null, bodies: () => match.ballBodies(),
    start: { room: STAGE, x: 3, z: -4 }, bowlAge: () => tide(match.now()/1000).age });
}

const DOME = bowlDome(STAGE_HALF);
const floatAt = (b, age) => boardWaterline(age, b.x, b.z) + BALL.r * .6;
function rollInBowl(b, age) {
  const radius = Math.hypot(b.x, b.z), limit = STAGE_HALF - BALL.r;
  if (radius > limit) {
    const x = b.x/radius, z = b.z/radius;
    b.x = x * limit; b.z = z * limit;
    const outward = b.vx*x + b.vz*z;
    if (outward > 0) {
      b.vx -= (1 + BOUNCE)*outward*x;
      b.vz -= (1 + BOUNCE)*outward*z;
    }
  }
  // 🔮 Over the lip the glass closes the bowl (skate-bowl.mjs bowlDome): a
  // hard shot comes back off it, and a slow one rolls round its inside.
  if (b.y > DOME.lip) {
    const dy = b.y - DOME.y, far = Math.hypot(b.x, dy, b.z), limit = DOME.radius - BALL.r;
    if (far > limit) {
      const normal = { x: -b.x/far, y: -dy/far, z: -b.z/far };
      b.x = -normal.x * limit; b.y = DOME.y - normal.y * limit; b.z = -normal.z * limit;
      const approach = -(b.vx*normal.x + b.vy*normal.y + b.vz*normal.z);
      if (approach > 0) {
        const v = reflect({x:b.vx,y:b.vy,z:b.vz}, normal, approach > 1.5 ? BOUNCE : 0, 1 - ROLL*DT);
        b.vx = v.x; b.vy = v.y; b.vz = v.z;
      }
    }
  }
  const floor = bowlHeight(b.x, b.z, STAGE_HALF) + BALL.r;
  const water = floatAt(b, age);
  if (b.y > Math.max(water, floor)) return false;
  b.y = Math.max(water, floor);
  if (water > floor) {
    b.vy = Math.max(0, b.vy);
    b.vx *= .96; b.vz *= .96;
  } else {
    const { dx, dz } = footing(b.x, b.z, STAGE_HALF);
    const len = Math.hypot(dx, 1, dz);
    const approach = (b.vx*dx + b.vz*dz - b.vy) / len;
    if (approach > 0) {
      const v = reflect({x:b.vx,y:b.vy,z:b.vz}, {x:-dx/len,y:1/len,z:-dz/len},
        approach > 1.5 ? BOUNCE : 0, 1 - ROLL*DT);
      b.vx = v.x; b.vy = v.y; b.vz = v.z;
    }
  }
  if (b.y === BALL.r && Math.hypot(b.vx, b.vz) < .08) b.vx = b.vz = 0;
  return water > floor;
}

// The bowl has no box obstacles. Take one fixed step before testing the
// curved floor, coping and changing water level, in the room and in flight.
export function bowlStep(b, wash) {
  b.vy -= G * DT;
  b.x += b.vx * DT;
  b.y += b.vy * DT;
  b.z += b.vz * DT;
  return rollInBowl(b, wash);
}

// The room can let a confirmed pass coast a little longer during a stall.
// On the flat, drag can only shorten the segment. Keep the whole segment
// away from the bank (including the goal) and out of a runner's reach.
const COAST = .45;
export const bowlHorizon = b => b.clear === true ? COAST : .25;
export function clearPass(b, seats) {
  const {x,z,vx,vz} = b, speed2 = vx*vx + vz*vz;
  if (speed2 <= .25 || Math.max(Math.hypot(x,z), Math.hypot(x+vx*COAST,z+vz*COAST)) >= BOWL_COURT-BALL.r)
    return false;
  for (const s of seats) {
    const p = s?.player;
    if (!p?.alive || p.raxball === false) continue;
    const dx=p.x-x, dz=p.z-z;
    const t=Math.max(0, Math.min(COAST, (dx*vx+dz*vz)/speed2));
    const reach=KICK_REACH + COAST*Math.max(CFG.runSpeed,Math.hypot(p.vx || 0,p.vz || 0));
    if (Math.hypot(dx-vx*t,dz-vz*t) <= reach) return false;
  }
  return true;
}

// Interpolate only the fractional last step so the picture can move at
// the display's refresh rate. Previews and older rooms hold at 250 ms.
export function bowlAt(sample, seconds) {
  const {x,y,z,vx,vy,vz} = sample;
  const b = {x,y,z,vx,vy,vz};
  const steps = Math.min(bowlHorizon(sample), Math.max(0,seconds)) / DT;
  const wash = sample.wash ?? 0;
  // Sleeping samples are shown for many frames. Leave them sleeping
  // unless the tide can reach the ball during this short interval.
  if (y === BALL.r && !vx && !vy && !vz && floatAt(b,wash) <= BALL.r &&
      floatAt(b,wash + Math.ceil(steps)*DT) <= BALL.r) return b;
  for (let i=1; i<=steps; i++) bowlStep(b, wash+i*DT);
  const fraction = steps % 1;
  if (fraction) {
    const next = {...b};
    bowlStep(next, wash+Math.ceil(steps)*DT);
    b.x += (next.x-b.x)*fraction;
    b.y += (next.y-b.y)*fraction;
    b.z += (next.z-b.z)*fraction;
  }
  return b;
}

// Where a ray first meets a box grown by the ball's radius: { t, normal }.
function meet(origin, dir, max, boxes) {
  let best = null;
  for (const b of boxes) {
    let near = -Infinity, far = max, axis = null, sign = 0, miss = false;
    for (const k of ['x', 'y', 'z']) {
      const lo = b[`${k}Min`] - BALL.r, hi = b[`${k}Max`] + BALL.r;
      if (Math.abs(dir[k]) < 1e-8) {
        if (origin[k] < lo || origin[k] > hi) { miss = true; break; }
        continue;
      }
      const a = (lo - origin[k]) / dir[k], c = (hi - origin[k]) / dir[k];
      const enter = Math.min(a, c);
      if (enter > near) { near = enter; axis = k; sign = dir[k] > 0 ? -1 : 1; }
      far = Math.min(far, Math.max(a, c));
      if (near > far) { miss = true; break; }
    }
    if (miss || near < 0 || near > max || !axis) continue;
    if (!best || near < best.t) best = { t: near, normal: { x: 0, y: 0, z: 0, [axis]: sign } };
  }
  return best;
}

// A body meets the ball as a wall that moves: the ball leaves with the
// body's speed and half as much again, and a little of it goes up.
export function kickBall(ball, p, dx = 0, dz = 0, intermediate = false) {
  if (p.raxball === false) return;
  const bx = p.x + dx, bz = p.z + dz, feet = p.y - CFG.eyeHeight;
  if (ball.y - BALL.r > feet + 1.2 || ball.y + BALL.r < feet) return;
  let nx = ball.x - bx, nz = ball.z - bz;
  const d = Math.hypot(nx, nz);
  if (d >= KICK_REACH) return;
  const pace = Math.hypot(p.vx || 0, p.vz || 0);
  if (d < 1e-4) { nx = pace ? p.vx / pace : 1; nz = pace ? p.vz / pace : 0; } else { nx /= d; nz /= d; }
  const closing = ((p.vx || 0) - ball.vx) * nx + ((p.vz || 0) - ball.vz) * nz;
  if (intermediate && closing <= 0) return;
  ball.x = bx + nx * KICK_REACH;
  ball.z = bz + nz * KICK_REACH;
  if (closing <= 0) return;
  ball.vx += nx * closing * KICK;
  ball.vz += nz * closing * KICK;
  ball.vy = Math.max(ball.vy, Math.min(6, closing * LOFT));
  return true;
}

// neighbours(room) → { east, west, north, south } of open blocks (or null);
// boxes(room) → what is solid there; bodies(room) → the players standing there;
// below(room) → { room, dy } for a floor of the tower: what lies under its
// edge and how far down (the ball rolls off the slab and falls there).
export function createBall({ neighbours, boxes = () => [], bodies = () => [], below = () => null, start = BALL, bowlAge = null } = {}) {
  const ball = { room: start.room, x: start.x, y: BALL.r, z: start.z, vx: 0, vy: 0, vz: 0, crossings: 0 };
  let kicked = false, kicker, afloat = false;
  const still = () => ball.y <= BALL.r + 0.001 && !ball.vx && !ball.vy && !ball.vz;
  const contact = (p, dx, dz) => {
    // One impulse per runner and ball per world tick. Check only positions
    // the server simulated, so teleporting across a ball cannot kick it.
    if (p.kickSteps) {
      for (let i = 0; i < p.kickSteps.length - 1; i++) {
        const step = p.kickSteps[i];
        if (step.life === p.life && kickBall(ball, step, dx, dz, true)) { kicked = true; kicker = p.seat; return; }
      }
    }
    if (kickBall(ball, p, dx, dz)) { kicked = true; kicker = p.seat; }
  };
  return {
    ball,
    still,
    get kicked() { return kicked; },
    get afloat() { return afloat; },
    get kicker() { return kicker; },
    // One tick of the world's clock. True when the ball is somewhere new.
    step() {
      afloat = false;
      kicked = false;
      kicker = undefined;
      const near = neighbours(ball.room) || {};
      for (const p of bodies(ball.room)) contact(p, 0, 0);
      for (const [side, axis, sign] of SIDES)
        if (near[side]) for (const p of bodies(near[side])) contact(p, axis === 'x' ? sign * SPAN : 0, axis === 'z' ? sign * SPAN : 0);
      // 🛗 In the car while it runs: the door is shut on it too, and it is
      // somewhere new every tick though it lies still on the car's floor.
      const riding = ball.ride;
      if (riding && ++riding.ran >= riding.shut) delete ball.ride;
      const age = bowlAge?.();
      if (still() && (!bowlAge || floatAt(ball, age) <= BALL.r)) return !!riding || kicked;
      if (bowlAge) {
        afloat = bowlStep(ball, age);
        return true;
      }
      ball.vy -= G * DT;
      const speed = Math.hypot(ball.vx, ball.vy, ball.vz);
      const solid = riding ? [...boxes(ball.room), carDoor()] : boxes(ball.room);
      const steps = Math.max(1, Math.ceil((speed * DT) / 0.15));
      for (let k = 0; k < steps; k++) {
        const sp = Math.hypot(ball.vx, ball.vy, ball.vz);
        if (sp < 1e-4) break;
        const dir = { x: ball.vx / sp, y: ball.vy / sp, z: ball.vz / sp }, travel = (sp * DT) / steps;
        const hit = solid.length ? meet(ball, dir, travel, solid) : null;
        const go = hit ? Math.max(0, hit.t - 0.01) : travel;
        ball.x += dir.x * go; ball.y += dir.y * go; ball.z += dir.z * go;
        if (hit) {
          const v = reflect({ x: ball.vx, y: ball.vy, z: ball.vz }, hit.normal, BOUNCE, 0.9);
          ball.vx = v.x; ball.vy = v.y; ball.vz = v.z;
        }
      }
      if (ball.y <= BALL.r) {
        ball.y = BALL.r;
        ball.vy = ball.vy < -1.5 ? -ball.vy * BOUNCE : 0;
        const slow = Math.max(0, 1 - ROLL * DT);
        ball.vx *= slow; ball.vz *= slow;
        if (Math.hypot(ball.vx, ball.vz) < 0.08) ball.vx = ball.vz = 0;
      }
      // Over a block's line: on into the next block, or back off the line.
      for (const [side, axis, sign] of SIDES) {
        if (ball[axis] * sign <= SPAN / 2) continue;
        if (near[side]) {
          ball.room = near[side];
          ball[axis] -= sign * SPAN;
          ball.crossings++;
        } else {
          const under = below(ball.room);
          if (under) {
            // Off the slab: the same place over the plaza, that much higher.
            ball.room = under.room;
            ball.y += under.dy;
            ball.crossings++;
          } else {
            ball[axis] = sign * SPAN / 2;
            ball[`v${axis}`] = -ball[`v${axis}`] * BOUNCE;
          }
        }
        break; // one line a tick: a corner is two ticks
      }
      return true;
    },
  };
}

// 🛗 A ball in the car when it leaves goes with it: it is in the room the car
// is bound for at once, as its rider is, and `ride` says how far short of
// that floor the car still is. `span` is the height the car has to cover
// (the floor left, less the floor bound for) and `seconds` how long it takes.
export function carry(ball, span, seconds) {
  ball.ride = { span, ticks: Math.max(1, Math.round(seconds / DT)), ran: 0, shut: shutTicks(seconds, 1 / DT) };
}
// How far the car a ball rides in still is from its floor (0 when it is not riding).
export const liftOf = (ball) => (ball.ride ? ball.ride.span * (1 - rideEase(ball.ride.ran / ball.ride.ticks)) : 0);

// Both transports carry the world's tick. A later reliable sample can arrive
// well after an earlier datagram; keep the elapsed simulation time between them.
export class BallClock {
  tick = -1;
  at = 0;

  sample(tick, now) {
    if (!Number.isSafeInteger(tick)) return now; // older ordered-only server
    if (tick <= this.tick) return null;
    const elapsed = (tick - this.tick) * DT * 1000;
    // Allow the clock to drift back toward arrival time, and bound extrapolation.
    this.at = this.tick < 0 ? now : Math.min(now, Math.max(now - 200, this.at + elapsed * 1.01));
    this.tick = tick;
    return this.at;
  }
}

// The ball a moment after it was last heard of (the page, between words
// from the server): on its way, falling, never under the ground. `g` is the
// ground it lies on, in the metres it was told in: another floor of the
// tower is that much above or below the one looked from.
export function ballAt(b, seconds) {
  // A hatch carries the ball below the normal extrapolation floor.
  if (b.panels && b.panels.phase !== 'play') return {x:b.x, y:b.y, z:b.z};
  if (b.panels?.scheme === 'soccer') {
    const {x,y,z} = bowlAt(b,seconds);
    return {x,y,z};
  }
  const t = Math.max(0, Math.min(1, seconds)), ground = (b.g || 0) + BALL.r;
  const y = b.y + b.vy * t - (b.y > ground + 0.001 || b.vy ? (G * t * t) / 2 : 0);
  return { x: b.x + b.vx * t, y: Math.max(ground, y), z: b.z + b.vz * t };
}
