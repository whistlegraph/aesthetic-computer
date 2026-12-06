// 🛹 The skateboard rides as Oskiewar's boards do (xbox/live/actions.mjs `travel`,
// board mode): it rolls on what it has, a foot push adds speed in strokes,
// friction bleeds it slowly and the stick carves, sharper the slower it goes.
// (2026-12-05, @jeffrey: "the 'b' to boost on board is weird it should be x to
// kick no ?", "b could be like for kick flips when in air", "and better physics
// like how oskiewar boards have".) Server and client both step it: keep it pure.
import { wheelMotion } from './monowheel.mjs';

export const SKATE = {
  wheel: .07, // wheel radius, metres (the roll of the drawn wheels)
  // (2026-12-05, @jeffrey: "tap x fast to gain loads of speed": a stroke is short, a tap mid-stroke kicks again at once.)
  stroke: .26, // seconds of one push, foot down to foot back on the deck
  kickAt: .25, // where in the stroke the foot meets the ground and the board goes
  cruiseSpeed: 7, // m/s on flat ground while holding forward
  cruiseCadence: .56, // seconds between automatic foot pushes
  kick: 2.4, // m/s a push adds
  pushTop: 15, // a push adds nothing past this; a bank can take it further
  fade: .55, // a push past half of pushTop adds this much less, down to it at the top
  roll: .1, // m/s² rolling resistance
  drag: .1, // per second, the rest of the friction
  carveG: 21, // m/s² sideways the wheels hold: the turn's radius goes with speed
  kickturn: 265, // °/s, slow or stopped: a pivot on the back wheels
  airTurn: 175, // °/s in the air
  brake: 5, // m/s² the stick held back against the roll: a powerslide
  pump: 21, // m/s² at most, the stick held along the roll through a bank
  flip: .35, // seconds of one flip trick
  pop: 1.6, // m/s more to an ollie from a crouch (B held)
  flick: .8, // the stick out this far, from near the middle, in the air: a trick
  clean: .8, // a flip this far round at touchdown is landed
  bail: .6, // seconds without a push after a bad landing
};
const TOP = wheelMotion.runSpeed, rad = Math.PI / 180;
const wrap = a => ((a % 360) + 540) % 360 - 180;

// 🎛️ The stick tilts the board (2026-12-05, @jeffrey: "left stick could be tilt",
// "hold b for hold crouch", "and kick flip etc"): across, the deck leans on its
// edge and carves that way; back drags the tail; forward through a bank pumps.
// In the air, the stick flicked out from the middle is a trick:
export const TRICKS = {
  left: { name: 'kickflip', roll: 1, spin: 0 },
  right: { name: 'heelflip', roll: -1, spin: 0 },
  back: { name: '360 shove-it', roll: 0, spin: 1 }, // (round about the up axis, a whole turn: the board lands the way it left)
  fwd: { name: '360 flip', roll: 1, spin: 1 },
};
const flicked = (fwd, right) => Math.abs(right) >= Math.abs(fwd) ? (right < 0 ? 'left' : 'right') : (fwd < 0 ? 'back' : 'fwd');

// `cmd.push` is a legacy press, one command each; `cmd.flip` (C on the keys) a kickflip press; `cmd.duck` (B held) the crouch.
export function skateDrive(p, cmd, dt, grade = 0, half = 0) {
  const old = p.monowheel, r = Math.hypot(p.x, p.z);
  const fwd = cmd.fwd || 0, right = cmd.right || 0;
  const stick = Math.min(1, Math.hypot(fwd, right));
  const fakie = (old.speed || 0) < -.5;
  const cross = right; // (the lean: across the stick, the board's own left and right)
  const groundSpeed = Math.hypot(p.vx || 0, p.vz || 0);
  // 🥣 Locked to the bowl (advanceBowl, below, takes it there off the lip): a fresh A in the air lets go.
  let pipe = old.pipe, escape = Math.max(0, (old.escape || 0) - dt), freed = false;
  const jumpHeld = !!(cmd.buttons & 1);
  if (pipe && !p.onGround && jumpHeld && !old.jumpHeld) { pipe = null; escape = .9; freed = true; }
  if (!half || r > half + .1) pipe = null;
  // (A wall stops it; the step's velocity lags a push by a tick or two, so the push is let through.)
  const cap = p.onGround ? groundSpeed + SKATE.kick + .6 : Infinity;
  let speed = Math.sign(old.speed || 0) * Math.min(Math.abs(old.speed || 0), cap);
  const way = speed < -.5 ? -1 : 1;
  // Keep explicit push commands from older clients compatible with held-forward strokes.
  const bail = Math.max(0, (old.bail || 0) - dt);
  const footing = p.onGround && !pipe?.air && Math.abs(grade) < .4 && !bail;
  let stroke = old.stroke || 0, queued = !!old.queued;
  let cadence = Math.max(0, (old.cadence || 0) - dt);
  const cruisePush = footing && !stroke && !cadence && fwd > .48 &&
    Math.abs(grade) <= .18 && Math.abs(speed) < SKATE.cruiseSpeed && !cmd.duck;
  if (cruisePush || cmd.push) {
    if (footing) cadence = SKATE.cruiseCadence;
    if ((!stroke || stroke > SKATE.kickAt) && footing) stroke = 1e-3; // (past its kick, a tap starts the next stroke now)
    else if (stroke) queued = true;
  }
  if (stroke) {
    const before = stroke;
    stroke += dt / SKATE.stroke;
    const v0 = Math.abs(speed), top = SKATE.pushTop;
    if (before < SKATE.kickAt && stroke >= SKATE.kickAt && footing && v0 < top)
      speed += way * Math.min(SKATE.kick * (1 - SKATE.fade * Math.max(0, v0 / top - .5) * 2), top - v0);
    if (stroke >= 1) { stroke = queued && footing ? 1e-3 : 0; queued = false; }
  }
  let braking = false;
  if (p.onGround) {
    const v = Math.abs(speed);
    speed -= Math.sign(speed) * Math.min(v, (SKATE.roll + SKATE.drag * v) * dt);
    // The stick along the way it rolls: through a bank that pumps (the knees
    // loading the transition); against it, the board powerslides to a stop.
    const along = fwd; // (forward: lean over the nose; back: down on the tail)
    if (v > 1 && along < -.5) {
      braking = true;
      speed -= Math.sign(speed) * Math.min(v, SKATE.brake * dt);
    } else if (v > .5 && along > .5 && Math.abs(grade) > .18) speed += Math.sign(speed) * Math.min(1, Math.abs(grade)) * SKATE.pump * along * dt;
    speed = Math.max(-TOP, Math.min(TOP, speed - 24 * grade / (1 + grade * grade) * dt));
  }
  // 🌀 Carving: as fast as the wheels hold at this speed, never faster than a kickturn.
  const v = Math.abs(speed);
  const rate = p.onGround ? Math.min(SKATE.kickturn, SKATE.carveG / Math.max(v, .1) / rad) : SKATE.airTurn;
  const maxTurn = rate * dt;
  const turn = (!p.onGround && old.flip > 0 && old.flip < 1) ? 0 : -maxTurn * Math.max(-1, Math.min(1, right * 1.15)) * (fakie ? -1 : 1);
  const leanTarget = p.onGround ? right * Math.max(.45, Math.min(1, v / 4)) : 0;
  const lean = (old.lean || 0) + (leanTarget - (old.lean || 0)) * (1 - Math.exp(-10 * dt));
  const yaw = (p.yaw + turn + 360) % 360; // (spun in the air too, locked or not)
  // 🔁 B in the air: the board turns over once about its length under the feet.
  let flip = old.flip || 0, flips = old.flips || 0, flipSeq = old.flipSeq, trick = old.trick || 'left';
  const wasOut = !!old.out, out = stick >= SKATE.flick ? true : stick < .3 ? false : wasOut;
  const flick = !p.onGround && out && !wasOut ? flicked(fwd, right) : cmd.flip ? 'left' : null;
  if (flick && !p.onGround && !bail && (!flip || flip >= 1)) {
    if (flip >= 1 && flick === trick) flips++; else if (flip >= 1) flips = 0;
    flip = 1e-3; flipSeq = cmd.seq; trick = flick;
  }
  if (flip && flip < 1) flip = Math.min(1, flip + dt / SKATE.flip);
  return {
    state: {
      type: 'skateboard',
      ...(pipe ? { pipe } : {}),
      ...(escape ? { escape } : {}),
      ...(freed ? { freed: old.pipe } : {}),
      ...(jumpHeld ? { jumpHeld: true } : {}),
      ...(cmd.duck ? { crouched: true } : {}),
      ...(out ? { out: true } : {}),
      ...(braking ? { braking: true } : {}),
      speed,
      lean,
      charge: 0,
      turbo: false,
      slope: p.onGround ? Math.atan(grade) : old.slope || 0,
      roll: old.roll || 0,
      ...(cadence ? { cadence } : {}),
      ...(stroke ? { stroke } : {}),
      ...(queued ? { queued: true } : {}),
      ...(flip ? { flip, flips, flipSeq, trick } : {}),
      ...(bail ? { bail } : {}),
    },
    cmd: {
      ...cmd,
      fwd: pipe?.air ? 0 : speed / TOP,
      right: 0,
      yaw,
      pitch: 0,
      freeWalk: false,
      buttons: cmd.buttons & 1,
      duck: !!cmd.duck && p.onGround, // 🧎 B held: the rider crouches (and pops higher off it: world.mjs)
      sit: false,
    },
  };
}

// The inward component returns down the bank; the tangent carries on around the rim.
function bowlLandingYaw(player, pipe) {
  return Math.atan2(-player.x * pipe.out - player.z * pipe.along,
    -player.z * pipe.out + player.x * pipe.along) / rad;
}

// Rising, apex, falling: phase comes from the vertical velocity the simulation
// integrated, so a small air and a big air each get one complete turn.
function airProgress(vy, launchVy) {
  const t = Math.max(0, Math.min(1, (1 - vy / launchVy) / 2));
  return t * t * (3 - 2 * t);
}

export function skateHeadLead(player) {
  const pipe = player.monowheel?.pipe;
  if (!pipe?.launchVy) return 0;
  const phase = airProgress(player.vy, pipe.launchVy);
  return Math.max(-28, Math.min(28, wrap(bowlLandingYaw(player, pipe) - player.yaw))) * Math.sin(Math.PI * phase);
}

// Follow the landing line independently of deck rotation during a trick.
export function landingCameraYaw(player, yaw, dt) {
  const { vx, vz } = player;
  const pipe = player.monowheel?.pipe;
  if (!pipe && Math.hypot(vx, vz) < .8) return yaw;
  const target = pipe ? bowlLandingYaw(player, pipe) : Math.atan2(vx, vz) / rad;
  const delta = wrap(target - yaw);
  const step = Math.min(Math.abs(delta) * (1 - Math.exp(-5 * dt)), 195 * dt);
  return (yaw + Math.sign(delta) * step + 360) % 360;
}

// Touchdown, after the step: a flip all but round is landed (and named, for
// the trick read-out); one caught half way is a bail, most of the speed lost.
export function skateLand(before, next) {
  const ride = next.monowheel;
  if (!ride?.flip || before.onGround || !next.onGround) return;
  const done = ride.flips + (ride.flip >= SKATE.clean ? 1 : 0);
  if (ride.flip >= SKATE.clean) {
    const name = TRICKS[ride.trick || 'left'].name;
    next.bikeAward = { name: done > 1 ? done + 'x ' + name : name, seq: ride.flipSeq ?? 0 };
  } else {
    ride.speed *= .3;
    ride.bail = SKATE.bail;
    next.vx *= .3;
    next.vz *= .3;
  }
  delete ride.flip;
  delete ride.flips;
  delete ride.flipSeq;
  delete ride.trick;
}

// 🥣 The bowl's lip, Tony Hawk's way (2026-12-05, @jeffrey: "unless u press a mid
// air on pipe it is locked to pipe so you always circumnavigate the pipe like
// tonyhawk mechanic style"). Off the lip at any angle the board is locked: in
// the air the outward part of its speed is held back for the way down, the part
// along the rim carries it round the bowl, and it lands back in on the bank,
// spun or not. A fresh A in the air (skateDrive) lets go: the held speed comes
// back and the board flies on out. After the step, on server and client alike.
export function advanceBowl(before, next, half) {
  const ride = next.monowheel;
  if (!ride || !half) return;
  const lip = half * .965;
  if (ride.freed) {
    const f = ride.freed, r = Math.hypot(next.x, next.z) || 1, ux = next.x / r, uz = next.z / r;
    next.vx = ux * f.out - uz * f.along; next.vz = uz * f.out + ux * f.along;
    delete ride.freed;
    return;
  }
  const pipe = ride.pipe;
  if (pipe) {
    const r = Math.hypot(next.x, next.z) || 1, ux = next.x / r, uz = next.z / r;
    if (!next.onGround) {
      // Round the rim: held at the radius it left from, moving along it.
      next.x = ux * pipe.r; next.z = uz * pipe.r;
      next.vx = -uz * pipe.along; next.vz = ux * pipe.along;
      if (pipe.launchVy > 0) {
        const was = airProgress(before.vy, pipe.launchVy);
        const phase = airProgress(next.vy, pipe.launchVy);
        const blend = Math.min(1, Math.max(0, phase - was) / Math.max(1e-6, 1 - was));
        next.yaw = (next.yaw + wrap(bowlLandingYaw(next, pipe) - next.yaw) * blend + 360) % 360;
        ride.slope = pipe.launchSlope * (1 - 2 * phase);
      }
      return;
    }
    // Down: back into the bowl, the held speed now inward.
    const vx = -ux * pipe.out - uz * pipe.along, vz = -uz * pipe.out + ux * pipe.along, v = Math.hypot(vx, vz);
    // (Facing the way it comes down, spun or not: the turn round at the top is the game's, as in Tony Hawk's.)
    next.vx = vx; next.vz = vz;
    next.yaw = (Math.atan2(vx, vz) * 180 / Math.PI + 360) % 360;
    ride.speed = v;
    delete ride.pipe;
    ride.escape = .4;
    return;
  }
  if (ride.escape || !before.onGround) return;
  const r0 = Math.hypot(before.x, before.z), r = Math.hypot(next.x, next.z);
  if (r < lip || r0 >= lip) return;
  const ux = next.x / r, uz = next.z / r;
  const out = next.vx * ux + next.vz * uz, along = -next.vx * uz + next.vz * ux;
  if (out < 1.5) return;
  next.onGround = false;
  next.vy = Math.max(next.vy || 0, Math.min(12.5, 3.1 + out * .78));
  next.x = ux * lip; next.z = uz * lip;
  next.vx = -uz * along; next.vz = ux * along;
  ride.pipe = { air: out, out, along, r: lip, launchVy: next.vy, launchSlope: ride.slope || 0 };
}
