// 🛹 The skateboard rides as Oskiewar's boards do (xbox/live/actions.mjs `travel`,
// board mode): it rolls on what it has, a foot push adds speed in strokes,
// friction bleeds it slowly and the stick carves, sharper the slower it goes.
// (2026-12-05, @jeffrey: "the 'b' to boost on board is weird it should be x to
// kick no ?", "b could be like for kick flips when in air", "and better physics
// like how oskiewar boards have".) Server and client both step it: keep it pure.
import { wheelMotion } from './monowheel.mjs';

export const SKATE = {
  wheel: .07, // wheel radius, metres (the roll of the drawn wheels)
  stroke: .5, // seconds of one push, foot down to foot back on the deck
  kickAt: .3, // where in the stroke the foot meets the ground and the board goes
  kick: 2.1, // m/s a push adds
  pushTop: 8.5, // a push adds nothing past this; a bank can take it further
  roll: .1, // m/s² rolling resistance
  drag: .1, // per second, the rest of the friction
  carveG: 15, // m/s² sideways the wheels hold: the turn's radius goes with speed
  kickturn: 220, // °/s, slow or stopped: a pivot on the back wheels
  airTurn: 140, // °/s in the air
  brake: 5, // m/s² the stick held back against the roll: a powerslide
  pump: 21, // m/s² at most, the stick held along the roll through a bank
  flip: .35, // seconds of one kickflip
  clean: .8, // a flip this far round at touchdown is landed
  bail: .6, // seconds without a push after a bad landing
};
const TOP = wheelMotion.runSpeed, rad = Math.PI / 180;
const wrap = a => ((a % 360) + 540) % 360 - 180;

// `cmd.push` (X) and `cmd.flip` (B) are presses, one command each.
export function skateDrive(p, cmd, dt, grade = 0, half = 0) {
  const old = p.monowheel, r = Math.hypot(p.x, p.z);
  const fwd = cmd.fwd || 0, right = cmd.right || 0;
  const stick = Math.min(1, Math.hypot(fwd, right));
  // The stick points into the picture, whatever way the camera has orbited.
  // Rolling backwards, the board carves about the way it is going.
  const aim = (cmd.yaw ?? p.yaw) - Math.atan2(right, fwd) / rad;
  const fakie = (old.speed || 0) < -.5;
  const error = stick ? wrap(aim - p.yaw - (fakie ? 180 : 0)) : 0;
  const cross = stick * Math.sin(error * rad);
  const groundSpeed = Math.hypot(p.vx || 0, p.vz || 0);
  let pipe = old.pipe, escape = Math.max(0, (old.escape || 0) - dt);
  if (pipe) {
    // Off the captured line by steering away from it (or shift in the air, as on the monowheel).
    const off = Math.abs(wrap(aim - pipe.yaw)), across = Math.min(off, 180 - off);
    if ((stick > .5 && across > 40) || (cmd.duck && !p.onGround && !old.crouched)) { pipe = null; escape = .9; }
  }
  if (!half || r > half + .1) pipe = null;
  const alongBank = r ? (p.x * Math.sin(p.yaw * rad) + p.z * Math.cos(p.yaw * rad)) / r : 0;
  if (!pipe && half && !escape && p.onGround && groundSpeed > 2.8 &&
      r >= half * .73 && r < half * .95 && Math.abs(alongBank) > .75 && Math.abs(cross) < .35) {
    const yaw = Math.round(p.yaw / 45) * 45;
    pipe = { yaw, lane: p.x * Math.cos(yaw * rad) - p.z * Math.sin(yaw * rad) };
  }
  // (A wall stops it; the step's velocity lags a push by a tick or two, so the push is let through.)
  const cap = p.onGround ? groundSpeed + SKATE.kick + .6 : Infinity;
  let speed = Math.sign(old.speed || 0) * Math.min(Math.abs(old.speed || 0), cap);
  const way = speed < -.5 ? -1 : 1;
  // 🦶 X: a push. A press late in a stroke is kept for the next.
  const bail = Math.max(0, (old.bail || 0) - dt);
  const footing = p.onGround && !pipe?.air && Math.abs(grade) < .4 && !bail;
  let stroke = old.stroke || 0, queued = !!old.queued;
  if (cmd.push) {
    if (!stroke && footing) stroke = 1e-3;
    else if (stroke > .4) queued = true;
  }
  if (stroke) {
    const before = stroke;
    stroke += dt / SKATE.stroke;
    if (before < SKATE.kickAt && stroke >= SKATE.kickAt && footing && Math.abs(speed) < SKATE.pushTop)
      speed += way * Math.min(SKATE.kick, SKATE.pushTop - Math.abs(speed));
    if (stroke >= 1) { stroke = queued && footing ? 1e-3 : 0; queued = false; }
  }
  let braking = false;
  if (p.onGround) {
    const v = Math.abs(speed);
    speed -= Math.sign(speed) * Math.min(v, (SKATE.roll + SKATE.drag * v) * dt);
    // The stick along the way it rolls: through a bank that pumps (the knees
    // loading the transition); against it, the board powerslides to a stop.
    const along = stick * Math.cos((pipe ? wrap(aim - pipe.yaw - (speed < 0 ? 180 : 0)) : error) * rad);
    if (v > 1 && (pipe ? along < -.5 : stick > .5 && Math.abs(error) > 150)) {
      braking = true;
      speed -= Math.sign(speed) * Math.min(v, SKATE.brake * dt);
    } else if (v > .5 && along > .5 && Math.abs(grade) > .18) speed += Math.sign(speed) * Math.min(1, Math.abs(grade)) * SKATE.pump * along * dt;
    speed = Math.max(-TOP, Math.min(TOP, speed - 24 * grade / (1 + grade * grade) * dt));
  }
  // 🌀 Carving: as fast as the wheels hold at this speed, never faster than a kickturn.
  const v = Math.abs(speed);
  const rate = p.onGround ? Math.min(SKATE.kickturn, SKATE.carveG / Math.max(v, .1) / rad) : SKATE.airTurn;
  const maxTurn = rate * dt;
  const turn = pipe || !stick ? 0 : Math.max(-maxTurn, Math.min(maxTurn, error * (1 - Math.exp(-8 * dt)))) * Math.min(1, stick * 1.4);
  const leanTarget = p.onGround ? -turn / maxTurn * Math.min(1, v / 4) : 0;
  const lean = (old.lean || 0) + (leanTarget - (old.lean || 0)) * (1 - Math.exp(-10 * dt));
  const yaw = pipe ? pipe.yaw : (p.yaw + turn + 360) % 360;
  // 🔁 B in the air: the board turns over once about its length under the feet.
  let flip = old.flip || 0, flips = old.flips || 0, flipSeq = old.flipSeq;
  if (cmd.flip && !p.onGround && !bail && (!flip || flip >= 1)) { if (flip >= 1) flips++; flip = 1e-3; flipSeq = cmd.seq; }
  if (flip && flip < 1) flip = Math.min(1, flip + dt / SKATE.flip);
  return {
    state: {
      type: 'skateboard',
      ...(pipe ? { pipe } : {}),
      ...(escape ? { escape } : {}),
      ...(cmd.duck ? { crouched: true } : {}),
      ...(braking ? { braking: true } : {}),
      speed,
      lean,
      charge: 0,
      turbo: false,
      slope: p.onGround ? Math.atan(grade) : old.slope || 0,
      roll: old.roll || 0,
      ...(stroke ? { stroke } : {}),
      ...(queued ? { queued: true } : {}),
      ...(flip ? { flip, flips, flipSeq } : {}),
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
      duck: false,
      sit: false,
    },
  };
}

// Touchdown, after the step: a flip all but round is landed (and named, for
// the trick read-out); one caught half way is a bail, most of the speed lost.
export function skateLand(before, next) {
  const ride = next.monowheel;
  if (!ride?.flip || before.onGround || !next.onGround) return;
  const done = ride.flips + (ride.flip >= SKATE.clean ? 1 : 0);
  if (ride.flip >= SKATE.clean) {
    next.bikeAward = { name: done > 1 ? done + 'x kickflip' : 'kickflip', seq: ride.flipSeq ?? 0 };
  } else {
    ride.speed *= .3;
    ride.bail = SKATE.bail;
    next.vx *= .3;
    next.vz *= .3;
  }
  delete ride.flip;
  delete ride.flips;
  delete ride.flipSeq;
}
