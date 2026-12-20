// 🛹 The skateboard rides as Oskiewar's boards do (xbox/live/actions.mjs `travel`,
// board mode, and oskiewar.js, the pool): it rolls on what it has, the stick
// along the deck is a throttle, a foot push adds speed in strokes on top of it,
// friction bleeds it slowly and the stick carves, sharper the slower it goes.
// (2026-12-05, @jeffrey: "the 'b' to boost on board is weird it should be x to
// kick no ?", "b could be like for kick flips when in air", "and better physics
// like how oskiewar boards have".) Server and client both step it: keep it pure.
import { wheelGrade } from './monowheel.mjs';
import { bowlHeight, bowlGrade } from './skate-bowl.mjs';
import { DECK_FEEL } from './bowl-ship.mjs';

export const SKATE = {
  wheel: .07, // wheel radius, metres (the roll of the drawn wheels)
  // (2026-12-05, @jeffrey: "tap x fast to gain loads of speed": a stroke is short, a tap mid-stroke kicks again at once.)
  stroke: .26, // seconds of one push, foot down to foot back on the deck
  kickAt: .25, // where in the stroke the foot meets the ground and the board goes
  contact: .3, // how much of the stroke the foot is on the ground after that: the kick goes into the board all that while (.08 s, 31 m/s²), not in one step
  // 🛼 The stick held forward is Oskiewar's throttle (oskiewar.js, the pool: `rolling += clamp((2700 − rolling) × 3, …, 4200) × step`, at its 128 units a metre): the board closes on `pushTop` at once, with no wait for a foot. (2026-12-12, @jeffrey: "the skateboard in rax being like the oskiewar skatevoard / which i think means faster accel? / looser".) The strokes under it are for the eye; a kick (X, or the stick flicked up) still adds its own, past the top.
  pushTop: 21, // m/s (47 mph) on flat ground while holding forward
  pushRate: 3, // per second: how fast it closes on that,
  pushAccel: 33, // m/s² at most (from a stand: 10 m/s in a third of a second, 20 in a second)
  cruiseCadence: .56, // seconds between the foot pushes drawn while it does
  kick: 2.4, // m/s a push adds
  // 🚀 No top to pushing (2026-12-06, @jeffrey: "you can get up to 60 or 80 or even uncapped mph on a skateboard / but wiping out can be deathly / gibby"): each push adds less the faster it goes (kick × ease / (ease + speed)), and the friction grows with speed, so a steady four kicks a second holds about 60 mph and mashing about 85; a bank adds to that. `top` is only where the sum stops.
  ease: 6, // m/s: at this speed a push adds half a kick
  top: 45, // m/s (100 mph): the most the board is ever taken to go
  roll: .1, // m/s² rolling resistance
  drag: .06, // per second, the rest of the friction
  looseDrag: .55, // per second on the wheels after the rider steps off
  flickOut: .7, flickIn: .35, // the stick up past flickOut, from under flickIn, is a kick (2026-12-06, @jeffrey: "if you keep pushing stick up from neutral then up on board it should keep kicking")
  // 💥 A wipe-out at speed hurts (landing.mjs landingDamage, head level): from about 28 mph, and past the fifties it is the end.
  slam: 8, // m/s a wall takes from the board in one step: a slam, and the rider is off their feet
  // ⚖️ The physics it is held to (2026-12-06, @jeffrey: "i want awesome excellent skate physics! / as good as our bullets"): `speed` is the speed along the surface, wherever that points. On the bowl it is traded for height exactly (speed² − 2 × gravity × the rise, each step, from the height the wheels really came to), so a board let go on the bank comes back to where it was let go less only its friction; gravity turns its line down the bank; off the lip it leaves with all of it, straight up the wall's own angle.
  gravity: 28, // m/s² (world.mjs CFG.gravity: what the air has, the bank has)
  stall: 1.5, // m/s: slower than this on a bank, gravity is summed step by step (the exact trade divides by the speed)
  pivot: 1.5, // m/s: gravity turns a board's line as if it were going at least this fast (stopped side-on, the nose swings down)
  air: 20, // m/s: the most a lip or an ollie throws it up (7 m over the coping)
  lift: 2, // m/s upward at the lip: slower than this it rolls over the coping on to the deck
  stride: .3, // metres: a step longer than this is taken in parts, so nothing is passed through (the thinnest rail, with a body's radius, is .89 m through)
  // 🛬 Coming down (2026-12-06, @jeffrey: "wiping out can be deathly / gibby / if you land the pipe wrong"): the wheels keep the speed along the deck, backward as well as forward (fakie); what is across them, and what goes straight into the ground, is the rider's to take.
  catch: 4, // m/s across the wheels at touchdown: more is a bail,
  square: 20, // unless the deck is within this many degrees of the way it is going (or of straight backward)
  stomp: 14, // m/s into the surface at touchdown (a 3.5 m drop to flat): more is a bail. A bank met along its slope takes almost none.
  carveG: 50, // m/s² sideways the wheels hold: loose trucks, Oskiewar's 2.4 rad/s of turn still there at the push top (it was 21: a third of that turn at speed)
  axle: .27, // centre to either truck, metres
  pivotStroke: .48, // seconds to load the tail, swing the nose and set it down
  kickturn: 265, // °/s, slow or stopped: a pivot on the back wheels
  airTurn: 175, // °/s in the air
  brake: 5, // m/s² the stick held back against the roll: a powerslide
  // 🦵 The pump: the stick held forward through a transition, the legs pushing against the curve. Each radian the surface turns under the wheels adds `pump` × the speed; but legs are only so strong, so past 6 m/s what a radian adds is `legs` of energy (m²/s²), less speed the faster it goes. The whole bank, court to lip, is 1.4 radians: 28 m²/s², a metre of height, where a real pump is a third of that.
  pump: .3, legs: 20,
  // 🤖 And it pumps by itself (2026-12-12, @jeffrey: "i think auto punp should happen / it shouldnt need lots of kicks"): rolling in the bowl, the stick let go, the rider pumps every transition until the board has what takes it `autoAir` over the coping, and then only what the friction took. The stick forward pumps on past that; eased back a little (past .3) it only rolls, and held back it brakes.
  auto: true, autoAir: 1.5, // metres over the lip the pump works up to with no stick
  flip: .35, // seconds of one flip trick
  pop: 1.6, // m/s more to an ollie from a crouch (B held),
  wind: .4, // seconds of crouch for all of it: a tap of B is a small pop
  slide: 14, // m/s² the stick back and across: a powerslide, the board side-on (the tail dragged, stick straight back, is `brake`)
  // 〰️ Speed wobble: past `wobble` the trucks shake, more the faster, unless the rider is tucked (B held).
  wobble: 25, shake: 4.5, sway: 40, // m/s it starts at; shakes a second; °/s of yaw at its worst (20 m/s over): a degree and a half each way
  flick: .8, // the stick out this far, from near the middle, in the air: a trick
  clean: .8, // a flip this far round at touchdown is landed
  bail: .6, // seconds without a push after a bad landing
};
const TOP = SKATE.top, rad = Math.PI / 180, MPH = 2.236936292;
const wrap = a => ((a % 360) + 540) % 360 - 180;
// How high the bowl's lip stands over its court (the top of its bank), for a room this wide.
const lips = new Map();
function lipHeight(half) {
  if (!lips.has(half)) { let top = 0; for (let k = 0; k <= 400; k++) top = Math.max(top, bowlHeight(half * k / 400, 0, half)); lips.set(half, top); }
  return lips.get(half);
}

// 🎛️ The stick tilts the board (2026-12-05, @jeffrey: "left stick could be tilt",
// "hold b for hold crouch", "and kick flip etc"): across, the deck leans on its
// edge and carves that way; oppose the roll to brake, then push the other way.
// In the air, the stick flicked out from the middle is a trick:
export const TRICKS = {
  left: { name: 'kickflip', roll: 1, spin: 0 },
  right: { name: 'heelflip', roll: -1, spin: 0 },
  back: { name: '360 shove-it', roll: 0, spin: 1 }, // (round about the up axis, a whole turn: the board lands the way it left)
  fwd: { name: '360 flip', roll: 1, spin: 1 },
};
const flicked = (fwd, right) => Math.abs(right) >= Math.abs(fwd) ? (right < 0 ? 'left' : 'right') : (fwd < 0 ? 'back' : 'fwd');

// A pair of taps within a quarter second. Keep repeated forward kicks free.
export function ollieGesture() {
  let stick = 0, last = 0, at = 0;
  function tap(dir, now) {
    if (last && now - at <= 250 && (dir < 0 || last < 0)) {
      last = 0;
      return true;
    }
    last = dir;
    at = now;
    return false;
  }
  return {
    tap,
    sample(axis, now) {
      const dir = Math.abs(axis) >= SKATE.flickOut ? Math.sign(axis)
        : Math.abs(axis) < SKATE.flickIn ? 0 : stick;
      if (dir === stick) return false;
      stick = dir;
      return !!dir && tap(dir, now);
    },
    reset() { stick = last = 0; },
  };
}

// `cmd.push` is a legacy press, one command each; `cmd.flip` (C on the keys) a kickflip press; `cmd.duck` (B held) the crouch.
// (`feet`: the height the wheels are at, world.mjs; without it the bank is summed step by step.)
export function skateDrive(p, cmd, dt, grade = 0, half = 0, feet, seaUp) {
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
  // (Whatever stops the body stops the board: the step's velocity lags a push by a tick or two, so the push is let through. A wall is met in skateWall, below; this is for the rest.)
  const level = Math.cos(old.slope || 0); // (the speed is along the surface, the body's velocity along the ground under it)
  const cap = p.onGround ? (groundSpeed + SKATE.kick + .6) / Math.max(.05, level) : Infinity;
  let speed = Math.sign(old.speed || 0) * Math.min(Math.abs(old.speed || 0), cap);
  // A held direction brakes to a stop before the other foot starts pushing.
  // Stay with a natural rollback when pumping through a bowl transition.
  // Releasing and pressing forward again still brakes a backward roll.
  const pumpingBack = half && old.up && !old.braking && speed < 0 && fwd > .48;
  const drive = pumpingBack ? -1 : Math.abs(fwd) > .48 ? Math.sign(fwd) : 0;
  const opposing = drive * speed < 0;
  const way = Math.sign(speed) || drive || 1;
  // Keep explicit push commands from older clients compatible with held-forward strokes.
  const bail = Math.max(0, (old.bail || 0) - dt);
  const footing = p.onGround && !pipe?.air && Math.abs(grade) < .4 && !bail;
  let stroke = old.stroke || 0, queued = !!old.queued, taps = old.taps || 0, shove = footing ? old.shove || 0 : 0; // (`shove`: the m/s of a kick the foot has still to give)
  let cadence = Math.max(0, (old.cadence || 0) - dt);
  const cruisePush = footing && !stroke && !cadence && drive && !opposing &&
    Math.abs(grade) <= .18 && Math.abs(speed) < SKATE.pushTop && !cmd.duck;
  // 🕹️ The stick flicked up from the middle is a kick, each time.
  const up = fwd >= SKATE.flickOut ? true : fwd < SKATE.flickIn ? false : !!old.up;
  const flickPush = up && !old.up && !opposing && !cmd.duck && p.onGround && Math.abs(grade) <= .18;
  if (opposing) { shove = taps = 0; queued = false; }
  if (cruisePush || (cmd.push && !opposing) || flickPush) {
    if (footing) cadence = SKATE.cruiseCadence;
    if ((cmd.push || flickPush) && footing) taps++; // (a kick asked for: the strokes of a held stick are drawn, and give nothing)
    if ((!stroke || stroke > SKATE.kickAt) && footing) stroke = 1e-3; // (past its kick, a tap starts the next stroke now)
    else if (stroke) queued = true;
  }
  if (stroke) {
    const before = stroke;
    stroke += dt / SKATE.stroke;
    const v0 = Math.abs(speed + shove), top = SKATE.top;
    if (before < SKATE.kickAt && stroke >= SKATE.kickAt && footing && taps) {
      taps--;
      if (v0 < top) shove += way * Math.min(SKATE.kick * SKATE.ease / (SKATE.ease + v0), top - v0);
    }
    if (stroke >= 1) { stroke = queued && footing ? 1e-3 : 0; queued = false; }
  }
  if (!stroke || !footing) taps = 0;
  // Both ends of the deck have the same throttle. Preserve faster downhill rolls.
  if (footing && drive && !opposing && Math.abs(grade) <= .18 && !cmd.duck) {
    const gap = SKATE.pushTop * Math.abs(fwd) - Math.abs(speed);
    if (gap > 0) speed += drive * Math.min(gap, Math.min(gap * SKATE.pushRate, SKATE.pushAccel * (old.skates ? 1.2 : 1)) * dt);
  }
  // 🦶 The foot pushes for as long as it is on the ground.
  if (shove) {
    const give = Math.sign(shove) * Math.min(Math.abs(shove), SKATE.kick / (SKATE.contact * SKATE.stroke) * dt);
    speed += give;
    shove = Math.abs(shove - give) < 1e-9 ? 0 : shove - give;
  }
  let braking = false, slide = 0;
  const crouch = !cmd.duck ? 0 : p.onGround ? Math.min(SKATE.wind, (old.crouch || 0) + dt) : old.crouch || 0;
  // ⛰️ On the bowl's own surface: the height under the wheels, and how much the surface turns over the step just rolled.
  const h = half && p.onGround && r <= half ? bowlHeight(p.x, p.z, half) : 0, riding = Math.abs(feet - h) < .05 && !!half && p.onGround && r <= half;
  // 🌊 Carried off by the sea alone (bowl-ship.mjs DECK_FEEL): a board that rolled away from a stand with nothing asked of it. Its rider is only standing there, and does not pump (SKATE.auto) until a push, a turn, a crouch or a jump says they are skating. It starts only from a stand on the flat court: a board that stalls up a wall and rolls back is still being skated.
  const asked = drive || cmd.push || flickPush || stroke || shove || cmd.duck || jumpHeld || Math.abs(right) > .08;
  const adrift = !!seaUp && !p.riderless && p.onGround && !asked && (!!old.adrift || (Math.abs(speed) <= .2 && riding && h < .02 && Math.abs(grade) < .02));
  if (p.onGround) {
    const v = Math.abs(speed);
    const drag = SKATE.drag + (p.riderless || adrift ? SKATE.looseDrag : 0); // (adrift, the feet are only resting on it: it runs as loose as a board by itself, and the sea sways it about the court where it would have run it up the walls)
    speed -= Math.sign(speed) * Math.min(v, (SKATE.roll + drag * v) * dt);
    // The stick along the way it rolls: through a bank that pumps (the knees
    // loading the transition); against it, the board powerslides to a stop.
    const along = pumpingBack ? fwd : fwd * Math.sign(speed);
    if (opposing) {
      braking = true;
      slide = Math.max(-1, Math.min(1, right / .7)); // (across as well: the board comes side-on and the wheels scrub)
      speed -= Math.sign(speed) * Math.min(Math.abs(speed), (SKATE.brake + (SKATE.slide - SKATE.brake) * Math.abs(slide)) * dt);
    } else if (v > .5 && half && (along > .5 || (SKATE.auto && !p.riderless && !adrift && along > -.3 && riding && !bail && v * v / 2 + SKATE.gravity * h < SKATE.gravity * (lipHeight(half) + SKATE.autoAir)))) {
      const a = p.yaw * rad, back = v * level * dt * Math.sign(speed);
      const bend = Math.abs(Math.atan(grade) - Math.atan(wheelGrade(p.x - Math.sin(a) * back, p.z - Math.cos(a) * back, p.yaw, half)));
      speed += Math.sign(speed) * Math.min(SKATE.pump * v, SKATE.legs / v) * bend * (along > .5 ? along : 1);
    }
    // Gravity along the slope: the exact trade of speed for the height just gained or lost, or near a stall the sum of it.
    const rise = riding && old.h !== undefined ? h - old.h : null;
    if (rise !== null && Math.abs(speed) > SKATE.stall) speed = Math.sign(speed) * Math.sqrt(Math.max(0, speed * speed - 2 * SKATE.gravity * rise));
    else speed -= SKATE.gravity * grade / Math.hypot(1, grade) * dt;
    // Project gravity along the wheels in the tilting deck frame. The
    // marble rise above already accounts for the vertical component.
    // 🛹 A board with feet on it rolls off from a stand as the deck tips (2026-12-20, @jeffrey: "really simmed"): it waited for .2 m/s of its own, so a rider at rest on the court felt no sea. A board left by itself still waits, and so comes to rest where it was left.
    if (seaUp && riding && !braking && (Math.abs(speed) > .2 || !p.riderless)) {
      const a = p.yaw * rad;
      speed -= DECK_FEEL * SKATE.gravity * dt * (seaUp[0]*Math.sin(a) + seaUp[2]*Math.cos(a)) / Math.hypot(1, grade);
    }
    speed = Math.max(-TOP, Math.min(TOP, speed));
  }
  // 🌀 Carving: as fast as the wheels hold at this speed, never faster than a kickturn.
  const v = Math.abs(speed);
  const rate = p.onGround ? Math.min(SKATE.kickturn, SKATE.carveG * (old.skates ? 1.35 : 1) / Math.max(v, .1) / rad) : SKATE.airTurn;
  const maxTurn = rate * dt;
  let turn = (!p.onGround && old.flip > 0 && old.flip < 1) ? 0 : -maxTurn * Math.max(-1, Math.min(1, right * 1.15)) * (fakie ? -1 : 1) * (1 - Math.abs(slide)); // (side-on in a slide it goes on the way it was going)
  // At walking speed a kickturn takes a weight transfer. Each stroke unloads
  // the front truck, swings the deck, then sets the front wheels down again.
  const slow = !old.skates && p.onGround && !pipe?.air && !stroke && !braking && !(cmd.buttons & 1)
    ? Math.max(0, 1 - v / 2) : 0;
  const pivoting = slow > 0 && Math.abs(right) > .08;
  const pivotPhase = pivoting ? ((old.pivotPhase || 0) + dt / SKATE.pivotStroke) % 1 : 0;
  const tailLoad = slow * Math.abs(right) * Math.sin(Math.PI * pivotPhase) ** 2;
  const pivotTurn = turn * tailLoad;
  turn = turn * (1 - slow) + pivotTurn;
  // Rotate the centre around the rear axle through the normal collision step.
  const pivotSide = SKATE.axle * Math.sin(pivotTurn * rad) / dt;
  const pivotForward = SKATE.axle * (1 - Math.cos(pivotTurn * rad)) / dt;
  const wobble = p.onGround && !cmd.duck ? Math.min(1, Math.max(0, v - SKATE.wobble) / 20) : 0;
  const shake = wobble ? ((old.shake || 0) + 2 * Math.PI * SKATE.shake * dt) % (2 * Math.PI) : 0;
  turn += wobble * SKATE.sway * Math.cos(shake) * dt;
  // 🌊 The fall line: across a bank gravity pulls the board's line downhill, so a carve up the wall comes round and back down by itself.
  const across = p.onGround && half ? wheelGrade(p.x, p.z, p.yaw + 90, half) : 0;
  // 🛹 The rolling deck is a bank too (bowl-ship.mjs DECK_FEEL): its low side draws a carve round, on the flat court as on the wall. Only a board that is rolling: at rest side-on the wheels hold, where on a wall the nose swings down.
  const b = (p.yaw + 90) * rad, tipped = seaUp && riding && !pipe ? DECK_FEEL * (seaUp[0] * Math.sin(b) + seaUp[2] * Math.cos(b)) * Math.min(1, v / SKATE.pivot) : 0;
  if (across || tipped) {
    const pull = SKATE.gravity * (across / (1 + grade * grade + across * across) + tipped) / Math.max(v * Math.cos(Math.atan(grade)), SKATE.pivot) / rad * dt;
    turn -= (fakie ? -1 : 1) * Math.max(-SKATE.kickturn * dt, Math.min(SKATE.kickturn * dt, pull));
  }
  const leanTarget = p.onGround ? right * Math.max(.45, Math.min(1, v / 4)) + wobble * .3 * Math.sin(shake) : 0;
  const lean = (old.lean || 0) + (leanTarget - (old.lean || 0)) * (1 - Math.exp(-10 * dt));
  const yaw = (p.yaw + turn + 360) % 360; // (spun in the air too, locked or not)
  // 🔁 B in the air: the board turns over once about its length under the feet.
  let flip = old.flip || 0, flips = old.flips || 0, flipSeq = old.flipSeq, trick = old.trick || 'left';
  const wasOut = !!old.out, out = stick >= SKATE.flick ? true : stick < .3 ? false : wasOut;
  const flick = !p.onGround && out && !wasOut ? flicked(fwd, right) : cmd.flip ? 'left' : null;
  if (!old.skates && flick && !p.onGround && !bail && (!flip || flip >= 1)) {
    if (flip >= 1 && flick === trick) flips++; else if (flip >= 1) flips = 0;
    flip = 1e-3; flipSeq = cmd.seq; trick = flick;
  }
  if (flip && flip < 1) flip = Math.min(1, flip + dt / SKATE.flip);
  // ✈️ In the air nothing steers the flight: the deck turns under the feet, the body goes on as it was thrown (asked of the step as the velocity it already has), and how the two meet is the landing (skateLand).
  const a = yaw * rad, glide = !p.onGround && !pipe;
  return {
    state: {
      type: 'skateboard', ...(old.skates ? {skates:true} : {}),
      ...(pipe ? { pipe } : {}),
      ...(escape ? { escape } : {}),
      ...(freed ? { freed: old.pipe } : {}),
      ...(jumpHeld ? { jumpHeld: true } : {}),
      ...(cmd.duck ? { crouched: true } : {}),
      ...(crouch ? { crouch } : {}),
      ...(slide ? { slide } : {}),
      ...(pivoting ? { pivotPhase, tailLoad } : {}),
      ...(shake ? { shake } : {}),
      ...(shove ? { shove } : {}),
      ...(out ? { out: true } : {}),
      ...(up ? { up: true } : {}),
      ...(braking ? { braking: true } : {}),
      ...(adrift ? { adrift: true } : {}),
      speed,
      lean,
      charge: 0,
      turbo: false,
      slope: p.onGround ? Math.atan(grade) : old.slope || 0,
      roll: old.roll || 0,
      ...(riding ? { h } : {}),
      ...(cadence ? { cadence } : {}),
      ...(stroke ? { stroke } : {}),
      ...(queued ? { queued: true } : {}),
      ...(taps ? { taps } : {}),
      ...(flip ? { flip, flips, flipSeq, trick } : {}),
      ...(bail ? { bail } : {}),
    },
    cmd: {
      ...cmd,
      fwd: pipe?.air ? 0 : glide ? ((p.vx || 0) * Math.sin(a) + (p.vz || 0) * Math.cos(a)) / TOP : (speed * Math.cos(Math.atan(grade)) + pivotForward) / TOP,
      right: glide ? ((p.vz || 0) * Math.sin(a) - (p.vx || 0) * Math.cos(a)) / TOP : -pivotSide / TOP,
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

// Third-person follow uses the direction of travel, including when riding fakie.
export function skateCamera(player, yaw, pitch, dt) {
  const ride = player.monowheel, pipe = ride?.pipe, vx = player.vx || 0, vz = player.vz || 0, flat = Math.hypot(vx, vz);
  const turnTo = (target, quick, most) => {
    const delta = wrap(target - yaw);
    return (yaw + Math.sign(delta) * Math.min(Math.abs(delta) * (1 - Math.exp(-quick * dt)), most * dt) + 360) % 360;
  };
  const tipTo = (target, quick) => pitch + (target - pitch) * (1 - Math.exp(-quick * dt));
  // (Out from the bowl's middle, which is behind a rider going up its wall; and back in, behind one coming down.)
  const out = Math.atan2(player.x, player.z) / rad, rising = (player.vy || 0) > 0;
  if (!player.onGround) {
    if (pipe) {
      // Sweep around the same side of the lip as the rider. Establish the
      // return line near the apex so the transition stays visible on descent.
      const progress = pipe.launchVy > 0
        ? Math.max(0, Math.min(1, (1 - player.vy / pipe.launchVy) / 2))
        : rising ? 0 : 1;
      const t = Math.min(1, progress / .68);
      const orbit = t * t * (3 - 2 * t);
      const entryAngle = Math.atan2(pipe.along, pipe.out) / rad;
      const sweep = (entryAngle < 0 ? 1 : -1) * (180 - 2 * Math.abs(entryAngle));
      const targetYaw = out - entryAngle + orbit * sweep;
      // Keep looking up through the side-on shot, then tilt down for re-entry.
      // The pan starts first so the board is framed against sky at the apex.
      const tilt = Math.max(0, Math.min(1, (progress - .2) / .56));
      const targetPitch = 21 - 26 * tilt * tilt * (3 - 2 * tilt);
      return { yaw: turnTo(targetYaw, 12, 360), pitch: tipTo(targetPitch, 10) };
    }
    // In a transfer the landing stays ahead. Follow the flight path a quarter
    // second along its arc, keeping a stationary ollie framed on the rider.
    const moving = Math.max(0, Math.min(1, (flat - 2) / 5));
    const flightPitch = Math.atan2((player.vy || 0) - SKATE.gravity * .25, flat) / rad;
    const targetPitch = -6 + moving * Math.max(-32, Math.min(9, .7 * flightPitch));
    return { yaw: flat > .8 ? turnTo(Math.atan2(vx, vz) / rad, 6, 230) : yaw, pitch: tipTo(targetPitch, 6) };
  }
  const steep = Math.abs(ride?.slope || 0) > .5; // (on the wall: its line is nearly straight up, so the bearing is taken from the bowl)
  const climb = Math.max(-18, Math.min(18, (ride?.slope || 0) / rad * .4 * Math.sign(ride?.speed || 1)));
  // Ease into a lower chase angle as the wheels climb off the flat court.
  const bank = Math.min(1, (ride?.h || 0) / .8);
  const bankPitch = -10 + climb + bank * (8 - Math.min(0, climb) * .6 + Math.max(0, climb) * .3);
  if (flat >= .8) {
    const heading = Math.atan2(vx, vz) / rad;
    const radius = Math.hypot(player.x, player.z);
    // On the curved bank, sight a short way around the rim in the direction
    // of travel. A radial approach gets the normal straight-up-the-wall view.
    const tangent = ride?.h > 0 && radius > 0 ? (player.z * vx - player.x * vz) / (radius * flat) : 0;
    const carve = bank * tangent * tangent;
    const lead = carve ? Math.max(-24, Math.min(24, .28 * flat * tangent / radius / rad)) * carve : 0;
    return { yaw: turnTo(heading + lead, 2.2 + Math.min(4, flat / 4) + 2 * carve, 240),
      pitch: tipTo(bankPitch - 7 * carve, 3 + 2 * carve) };
  }
  if (steep && Math.abs(player.vy || 0) > 1) return { yaw: turnTo(rising ? out : out + 180, 5, 240), pitch: tipTo(rising ? 21 : -7, 3) };
  return { yaw, pitch: tipTo(bankPitch, 3) };
}

// Off the board's feet: most of the speed gone, and no push for a moment.
function skateBail(next) {
  const ride = next.monowheel;
  if (ride.bail) return;
  ride.speed *= .3; next.vx *= .3; next.vz *= .3;
  ride.bail = SKATE.bail;
}

// 🪜 How many parts the step is taken in (world.mjs): no part longer than a stride, so at 100 mph (.75 m a step) a rail is still met. The same count on server and client: it is from the state alone.
export const skateSteps = (p) => Math.max(1, Math.ceil(Math.max(Math.abs(p.monowheel?.speed || 0), Math.hypot(p.vx || 0, p.vz || 0)) / 60 / SKATE.stride));

// 🚀 What an ollie leaves the ground with: the pop, and the part of the board's speed that is already going up the slope it is on.
export const skatePop = (ride) => SKATE.pop * Math.min(1, (ride.crouch || 0) / SKATE.wind) + Math.max(-1.5, Math.min(SKATE.air, Math.sin(ride.slope || 0) * (ride.speed || 0)));

// 🧱 A wall, a rail, a box: `free` is the part-step as it would have gone with nothing in the way, `next` as it went. What the wall took from the velocity is what the rider takes (returned, m/s); the board keeps the rest and goes on along the wall, turned to it.
export function skateWall(next, free) {
  const ride = next.monowheel, lost = Math.hypot(free.vx - next.vx, free.vz - next.vz);
  if (lost < .05) return 0;
  const meant = Math.hypot(free.vx, free.vz), left = Math.hypot(next.vx, next.vz), back = (ride.speed || 0) < 0;
  next.monowheel = { ...ride, speed: meant ? ride.speed * Math.min(1, left / meant) : 0, ...(lost > SKATE.slam ? { bail: SKATE.bail } : {}) };
  if (next.onGround && left > .5) next.yaw = (Math.atan2(next.vx, next.vz) / rad + (back ? 180 : 0) + 360) % 360;
  return lost;
}

// Touchdown, after the step: a flip all but round is landed (and named, for
// the trick read-out); one caught half way is a bail, most of the speed lost.
export function skateLand(before, next, half = 0) {
  const ride = next.monowheel;
  if (!ride || before.onGround || !next.onGround) return;
  // 🛬 How it meets the ground (a bowl's own air is brought round to its landing by advanceBowl: that one is clean). The flight is split along the surface and into it; what is along it is split along the deck and across it. The wheels keep what is along the deck, backward too (fakie).
  if (!before.monowheel?.pipe) {
    const vx = before.vx || 0, vz = before.vz || 0, vy = (before.vy || 0) - SKATE.gravity / 60;
    const gx = wheelGrade(next.x, next.z, 90, half), gz = wheelGrade(next.x, next.z, 0, half), n = Math.hypot(1, gx, gz); // (the surface's normal is (-gx, 1, -gz) / n)
    const into = Math.max(0, (vx * gx + vz * gz - vy) / n), tx = vx - into * gx / n, ty = vy + into / n, tz = vz - into * gz / n;
    const a = next.yaw * rad, gd = Math.sin(a) * gx + Math.cos(a) * gz, d = Math.hypot(1, gd); // (the deck lies along (sin a, gd, cos a) / d)
    const rolls = (tx * Math.sin(a) + ty * gd + tz * Math.cos(a)) / d, slides = Math.sqrt(Math.max(0, tx * tx + ty * ty + tz * tz - rolls * rolls));
    ride.speed = Math.max(-TOP, Math.min(TOP, rolls));
    next.vx = Math.sin(a) * ride.speed / d; next.vz = Math.cos(a) * ride.speed / d;
    const sideways = slides > Math.max(SKATE.catch, Math.abs(rolls) * Math.tan(SKATE.square * rad)), hard = into > SKATE.stomp;
    if (sideways || hard) {
      const mph = Math.hypot(sideways ? slides : 0, hard ? into : 0) * MPH;
      if (mph > 12) next.landingHit = { mph, up: 0 };
      skateBail(next);
    }
  }
  if (!ride.flip) return;
  const done = ride.flips + (ride.flip >= SKATE.clean ? 1 : 0);
  if (ride.flip >= SKATE.clean) {
    const name = TRICKS[ride.trick || 'left'].name;
    if (!ride.bail) next.bikeAward = { name: done > 1 ? done + 'x ' + name : name, seq: ride.flipSeq ?? 0 };
  } else {
    // 💥 Caught half way round: a bail, and at speed a hard one (the room takes it as a landing on the shoulder).
    const mph = Math.hypot(before.vx || 0, before.vy || 0, before.vz || 0) * MPH;
    if (mph > 12 && !(next.landingHit?.mph > mph)) next.landingHit = { mph, up: 0 };
    skateBail(next);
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
        ride.slope = pipe.launchSlope + ((pipe.landSlope ?? -pipe.launchSlope) - pipe.launchSlope) * phase; // (nose up the wall going out, down it coming in; gone up backward, it is nose down all the way)
      }
      return;
    }
    // Down: back into the bowl, the held speed now inward.
    const vx = -ux * pipe.out - uz * pipe.along, vz = -uz * pipe.out + ux * pipe.along, v = Math.hypot(vx, vz);
    // (Facing the way it comes down, spun or not: the turn round at the top is the game's, as in Tony Hawk's.)
    next.vx = vx; next.vz = vz;
    next.yaw = (Math.atan2(vx, vz) * 180 / Math.PI + 360) % 360;
    ride.speed = pipe.v ?? v; // (all the speed it left with, along the wall again)
    delete ride.pipe;
    return;
  }
  if (ride.escape || !before.onGround) return;
  const r0 = Math.hypot(before.x, before.z), r = Math.hypot(next.x, next.z);
  if (r < lip || r0 >= lip) return;
  // 🚀 Over the lip it leaves along the wall: the speed it has (along the surface) at the angle the wall stands, so most of it is straight up. What is left over the ground is split out from the bowl (held back) and along the rim.
  const ux = next.x / r, uz = next.z / r, a = next.yaw * rad, way = Math.sign(ride.speed || 0);
  // (The speed it has at the lip's own height: the last of the climb is paid here, and it comes down to the same height it left.)
  const rim = bowlHeight(ux * lip, uz * lip, half), v = Math.sqrt(Math.max(0, ride.speed * ride.speed - 2 * SKATE.gravity * (rim - (ride.h ?? rim))));
  const tx = Math.sin(a) * way, tz = Math.cos(a) * way, outward = tx * ux + tz * uz, round = -tx * uz + tz * ux;
  const climb = Math.atan(bowlGrade(lip / half * 14) * outward), up = v * Math.sin(climb), flat = v * Math.cos(climb);
  if (outward <= 0 || up < SKATE.lift) return;
  next.y += rim - bowlHeight(ux * Math.min(r, half), uz * Math.min(r, half), half);
  const out = flat * outward, along = flat * round;
  next.onGround = false;
  next.vy = Math.min(SKATE.air, up);
  next.x = ux * lip; next.z = uz * lip;
  next.vx = -uz * along; next.vz = ux * along;
  ride.pipe = { air: out, out, along, v, r: lip, launchVy: next.vy, launchSlope: climb * way, landSlope: -climb };
}
