import { FOOTWORK } from './footwork.mjs';
import { WINGS } from './wings.mjs';

export function trampolineCombo(p) {
  const beat = p?.trampolineBeat;
  return p?.alive && beat?.phase !== 'ready' && beat?.rebounds > 0 ? 'x' + beat.rebounds : null;
}

function moveControl(input,stickless) {
  return input === 'keys' ? '{w}{a}{s}{d}' : stickless ? '[DV] / [L] / [R]' : '[LS]';
}

export function movementHints(p, input, {still, learning, tried = {}, equipped, locked, touchScheme, stickless} = {}) {
  if (!p?.alive || p.obbyGrip || p.bike || p.boat || p.balloon || p.seaTicks || p.frozen || p.limp || p.skyEntry) return [];
  const pad = input === 'pad';
  if (input === 'touch') return still && touchScheme === 'tap' ? ['tap to move'] : [];
  if (!pad && input !== 'keys') return [];
  const move = moveControl(input,stickless);
  if (still) {
    const lines = [move + (p.swimming ? ' swim' : ' move')];
    if (learning && equipped && !locked && !p.swimming)
      lines.push(pad ? 'hold [LB] wrist' : 'hold {r} wrist');
    return lines;
  }
  if (!learning || !p.onGround || p.swimming || p.sitting || p.prone) return [];
  if (!tried.jump) return [pad ? '[A] jump' : '{space} jump'];
  if (!tried.duck && (!pad || !locked)) return [pad ? '[B] duck' : '{shift} duck'];
  return [];
}

// Show the next gesture above the touch row. An ordinary tap is much
// shorter than the time needed to read the next move.
export function touchTricks(p, action) {
  if (!p?.alive || p.sitting || p.seaTicks || p.swimming || p.frozen || p.boat ||
      p.balloon || p.skyEntry || p.trampoline || p.trampolineBeat || p.obbyGrip) return [];
  if (p.monowheel?.type === 'skateboard')
    return p.onGround && (action === 'duck' || action === 'ollie') ? ['Hold Duck for a higher ollie'] : [];
  if (p.bike || p.monowheel) return [];
  if (p.limp || p.layout || p.prone) {
    if (p.postureWindow && !p.limp) return ['Tap Duck again to go limp'];
    return [p.onGround ? 'Tap Duck to stand' : 'Tap Duck to straighten'];
  }
  if (action === 'duck') return [
    p.onGround ? 'Double-tap Duck to go prone' : 'Double-tap Duck to lay out',
    'Triple-tap Duck to go limp',
  ];
  if (action === 'jump' && p.wings > 0) return ['Hold Jump to glide'];
  if (action === 'jump' && p.airJump) return ['Tap Jump again anytime in the air'];
  return [];
}

export function trickHints(p, input, touchScheme, locked, wall = true, stickless = false) {
  if (!p?.alive || p.sitting || p.obbyGrip) return [];
  const pad = input === 'pad', keys = input === 'keys';
  if (p.monowheel?.type === 'skateboard') {
    const ride = p.monowheel;
    if (!pad && !keys) return [];
    if (ride.bail > 0) return ['bail'];
    if (!p.onGround && ride.pipe) return [pad ? 'locked to the bowl · [A] break free' : 'locked to the bowl · {space} jump off'];
    if (!p.onGround) return ride.skates || (ride.flip && ride.flip < 1) ? [] : [pad ? 'flick [LS]: tricks' : '{a}{d}{s}{w} flick or {c}: tricks'];
    return [];
  }
  if (p.monowheel) {
    if (p.monowheel.pipe) {
      const action = p.monowheel.pipe.air ? 'exit' : 'pump';
      return [pad ? 'pipe locked · [B] ' + action : keys ? 'pipe locked · {shift} ' + action : 'pipe locked'];
    }
    const speed = Math.abs(p.monowheel.speed || 0);
    if (p.monowheel.turbo) return ['turbo'];
    if (speed > 6) return ['hold speed for turbo'];
    return []; // The mount legend already shows drive, carve and jump.
  }
  if (p.bike) {
    if (!pad && !keys && touchScheme !== 'sticks') return [];
    const stick = pad ? '[LS]' : 'stick';
    if (p.bikeSpinLeft > 0)
      return p.bikeGesture?.holding && !p.bikeGesture.extended ? ['release: 180 / hold: 360'] : [];
    return keys
      ? ['{a}{a} or {d}{d} dash', '{a}{d}{a} spin / hold for 360']
      : [stick + ' flick twice one side: dash', stick + ' left-right-left: spin'];
  }
  if (!pad && !keys) return [];
  if (p.boat || p.balloon || p.seaTicks || p.limp || p.frozen || p.layout || p.prone) return [];
  const jump = pad ? '[A]' : '{space}', crouch = pad ? '[B]' : '{shift}';
  const flip = (pad ? '[B]' : '{c}') + ' + ' + moveControl(input,stickless);
  const canFlip = !pad || !locked;
  if (p.footTrick === 'wall run') return [jump + ' kick off wall'];
  if (['backflip','frontflip','sideflip'].includes(p.footTrick))
    return canFlip && !p.onGround && !p.flipOpen && (p.swimming || p.vy > 9 || p.flipSeries) ? ['hold ' + flip + ' to link'] : [];
  if (p.swimming) return canFlip ? [flip + ' flip'] : [];
  if (p.footTrick === 'triple jump') return [];
  if (wall && !p.onGround && p.vy > 1 && Math.hypot(p.vx || 0, p.vz || 0) >= FOOTWORK.wallSpeed &&
      p.footTrick !== 'double jump')
    return [pad ? 'hold [LS] forward along wall' : 'hold {w} along wall'];
  // 🦋 Wings on the back, in the air: a press flaps while flaps are left; held, it glides (wings.mjs). Ruined wings say nothing.
  if (p.wings > 0 && !p.onGround) return (p.flaps || 0) < WINGS.lifts.length ? [jump + ' flap', 'hold ' + jump + ' glide'] : ['hold ' + jump + ' glide'];
  if (FOOTWORK.hopChain > 1 && (p.hopChain === 1 || p.hopChain === 2) && (!p.onGround || p.hopWindow > 0))
    return [...(!p.onGround && canFlip ? [flip + ' flip'] : []), ...(p.hopChain < FOOTWORK.hopChain ? [jump + ' at landing: ' + (p.hopChain === 2 ? 'triple' : 'double') + ' jump'] : [])];
  if (!p.onGround) return canFlip ? [flip + ' flip'] : []; // (only with a wall at the shoulder: 2026-12-03, @jeffrey: "wall run should only show up on the wall")
  if (p.crouchT > .55 || p.footTrick === 'slide')
    return [jump + ' jump', ...(canFlip ? ['in air: ' + flip + ' flip'] : [])];
  if ((!pad || !locked) && Math.hypot(p.vx || 0, p.vz || 0) >= FOOTWORK.slideSpeed)
    return ['hold ' + crouch + ' to slide'];
  return FOOTWORK.hopChain >= 3 ? ['run, ' + jump + ' each landing: triple jump'] : []; // (no chain, no tip: footwork.mjs hopChain)
}

// A snapshot retains its last award. Announce it only on a new command
// sequence in the same life; reopening a wrist or redrawing cannot replay it.
export const TRICK_SHOWN_MS = 1600;
export const TRICK_END_MS = 4200; // (how long a finished run's count, place and leaders stay up: view.mjs)

// 🏅 A finished run of bounces or flips, as small lines over the sight: the
// count with where it placed, then the three longest. `you` is the viewer's
// own name as the board has it ('@handle'), to mark their row.
export function trickEndLines(end, games, you = null) {
  const game = games[end?.game];
  if (!game || !(end.count > 0)) return null;
  const place = end.rank ? (end.record ? 'new record' : end.best ? 'new best #' + end.rank : '#' + end.rank) : '';
  const rows = (end.top || []).filter(row => typeof row?.[0] === 'string' && Number.isInteger(row[1]))
    .map(([name, count], i) => ({ text: (i + 1) + ' ' + name.slice(0, 18) + ' ' + count, own: !!you && name.toLowerCase() === you.toLowerCase() }));
  return { summary: 'x' + end.count + ' ' + (end.count === 1 ? game.one : game.many) + (place ? '  ' + place : ''), record: !!end.record, rows };
}
export function trickResult(state, p, seat, now) {
  const seq = Math.max(p?.bikeAward?.seq ?? -1, p?.footAward?.seq ?? -1);
  const epoch = p?.inputEpoch ?? 0;
  if (!p?.alive || seat < 0 || state.life !== p.life || state.seat !== seat || state.epoch !== epoch) {
    Object.assign(state, { life: p?.life, seat, epoch, seq, until: 0, name: null });
    return null;
  }
  if (seq > state.seq) {
    const award = p.bikeAward?.seq === seq ? p.bikeAward : p.footAward;
    Object.assign(state, { seq, name: award.name, until: now + TRICK_SHOWN_MS });
  }
  return now < state.until ? state.name : null;
}

// Rotate each body part about the character's hip in its facing plane. The
// projector applies Z roll, then X pitch, then Y yaw to its mesh.
const FLIP_EASE = 0.35; // (0: an even turn; 1: smoothstep, from rest to rest)
// 🤸 How far over a flip is (0 … 1), and which way: a backflip turns over the body's right side, a sideflip over its front (2026-12-03). null when no flip is on.
export function flipTurn(p) {
  if (!['backflip', 'frontflip', 'sideflip'].includes(p?.footTrick)) return null;
  const ticks = p.flipTicks || FOOTWORK.backflipTicks, o = p.flipOpen;
  // (Opened into a layout at `o.at`, `o.t0` of the way round: the rest of the turn runs over the stretched ticks.)
  const t = Math.max(0, Math.min(1, o && ticks > o.at ? o.t0 + (1 - o.t0) * (p.footFrames - o.at) / (ticks - o.at) : p.footFrames / ticks));
  if (!t || t === 1) return null;
  // (Only a hint of easing: a body keeps turning, so a flip starts and ends at about two thirds of its speed, not
  // at rest, and flips linked one into the next flow on without a stop between them, 2026-12-10, seen in slow motion.)
  const eased = t + FLIP_EASE * (t * t * (3 - 2 * t) - t);
  return p.footTrick !== 'sideflip' ? { pitch: (p.footTrick === 'frontflip' ? 2 : -2) * Math.PI * eased, roll: 0 } : { pitch: 0, roll: 2 * Math.PI * eased * (p.flipSide || 1) };
}
// 🌀 A layout's twist: how far round its own length the opened body has turned (radians), 0 when it is not twisting.
export function flipTwist(p) {
  const o = p?.flipOpen, ticks = p?.flipTicks;
  if (!o?.twist || !flipTurn(p) || !(ticks > o.at)) return 0;
  const u = Math.max(0, Math.min(1, (p.footFrames - o.at) / (ticks - o.at)));
  return 2 * Math.PI * o.twist * u * u * (3 - 2 * u);
}
// Turn about the upright body's own length (the vertical through the hip), before it is tilted into the flip.
function spin(x, y, z, a) {
  const s = Math.sin(a), c = Math.cos(a);
  return [x * c + z * s, y, -x * s + z * c];
}
// A positive body roll sends the head right. Projector.camera measures a positive
// roll by raising its right axis, so a pilot banking right uses the opposite sign.
const levelView = Object.freeze({ pitch: 0, bank: 0, spread: 0 });
export function firstPersonFlip(p) {
  const turn = flipTurn(p);
  if (!turn) return levelView;
  // Diagonal input describes a single rotation in a tilted plane. Resolve its
  // forward and up vectors for the camera so it returns upright after one turn.
  const a = p.flipAngle;
  if (Number.isFinite(a) && Math.abs(Math.sin(a) * Math.cos(a)) > .001) {
    const angle = Math.abs(turn.pitch || turn.roll), s = Math.sin(angle), c = Math.cos(angle);
    const x = -Math.sin(a), z = Math.cos(a);
    const fx = x*z*(c-1), fy = -z*s, fz = 1 + z*z*(c-1), yaw = Math.atan2(fx,fz);
    const pitch = Math.atan2(-fy,Math.hypot(fx,fz));
    const horizontal = x*s*Math.sin(yaw) + z*s*Math.cos(yaw);
    const bank = Math.atan2(s*(x*Math.cos(yaw)-z*Math.sin(yaw)), c*Math.cos(pitch)+horizontal*Math.sin(pitch));
    return { yaw, pitch, bank, spread: 2*Math.abs(Math.sin(angle/2)*x) };
  }
  const bank = -turn.roll;
  return { pitch: turn.pitch, bank, spread: 2 * Math.sin(Math.abs(bank) / 2) };
}

// Keep a free-aim sight in its original world direction while the view banks.
export function unbankSight(x, y, bank) {
  const c = Math.cos(bank), s = Math.sin(bank);
  return [c * x + s * y, -s * x + c * y];
}

// Rotate in the plane containing the vertical and the chosen direction of travel.
function tilt(x, y, z, dx, dz, s, c) {
  const along = x * dx + z * dz, change = y * s + along * (c - 1);
  return [x + dx * change, y * c - along * s, z + dz * change];
}

function bodyRotation(p) {
  const turn = flipTurn(p), layout = Math.max(0, Math.min(1, p?.layoutT || 0)) * Math.PI/2;
  if (!turn && !layout) return null;
  const facing = (p.yaw || 0) * Math.PI/180, fx = Math.sin(facing), fz = Math.cos(facing);
  const ls = Math.sin(layout), lc = Math.cos(layout);
  if (!turn) return (x,y,z) => tilt(x,y,z,fx,fz,ls,lc);
  const side = !!turn.roll, angle = turn.roll || turn.pitch;
  const hasHeading = Number.isFinite(p.flipHeading);
  const dx = hasHeading ? Math.sin(p.flipHeading) : side ? -fz : fx;
  const dz = hasHeading ? Math.cos(p.flipHeading) : side ? fx : fz;
  const s = Math.sin(hasHeading ? Math.abs(angle) : angle), c = Math.cos(angle), twist = flipTwist(p);
  return (x,y,z) => {
    if (twist) [x,y,z] = spin(x,y,z,twist);
    if (layout) [x,y,z] = tilt(x,y,z,fx,fz,ls,lc);
    return tilt(x,y,z,dx,dz,s,c);
  };
}

// 🤸 The flip alone, as a turn of world directions: the same one bodyRotation gives the body (without the layout's lean). null when no flip is on.
function flipRotation(p) {
  const turn = flipTurn(p);
  if (!turn) return null;
  const facing = (p.yaw || 0) * Math.PI/180, fx = Math.sin(facing), fz = Math.cos(facing);
  const side = !!turn.roll, angle = turn.roll || turn.pitch;
  const hasHeading = Number.isFinite(p.flipHeading);
  const dx = hasHeading ? Math.sin(p.flipHeading) : side ? -fz : fx;
  const dz = hasHeading ? Math.cos(p.flipHeading) : side ? fx : fz;
  const s = Math.sin(hasHeading ? Math.abs(angle) : angle), c = Math.cos(angle), twist = flipTwist(p);
  return twist ? (x, y, z) => tilt(...spin(x, y, z, twist), dx, dz, s, c) : (x, y, z) => tilt(x, y, z, dx, dz, s, c);
}
// 👁️ The first-person eye in a flip: where it is and which way it faces, turned
// about the hip by exactly the turn that turns the body (backflipPose), so the
// view is what the head would see from where it is, wherever it was looking
// when it left the ground: looking down in a sideflip the ground sweeps past to
// the side, not round the middle of the picture. (2026-12-04, @jeffrey: "please
// make sure our flips mathematically correspond to the proper views".)
// `basis` is { forward, right, up } as the projector set them; null when no flip is on.
export function flipEye(p, eye, hip, basis) {
  const rotate = flipRotation(p);
  if (!rotate) return null;
  const at = rotate(eye.x - p.x, eye.y - hip, eye.z - p.z);
  const turn = (v) => rotate(v[0], v[1], v[2]);
  return { eye: { x: p.x + at[0], y: hip + at[1], z: p.z + at[2] }, forward: turn(basis.forward), right: turn(basis.right), up: turn(basis.up) };
}

export function headUp(p) {
  const rotate = bodyRotation(p);
  return rotate ? rotate(0,1,0)[1] : 1;
}

export function backflipPose(p, base) {
  const rotate = bodyRotation(p);
  if (!rotate) return null;
  const hip = base + .9;
  return (x, y, z, yaw = 0, pitch = 0, scale = 1, roll = 0) => {
    const pos = rotate(x - p.x, y - hip, z - p.z);
    const a = Math.sin(yaw), b = Math.cos(yaw), d = Math.sin(pitch), e = Math.cos(pitch);
    const h = Math.sin(roll), k = Math.cos(roll);
    const forward = rotate(a * e, -d, b * e);
    const right = rotate(b * k + a * d * h, e * h, -a * k + b * d * h);
    const up = rotate(-b * h + a * d * k, e * k, a * h + b * d * k);
    const level = Math.hypot(forward[0], forward[2]);
    return [pos[0] + p.x, pos[1] + hip, pos[2] + p.z,
      level > 1e-6 ? Math.atan2(forward[0], forward[2]) : Math.atan2(-right[2], right[0]),
      Math.atan2(-forward[1], level), scale, level > 1e-6 ? Math.atan2(right[1], up[1]) : 0];
  };
}
