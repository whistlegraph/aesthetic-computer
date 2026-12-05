import { FOOTWORK } from './footwork.mjs';
import { WINGS } from './wings.mjs';

export function trickHints(p, input, touchScheme, locked, wall = true) {
  if (!p?.alive || p.sitting) return [];
  const pad = input === 'pad', keys = input === 'keys';
  if (p.monowheel) {
    if (p.monowheel.pipe) return [pad ? 'pipe locked · [B] exit' : keys ? 'pipe locked · {shift} exit' : 'pipe locked'];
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
  const jump = pad ? '[A]' : '{space}', crouch = pad ? '[B]' : '{shift}';
  if (p.footTrick === 'wall run') return [jump + ' kick off wall'];
  if (['backflip','frontflip','sideflip'].includes(p.footTrick))
    return !p.onGround && (p.vy > 9 || p.flipSeries) ? [pad ? 'hold [B] to keep flipping' : 'hold {c} to keep flipping'] : [];
  if (p.footTrick === 'triple jump') return [];
  if (wall && !p.onGround && p.vy > 1 && Math.hypot(p.vx || 0, p.vz || 0) >= FOOTWORK.wallSpeed &&
      p.footTrick !== 'double jump')
    return [pad ? 'hold [LS] forward along wall' : 'hold {w} along wall'];
  // 🦋 Wings on the back, in the air: a press flaps while flaps are left; held, it glides (wings.mjs). Ruined wings say nothing.
  if (p.wings > 0 && !p.onGround) return (p.flaps || 0) < WINGS.lifts.length ? [jump + ' flap', 'hold ' + jump + ' glide'] : ['hold ' + jump + ' glide'];
  if ((p.hopChain === 1 || p.hopChain === 2) && (!p.onGround || p.hopWindow > 0))
    return [...(!p.onGround ? [pad ? 'direction + [B] flip' : 'direction + {c} flip'] : []), jump + ' at landing: ' + (p.hopChain === 2 ? 'triple' : 'double') + ' jump'];
  if (!p.onGround) return [pad ? 'direction + [B] flip' : 'direction + {c} flip']; // (only with a wall at the shoulder: 2026-12-03, @jeffrey: "wall run should only show up on the wall")
  if (p.crouchT > .55 || p.footTrick === 'slide')
    return [pad ? '[LS] back + [A] backflip' : 'hold {shift}{s} + {space} backflip', pad ? '[LS] side + [A] sideflip' : 'hold {shift}{a} or {d} + {space} sideflip'];
  if ((!pad || !locked) && Math.hypot(p.vx || 0, p.vz || 0) >= FOOTWORK.slideSpeed)
    return ['hold ' + crouch + ' to slide'];
  return ['run, ' + jump + ' each landing: triple jump'];
}

// A snapshot retains its last award. Announce it only on a new command
// sequence in the same life; reopening a wrist or redrawing cannot replay it.
export const TRICK_SHOWN_MS = 1600; // (a done trick's name, big in the middle: view.mjs)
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
// 🤸 How far over a flip is (0 … 1), and which way: a backflip turns over the body's right side, a sideflip over its front (2026-12-03). null when no flip is on.
export function flipTurn(p) {
  if (!['backflip', 'frontflip', 'sideflip'].includes(p?.footTrick)) return null;
  const t = Math.max(0, Math.min(1, p.footFrames / (p.flipTicks || FOOTWORK.backflipTicks)));
  if (!t || t === 1) return null;
  const eased = t * t * (3 - 2 * t);
  return p.footTrick !== 'sideflip' ? { pitch: (p.footTrick === 'frontflip' ? 2 : -2) * Math.PI * eased, roll: 0 } : { pitch: 0, roll: 2 * Math.PI * eased * (p.flipSide || 1) };
}
// A positive body roll sends the head right. Projector.camera measures a positive
// roll by raising its right axis, so a pilot banking right uses the opposite sign.
const levelView = Object.freeze({ pitch: 0, bank: 0, spread: 0 });
export function firstPersonFlip(p) {
  const turn = flipTurn(p);
  if (!turn) return levelView;
  const bank = -turn.roll;
  return { pitch: turn.pitch, bank, spread: 2 * Math.sin(Math.abs(bank) / 2) };
}

// Keep a free-aim sight in its original world direction while the view banks.
export function unbankSight(x, y, bank) {
  const c = Math.cos(bank), s = Math.sin(bank);
  return [c * x + s * y, -s * x + c * y];
}

export function backflipPose(p, base) {
  const turn = flipTurn(p);
  if (!turn) return null;
  const side = !!turn.roll, angle = side ? turn.roll : turn.pitch; // (its top goes the way it leaps: back for a backflip, to the side for a sideflip)
  const facing = p.yaw * Math.PI / 180, sy = side ? -Math.cos(facing) : Math.sin(facing), cy = side ? Math.sin(facing) : Math.cos(facing); // (the level way that turns up: ahead for a backflip, the right for a sideflip)
  const s = Math.sin(angle), c = Math.cos(angle), hip = base + .9;
  function rotate(x, y, z) {
    const f = x * sy + z * cy, change = y * s + f * (c - 1);
    return [x + sy * change, y * c - f * s, z + cy * change];
  }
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
