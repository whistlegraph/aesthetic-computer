// 🛵 The cabin bike: everyone's own small aircraft, a scooter with a glass
// cabin over the seat. B gets on and off. On it there is no gravity: it goes
// where the eye looks, space lifts it, shift lets it sink, and it never sets
// down on the ground — it hovers a little over whatever is under it. Off it
// in the air, the body falls as any jump does.
//
// Pure, so the client's prediction and the server run the same flight. This
// is how a body gets to the planets hung over home (orbits.mjs HUNG): it is
// pointed at one and flown there, across the blocks as a walk does, and
// comes to rest hovering on it (world.mjs `move` keeps it out of the ball).
// (world.mjs's own `direction`, kept here so world.mjs can import this file.)
const direction = (yaw, pitch = 0) => {
  const y = (yaw * Math.PI) / 180, p = (pitch * Math.PI) / 180;
  return { x: Math.sin(y) * Math.cos(p), y: Math.sin(p), z: Math.cos(y) * Math.cos(p) };
};

export const BIKE = {
  cruise: 14, // metres a second, flat out ahead
  strafe: 0.6, // of cruise, sideways
  lift: 7, // metres a second, straight up or down
  ease: 2.6, // how quickly it comes to the speed asked (1/s): a bike drifts
  hover: 0.55, // its keel's height over what is under it, metres
  seat: 0.45, // the rider sits this much higher than they stand
  top: 120, // highest it goes over the land, metres
};

// Command steps run at 60 Hz on both ends. A lateral flick must reach the
// outer stick, and must cross a separate inner threshold to release.
const FLICK = .7, RELEASE = .27;
const DOUBLE_TAP = 17, RELEASE_TICKS = 3, SPIN_WINDOW = 27, DASH_COOLDOWN = 27;
const DASH_SPEED = 18, SPIN_DEGREES_PER_SECOND = 540;

export const bikeYaw = p => (p.yaw || 0) + (p.bikeTurn || 0);

export function clearBikeTricks(p) {
  delete p.bikeGesture;
  delete p.bikeSpinLeft;
  delete p.bikeSpinSide;
  if (!p.bike) delete p.bikeTurn; // A connected rider keeps the chassis heading through a handover.
  delete p.bikeAward;
  return p;
}

function bikeGesture(next, cmd, dt) {
  const right = cmd.right;
  if (!next.bikeGesture && !(Math.abs(right) >= FLICK)) return 0;
  const g = next.bikeGesture = { ...next.bikeGesture };
  // A missing command can advance flight; only a received stick sample can
  // supply a new press or release.
  let side = g.side || 0;
  if (Math.abs(right) >= FLICK) side = Math.sign(right);
  else if (Math.abs(right) <= RELEASE) side = 0;
  g.tap = Math.max(0, (g.tap || 0) - 1);
  g.chain = Math.max(0, (g.chain || 0) - 1);
  g.cool = Math.max(0, (g.cool || 0) - 1);
  let dash = 0;
  if (side && side !== g.side && !next.bikeSpinLeft) {
    if (side === g.last && g.tap && g.released >= RELEASE_TICKS && !g.cool) {
      dash = side;
      g.dashSeq = cmd.seq;
      g.cool = DASH_COOLDOWN;
      g.chain = 0;
    } else if (side === -g.last && g.chain) {
      g.flicks++;
      if (g.flicks === 3) {
        next.bikeSpinSide = side;
        next.bikeSpinLeft = 180;
        g.spinSeq = cmd.seq;
        g.holding = true;
        g.chain = 0;
      }
    } else {
      g.flicks = 1;
      g.chain = SPIN_WINDOW + 1;
    }
    g.last = side;
    g.tap = DOUBLE_TAP + 1;
  }
  g.released = !side && Number.isFinite(right) ? Math.min(RELEASE_TICKS, (g.released || 0) + 1) : side ? 0 : g.released;
  g.side = side;
  if (next.bikeSpinLeft) {
    if (side !== next.bikeSpinSide) g.holding = false;
    const angle = Math.min(next.bikeSpinLeft, SPIN_DEGREES_PER_SECOND * dt);
    // Positive yaw turns toward the player's left in Rax.
    next.bikeTurn = (next.bikeTurn || 0) - next.bikeSpinSide * angle;
    next.bikeSpinLeft -= angle;
    if (next.bikeSpinLeft < 1e-6) {
      if (g.holding && !g.extended) {
        next.bikeSpinLeft = 180;
        g.extended = true;
      } else {
        next.bikeAward = { name: g.extended ? '360' : '180', seq: g.spinSeq };
        next.bikeTurn = ((next.bikeTurn % 360) + 360) % 360;
        delete next.bikeSpinLeft;
        delete next.bikeSpinSide;
        delete g.holding;
        delete g.extended;
        delete g.spinSeq;
      }
    }
  }
  if (!side && !g.cool && !g.tap && !g.chain && !next.bikeSpinLeft) delete next.bikeGesture;
  return dash;
}

// The authoritative collision pass has clipped the flight step. Only call
// a dash when the bike actually moved in the requested direction.
export function finishBikeStep(previous, next) {
  const g = next.bikeGesture;
  if (g?.dashSeq != null) {
    const side = direction(next.yaw - 90);
    const travelled = (next.x - previous.x) * side.x + (next.z - previous.z) * side.z;
    if (travelled * g.last > .05) next.bikeAward = { name: 'Side Dash', seq: g.dashSeq };
    delete g.dashSeq;
  }
  return next;
}

// 🚪 A bike is a thing in the room, not a thing called up (2026-11-28): it stands parked, a body beside it (within BOARD metres) gets in, and getting out leaves it where it is: in the air, it falls. Its cabin flips up and back on a hinge at its tail to let the body in or out: LID_TICKS of that, at the match's sixty a second.
export const BOARD = 2.6, LID_TICKS = 54, LID_OPEN = 1.05;
// How far open the cabin is, `since` ticks after it was let go (0 shut, 1 right up): up quickly, held, down again.
export const lidAt = (since) => (since < 0 || since >= LID_TICKS ? 0 : since < 10 ? since / 10 : since < 34 ? 1 : 1 - (since - 34) / (LID_TICKS - 34));
// 🤸 Getting in is a hop: from where the body stood (the snapshot says: a bike's [7], [8], [9], the eye's place then) up and over the side and down on to the seat, between HOP_FROM and HOP_TO ticks after the cabin was let go (it is up by then, and comes down after). Where the body is on the way: { x, y, z } at the eye, or null when it is not hopping. `bike`: a snapshot's row; `seat`: where its rider sits (the body as the room has it).
export const HOP_FROM = 5, HOP_TO = 27, HOP_HIGH = 0.85;
export function hopAt(bike, seat) {
  const since = bike?.[6] ?? -1;
  if (!bike || !Number.isFinite(bike[7]) || since < 0 || since >= HOP_TO) return null;
  const t = Math.max(0, (since - HOP_FROM) / (HOP_TO - HOP_FROM)), e = t * t * (3 - 2 * t);
  return { x: bike[7] + (seat.x - bike[7]) * e, y: bike[8] + (seat.y - bike[8]) * e + Math.sin(Math.PI * t) * HOP_HIGH, z: bike[9] + (seat.z - bike[9]) * e };
}
// The free bike a body may get in to: the nearest within BOARD of it. `bikes`: [id, x, y, z, yaw, rider, since] as a snapshot has them, or the match's own records.
export function boardable(bikes, p, allowed) {
  let best = null, near = BOARD;
  for (const b of bikes || []) {
    const [x, y, z, rider] = Array.isArray(b) ? [b[1], b[2], b[3], b[5]] : [b.x, b.y, b.z, b.rider];
    if (rider >= 0 || (allowed && !allowed(b))) continue;
    const d = Math.hypot(x - p.x, z - p.z);
    if (d < near && Math.abs(y - p.y) < 2.5) { near = d; best = b; }
  }
  // A skateboard underfoot never offers a button for itself or a bike behind it.
  return isSkateboard(best) ? null : best;
}

const isSkateboard = b => (Array.isArray(b) ? b[0] : b?.id)?.startsWith('skateboard-');
// Space sends the existing dismount and fresh jump together. A plain dismount
// still steps to the side, and an ollie keeps the rider on the deck.
export const jumpsOffBoard = (p, cmd) =>
  p.monowheel?.type === 'skateboard' && !!cmd.bike && !!cmd.jumpPressed && !!(cmd.buttons & 1);
export const STEP_ON = { reach: 0.55, clear: 0.95, swim: 1.15 };
export function steppedOn(bikes, p, allowed, tick) {
  const swimming = p?.swimming && !p.seaTicks;
  if ((!p?.onGround && !swimming) || !Math.hypot(p.vx || 0, p.vz || 0)) return null;
  let best = null, near = swimming ? STEP_ON.swim : STEP_ON.reach;
  for (const b of bikes || []) {
    if (!isSkateboard(b) || (allowed && !allowed(b))) continue;
    const [, x, y, z, , rider, recent] = Array.isArray(b) ? b :
      [b.id, b.x, b.y, b.z, b.yaw, b.rider, tick - b.lidAt < 60 ? 0 : -1];
    if (rider >= 0 || recent >= 0 || Math.abs(y - p.y) >= (swimming ? 2.2 : .7)) continue;
    const d = Math.hypot(x - p.x, z - p.z);
    if (d < near) { near = d; best = b; }
  }
  return best;
}
// Resolve the same mount command in prediction, replay and the room.
export const mountTarget = (bikes, p, allowed, tick) =>
  steppedOn(bikes, p, allowed, tick) || boardable(bikes, p, allowed);
// (Whether a body is clear of every free skateboard: one it has just got off is not stepped on again until it has been.)
export const clearOfBoards = (bikes, p) => !(bikes || []).some((b) => isSkateboard(b) && b[5] < 0 && Math.hypot(b[1] - p.x, b[3] - p.z) < (p.swimming ? STEP_ON.swim + .4 : STEP_ON.clear));

// Where a bike may be ridden: not in a game's side-on arena or the inner sea,
// and not under a low roof (the cellar's). Judged where the body stands
// (`at`: { x, y, z }, y at the eyes), not by the room: the plaza's lobby is a
// twelve-metre hall and its courtyard open sky. A roof is a ceiling of some
// size (a glass wall's rails are ceilings too, a few centimetres deep).
// (Until 2026-11-24 any ceiling or window in a room refused the bike there,
// the plaza included, where everyone starts.)
const LOW = 2.5; // metres over the eyes: a roof nearer than this is no place to fly
export const rideable = (fixed = [], flat = false, at = null) =>
  !flat && !fixed.some((b) => b.water) &&
  !(at && fixed.some((b) => b.ceiling && (b.xMax - b.xMin) * (b.zMax - b.zMin) > 4 &&
    at.x >= b.xMin && at.x <= b.xMax && at.z >= b.zMin && at.z <= b.zMax && b.yMin >= at.y - 0.2 && b.yMin - at.y < LOW));

// One tick of flight. `floor` is the height of what is under the bike,
// `eye` the eye's height over the feet (world.mjs CFG.eyeHeight).
// Back comes the next body (position, velocity, on the bike).
export function fly(player, cmd, floor, dt, eye = 1.7) {
  const look = direction(cmd.yaw ?? player.yaw, cmd.pitch ?? player.pitch ?? 0);
  const side = direction((cmd.yaw ?? player.yaw) - 90);
  const fwd = cmd.fwd || 0, right = cmd.right || 0;
  const up = (cmd.buttons & 1 ? 1 : 0) - (cmd.duck ? 1 : 0);
  const want = {
    x: look.x * fwd * BIKE.cruise + side.x * right * BIKE.cruise * BIKE.strafe,
    y: look.y * fwd * BIKE.cruise + up * BIKE.lift,
    z: look.z * fwd * BIKE.cruise + side.z * right * BIKE.cruise * BIKE.strafe,
  };
  const k = 1 - Math.exp(-dt * BIKE.ease);
  let vx = (player.vx || 0) + (want.x - (player.vx || 0)) * k;
  const vy = (player.vy || 0) + (want.y - (player.vy || 0)) * k;
  let vz = (player.vz || 0) + (want.z - (player.vz || 0)) * k;
  const next = { ...player, yaw: cmd.yaw ?? player.yaw, pitch: cmd.pitch ?? player.pitch, onGround: false, bike: true };
  const dash = bikeGesture(next, cmd, dt);
  if (dash) {
    const impulse = DASH_SPEED * dash - (vx * side.x + vz * side.z);
    vx += side.x * impulse;
    vz += side.z * impulse;
  }
  Object.assign(next, { x: player.x + vx * dt, y: player.y + vy * dt, z: player.z + vz * dt, vx, vy, vz });
  const lowest = floor + BIKE.hover + BIKE.seat + eye, highest = Math.max(0, floor) + BIKE.top;
  if (next.y < lowest) { next.y = lowest; next.vy = Math.max(0, next.vy); }
  if (next.y > highest) { next.y = highest; next.vy = Math.min(0, next.vy); }
  return next;
}

export function vehicleGauge(body, drone = false) {
  if (!body || (!drone && (!body.alive || !(body.bike || body.boat || body.balloon != null)))) return null;
  const speed = Math.hypot(body.vx || 0, body.vy || 0, body.vz || 0);
  const mph = speed * 2.23694;
  return drone ? {mph, rpm:Math.max(2400, 5400 + speed * 190 + (body.vy || 0) * 260),
    feet:(body.y || 0) * 3.28084} : {mph};
}
