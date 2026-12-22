// The wire still calls a ride "bike". Only boards and skates have a rider.
import { boardType, isRideBoard } from './monowheel.mjs';

export const bikeYaw = p => (p.yaw || 0) + (p.bikeTurn || 0);

export function clearBikeTricks(p) {
  delete p.bikeGesture;
  delete p.bikeSpinLeft;
  delete p.bikeSpinSide;
  if (!p.bike) delete p.bikeTurn; // A connected rider keeps the chassis heading through a handover.
  delete p.bikeAward;
  return p;
}

export const BOARD = 2.6;
// The camera follows the hop onto a board from the eye position in slots 7–9.
export const HOP_FROM = 5, HOP_TO = 27, HOP_HIGH = 0.85;
export function hopAt(bike, seat) {
  const since = bike?.[6] ?? -1;
  if (!isRideBoard(bike) || !Number.isFinite(bike[7]) || since < 0 || since >= HOP_TO) return null;
  const t = Math.max(0, (since - HOP_FROM) / (HOP_TO - HOP_FROM)), e = t * t * (3 - 2 * t);
  return { x: bike[7] + (seat.x - bike[7]) * e, y: bike[8] + (seat.y - bike[8]) * e + Math.sin(Math.PI * t) * HOP_HIGH, z: bike[9] + (seat.z - bike[9]) * e };
}
// Find the nearest free board in either a snapshot or the match's records.
export function boardable(bikes, p, allowed) {
  let best = null, near = BOARD;
  for (const b of bikes || []) {
    if (!isRideBoard(b)) continue;
    const [x, y, z, rider] = Array.isArray(b) ? [b[1], b[2], b[3], b[5]] : [b.x, b.y, b.z, b.rider];
    if (rider >= 0 || (allowed && !allowed(b))) continue;
    const d = Math.hypot(x - p.x, z - p.z);
    if (d < near && Math.abs(y - p.y) < 2.5) { near = d; best = b; }
  }
  // A skateboard underfoot never offers a button for itself or a monowheel behind it.
  return isSkateboard(best) ? null : best;
}

const isSkateboard = b => boardType(b) === 'skateboard';
// Space sends the existing dismount and fresh jump together. A plain dismount
// still steps to the side, and an ollie keeps the rider on the deck.
export const jumpsOffBoard = (p, cmd) =>
  p.monowheel?.type === 'skateboard' && !!cmd.bike && !!cmd.jumpPressed && !!(cmd.buttons & 1);
export const STEP_ON = { reach: 0.55, clear: 0.95 };
export function steppedOn(bikes, p, allowed, tick) {
  if (!p?.onGround || p.swimming || !Math.hypot(p.vx || 0, p.vz || 0)) return null;
  let best = null, near = STEP_ON.reach;
  for (const b of bikes || []) {
    if (!isSkateboard(b) || (allowed && !allowed(b))) continue;
    const [, x, y, z, , rider, recent] = Array.isArray(b) ? b :
      [b.id, b.x, b.y, b.z, b.yaw, b.rider, tick - b.lidAt < 60 ? 0 : -1];
    if (rider >= 0 || recent >= 0 || Math.abs(y - p.y) >= .7) continue;
    const d = Math.hypot(x - p.x, z - p.z);
    if (d < near) { near = d; best = b; }
  }
  return best;
}
// Resolve the same mount command in prediction, replay and the room.
export const mountTarget = (bikes, p, allowed, tick) =>
  steppedOn(bikes, p, allowed, tick) || boardable(bikes, p, allowed);
// (Whether a body is clear of every free skateboard: one it has just got off is not stepped on again until it has been.)
export const clearOfBoards = (bikes, p) => !(bikes || []).some((b) => isSkateboard(b) && b[5] < 0 && Math.hypot(b[1] - p.x, b[3] - p.z) < STEP_ON.clear);

// Check headroom at the rider, ignoring thin window rails.
const LOW = 2.5;
export const rideable = (fixed = [], flat = false, at = null) =>
  !flat && !fixed.some((b) => b.water) &&
  !(at && fixed.some((b) => b.ceiling && (b.xMax - b.xMin) * (b.zMax - b.zMin) > 4 &&
    at.x >= b.xMin && at.x <= b.xMax && at.z >= b.zMin && at.z <= b.zMax && b.yMin >= at.y - 0.2 && b.yMin - at.y < LOW));

export function vehicleGauge(body, drone = false) {
  if (!body || (!drone && (!body.alive || !(body.monowheel || body.boat || body.balloon != null)))) return null;
  const speed = Math.hypot(body.vx || 0, body.vy || 0, body.vz || 0);
  const mph = speed * 2.23694;
  return drone ? {mph, rpm:Math.max(2400, 5400 + speed * 190 + (body.vy || 0) * 260),
    feet:(body.y || 0) * 3.28084} : {mph};
}
