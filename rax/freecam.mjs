import {damagedFlight} from './drone-parts.mjs';
import { direction, clamp, droneSolidHit } from './world.mjs';
import { PLANET } from './planet.mjs';
// 🚁 The eye of someone looking on flies as a small drone does: it leans
// into where it is asked to go and takes a moment to get there, and let go
// it drifts to a hover. (Others see it as one: view.mjs draws the drone.)
const PUSH = 5, DRIFT = 2.2; // how quickly it takes up a speed asked for, and loses one let go (per second)
// air: what the air is doing where it is (air.mjs), metres a second. It holds
// its place against most of a steady wind, as a drone does, and rides the rest:
// a fifth of the wind across, a third of what rises and sinks: a slow float, as
// a gyro holds it, never a shake.
const RIDE = 0.2, HEAVE = 0.35;
export const REACH = 4000; // how far out over the land an eye may fly, metres from its room's middle
export const CEILING = 50000; // over the top of the tallest tower there can be (tower.mjs TOP)
// Arrive behind the other pilot facing the same way. Look to either side for
// clearance if the space directly behind the peer is occupied.
export function peerWarpPose(peer, obstacles, radius = 0.35) {
  const occupied = p => obstacles.some(b => {
    if (b.ball) return Math.hypot(p.x - b.x, p.y - b.y, p.z - b.z) <= b.r + radius;
    if (p.y < b.yMin - 0.12 || p.y > b.yMax + 0.12) return false;
    if (b.round) return Math.hypot(p.x - (b.x || 0), p.z - (b.z || 0)) <= b.round + radius;
    return p.x >= b.xMin - radius && p.x <= b.xMax + radius &&
      p.z >= b.zMin - radius && p.z <= b.zMax + radius;
  });
  for (const offset of [180, 145, -145, 90, -90]) {
    const away = direction(peer.yaw + offset);
    const point = { x: peer.x + 1.6 * away.x, y: peer.y, z: peer.z + 1.6 * away.z };
    if (!occupied(point) && !droneSolidHit(peer, point, obstacles, radius))
      return { ...point, yaw: peer.yaw, pitch: peer.pitch ?? 0 };
  }
  return null;
}

// 🕳️ The land is no floor to it: it flies straight through into the hollow
// planet (planet.mjs), down to just over the inside of the far side, and back
// out the same way. `hollow` is false over a floor of the tower, which is only
// a floor: there it is held FLOOR over it.
export const FLOOR = 0.15, DEEP = -(2 * PLANET - 4);
export function moveFreecam(camera, input, seconds, air = null, hollow = true) {
  const f = direction(camera.yaw, camera.pitch),
    r = direction(camera.yaw - 90);
  const x = f.x * input.fwd + r.x * input.right,
    y = f.y * input.fwd + input.up,
    z = f.z * input.fwd + r.z * input.right;
  // The speed asked for: never more on a diagonal than straight ahead.
  const damage=input.lostFans ? damagedFlight(input.lostFans,input.time || 0) : null;
  const length=Math.max(1,Math.hypot(x,y,z));
  const top=(6+10*clamp(Number(input.boost || 0),0,1))*(damage?.control ?? 1)/length;
  // Above the rooftops it climbs and sinks as fast as it is high (the tower is
  // kilometres tall); across, it flies as it does anywhere.
  const climb = 1 + Math.min(60, Math.max(0, camera.y - 20) / 40);
  const dt = Math.min(0.1, Math.max(0, seconds)), asked = Math.hypot(x, y, z) > 0.01;
  const k = 1 - Math.exp(-dt * (asked ? PUSH : DRIFT));
  const ax = (air?.x || 0)*RIDE+r.x*(damage?.drift || 0), ay=(air?.y || 0)*HEAVE-(damage?.sink || 0), az=(air?.z || 0)*RIDE+r.z*(damage?.drift || 0);
  let vx = (camera.vx || 0) + (x * top + ax - (camera.vx || 0)) * k,
    // (Only the up and down asked for outright: flying ahead with the eye tipped
    // a little keeps its line at any height.)
    vy = (camera.vy || 0) + ((f.y * input.fwd + input.up * climb) * top + ay - (camera.vy || 0)) * k,
    vz = (camera.vz || 0) + (z * top + az - (camera.vz || 0)) * k;
  if (!asked && !air && !damage && Math.hypot(vx, vy, vz) < 0.02) vx = vy = vz = 0; // at a hover (in still air)
  const nx = clamp(camera.x + vx * dt, -REACH, REACH), ny = clamp(camera.y + vy * dt, hollow ? DEEP : FLOOR, CEILING), nz = clamp(camera.z + vz * dt, -REACH, REACH);
  // Against the edge of the air it stops, it does not push.
  if (nx !== camera.x + vx * dt) vx = 0;
  if (ny !== camera.y + vy * dt) vy = 0;
  if (nz !== camera.z + vz * dt) vz = 0;
  return { ...camera, x: nx, y: ny, z: nz, vx, vy, vz };
}

// A ray can graze a moving drone on alternate frames. Confirm a hover first,
// then allow brief misses while the same live peer remains in warp range.
export class PeerWarpHint {
  id = null;
  amount = 0;
  seen = -Infinity;
  since = 0;
  previous = 0;
  retainedAt(now) { return this.amount > 0 && now - this.seen < 440; }
  update(id, retain, now, locked = false) {
    if (id !== this.id && (id || !retain || !this.retainedAt(now))) {
      this.id = id;
      this.amount = 0;
      this.since = this.previous = now;
    }
    if (!this.id) return;
    const dt = Math.max(0, now - this.previous);
    if (id) {
      this.seen = now;
      const start = locked ? this.since : this.since + 90;
      this.amount = Math.min(1, this.amount + Math.max(0, now - Math.max(this.previous, start)) / 150);
    } else if (now > this.seen + 240) {
      const fading = Math.min(dt, now - this.seen - 240);
      this.amount = Math.max(0, this.amount - fading / 200);
      if (!this.amount) this.id = null;
    }
    this.previous = now;
  }
}
