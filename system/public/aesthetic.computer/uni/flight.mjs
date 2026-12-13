import { droneResponse } from "../lib/drone-controls.mjs";
// uni is the space outside Rax. Chart north is +Z, east +X, up +Y, as in Rax.
// Chart units and Rax metres meet at the pad. Keeping the scales separate
// preserves small local movements.
export const RAD = Math.PI / 180;
export const wrap = (a) => ((a + 180) % 360 + 360) % 360 - 180;
export const clamp = (n, lo, hi) => Math.max(lo, Math.min(hi, n));
export function vector(yaw, pitch, range = 1) {
  const flat = range * Math.cos(pitch * RAD);
  return [flat * Math.sin(yaw * RAD), range * Math.sin(pitch * RAD), flat * Math.cos(yaw * RAD)];
}
export function bearing([x, y, z]) {
  return { yaw: Math.atan2(x, z) / RAD, pitch: Math.atan2(y, Math.hypot(x, z)) / RAD, range: Math.hypot(x, y, z) };
}
export const rax = { name: "Rax", position: vector(24,-5,12) };
export const themes = ["ambient","dark","light"];
export const difference = (to, from) => to.map((n, i) => n - from[i]);
const offset = (p, v) => p.map((n, i) => n + v[i]);
const approach = [-1.7, 0.55, -1.65];
const metre = 0.0005;
export function padPosition(pad) {
  return offset(offset(rax.position, approach), [pad.x, pad.y, pad.z].map((n) => n * metre));
}
export function initial() {
  const pad = { x: 0, y: 0, z: 0, yaw: 57, pitch: 1, room: null };
  return { position: padPosition(pad), yaw: pad.yaw, pitch: pad.pitch, pad, docked: true, theme: "ambient", course: false, camera:"cockpit", velocity:[0,0,0] };
}
const finite = (v) => Number.isFinite(v) && Math.abs(v) < 1e9;
export function restored(value) {
  if (!value || !Array.isArray(value.position) || value.position.length !== 3 || !value.position.every(finite) ||
      !finite(value.yaw) || !finite(value.pitch) ||
      !value.pad || !["x", "y", "z", "yaw", "pitch"].every((k) => finite(value.pad[k])) ||
      typeof value.docked !== "boolean") return initial();
  return { position:value.position, yaw:value.yaw, pad:value.pad, docked:value.docked, groundVisit:value.groundVisit,
    theme:themes.includes(value.theme)?value.theme:"ambient", pitch: clamp(value.pitch, -85, 85), course: false, camera:value.camera==="exterior"?"exterior":"cockpit", velocity:[0,0,0] };
}
export function capturePad(ship, state) {
  const p = state?.you;
  if (!state?.connected || !p || !["x", "y", "z", "yaw", "pitch"].every((k) => finite(p[k]))) return false;
  ship.pad = { x: p.x, y: p.y, z: p.z, yaw: p.yaw, pitch: p.pitch, room: state.room };
  ship.position = padPosition(ship.pad);
  ship.yaw = p.yaw; ship.pitch = clamp(p.pitch, -89, 89);
  return true;
}
export function reading(ship) { return bearing(difference(padPosition(ship.pad), ship.position)); }
export const berth = 1.25;
export function land(ship) {
  if (reading(ship).range > berth) return false;
  ship.position = padPosition(ship.pad);
  ship.docked = true; ship.course = false;
  ship.velocity = [0,0,0];
  ship.yaw = ship.pad.yaw; ship.pitch = ship.pad.pitch;
  return true;
}
// A look this frame, in degrees. Any steering takes the ship off its course.
export function steer(ship, yaw, pitch) {
  if (ship.docked || !(yaw || pitch)) return;
  ship.yaw = wrap(ship.yaw + yaw);
  ship.pitch = clamp(ship.pitch + pitch, -85, 85);
  ship.course = false;
}
export const speed = (ship) => Math.hypot(...ship.velocity);
// A hover is never dead still. The ship rides a slow swell, as rax's drone
// floats on its gyro (rax/freecam.mjs), less the faster it flies; and the eye
// that watches wanders a little, in degrees. Both are only drawn: the place
// and heading that the chart, the pad and the save read do not move.
export function float(ship, now) {
  const t = now / 1000, k = 1 / (1 + speed(ship));
  return [0.012 * k * Math.sin(t * 0.53 + 1.3), 0.022 * k * Math.sin(t * 0.71), 0.012 * k * Math.sin(t * 0.41 + 2.1)];
}
export function sway(now) {
  const t = now / 1000;
  return { yaw: 0.5 * Math.sin(t * 0.37) + 0.2 * Math.sin(t * 0.83 + 1), pitch: 0.32 * Math.sin(t * 0.29 + 2) + 0.14 * Math.sin(t * 0.67) };
}
export function tick(ship, seconds, { thrust = 0, strafe = 0, boost = 0 } = {}) {
  if (ship.docked) return;
  const dt = clamp(seconds, 0, 0.08);
  if (thrust || strafe || boost) ship.course = false;
  const dest = reading(ship);
  if (ship.course) {
    const follow = 1 - Math.exp(-5 * dt);
    ship.yaw = wrap(ship.yaw + wrap(dest.yaw - ship.yaw) * follow);
    ship.pitch += (dest.pitch - ship.pitch) * follow;
    if (dest.range <= berth * 0.82) { ship.course = false; ship.velocity = [0,0,0]; return; }
    const aimed = Math.abs(wrap(dest.yaw - ship.yaw)) <= 10 && Math.abs(dest.pitch - ship.pitch) <= 10;
    const step = aimed ? Math.min(4.2 * dt, dest.range - berth * 0.8) : 0;
    ship.velocity = dt ? vector(dest.yaw, dest.pitch, step / dt) : [0,0,0];
    ship.position = offset(ship.position, vector(dest.yaw, dest.pitch, step));
  } else {
    const fwd = thrust || (!strafe && boost ? boost : 0);
    const along = vector(ship.yaw, ship.pitch, fwd), across = vector(ship.yaw-90,0,strafe);
    const pace = (4.2+7*boost)/Math.max(1,Math.hypot(fwd,strafe));
    const k = droneResponse(dt,Boolean(fwd || strafe));
    for (let i=0; i<3; i++) {
      ship.velocity[i] += ((along[i]+across[i])*pace-ship.velocity[i])*k;
      ship.position[i] += ship.velocity[i]*dt;
    }
  }
}
