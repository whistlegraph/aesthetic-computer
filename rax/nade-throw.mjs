// The trajectory ends at the first surface or the end of the fuse.
import { direction, along, surfaceHit, DT } from './world.mjs';

export const NADE_DRAW_MS = 750, ITEM_GRAVITY = 22, NADE_FUSE_SECONDS = 0.85;
export const nadePower = ms => Math.min(1, Math.max(0, ms / NADE_DRAW_MS));

export function itemHand(player) {
  const forward = direction(player.yaw, player.pitch), right = direction(player.yaw - 90);
  return {
    x: player.x + right.x * 0.3 + forward.x * 0.45,
    y: player.y - 0.55 + forward.y * 0.45,
    z: player.z + right.z * 0.3 + forward.z * 0.45,
  };
}

export function nadeLaunch(player, power) {
  const forward = direction(player.yaw, player.pitch), hand = itemHand(player);
  const speed = 7 + power * 10;
  return {
    ...hand, y: Math.max(0.05, hand.y),
    vx: forward.x * speed + (player.vx || 0) * 0.5,
    vy: forward.y * speed + 2 + power * 1.5,
    vz: forward.z * speed + (player.vz || 0) * 0.5,
  };
}

export function nadeArc(player, power, objects, time, half, fixed = []) {
  const flight = nadeLaunch(player, power), dots = [];
  const ticks = Math.round(NADE_FUSE_SECONDS / DT);
  for (let step = 0; step < ticks; step++) {
    flight.vy -= ITEM_GRAVITY * DT;
    const speed = Math.hypot(flight.vx, flight.vy, flight.vz);
    if (!speed) continue;
    const ray = { x: flight.vx / speed, y: flight.vy / speed, z: flight.vz / speed };
    const distance = speed * DT;
    const hit = surfaceHit(flight, ray, distance, objects, time + step * DT, half, null, null, fixed);
    const ground = ray.y < 0 ? -flight.y / ray.y : Infinity;
    const travel = Math.max(0, Math.min(distance, hit?.t ?? Infinity, ground));
    const point = along(flight, ray, travel);
    Object.assign(flight, point);
    const landed = !!hit || ground <= distance;
    if (step % 4 === 0 || landed || step === ticks - 1) dots.push(point);
    if (landed) break;
  }
  return dots;
}
