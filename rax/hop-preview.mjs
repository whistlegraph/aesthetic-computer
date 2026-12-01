import { DT, HZ, eyeHeightOf, move } from './world.mjs';

export const hopFoot = p => [p.x, p.y - eyeHeightOf(p) + 0.035, p.z];

// Horizontal speed relative to takeoff. A small deadband keeps steady speed orange.
export const gainInk = gain => gain > 0.05 ? 0x65fa80 : gain < -0.05 ? 0xff5151 : 0xffaa42;

export function projectHop(player, input, startSpeed, tick, objects, fixed, flat, open, half) {
  const points = [];
  let body = player;
  const held = { ...input, bike: false };
  // Cap the cost and leave the arc open when falling beyond the visible landing horizon.
  for (let step = 1; step <= HZ; step++) {
    body = move(body, held, objects, (tick + step) * DT, fixed, flat, open, half);
    if (step % 3 === 0 || body.onGround) {
      const gain = Math.hypot(body.vx, body.vz) - startSpeed;
      points.push({ foot: hopFoot(body), gain, step });
      if (body.onGround) return { points, landingGain: gain };
    }
  }
  return { points, landingGain: null };
}
