// 🚪 The door in the wall of the bowl (jungle.mjs is what lies behind it). A
// stone in the west-northwest bank carries a palm. Push it and the stones of
// the bank part round it for DOOR_SECONDS; a body that walks in while they
// are apart is in the jungle, and then they close. A body that leaves the
// jungle by the hole at its far end comes out of this same door.
//
// The stone is a bank stone like the others (bank-stone.mjs). The door is
// drawn on the bank and follows its curve; nothing is cut out of the bowl.
import { STAGE_HALF, eyeHeightOf, HZ } from './world.mjs';
import { bowlHeight } from './skate-bowl.mjs';
import { bankButton } from './bank-stone.mjs';

export const DOOR_SECONDS = 8;
export const DOOR_TICKS = DOOR_SECONDS * HZ;
export const POP_TICKS = 3 * HZ; // (how long it stands open behind a body that came out of it)
export const JUNGLE_STONE = bankButton(-Math.PI / 3);

// The door's own axes on the ground: `n` out from the bowl's centre through the stone, `t` along the bank.
const R = Math.hypot(JUNGLE_STONE.x, JUNGLE_STONE.z);
const n = { x: JUNGLE_STONE.x / R, z: JUNGLE_STONE.z / R }, t = { x: n.z, z: -n.x };
export const WALL_DOOR = Object.freeze({ wide: 2.2, from: R - 2, to: R + 0.9, r: R, n, t });
export const DOOR_AXES = Object.freeze({ R, n, t });
const along = (p) => ({ r: p.x * n.x + p.z * n.z, u: p.x * t.x + p.z * t.z });

// Near enough to push it: on the bank before it, or swimming over it when the bowl is full.
export function atJungleStone(p) {
  if (!p?.alive || p.skyEntry || p.frozen) return false;
  const feet = p.y - eyeHeightOf(p);
  return Math.hypot(p.x - JUNGLE_STONE.x, p.z - JUNGLE_STONE.z) < 3.4 && feet > -0.5 && feet < JUNGLE_STONE.y + 2.5;
}
export const doorOpen = (until, tick) => Number.isFinite(until) && tick < until;
// In the doorway: between the parted stones and up against the bank.
export function inWallDoor(p) {
  if (!p?.alive || p.skyEntry) return false;
  const { r, u } = along(p);
  return Math.abs(u) < WALL_DOOR.wide / 2 - 0.15 && r > R - 1.15 && r < R + 1.5 && p.y - eyeHeightOf(p) < JUNGLE_STONE.y + 2.5;
}
// Where a body that comes out of it stands: on the court before it, looking at the middle of the bowl.
export function popOut() {
  const r = R - 3, x = n.x * r, z = n.z * r;
  return { x, z, y: bowlHeight(x, z, STAGE_HALF), yaw: Math.atan2(n.x, n.z) * 180 / Math.PI + 180 };
}
// How far the stones stand apart, 0 to 1: half a second to part, and the last second to close.
export function doorGap(until, tick, opened = until - DOOR_TICKS) {
  if (!doorOpen(until, tick)) return 0;
  return Math.max(0, Math.min(1, (tick - opened) / (HZ * 0.5), (until - tick) / HZ));
}

