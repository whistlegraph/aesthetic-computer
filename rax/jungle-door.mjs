// 🚪 The palm and the south arch share a vertical opening. The camera,
// input and body all make the same turn between the bank and the trail.
import { CFG, STAGE, STAGE_HALF, eyeHeightOf, HZ, halfOf, move, roofBoxes, spawn } from './world.mjs';
import { JUNGLE_DOOR, JUNGLE_ROOM } from './jungle.mjs';
import { bowlMovement } from './net.mjs';
import { bowlHeight } from './skate-bowl.mjs';
import { bankButton, atDoorStone } from './bank-stone.mjs';

export const DOOR_SECONDS = 8;
export const DOOR_TICKS = DOOR_SECONDS * HZ;
export const POP_TICKS = 3 * HZ; // (how long it stands open behind a body that came out of it)
export const JUNGLE_STONE = bankButton(-Math.PI / 3);

// The door's own axes on the ground: `n` out from the bowl's centre through the stone, `t` along the bank.
const R = Math.hypot(JUNGLE_STONE.x, JUNGLE_STONE.z);
const n = { x: JUNGLE_STONE.x / R, z: JUNGLE_STONE.z / R }, t = { x: n.z, z: -n.x };
export const DOOR_AXES = Object.freeze({ R, n, t });
const sill = R - 1.15;
export const WALL_DOOR = Object.freeze({
  wide: JUNGLE_DOOR.wide, tall: JUNGLE_DOOR.tall, r: sill,
  x: n.x*sill, y: bowlHeight(sill, 0, STAGE_HALF), z: n.z*sill,
});
const bearing = Math.atan2(n.x,n.z)*180/Math.PI;
export const portalTurn = back => back ? bearing : -bearing;
export const portalYaw = (yaw,back) => (yaw+portalTurn(back)+360)%360;
// Positive on the approach side. +n through the palm becomes +z on the
// trail, and +t becomes +x. Keeping handedness makes strafing reversible.
export const portalDistance = (p, back) => back ? p.z-JUNGLE_DOOR.z : sill-p.x*n.x-p.z*n.z;
export const portalAcross = (p, back) => back ? p.x-JUNGLE_DOOR.x : p.x*t.x+p.z*t.z;
export function portalVector(x, z, back) {
  return back ? {x:x*t.x+z*n.x, z:x*t.z+z*n.z} : {x:x*t.x+z*t.z, z:x*n.x+z*n.z};
}
export function portalPoint(p, back) {
  const from = back ? JUNGLE_DOOR : WALL_DOOR, to = back ? WALL_DOOR : JUNGLE_DOOR;
  const v = portalVector(p.x-from.x, p.z-from.z, back);
  return {x:to.x+v.x, y:p.y+(back ? WALL_DOOR.y : -WALL_DOOR.y), z:to.z+v.z};
}

// Resolve one swept movement step. The slab can hold a runner while it
// parts. Keep their lateral motion so they can slide into the opening.
export function stepPortal(before, after, back, gap) {
  if (before.insidePalm && (!gap || !inWallDoor(after))) delete after.insidePalm;
  if (!(gap > 0) || !after.alive || after.skyEntry || after.frozen || after.midlife || after.seaTicks) return false;
  const a = portalDistance(before,back), b = portalDistance(after,back);
  // Someone standing on the button when they pressed it is already
  // between the bank and the sill. They still have to walk into the door.
  if ((a < -1e-7 && !before.insidePalm) || b > 1e-7 || a-b < 1e-7) return false;
  const k = Math.max(0,Math.min(1,a/(a-b)));
  const u = (1-k)*portalAcross(before,back) + k*portalAcross(after,back);
  const y = before.y + k*(after.y-before.y) - (back ? 0 : WALL_DOOR.y);
  const half = WALL_DOOR.wide/2, feet = y-eyeHeightOf(after);
  if (Math.abs(u)>half+.16 || feet>WALL_DOOR.tall+.17 || y<0) return false;
  if (Math.abs(u)+CFG.playerRadius <= gap*half+1e-7 &&
      (feet>=-.12 || after.swimming) && y+.12<=WALL_DOOR.tall) return true;
  const x = back ? 0 : n.x, z = back ? -1 : n.z;
  const through = after.vx*x+after.vz*z;
  const push = Math.min(a,.09)-b;
  after.x -= x*push; after.z -= z*push;
  after.vx -= x*through; after.vz -= z*through;
  if (after.onGround && !back) after.y = bowlHeight(after.x,after.z,STAGE_HALF)+eyeHeightOf(after);
  return false;
}

// Carry motion, including the part of the step beyond the threshold.
// The destination seat owns its own equipment, health and run state.
export function portalArrival(p, back) {
  const at = portalPoint(p,back), velocity = portalVector(p.vx,p.vz,back);
  const ground = (back ? bowlHeight(at.x,at.z,STAGE_HALF) : 0)+eyeHeightOf(p);
  const onGround = !!p.onGround || (at.y <= ground && p.vy <= 0);
  return {...at, y:onGround ? ground : Math.max(ground, at.y),
    vx:velocity.x, vy:onGround ? 0 : p.vy, vz:velocity.z,
    yaw:portalYaw(p.yaw,back), pitch:p.pitch, onGround, skyEntry:false,
    crouchT:p.crouchT || 0, proneT:p.proneT || 0, duck:!!p.duck};
}

export function portalCommand(c,back) {
  return {...bowlMovement(c),yaw:portalYaw(c.yaw,back),drop:false};
}

// Between the predicted crossing and its acknowledgement the camera still
// belongs to the old room. Walk on the destination floor, then express that
// step in the old axes. Replaying from a fresh snapshot starts a new walk.
const preview = new WeakMap();
export function previewPortal(before,after,back,gap,c,tick,seconds) {
  const prior = preview.get(before);
  if (!prior && !stepPortal(before,after,back,gap)) return false;
  const to = back ? STAGE : JUNGLE_ROOM, half = halfOf(to);
  const far = prior
    ? move(prior,portalCommand(c,back),[],tick/HZ,roofBoxes(half,to),false,null,half,null,null,seconds)
    : {...spawn(after.seat,after.life,half),...portalArrival(after,back)};
  preview.set(after,far);
  const v = portalVector(far.vx,far.vz,!back);
  Object.assign(after,portalPoint(far,!back),{vx:v.x,vy:far.vy,vz:v.z,onGround:far.onGround});
  return true;
}

export const atJungleStone = (p) => atDoorStone(p, JUNGLE_STONE);
export const doorOpen = (until, tick) => Number.isFinite(until) && tick < until;
// In the doorway: between the parted stones and up against the bank.
export function inWallDoor(p) {
  if (!p?.alive || p.skyEntry) return false;
  const d = portalDistance(p,false);
  return Math.abs(portalAcross(p,false)) < WALL_DOOR.wide/2-CFG.playerRadius &&
    d <= 0 && d > -1.5 && p.y < WALL_DOOR.y+WALL_DOOR.tall;
}
// Where a body that comes out of it stands: on the court before it, looking at the middle of the bowl.
export function popOut() {
  const r = R - 3, x = n.x * r, z = n.z * r;
  return { x, z, y: bowlHeight(x, z, STAGE_HALF), yaw: bearing + 180 };
}
// How far the stones stand apart, 0 to 1: half a second to part, and the last second to close.
export function doorGap(until, tick, opened = until - DOOR_TICKS) {
  if (!doorOpen(until, tick)) return 0;
  return Math.max(0, Math.min(1, (tick - opened) / (HZ * 0.5), (until - tick) / HZ));
}

