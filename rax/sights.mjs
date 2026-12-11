import { backflipPose, firstPersonFlip } from './trick-hud.mjs';
// 🎯 Aiming down a gun's own sights. With the lens closed a gun in hand is
// held under the eye (view.mjs), and it is put there by its own shape: the
// highest thing on its centre line, the front post, sits just under the line
// of sight, so the gun never covers what is aimed at, whatever it is and
// however the eye sits in the head. What stands either side of the centre
// line (the two ears of a rear notch) may stand higher: that is the notch
// looked through.
// A gun's shape is its program's triangles, 18 numbers each (three corners
// of x y z r g b), x across, y up, z down the barrel.
export const SIGHT = {
  strip: 0.008, // metres either side of the centre line that count as on it
  clear: 0.012, // metres of air kept between the front post and the line of sight
  reach: 0.4, // metres from the eye out to the grip
};

// The body, the reflection and the first-person eye share this pose.
export const AIM_HEAD = { lean: 0.10, tilt: 0.065 };

export function aimWeight(raise) {
  const t = Math.max(0, Math.min(1, raise));
  return t * t * (3 - 2 * t);
}

export function reachGrip(to, grip, side, free = 1) {
  if (!grip) return;
  const target = side === 1 ? grip.wrist || [grip.x, grip.y - .05, grip.z] : grip.support;
  if (!target) return;
  const weight = side === 1 ? grip.reach : grip.raise * grip.reach * free;
  for (let k = 0; k < 3; k++) to[k] += (target[k] - to[k]) * weight;
}

// The highest point of a shape on its centre line.
export function sightLine(vertices) {
  let top = -Infinity;
  for (let i = 0; i + 18 <= vertices.length; i += 18) {
    const a = vertices[i], b = vertices[i + 6], c = vertices[i + 12];
    if (Math.max(a, b, c) <= -SIGHT.strip || Math.min(a, b, c) >= SIGHT.strip) continue;
    top = Math.max(top, vertices[i + 1], vertices[i + 7], vertices[i + 13]);
  }
  return Number.isFinite(top) ? top : 0;
}

// Where a gun is held when it is aimed: { x, y, z, yaw, pitch } for the eye
// and the way the eye looks (`forward` is [x, y, z]).
export function aimedGrip(vertices, eye, forward, { grip } = {}) {
  const reach = grip ? .64 : SIGHT.reach;
  const drop = sightLine(vertices) + SIGHT.clear;
  // The mesh stays upright as the eye tilts. Drop it along its own local up.
  const yaw = Math.atan2(forward[0], forward[2]);
  const upright = [-Math.sin(yaw) * forward[1], Math.hypot(forward[0], forward[2]), -Math.cos(yaw) * forward[1]];
  return {
    x: eye.x + forward[0] * reach - upright[0] * drop,
    y: eye.y + forward[1] * reach - upright[1] * drop,
    z: eye.z + forward[2] * reach - upright[2] * drop,
    yaw,
    pitch: -Math.asin(Math.max(-1, Math.min(1, forward[1]))),
  };
}

// Apply the same pitch, yaw and translation as the displayed item's mesh.
export function gripPoint(pose, [x, y, z]) {
  const cy = Math.cos(pose.yaw), sy = Math.sin(pose.yaw);
  const cp = Math.cos(pose.pitch), sp = Math.sin(pose.pitch);
  if (pose.roll) {
    const c = Math.cos(pose.roll), s = Math.sin(pose.roll);
    [x, y] = [x*c-y*s, x*s+y*c];
  }
  const depth = y * sp + z * cp;
  return [pose.x + x * cy + depth * sy, pose.y + y * cp - z * sp, pose.z - x * sy + depth * cy];
}

// Rotate the hand about the same hip as the character, then sight from the
// moving hand. An end-over-end flip and the line of fire are independent.
export function flippingGun(player, base, pose, aim) {
  const turn = backflipPose(player, base);
  if (!turn) return pose;
  const [x,y,z] = turn(pose.x,pose.y,pose.z);
  const yaw = aim ? Math.atan2(aim.x-x,aim.z-z) : pose.yaw;
  const pitch = aim ? -Math.atan2(aim.y-y,Math.hypot(aim.x-x,aim.z-z)) : pose.pitch;
  return { x,y,z,yaw,pitch,roll:-firstPersonFlip(player).bank };
}

// Carry one visible model through a change of ownership. A rapid second
// handoff starts at the last drawn pose, while the destination keeps moving.
export function carryPose(previous, target, holder, now) {
  let from = previous?.from, began = previous?.began, startReach = previous?.startReach || 0;
  const recent = previous && now - previous.time < 500;
  if (!recent) from = null;
  else if (previous.holder !== holder) { from = previous.pose; began = now; startReach = previous.reach; }
  const t = from ? Math.min(1, Math.max(0, (now - began) / 230)) : 1;
  const weight = t * t * (3 - 2 * t);
  let pose = target;
  if (from && t < 1) {
    const mix = key => from[key] + (target[key] - from[key]) * weight;
    const turn = Math.atan2(Math.sin(target.yaw - from.yaw), Math.cos(target.yaw - from.yaw));
    pose = { x: mix('x'), y: mix('y'), z: mix('z'), pitch: mix('pitch'), yaw: from.yaw + turn * weight };
  }
  const hand = holder >= 0 ? holder : recent ? previous.hand : -1;
  return { pose, from: t < 1 ? from : null, began, holder, hand, time: now, startReach,
    reach: startReach + (Number(holder >= 0) - startReach) * weight };
}
