import { hipTransform } from './trick-hud.mjs';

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
  const weight = side === 1 ? grip.reach : (grip.supportHand?.reach ?? grip.raise * grip.reach) * free;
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

// Carry the can in the walking hand. The wrist trails a pointer sweep,
// but the paint contact stays on the marble under the pointer.
export function sprayGrip(base, rig, target, now) {
  const {yaw, pitch} = base;
  const s=Math.sin(yaw), c=Math.cos(yaw);
  const dx=target ? target.x-base.x : 0, dz=target ? target.z-base.z : 0;
  const distance=Math.hypot(dx,dz);
  const limit=v=>Math.max(-1,Math.min(1,v));
  const side=distance ? limit((s*dz-c*dx)/distance) : 0;
  const aim=target ? Math.atan2(base.y+.29-target.y,distance) : pitch*.45;
  const prev=rig.can;
  const mix=prev && now>=prev.time && now-prev.time<300 ? Math.exp((prev.time-now)/62) : 0;
  const sweep=side + ((prev?.side ?? side)-side)*mix;
  const tilt=aim + ((prev?.tilt ?? aim)-aim)*mix;
  rig.can={side:sweep,tilt,time:now};
  const swing=rig.amp*Math.sin(rig.phase), bounce=rig.amp*Math.cos(2*rig.phase);
  const across=.135*sweep + .055*swing - .035*limit(rig.vs/5);
  const ahead=.04*swing-.03*limit(rig.vf/5);
  return {
    x:base.x-c*across+s*ahead, z:base.z+s*across+c*ahead,
    y:base.y+.20+.048*bounce-.035*Math.sin(tilt)+.5*rig.dip,
    yaw:distance ? Math.atan2(dx,dz) : yaw,
    pitch:tilt*.72+.13*bounce, roll:.22*swing+.27*limit(side-sweep)+.5*rig.tilt,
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

// Move along the handle in the model, then put the cuff in world space.
export function gripContact(at, boxes, socket) {
  const part = boxes[socket.part];
  if (!part) return;
  const [x,y,z] = gripPoint(at, [part.x,part.y,part.z]);
  const pose = {x,y,z,yaw:at.yaw,pitch:at.pitch + (socket.pitch || 0)};
  if (at.roll) {
    // The handle tilts in the barrel's frame, before the launcher banks.
    const axis = {...at,x:0,y:0,z:0};
    const turn = hipTransform(x,y,z,(...v) => gripPoint(axis,v));
    [,,,pose.yaw,pose.pitch,,pose.roll] = turn(x,y,z,0,socket.pitch);
  }
  if (socket.offset) [pose.x,pose.y,pose.z] = gripPoint(pose,[0,socket.offset,0]);
  return { socket, pose, wrist:gripPoint(pose,socket.wrist) };
}

// Aim in the same frame as the arm. A lock stays in the room while the
// barrel, grip and sights turn together, including their roll.
export function heldPose(turn, pose, aim) {
  if (aim) {
    const [x,y,z] = turn ? turn.inverse().point(aim.x,aim.y,aim.z) : [aim.x,aim.y,aim.z];
    const dx = x-pose.x, dz = z-pose.z;
    pose = {...pose, yaw:Math.atan2(dx,dz), pitch:-Math.atan2(y-pose.y,Math.hypot(dx,dz))};
  }
  return turn ? turn.pose(pose) : pose;
}

// Carry one visible model through a change of ownership. A rapid second
// handoff starts at the last drawn pose, while the destination keeps moving.
export function carryPose(previous, target, holder, now, loan=null) {
  let from = previous?.from, began = previous?.began, startReach = previous?.startReach || 0;
  const recent = previous && now - previous.time < 500;
  if (!recent) from = null;
  else if (previous.holder !== holder) { from = previous.pose; began = now; startReach = previous.reach; }
  if (loan) { from=loan.pose; startReach=0; }
  const t = loan ? 1 : from ? Math.min(1, Math.max(0, (now - began) / 230)) : 1;
  const weight = loan ? loan.t : t * t * (3 - 2 * t);
  let pose = target;
  if (from && weight < 1) {
    const mix = key => from[key] + (target[key] - from[key]) * weight;
    const angle = (a, b) => a + Math.atan2(Math.sin(b-a), Math.cos(b-a)) * weight;
    pose = { x: mix('x'), y: mix('y'), z: mix('z'), pitch: mix('pitch'), yaw: angle(from.yaw,target.yaw) };
    if (from.roll || target.roll) pose.roll = angle(from.roll || 0, target.roll || 0);
  }
  const hand = holder >= 0 ? holder : recent ? previous.hand : -1;
  return { pose, from: t < 1 ? from : null, began, holder, hand, time: now, startReach,
    reach: startReach + (Number(holder >= 0) - startReach) * weight };
}

// 🤾 The arm after a throw: where the hand is from the shoulder, `out` along
// the look, `up`, and `across` the body, with how much of the arm it takes.
// It starts high by the ear, snaps out, then falls across the hips.
export const THROW_SWING = { seconds: .46, snap: .12 };
export function throwSwing(age) {
  const { seconds, snap } = THROW_SWING;
  if (!(age >= 0) || age >= seconds) return { out: 0, up: 0, across: 0, weight: 0 };
  const t = age < snap ? age / snap : 1, fall = age < snap ? 0 : (age - snap) / (seconds - snap);
  const e = t * t * (3 - 2 * t), f = fall * fall * (3 - 2 * fall);
  return { out: .08 + .52 * e - .22 * f, up: .30 - .22 * e - .52 * f, across: .26 * f,
    weight: Math.min(1, age / .04) * (1 - f * f) };
}
