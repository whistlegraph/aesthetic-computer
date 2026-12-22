// A living ragdoll keeps the player's moving hips. The eyes and the visible
// head share the torso's neck, including when it rolls past vertical.
import { Gore, pose, anglesOf } from './gore.mjs';
import { NECK, turnedPoint } from './gait.mjs';
import { CFG, eyeHeightOf } from './world.mjs';
import { bowlHeight } from './skate-bowl.mjs';

const eyes = [0, 1.625, .19]; // midpoint of the eyes in avatarFace
const neck = [0, NECK, 0];

// Unit quaternion for the model's yaw, pitch and roll, in draw order.
function rotation(yaw,pitch,roll) {
  const a = Math.cos(yaw/2), b = Math.sin(yaw/2);
  const c = Math.cos(pitch/2), d = Math.sin(pitch/2);
  const e = Math.cos(roll/2), f = Math.sin(roll/2);
  return [a*d*e+b*c*f, b*c*e-a*d*f, a*c*f-b*d*e, a*c*e+b*d*f];
}

// Choose the short arc once, then keep both ends continuous. Choosing
// again as the body rolls through 180° reverses the turn halfway up.
function align(q, previous) {
  return previous && q.reduce((sum,v,k) => sum+v*previous[k],0) < 0 ? q.map(v => -v) : q;
}

function mixRotation(from,to,t,fallback) {
  const [x,y,z,w] = from.map((v,k) => v*(1-t)+to[k]*t);
  const norm = x*x + y*y + z*z + w*w;
  if (norm < 1e-10) return fallback;
  const s = 2/norm;
  const {yaw,pitch,roll} = anglesOf(
    {x:1-s*(y*y+z*z), y:s*(x*y+z*w), z:s*(x*z-y*w)},
    {y:1-s*(x*x+z*z)},
    {x:s*(x*z+y*w), y:s*(y*z-x*w), z:1-s*(x*x+y*y)});
  return [yaw,pitch,roll];
}

export function livingRagPose(livingDolls, p, i, now, worldTime, radius) {
  let live = livingDolls.get(i);
  if (!live || live.life !== p.life || now-live.seen > 350) {
    const sim = new Gore(), origin = p.onGround ? 0 : 6;
    const doll = sim.ragdoll(pose({ x: 0, base: origin, z: 0, yaw: p.yaw }), { x: 0, y: 0, z: 0 }, i);
    // Give the unsupported limbs their takeoff momentum around the hips.
    for (const [j, joint] of Object.values(doll.points).entries()) {
      joint.was.x -= .016*Math.sin(1.7*j+i);
      joint.was.z -= .018*Math.cos(1.3*j-i);
    }
    live = { sim, doll, life: p.life, seen: now, clock: worldTime, owed: 0 };
    livingDolls.set(i, live);
  }
  const ps = live.doll.points;
  // In air the solver runs six metres above its floor. Bring the whole
  // skeleton back to the ground together, preserving each joint's velocity.
  if (p.onGround && live.airborne) {
    const lift = .8 - ps.pelvis.at.y;
    for (const pt of Object.values(ps)) { pt.at.y += lift; pt.was.y += lift; }
  }
  live.airborne = !p.onGround;
  live.seen = now;
  live.owed += Math.min(.1, Math.max(0, worldTime-live.clock));
  live.clock = worldTime;
  while (live.owed >= 1/120) {
    live.owed -= 1/120;
    // The server moves the swimmer. The living joints trail the same moving pelvis.
    const lift = p.onGround ? 0 : 6.8 - ps.pelvis.at.y;
    for (const pt of Object.values(ps)) { pt.at.y += lift; pt.was.y += lift; }
    for (const [n, name] of ['handL','handR','footL','footR'].entries()) {
      const at = ps[name].at, phase = worldTime*7 + i*1.8 + n*2.3;
      at.x += .00065*Math.cos(phase); at.y += .0008*Math.sin(phase*1.3);
    }
    live.sim.stepDoll(live.doll, 1/120, [], 0);
  }
  const pelvis = ps.pelvis.at;
  const [torso] = live.sim.draws();
  const angles = [torso.yaw, torso.pitch, torso.roll];
  const floor = p.y - eyeHeightOf(p);
  let dy = p.onGround ? floor : p.y - CFG.eyeHeight + .8 - pelvis.y;
  const point = v => [p.x + v.x - pelvis.x, dy + v.y, p.z + v.z - pelvis.z];
  if (p.onGround) {
    // The solver treats the skull as a point. Give the face clearance
    // above the bank by lifting the skeleton, keeping the eye in its head.
    const [x,y,z] = point(torso), [dx,dyEye,dz] = turnedPoint(eyes,...angles);
    const ground = radius && Math.abs(bowlHeight(p.x,p.z,radius)-floor) < .1
      ? bowlHeight(x+dx,z+dz,radius) : floor;
    dy += Math.max(0,ground+.12-y-dyEye);
  }
  const joints = Object.fromEntries(Object.entries(ps).map(([name, joint]) => [name, point(joint.at)]));
  const t = p.ragAmount ?? 1, weight = t * t * (3 - 2*t);
  const at = point(torso), offset = turnedPoint(neck,...angles);
  const target = at.map((v,k) => v + offset[k]);
  const dest = weight < 1 && rotation(...angles);
  if (weight === 1) live.head = live.torso = null;
  function blendAngles(part, yaw, pitch, roll) {
    if (weight === 1) return angles;
    const from = align(rotation(yaw,pitch,roll), live[part]?.from);
    const to = align(dest, live[part]?.to || from);
    live[part] = {from,to};
    return mixRotation(from,to,weight,angles);
  }
  // Blend at the neck. Interpolating model origins would swing the
  // face on a 1.6 m arc and pull it away from the shoulders.
  function blendFrame(part, x, y, z, yaw, pitch, roll, anchor) {
    if (weight === 1) return [...at,...angles];
    const turn = blendAngles(part,yaw,pitch,roll);
    const from = turnedPoint(neck,yaw,pitch,roll), to = turnedPoint(neck,...turn);
    const pos = [x,y,z].map((v,k) => (anchor ? anchor[k] :
      (v+from[k])*(1-weight) + target[k]*weight) - to[k]);
    return [...pos,...turn];
  }
  function blendLimb(index, root, bend, tip) {
    const side = index % 2 ? 'R' : 'L', arm = index < 2;
    const a = joints[(arm ? 'shoulder' : 'hip') + side], c = joints[(arm ? 'hand' : 'foot') + side];
    for (let k = 0; k < 3; k++) {
      const flex = bend[k] - (root[k] + tip[k]) / 2;
      bend[k] += ((a[k] + c[k]) / 2 + flex*.22 - bend[k])*weight;
      root[k] += (a[k]-root[k])*weight;
      tip[k] += (c[k]-tip[k])*weight;
    }
  }
  return { weight, blendFrame, blendAngles, blendLimb };
}

export function ragCamera(loose, eye, {forward:f, right:r, up:u}) {
  // Projector.right points along model -X. Recover the ordinary head at
  // entry so the same posture blend also takes the eye back out on release.
  const yaw = Math.atan2(f[0],f[2]), pitch = Math.atan2(-f[1],Math.hypot(f[0],f[2]));
  const roll = Math.atan2(-r[1],u[1]);
  const [dx,dy,dz] = turnedPoint(eyes,yaw,pitch,roll);
  const head = loose.blendFrame('head',eye.x-dx,eye.y-dy,eye.z-dz,yaw,pitch,roll);
  const local = point => turnedPoint(point,head[3],head[4],head[5]);
  const world = point => local(point).map((v,k) => v+head[k]);
  const [x,y,z] = world(eyes);
  return {loose,head,neck:world(neck),eye:{x,y,z},
    forward:local([0,0,1]),right:local([-1,0,0]),up:local([0,1,0])};
}
