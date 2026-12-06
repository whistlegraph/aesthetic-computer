import {rayBox} from './world.mjs';

// The four slots use the same local coordinates and order as the rendered model.
import { FAN_SLOTS } from './spectator-models.mjs';
export { FAN_SLOTS };
const body = {xMin:-.15,xMax:.15,yMin:-.08,yMax:.08,zMin:-.19,zMax:.19};
const fans = FAN_SLOTS.map(([x,z])=>({
  xMin:x*.24-.14,xMax:x*.24+.14,yMin:.015,yMax:.13,zMin:z*.24-.14,zMax:z*.24+.14,
}));

export function droneContact(from, dir, drone, limit, scale=1) {
  const turn=(drone.yaw || 0)*Math.PI/180, c=Math.cos(turn), s=Math.sin(turn);
  const dx=from.x-drone.x, dz=from.z-drone.z;
  const origin={x:(dx*c-dz*s)/scale,y:(from.y-drone.y)/scale,z:(dx*s+dz*c)/scale};
  const ray={x:(dir.x*c-dir.z*s)/scale,y:dir.y/scale,z:(dir.x*s+dir.z*c)/scale};
  let distance=rayBox(origin,ray,body,limit), fan=-1;
  for (let i=0;i<fans.length;i++) {
    if (drone.lostFans & (1<<i)) continue;
    const d=rayBox(origin,ray,fans[i],limit);
    if (d<distance) {distance=d;fan=i;}
  }
  return {distance,fan};
}

export function damagedFlight(mask, seconds) {
  let missing=0;
  for (let i=0;i<4;i++) if (mask & (1<<i)) missing++;
  const beat=seconds*3+mask;
  return {control:1-.22*missing, sink:missing*.85,
    drift:missing*(Math.sin(beat)+.45*Math.sin(beat*2.3)), bank:missing*.10*Math.sin(beat)};
}
