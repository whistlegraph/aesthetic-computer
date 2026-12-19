// The approach and the hole use the original gallery coordinates. Walking
// between them uses an ordinary Rax body, with feet on the cube's y=0 floor.
import { gate, showroom, tables } from './midlife.mjs';

const { width, ceiling, end, exit } = showroom;
export const shopCentre = (gate.z + end) / 2;
const front = gate.z - shopCentre, back = end - shopCentre;
const roof = ceiling - exit.y;
const solid = (xMin,xMax,yMin,yMax,zMin,zMax) => ({ type:'box',xMin,xMax,yMin,yMax,zMin,zMax });
export const shopWalls = [
  { ...solid(-width-1,-width,-1,roof,front,back), shop:true },
  solid(width,width+1,-1,roof,front,back),
  solid(-width-1,width+1,-1,roof,front-1,front),
  solid(-width-1,width+1,-1,roof,back,back+1),
  { ...solid(-width,width,roof,roof+.5,front,back), ceiling:true },
  ...tables.map(t => solid(-t.x-t.width/2,-t.x+t.width/2,0,t.height,
    t.z-shopCentre-t.depth/2,t.z-shopCentre+t.depth/2)),
];

// Two simultaneous arrivals should see each other, even if they both
// crossed the exact centre of the ring.
export function openEntrance(pose,seats) {
  const free=at=>seats.every(s=>!s?.player.alive || Math.hypot(s.player.x-at.x,s.player.z-at.z)>.85);
  if (free(pose)) return pose;
  for (let i=0;i<seats.length+2;i++) {
    const {x,z}=shopSpawn(i);
    if (free({x,z})) return {...pose,x,z};
  }
  return pose;
}
export const shopSpawn = seat => ({
  x:seat ? (seat%2 ? -1 : 1) * (1 + ((seat-1)>>1)%4) * .86 : 0,
  z:front+.75+Math.floor(seat/9)%3*.95, yaw:0, pitch:-12, onGround:true,
});
export const shopEntry = s => ({
  x:-s.x, z:Math.max(front+.65,s.z-shopCentre), yaw:s.yaw || 0,
  pitch:Math.max(-50,Math.min(15,(s.pitch || 0)-12)), onGround:true,
});
export const shopPose = (p,kind) => ({
  phase:'hall', kind, x:-p.x, y:p.y+exit.y, z:p.z+shopCentre, yaw:p.yaw, pitch:p.pitch,
});
export const throughShopExit = p => p?.alive && p.onGround &&
  Math.hypot(p.x+exit.x,p.z+shopCentre-exit.z)<exit.radius-.12;

export function shopExit(p,kind) {
  const air = kind === 'air';
  const midlife = { ...shopPose(p,kind), phase:air?'exit':'pull', vy:0, pull:0 };
  return { alive:false, health:0, gibbed:true, drowned:!air, midlife, yaw:p.yaw, pitch:p.pitch };
}
