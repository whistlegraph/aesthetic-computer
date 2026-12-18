// A grip belongs to one point on a stone's perimeter. Send the point,
// effort and initial side offset in local coordinates as the stone moves.
import { edgePoint, nearestRim, padRide } from './obby-shapes.mjs';

// Durations in movement ticks at 60 Hz. Reaching the notch on the last
// tick still wins. The short vault after it needs no more input.
export const GRIP = Object.freeze({ catch: 13, hold: 132, pull: 27, vault: 19 });
function ease(t) {
  t=Math.max(0,Math.min(1,t));
  return t*t*(3-2*t);
}

// Walk a palm's distance around the contour in metres. At a star tip
// the hands naturally fold around opposite sides of the same point.
function palm(outline,u,side) {
  const n=outline.length;
  let [x,z]=edgePoint(outline,u), left=.265;
  let i=side>0 ? Math.floor(u*n)+1 : Math.ceil(u*n)-1;
  for(let j=0;j<n;j++,i+=side) {
    const [a,b]=outline[(i+n)%n], d=Math.hypot(a-x,b-z);
    if(d>=left) return [x+(a-x)*left/d,z+(b-z)*left/d];
    left-=d;
    x=a; z=b;
  }
  return [x,z];
}

// Relative to the swaying centre. Prediction, the room and both arm
// targets share this pose. Draw the knees up on the low first flower.
export function gripPose(g,stone) {
  const {outline,sx=0,sz=0}=stone;
  const left=palm(outline,g.u,1), right=palm(outline,g.u,-1);
  const dx=left[0]-right[0], dz=left[1]-right[1], span=Math.hypot(dx,dz);
  const nx=-dz/span, nz=dx/span;
  const caught=ease(g.age/GRIP.catch), effort=g.pull/GRIP.pull;
  const vault=g.vault/GRIP.vault, over=ease((vault-.22)/.78);
  // Between two close petals, brace over the lower one. The feet need
  // room to land there again if the player lets go.
  const reach=.04+(g.floor ? .49 : .29)*caught-.085*effort;
  let x=(left[0]+right[0])/2-nx*reach, z=(left[1]+right[1])/2-nz*reach;
  const [ex,ez]=edgePoint(outline,g.u);
  const top=(stone.yMax ?? stone.y)+sx*ex+sz*ez;
  // Every stone is a triangle fan. A point on the same radius, halfway
  // to the centre, always puts both feet safely back over moss.
  let drop=Math.min(1.78,top-(g.floor || .08))*caught-.39*effort;
  // A side catch starts at impact. Blend into the same two-handed
  // hang without first lifting the feet up onto the stone.
  if(g.start) {
    x+=(g.start[0]-x)*(1-caught);
    z+=(g.start[1]-z)*(1-caught);
    drop=Math.min(top-(g.floor || 0),drop+g.start[2]*(1-caught));
  }
  const lift=(sx*ex+sz*ez)*(1-.5*over);
  for (const hand of [left,right]) hand.push(sx*hand[0]+sz*hand[1]-lift);
  return {left,right,nx,nz,effort,vault,caught,lift,
    x:x+(.5*ex-x)*over,z:z+(.5*ez-z)*over,
    drop:drop*(1-ease(vault))};
}

function placeGrip(p,pad,eyeHeight) {
  const pose=gripPose(p.obbyGrip,pad);
  p.x=pad.x+pose.x; p.z=pad.z+pose.z;
  p.y=pad.yMax+pose.lift+eyeHeight-pose.drop;
  p.vx=p.vy=p.vz=0;
  p.onGround=false;
  return p;
}

export function carryGrip(player,pad,eyeHeight) {
  return placeGrip({...player},pad,eyeHeight);
}

export function catchRim(p,pad,eyeHeight,{side,floor}={}) {
  const {u}=nearestRim(pad.outline,p.x-pad.x,p.z-pad.z);
  p.obbyGrip={n:pad.obby,u,age:0,pull:0,vault:0};
  if(floor) p.obbyGrip.floor=floor;
  if(side) {
    const [x,z]=edgePoint(pad.outline,u);
    const lift=(pad.sx || 0)*x+(pad.sz || 0)*z;
    p.obbyGrip.start=[p.x-pad.x,p.z-pad.z,pad.yMax+lift+eyeHeight-p.y];
  }
  delete p.obbyDrop;
  p.crouchT=0;
  delete p.proneT;
  delete p.obbyRide;
  return placeGrip(p,pad,eyeHeight);
}

export function stepGrip(player,cmd,pad,eyeHeight) {
  const g={...player.obbyGrip}, buttons=cmd.buttons || 0;
  const p={...player,obbyGrip:g,yaw:cmd.yaw ?? player.yaw,pitch:cmd.pitch ?? player.pitch};
  if(!cmd.noInput) p.footButtons=buttons;
  const climbing=g.pull===GRIP.pull;
  if(climbing) g.vault++;
  else {
    g.age++;
    if(g.age===GRIP.catch) delete g.start;
    g.pull=Math.max(0,g.pull+((buttons&1) ? 1 : -1));
  }
  if(!pad || cmd.rag || cmd.bike || (!climbing && (buttons&2)) || p.frozen || p.skyEntry || p.balloon ||
      (g.age>=GRIP.hold && g.pull<GRIP.pull)) {
    if(pad) p.obbyDrop=g.n;
    delete p.obbyGrip;
    return p;
  }
  placeGrip(p,pad,eyeHeight);
  if(g.vault>=GRIP.vault) {
    delete p.obbyGrip;
    p.onGround=true;
    p.obbyRide=padRide(pad,p);
  }
  return p;
}
