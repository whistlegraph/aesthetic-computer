// A grip belongs to one point on a stone's perimeter. Only this point
// and the climber's effort travel over the wire, never the moving mesh.
import { edgePoint } from './obby-shapes.mjs';

// Durations in movement ticks at 60 Hz. Reaching the notch on the last
// tick still wins. The short vault after it needs no more input.
export const GRIP = Object.freeze({ catch: 13, hold: 132, pull: 27, vault: 19 });
function ease(t) {
  t=Math.max(0,Math.min(1,t));
  return t*t*(3-2*t);
}

// Project the departing foot onto the actual rim, including concave cuts.
function nearestRim(outline,x,z) {
  let best=Infinity, u=0;
  for(let i=0;i<outline.length;i++) {
    const [ax,az]=outline[i], [bx,bz]=outline[(i+1)%outline.length];
    const dx=bx-ax, dz=bz-az;
    const t=Math.max(0,Math.min(1,((x-ax)*dx+(z-az)*dz)/(dx*dx+dz*dz)));
    const d=(ax+t*dx-x)**2+(az+t*dz-z)**2;
    if(d<best) {best=d; u=(i+t)/outline.length;}
  }
  return u;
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
  const {outline}=stone, top=stone.yMax ?? stone.y;
  const left=palm(outline,g.u,1), right=palm(outline,g.u,-1);
  const dx=left[0]-right[0], dz=left[1]-right[1], span=Math.hypot(dx,dz);
  const nx=-dz/span, nz=dx/span;
  const caught=ease(g.age/GRIP.catch), effort=g.pull/GRIP.pull;
  const vault=g.vault/GRIP.vault, over=ease((vault-.22)/.78);
  const reach=.04+.29*caught-.085*effort;
  const x=(left[0]+right[0])/2-nx*reach, z=(left[1]+right[1])/2-nz*reach;
  const [ex,ez]=edgePoint(outline,g.u);
  // Every stone is a triangle fan. A point on the same radius, halfway
  // to the centre, always puts both feet safely back over moss.
  const drop=Math.min(1.78,top-.08)*caught-.39*effort;
  return {left,right,nx,nz,effort,vault,caught,
    x:x+(.5*ex-x)*over,z:z+(.5*ez-z)*over,
    drop:drop*(1-ease(vault))};
}

function placeGrip(p,pad,eyeHeight) {
  const pose=gripPose(p.obbyGrip,pad);
  p.x=pad.x+pose.x; p.z=pad.z+pose.z;
  p.y=pad.yMax+eyeHeight-pose.drop;
  p.vx=p.vy=p.vz=0;
  p.onGround=false;
  return p;
}

export function carryGrip(player,pad,eyeHeight) {
  return placeGrip({...player},pad,eyeHeight);
}

export function catchRim(p,pad,eyeHeight) {
  const u=nearestRim(pad.outline,p.x-pad.x,p.z-pad.z);
  p.obbyGrip={n:pad.obby,u,age:0,pull:0,vault:0};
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
    g.pull=Math.max(0,g.pull+((buttons&1) ? 1 : -1));
  }
  if(!pad || cmd.rag || cmd.bike || (!climbing && (buttons&2)) || p.frozen || p.skyEntry || p.balloon ||
      (g.age>=GRIP.hold && g.pull<GRIP.pull)) {
    delete p.obbyGrip;
    return p;
  }
  placeGrip(p,pad,eyeHeight);
  if(g.vault>=GRIP.vault) {
    delete p.obbyGrip;
    p.onGround=true;
    p.obbyRide=[pad.obby,pad.shift];
  }
  return p;
}
