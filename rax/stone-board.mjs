// A single set of small stone keys on the bank above the Jungle door.
// Each row has its own pitch. Its plane is shared by the stone cutter,
// player and pointer rays, accessible targets and the approach by address.
import { STAGE_HALF, eyeHeightOf } from './world.mjs';
import { bowlHeight } from './skate-bowl.mjs';
import { radiusAtRun } from './bowl-surface.mjs';

export const BOARD_ANGLE = -Math.PI / 3;
export const BOARD_RUN = 13.68;
export const COLUMN = .87, ROW = .87;
const ring = radiusAtRun(BOARD_RUN);
const radial = run => radiusAtRun(BOARD_RUN + run);
const height = run => bowlHeight(radial(run),0,STAGE_HALF);
export const boardRows = [
  ['foundry-zombies','silt-zombies','blackout','foundry','silt'],
  ['obby','campfire','jungle','drawing','flower'],
  ['soccer','rocket','saber','flying-heads'],
];
export const boardIds = boardRows.flat();
export const travelKey = id => boardRows[0].includes(id);

// u increases toward screen right from the centre of the court, v uphill.
// The height follows arc length on the same conical bands as a player's feet.
export function boardSurface(u,v,d=0) {
  const a=BOARD_ANGLE-u/ring, r=radial(v), slope=(radial(v+.02)-radial(v-.02))/.04;
  const h=r-d*Math.sqrt(Math.max(0,1-slope*slope));
  return [Math.sin(a)*h,height(v)+d*slope,Math.cos(a)*h];
}

function key(id,col,row) {
  const u=col*COLUMN, v=row*ROW;
  const bearing=BOARD_ANGLE-u/ring, nx=Math.sin(bearing), nz=Math.cos(bearing);
  const slope=(radial(v+.4)-radial(v-.4))/.8, up=Math.sqrt(1-slope*slope);
  const right=[-nz,0,nx], vertical=[nx*slope,up,nz*slope], normal=[-nx*up,slope,-nz*up];
  const [x,y,z]=boardSurface(u,v,.105);
  const point=(a,b,d=0)=>[
    x+a*right[0]+b*vertical[0]+d*normal[0],
    y+b*vertical[1]+d*normal[1],
    z+a*right[2]+b*vertical[2]+d*normal[2],
  ];
  return Object.freeze({id,u,v,x,y,z,right,vertical,normal,bearing,point});
}
export const boardKeys=Object.freeze(Object.fromEntries(boardRows.flatMap((row,i)=>
  row.map((id,j)=>[id,key(id,j-(row.length-1)/2,1-i)]))));
export const boardCenter=boardKeys.jungle;
export const boardAddress=word=>word==='stones' || word==='stone-board';

export function boardReach(p) {
  if (!p?.alive || p.skyEntry || p.seaTicks || p.frozen) return false;
  const feet=p.y-eyeHeightOf(p);
  return Math.hypot(p.x-boardCenter.x,p.z-boardCenter.z)<4.25 && feet>-.5 &&
    (p.swimming ? feet<boardCenter.y+2.5 : Math.abs(feet-bowlHeight(p.x,p.z,STAGE_HALF))<1);
}

// Slots belonging to an occupied court never redirect to an adjacent button.
// Travel stays available in either bowl mode, even during a local game.
export function boardEnabled(id,focused,active) {
  if (travelKey(id)) return true;
  if (focused) return false;
  if (id==='drawing'||id==='jungle'||!active) return true;
  return id===active && (id==='saber'||id==='rocket'||id==='flower');
}

export function boardHit(eye,ray) {
  if (!eye || !ray) return null;
  let hit=null, nearest=Infinity;
  for (const id of boardIds) {
    const {x,y,z,normal:n,right:r,vertical:v}=boardKeys[id];
    const facing=n[0]*ray.x+n[1]*ray.y+n[2]*ray.z;
    if (facing>=-.01) continue;
    const dx=eye.x-x, dy=eye.y-y, dz=eye.z-z;
    const t=-(n[0]*dx+n[1]*dy+n[2]*dz)/facing;
    if (!(t>0 && t<nearest)) continue;
    const a=dx+t*ray.x, b=dy+t*ray.y, c=dz+t*ray.z;
    if (Math.abs(a*r[0]+c*r[2])<=COLUMN/2 && Math.abs(a*v[0]+b*v[1]+c*v[2])<=ROW/2) {
      hit=id;
      nearest=t;
    }
  }
  return hit;
}

// Both players can see the board. Leave a clear line up the centre to
// walk through the palm, and space the two sides of a duel apart.
export function boardApproach(seat=0,id) {
  const side=(seat%2 ? -1 : 1)*(id==='saber'||id==='rocket' ? .76 : .26);
  const a=BOARD_ANGLE, r=ring-3.2;
  return {x:r*Math.sin(a)+side*Math.cos(a),z:r*Math.cos(a)-side*Math.sin(a)};
}

// Leave the trampoline to either side, including the mast in focused mode.
export function boardRoute(p,to) {
  const dx=to.x-p.x,dz=to.z-p.z, length=Math.hypot(dx,dz);
  const t=-(dx*p.x+dz*p.z)/(length*length);
  if (!(t>0 && t<1) || Math.hypot(p.x+t*dx,p.z+t*dz)>4.6) return to;
  const side=dx*p.z-dz*p.x>0 ? 1 : -1;
  return {x:-side*dz/length*6.3,z:side*dx/length*6.3,via:to};
}
