// Chalk lies on the same polygonal rings that the roof renderer submits.
// Within a sector the height is linear in distance along its face normal.
import { BOWL_SIDES, bowlHeight } from './skate-bowl.mjs';

// Cream, coral, gold, mint, sky, lilac and rose sidewalk chalk.
export const CHALK_COLORS = Object.freeze([0xfff2d5,0xff735d,0xffce51,0x65df9c,0x6bbff5,0xac82ef,0xff89bb]);
export const CHALK_METRES = 48;

const sector = 2 * Math.PI / BOWL_SIDES;
const apothem = Math.cos(sector / 2);
const radius = .029, lift = .023;
function pigmentPoint(x, z, half) {
  const angle = Math.atan2(x,z);
  const facing = (Math.floor(angle / sector) + .5) * sector;
  const r = (x * Math.sin(facing) + z * Math.cos(facing)) / apothem;
  if (r > half) { const k = half / r; x *= k; z *= k; }
  return [x, bowlHeight(Math.min(half,r), 0, half) + lift, z];
}

// A thin strip with joined bends and rounded ends, draped over changes of
// grade. The brush width is measured along the surface even on the steep lip.
export function drawBowlStroke(points, half, tri) {
  const at = (x,z) => pigmentPoint(x,z,half);
  function edge(center, nx, nz) {
    const x=center[0], z=center[2];
    const here=at(x+nx*radius,z+nz*radius);
    const scale = Math.min(1, radius / (Math.hypot(here[0]-x,here[1]-center[1],here[2]-z) || 1));
    return at(x+scale*nx*radius,z+scale*nz*radius);
  }
  function cap(center) {
    let previous=edge(center,1,0);
    for(let i=1;i<=8;i++){
      const angle=i*Math.PI/4, next=edge(center,Math.cos(angle),Math.sin(angle));
      tri(center,next,previous);
      previous=next;
    }
  }
  let previous=null, lastSides=null;
  function span(a,b,depth=0) {
    const dx=b[0]-a[0], dz=b[2]-a[2], length=Math.hypot(dx,dz);
    if(length<.001) return;
    const mid=at((a[0]+b[0])/2,(a[2]+b[2])/2);
    if(depth<12 && (length>.35 || Math.abs(mid[1]-(a[1]+b[1])/2)>.0015)) {
      span(a,mid,depth+1);
      span(mid,b,depth+1);
      return;
    }
    const nx=-dz/length, nz=dx/length;
    const left=edge(a,nx,nz), right=edge(a,-nx,-nz);
    const endLeft=edge(b,nx,nz), endRight=edge(b,-nx,-nz);
    if(lastSides && Math.abs(lastSides[0][0]-left[0])+Math.abs(lastSides[0][2]-left[2])>.0001) {
      tri(a,lastSides[0],left);
      tri(a,right,lastSides[1]);
    }
    tri(a,left,endLeft); tri(a,endLeft,b);
    tri(a,b,endRight); tri(a,endRight,right);
    lastSides=[endLeft,endRight];
  }
  for(const p of points) {
    if(!p || !Number.isFinite(p.x) || !Number.isFinite(p.z) || Math.hypot(p.x,p.z)>half+.012) {
      if(previous && lastSides) cap(previous);
      previous=lastSides=null;
      continue;
    }
    const next=at(p.x,p.z);
    if(!previous) cap(next);
    else if(Math.hypot(next[0]-previous[0],next[2]-previous[2])<.001) continue;
    else span(previous,next);
    previous=next;
  }
  if(previous && lastSides) cap(previous);
}
