// Each stone has a permanent note. Distance measured up the curved floor
// sets the register. A walk along a contour rises and falls in short phrases.
import { extraRun, PAINT_HALF } from './bowl-surface.mjs';
import { bowlHeight, BOWL_LIP } from './skate-bowl.mjs';
import { BOWL_TRAMPOLINE } from './trampoline.mjs';
import { eyeHeightOf } from './world.mjs';
import { BOWL_MAT_SIDES } from './trampoline-props.mjs';
import { lipCrossing } from './flagstones.mjs';

const hole = BOWL_TRAMPOLINE.half + BOWL_TRAMPOLINE.ring;
const edge = PAINT_HALF + extraRun(PAINT_HALF);
const order = [0, 2, 4, 7, 9]; // G A B D E, in tune with the wind bells.
export const stoneMidi = step => 31 + 12 * Math.floor(step / 5) + order[step % 5];

function pitch(u, v, neighbors) {
  const angle = Math.atan2(u,v), distance = (Math.hypot(u,v)-hole)/(edge-hole);
  const tune = 1 + 21*distance + 1.35*Math.sin(5*angle) + .78*Math.sin(11*angle + 6*distance);
  // Keep shared edges melodic, even around the flat part of a contour.
  let best = 0, cost = Infinity;
  for (let n=0; n<=23; n++) {
    const score = Math.abs(n-tune) + (neighbors.has(n) ? 8 : 0);
    if (score < cost) { best=n; cost=score; }
  }
  return best;
}

// Split outer seams at the same crease as foldLip in flagstones.mjs.
function fold(border) {
  const points=[];
  let a=border.at(-1), r=Math.hypot(a[0],a[2]);
  for (const b of border) {
    const s=Math.hypot(b[0],b[2]);
    if ((r>BOWL_LIP)!==(s>BOWL_LIP)) {
      const [x,z]=lipCrossing(a,b,r,s);
      points.push([x,0,z]);
    }
    points.push(b);
    a=b; r=s;
  }
  return points;
}

function contains(edge, x, z) {
  let inside = false, a = edge.at(-1);
  for (const b of edge) {
    if ((a[2]>z)!==(b[2]>z) && x < (b[0]-a[0])*(z-a[2])/(b[2]-a[2])+a[0]) inside=!inside;
    a=b;
  }
  return inside;
}

const bucket = (x,z) => Math.floor(x)*32 + Math.floor(z);
const memory = 3.2;
export function stoneLevel(cell, now) {
  if (cell.held) return 1;
  const t = (now-cell.lit)/memory;
  return t >= 0 && t < 1 ? (1-t)**2 : 0;
}

export class StoneSong {
  cells = [];
  bins = new Map();
  feet = new Map();
  trail = new Set();
  corners = new Map();

  // Called by the actual floor builder. Mirror meshes and rebuilds reuse the
  // same numbering. The triangles which fold over the lip remain one key.
  capture(id, u, v, poly, place, curved) {
    if (this.cells[id]) return;
    const [x,y,z] = place(u,v), border = [], near = new Set(), joints = [];
    for (let i=0; i<poly.length; i++) {
      const [a,b]=poly[i], [c,d]=poly[(i+1)%poly.length];
      border.push(place(a,b));
      if (curved) border.push(place((a+c)/2,(b+d)/2));
      const joint=Math.round(a*1e5)*1e7+Math.round(b*1e5);
      joints.push(joint);
      for (const note of this.corners.get(joint) || []) near.add(note);
    }
    const step=pitch(u,v,near);
    for (const joint of joints) {
      if (!this.corners.has(joint)) this.corners.set(joint,[]);
      this.corners.get(joint).push(step);
    }
    const cell = {id,x,y,z,step,border:curved ? fold(border) : border,held:0,lit:-Infinity,struck:-Infinity};
    this.cells[id]=cell;
    const xs=cell.border.map(p=>p[0]), zs=cell.border.map(p=>p[2]);
    for (let i=Math.floor(Math.min(...xs)); i<=Math.max(...xs); i++)
      for (let j=Math.floor(Math.min(...zs)); j<=Math.max(...zs); j++) {
        const k=bucket(i,j);
        if (!this.bins.has(k)) this.bins.set(k,[]);
        this.bins.get(k).push(cell);
      }
  }

  under(p) {
    if (!p || p.onGround === false || p.alive === false || p.skyEntry || p.seaTicks) return null;
    const {x,z}=p;
    const r=Math.hypot(x,z);
    if (!(r<PAINT_HALF && Math.abs(p.y-eyeHeightOf(p)-bowlHeight(x,z,PAINT_HALF)) <= .23)) return null;
    if (r<hole) {
      // The trampoline opening is a polygon, shared with holed().
      const turn=2*Math.PI/BOWL_MAT_SIDES, a=Math.atan2(x,z);
      if (r*Math.cos(a-(Math.floor(a/turn)+.5)*turn)<hole*Math.cos(turn/2)) return null;
    }
    // The drawn 96-sided coping ends a few millimetres inside the circular
    // collision surface. Continue its last key all the way to the piano.
    const hit=this.find(x,z);
    if (hit || r<PAINT_HALF-.01) return hit;
    const k=(PAINT_HALF-.01)/r;
    return this.find(x*k,z*k);
  }

  find(x,z) {
    for (const cell of this.bins.get(bucket(x,z)) || [])
      if (contains(cell.border,x,z)) return cell;
    return null;
  }

  reset() {
    for (const cell of this.trail) { cell.held=0; cell.lit=cell.struck=-Infinity; }
    this.feet.clear();
    this.trail.clear();
  }

  step(now, bodies, ring) {
    if (!this.cells.length) return this.trail;
    for (const cell of this.trail) {
      if (cell.held) cell.lit=now;
      cell.held=0;
      if (!stoneLevel(cell,now)) this.trail.delete(cell);
    }
    for (const id of this.feet.keys()) if (!bodies.has(id)) this.feet.delete(id);
    for (const [id,p] of bodies) {
      const cell=this.under(p), prev=this.feet.get(id);
      if (cell) {
        cell.held++;
        cell.fx=p.x; cell.fy=p.y-eyeHeightOf(p); cell.fz=p.z;
        this.trail.add(cell);
        // Joining, respawning and reconnecting should not play a chord.
        // Suppress tiny corrections back and forth across the same seam.
        if (prev && prev.life===p.life && cell!==prev.cell && now-cell.struck>.115 &&
            now>=prev.at && now-prev.at<.5 && Math.hypot(p.x-prev.x,p.z-prev.z)<4) {
          const speed=Math.hypot(p.vx || 0,p.vz || 0);
          const strength=prev.air ? 1 : .54+.24*Math.min(1,speed/7);
          cell.struck=now;
          ring?.(cell,strength,id);
        }
      }
      this.feet.set(id,{cell,life:p.life,x:p.x,z:p.z,at:now,air:p.onGround===false});
    }
    return this.trail;
  }
}
