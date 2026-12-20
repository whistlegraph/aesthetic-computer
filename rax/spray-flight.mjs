// One shared trajectory for a cloud of paint. The input is a short,
// validated sight line. Only the room decides where and when to paint.
import { CFG, rayBox } from './world.mjs';
import { bowlPaintRay, bowlHeight, sprayShape } from './skate-bowl.mjs';

export const sprayGravity=CFG.gravity, launchTicks=4;
const step=1/24, limit=2.25;

// The room launches one dab every four ticks. All the grains in that
// interval need its mask and colour, including ticks between snapshots.
export function activeLaunch(tip,seed,confirmed,previous) {
  for (const mark of [confirmed,previous]) {
    const arc=mark?.arc;
    if (arc?.paint && seed>=arc.seed && seed-arc.seed<launchTicks &&
        tip.size===mark.size && tip.fan===mark.fan && tip.pressure===mark.pressure) return arc;
  }
}

// The camera stops five degrees short of vertical. Ease those last
// degrees out at the top of the aim, before the room clips the sight line.
export function sprayTarget(eye,ray,origin,reach) {
  const slope=Math.hypot(ray.x,ray.z);
  const t=ray.y>0 ? Math.min(1,Math.max(0,(slope-.09)/.12)) : 1;
  if (t===1) return {x:eye.x+ray.x*reach,y:eye.y+ray.y*reach,z:eye.z+ray.z*reach};
  const k=t*t*(3-2*t);
  return {
    x:origin.x+k*(eye.x-origin.x+ray.x*reach),
    y:origin.y+reach+k*(eye.y-origin.y+(ray.y-1)*reach),
    z:origin.z+k*(eye.z-origin.z+ray.z*reach),
  };
}

export function sprayFlight(origin, tip, half, boxes, walk, seed) {
  const dx=tip.x-origin.x, dy=tip.y-origin.y, dz=tip.z-origin.z;
  const length=Math.hypot(dx,dy,dz);
  if (!(length>=.01)) return null;
  const speed=14+10*Math.max(0,Math.min(1,tip.pressure ?? 1));
  const vx=dx*speed/length, vy=dy*speed/length, vz=dz*speed/length;
  const at=t=>({x:origin.x+vx*t,y:origin.y+(vy-.5*sprayGravity*t)*t,z:origin.z+vz*t});
  // A path is straight from above. Reject off-axis solids once before
  // sweeping short chords (at most 6.1 mm from the parabolic path).
  const solids=boxes.filter(b=>!b.slab && !b.water && b.walk!=='deck' &&
    rayBox({x:origin.x,y:b.yMin,z:origin.z},{x:vx,y:0,z:vz},b,limit)<Infinity);
  let start=origin;
  for (let i=1;i<=limit/step;i++) {
    const t=i*step, end=at(t);
    const d={x:end.x-start.x,y:end.y-start.y,z:end.z-start.z};
    const hit=bowlPaintRay(start,d,1,half,walk);
    let fraction=hit?.t ?? Infinity;
    for (const b of solids) {
      if (b.yMin>Math.max(start.y,end.y) || b.yMax<Math.min(start.y,end.y)) continue;
      fraction=Math.min(fraction,rayBox(start,d,b,Math.min(1,fraction)));
    }
    if (fraction<=1) {
      const seconds=(i-1+fraction)*step;
      const point=at(seconds);
      const paint=hit?.t===fraction && hit.normal.y>0;
      if (paint) {
        point.y=hit.walk ? walk.y : bowlHeight(point.x,point.z,half);
        if (Number.isInteger(seed)) point.seed=seed;
        if (tip.fan) point.angle=sprayShape(origin,point,tip).angle;
        point.distance=Math.min(8,Math.hypot(point.x-origin.x,point.z-origin.z)*.65+seconds);
      }
      return {...point,seconds,paint};
    }
    if (end.y<0 || t>=limit) return {...end,seconds:t,paint:false};
    start=end;
  }
}
