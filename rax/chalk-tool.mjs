// Dimensions of the authored hexagonal stick, before its 0.8 world scale.
import { gripPoint } from './sights.mjs';

const worn = new WeakMap();
export function chalkForm(mesh, left = 1) {
  const step = Math.round(Math.max(0, Math.min(1, left)) * 40);
  let forms = worn.get(mesh);
  if (!forms) worn.set(mesh, forms = new Map());
  if (!forms.has(step)) {
    const length = .24 + .76 * step / 40;
    const vertices = new Float32Array(mesh);
    for (let i = 2; i < vertices.length; i += 6) vertices[i] *= length;
    forms.set(step, {vertices, length});
  }
  return forms.get(step);
}

// Kneel and lean into the mark. For a long surface ray the wrist stops at
// arm's length; the nib still points down the line toward the contact.
export function writingPose(holder, tip, floor, length) {
  const dx = tip.x-holder.x, dz = tip.z-holder.z, horizontal = Math.hypot(dx,dz);
  const facing = (holder.yaw || 0)*Math.PI/180;
  const yaw = horizontal > .025 ? Math.atan2(dx,dz) : facing;
  const fx = Math.sin(yaw), fz = Math.cos(yaw), reach = .49;
  const lean = .58, sink = .46;
  const shoulder = [holder.x + fx*.54 - Math.cos(facing)*.21, floor+.62,
    holder.z + fz*.54 + Math.sin(facing)*.21];
  const x = tip.x - shoulder[0], y = tip.y - shoulder[1], z = tip.z - shoulder[2];
  const distance = Math.hypot(x,y,z) || 1;
  const along = Math.min(distance,reach+.209*.8*length);
  const nib = [shoulder[0]+x/distance*along,shoulder[1]+y/distance*along,shoulder[2]+z/distance*along];
  const pitch = -Math.atan2(y,Math.hypot(x,z)), penYaw = Math.atan2(x,z);
  const axis = {x:0,y:0,z:0,yaw:penYaw,pitch};
  const offset = gripPoint(axis,[0,.073*.8,.209*.8*length]);
  const pose = {x:nib[0]-offset[0],y:nib[1]-offset[1],z:nib[2]-offset[2],yaw:penYaw,pitch};
  return {pose, nib, lean:lean*Math.cos(yaw-facing), tilt:-lean*Math.sin(yaw-facing), sink};
}

// Orthographic pixel thumbnail of the same worn mesh. Local z points along
// the barrel, the second projected axis tips its top face toward the viewer.
export function chalkSprite(form) {
  if (form.sprite) return form.sprite;
  const w=34, h=18, ink=new Int32Array(w*h).fill(-1), depth=new Float32Array(w*h).fill(-Infinity);
  const m=form.vertices;
  for(let i=0;i<m.length;i+=18) {
    const points=[0,6,12].map(k=>{
      const x=m[i+k],y=m[i+k+1]-.073,z=m[i+k+2];
      return [16+z*67+x*26,9+y*64+z*17-x*12,x*52-y*18-z*19];
    });
    const [a,b,c]=points;
    const area=(b[0]-a[0])*(c[1]-a[1])-(b[1]-a[1])*(c[0]-a[0]);
    if(Math.abs(area)<1e-7) continue;
    const color=(Math.round(m[i+3]*255)<<16)|(Math.round(m[i+4]*255)<<8)|Math.round(m[i+5]*255);
    for(let y=Math.max(0,Math.floor(Math.min(a[1],b[1],c[1])));y<Math.min(h,Math.ceil(Math.max(a[1],b[1],c[1])));y++)
      for(let x=Math.max(0,Math.floor(Math.min(a[0],b[0],c[0])));x<Math.min(w,Math.ceil(Math.max(a[0],b[0],c[0])));x++) {
        const u=((x+.5-a[0])*(c[1]-a[1])-(y+.5-a[1])*(c[0]-a[0]))/area;
        const v=((b[0]-a[0])*(y+.5-a[1])-(b[1]-a[1])*(x+.5-a[0]))/area;
        if(u<0 || v<0 || u+v>1) continue;
        const d=a[2]+u*(b[2]-a[2])+v*(c[2]-a[2]), at=y*w+x;
        if(d<=depth[at]) continue;
        depth[at]=d; ink[at]=color;
      }
  }
  const runs=[];
  for(let y=0;y<h;y++) for(let x=0;x<w;) {
    const start=x++, color=ink[y*w+start];
    while(x<w && ink[y*w+x]===color) x++;
    if(color>=0) runs.push([start,y,x-start,color]);
  }
  return form.sprite=runs;
}
