// Dimensions of the authored hexagonal stick, before its 0.8 world scale.
import { gripPoint } from './sights.mjs';

export const CHALK_BUTT = -.183, CHALK_GRIP = -.133, CHALK_TIP = .635, CHALK_AXIS_Y = .073;
export const CHALK_SCALE = .8, CHALK_CREAM = 0xfff2d5;
export const CHALK_THUMB = {width:48,height:20};
const worn = new WeakMap();
function meshWear(mesh) {
  let cached=worn.get(mesh);
  if (!cached) {
    // Also handles an already-loaded copy of the old short house model.
    let nib=-Infinity, bevel=-Infinity;
    for(let i=2;i<mesh.length;i+=6) {
      const z=mesh[i];
      if(z>nib+.0001){bevel=nib;nib=z;}
      else if(z<nib-.0001 && z>bevel) bevel=z;
    }
    cached={forms:new Map(),nib,bevel};
    worn.set(mesh,cached);
  }
  return cached;
}

export function chalkForm(mesh, left = 1, color = CHALK_CREAM) {
  const step=Math.round(Math.max(0,Math.min(1,Number.isFinite(left)?left:1))*80);
  const rgb=Number.isInteger(color)?color&0xffffff:CHALK_CREAM;
  const key=step+':'+rgb;
  const {forms,nib,bevel}=meshWear(mesh);
  if (forms.has(key)) return forms.get(key);

  // The blunted stub retains enough material for a grip. Shorten only the
  // forward ends of the hexagonal faces, leaving the rear cap and band in place.
  const remaining=step/80, length=.140+(nib-CHALK_BUTT-.140)*remaining;
  const nibZ=CHALK_BUTT+length, shoulder=nibZ-(.038+(nib-bevel-.038)*remaining);
  const vertices=new Float32Array(mesh), epsilon=.0001;
  for (let t=0;t<mesh.length;t+=18) {
    const maxZ=Math.max(mesh[t+2],mesh[t+8],mesh[t+14]);
    const minZ=Math.min(mesh[t+2],mesh[t+8],mesh[t+14]);
    const paper=minZ>CHALK_BUTT+epsilon && maxZ<.08;
    for(let i=t;i<t+18;i+=6) {
      const z=mesh[i+2];
      if (paper) vertices[i+2]=Math.min(z,shoulder-.006);
      else if (Math.abs(z-nib)<epsilon) vertices[i+2]=nibZ;
      else if (Math.abs(z-bevel)<epsilon) vertices[i+2]=shoulder;
      if (!paper && rgb!==CHALK_CREAM) {
        // Ink shade is baked into each face, including its bevel and cap.
        const shade=Math.min(1,.30*mesh[i+3]+.59*mesh[i+4]+.11*mesh[i+5]);
        vertices[i+3]=(rgb>>>16)/255*shade;
        vertices[i+4]=((rgb>>>8)&255)/255*shade;
        vertices[i+5]=(rgb&255)/255*shade;
      }
    }
  }
  if(forms.size>=160) forms.delete(forms.keys().next().value);
  const form={vertices,length,nibZ,color:rgb};
  forms.set(key,form);
  return form;
}

// Kneel and lean into the mark. For a long surface ray the wrist stops at
// arm's length; the nib still points down the line toward the contact.
export function writingPose(holder, tip, floor, form) {
  const dx = tip.x-holder.x, dz = tip.z-holder.z, horizontal = Math.hypot(dx,dz);
  const facing = (holder.yaw || 0)*Math.PI/180;
  const yaw = horizontal > .025 ? Math.atan2(dx,dz) : facing;
  const fx = Math.sin(yaw), fz = Math.cos(yaw), reach = .49;
  const crouch = .10*Math.max(0,1-form.length/.36);
  const lean = .58, sink = .46+crouch;
  const shoulder = [holder.x + fx*.54 - Math.cos(facing)*.21, floor+.62-crouch,
    holder.z + fz*.54 + Math.sin(facing)*.21];
  const x = tip.x - shoulder[0], y = tip.y - shoulder[1], z = tip.z - shoulder[2];
  const distance = Math.hypot(x,y,z) || 1;
  const along = Math.min(distance,reach+(form.nibZ-CHALK_GRIP)*CHALK_SCALE);
  const nib = [shoulder[0]+x/distance*along,shoulder[1]+y/distance*along,shoulder[2]+z/distance*along];
  const pitch = -Math.atan2(y,Math.hypot(x,z)), penYaw = Math.atan2(x,z);
  const axis = {x:0,y:0,z:0,yaw:penYaw,pitch};
  const offset = gripPoint(axis,[0,CHALK_AXIS_Y*CHALK_SCALE,form.nibZ*CHALK_SCALE]);
  const pose = {x:nib[0]-offset[0],y:nib[1]-offset[1],z:nib[2]-offset[2],yaw:penYaw,pitch};
  return {pose, nib, lean:lean*Math.cos(yaw-facing), tilt:-lean*Math.sin(yaw-facing), sink};
}

// Orthographic pixel thumbnail of the same worn mesh. Local z points along
// the barrel, the second projected axis tips its top face toward the viewer.
export function chalkSprite(form) {
  if (form.sprite) return form.sprite;
  const {width:w,height:h}=CHALK_THUMB, ink=new Int32Array(w*h).fill(-1), depth=new Float32Array(w*h).fill(-Infinity);
  const m=form.vertices;
  for(let i=0;i<m.length;i+=18) {
    const points=[0,6,12].map(k=>{
      const x=m[i+k],y=m[i+k+1]-.073,z=m[i+k+2];
      return [4+(z-CHALK_BUTT)*47+x*26,6+y*64+(z-CHALK_BUTT)*11-x*12,x*52-y*18-z*19];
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
