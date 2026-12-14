// One sorted list of flat surfaces and soft glows, drawn in a single pass.
import { SPLAT_FLOATS } from "../lib/gpu-frame.mjs";
import { RAD, rax, vector, clamp, bearing, difference, float, sway, wrap } from "./flight.mjs";
import { emitField, emitRax, emitShip, drawCanopy } from "./solids.mjs";
import { loadPlaces, places, NAMED } from "./mimes.mjs";

const limit=8192, stride=SPLAT_FLOATS;
class Scene {
  constructor() {
    this.data=new Float32Array(limit*stride);
    this.depths=new Float32Array(limit);
    this.bits=new Uint32Array(this.depths.buffer);
    this.sorted=new Float32Array(limit*stride);
    this.order=new Uint16Array(limit);
    this.scratch=new Uint16Array(limit);
    this.bins=new Uint16Array(2048);
    this.view=new Float32Array(9); // rows: right, up, depth
  }
  begin(camera,w,h) {
    this.count=0; this.eye=camera.position; this.w=w; this.h=h;
    this.focal=Math.min(w*.82,h*.88); this.horizon=h*.45;
    const yaw=camera.yaw*RAD,pitch=camera.pitch*RAD;
    const sy=this.sy=Math.sin(yaw), cy=this.cy=Math.cos(yaw), sp=this.sp=Math.sin(pitch), cp=this.cp=Math.cos(pitch);
    this.view.set([-cy,0,sy, -sy*sp,cp,-cy*sp, sy*cp,sp,cy*cp]);
  }
  get free() { return limit-this.count; }
  depth(x,y,z) {
    return ((x-this.eye[0])*this.sy+(z-this.eye[2])*this.cy)*this.cp+(y-this.eye[1])*this.sp;
  }
  visible(x,y,z,r) {
    const dx=x-this.eye[0],dy=y-this.eye[1],dz=z-this.eye[2], front=dx*this.sy+dz*this.cy;
    const depth=front*this.cp+dy*this.sp;
    if(depth+r<=.025) return false;
    const right=dz*this.sy-dx*this.cy, up=dy*this.cp-front*this.sp;
    return Math.abs(right)<(depth+r)*this.w/(2*this.focal)+r &&
      Math.abs(up)<(depth+r)*this.h*.55/this.focal+r;
  }
  // Where a point in the chart lands on the screen, or null behind the eye.
  screen(x,y,z) {
    const dx=x-this.eye[0],dy=y-this.eye[1],dz=z-this.eye[2], front=dx*this.sy+dz*this.cy;
    const depth=front*this.cp+dy*this.sp;
    if(depth<=.05) return null;
    return [this.w/2+(dz*this.sy-dx*this.cy)*this.focal/depth,this.horizon-(dy*this.cp-front*this.sp)*this.focal/depth,depth];
  }
  // A soft round glow: a star, a drive.
  glow(x,y,z,r,color,alpha=1) {
    if(this.count>=limit || alpha<.012) return;
    const dx=x-this.eye[0],dy=y-this.eye[1],dz=z-this.eye[2];
    const front=dx*this.sy+dz*this.cy, depth=front*this.cp+dy*this.sp;
    if(depth<=.025 || depth<=r*1.05) return;
    alpha*=Math.min(1,(depth/r-1.05)*3);
    const right=dz*this.sy-dx*this.cy, up=dy*this.cp-front*this.sp;
    if(Math.abs(right)>(depth+r)*this.w/(2*this.focal)+r ||
       Math.abs(up)>(depth+r)*this.h*.55/this.focal+r) return;
    // Preserve the flux of a subpixel point as it recedes.
    const minRadius=.79*depth/this.focal;
    if(r<minRadius) { alpha*=r*r/(minRadius*minRadius); r=minRadius; }
    if(alpha<.012) return;
    const o=this.data, i=this.count*stride;
    this.depths[this.count]=depth;
    this.order[this.count]=this.count; this.count++;
    o[i]=right; o[i+1]=up; o[i+2]=depth;
    o[i+3]=r; o[i+4]=r; o[i+5]=r; o[i+6]=this.focal; o[i+7]=this.horizon;
    o[i+8]=color[0]/255; o[i+9]=color[1]/255; o[i+10]=color[2]/255; o[i+11]=alpha;
    o[i+15]=0;
  }
  // A flat surface from view-space numbers: its centre and two tangents.
  // kind 2 is the triangle (centroid, half of two edges), 5 the parallelogram.
  surface(kind,cx,cy,cz,ux,uy,uz,vx,vy,vz,r,g,b,alpha,sortDepth) {
    if(this.count>=limit) return;
    const o=this.data, i=this.count*stride;
    o[i]=cx; o[i+1]=cy; o[i+2]=cz; o[i+3]=ux; o[i+4]=uy; o[i+5]=uz;
    o[i+6]=this.focal; o[i+7]=this.horizon;
    o[i+8]=r; o[i+9]=g; o[i+10]=b; o[i+11]=alpha;
    o[i+12]=vx; o[i+13]=vy; o[i+14]=vz; o[i+15]=kind;
    this.depths[this.count]=Math.max(.001,sortDepth);
    this.order[this.count]=this.count; this.count++;
  }
  // A parallelogram given in the chart: centre and two half-extents.
  quad(center,u,v,color,alpha=1,sortDepth) {
    const m=this.view, e=this.eye;
    const x=center[0]-e[0], y=center[1]-e[1], z=center[2]-e[2];
    const cz=m[6]*x+m[7]*y+m[8]*z;
    this.surface(5,m[0]*x+m[1]*y+m[2]*z,m[3]*x+m[4]*y+m[5]*z,cz,
      m[0]*u[0]+m[1]*u[1]+m[2]*u[2],m[3]*u[0]+m[4]*u[1]+m[5]*u[2],m[6]*u[0]+m[7]*u[1]+m[8]*u[2],
      m[0]*v[0]+m[1]*v[1]+m[2]*v[2],m[3]*v[0]+m[4]*v[1]+m[5]*v[2],m[6]*v[0]+m[7]*v[1]+m[8]*v[2],
      color[0]/255,color[1]/255,color[2]/255,alpha,sortDepth??cz);
  }
  sort() {
    // Positive float depths sort by their unsigned bits. Three stable radix
    // passes keep coincident surfaces in the order they were drawn.
    let order=this.order, next=this.scratch;
    const bins=this.bins, bits=this.bits;
    for(let shift=0;shift<32;shift+=11) {
      const mask=shift===22?1023:2047;
      bins.fill(0,0,mask+1);
      for(let j=0;j<this.count;j++) bins[(bits[order[j]]>>>shift)&mask]++;
      let start=0;
      for(let k=mask;k>=0;k--) { const count=bins[k]; bins[k]=start; start+=count; }
      for(let j=0;j<this.count;j++) {
        const id=order[j], key=(bits[id]>>>shift)&mask;
        next[bins[key]++]=id;
      }
      const swap=order; order=next; next=swap;
    }
    for(let j=0;j<this.count;j++) {
      const from=order[j]*stride;
      for(let k=0;k<stride;k++) this.sorted[j*stride+k]=this.data[from+k];
    }
    return this.sorted.subarray(0,this.count*stride);
  }
}
const scene=new Scene();

// A sparse catalogue: most of the sky stays empty.
function starCatalog() {
  let seed=24;
  const rand=()=>((seed=(Math.imul(1664525,seed)+1013904223)>>>0)/4294967296);
  const stars=[];
  for(let i=0;i<420;i++) {
    const yaw=rand()*360-180, pitch=Math.asin(2*rand()-1)/RAD;
    const bright=rand()**4;
    stars.push({point:vector(yaw,pitch,1800),r:2.6+bright*6.5,alpha:.34+bright*.62,tone:Math.floor(rand()*3)});
  }
  return stars;
}
const stars=starCatalog();
// 🌌 The MIMEs (rax/mime-sky.mjs, mimes.mjs): the stars rax sees at night,
// standing out along the same directions at their own distances, so a ship can
// fly to one. Each is a core in its author's colour inside a faint halo.
loadPlaces();

// What each universe colour gives the solids: a clear colour behind the sky
// pass, star tones, four body colours, the ship, and how deep shade falls.
const inks={
  dark:{clear:[4,7,16],stars:[[248,214,176],[160,196,240],[216,230,234]],
    solids:[[214,222,230],[112,190,204],[238,170,122],[162,146,224]],hull:[232,238,235],drive:[120,236,214],shade:.20},
  light:{clear:[227,232,227],stars:[[70,88,104],[70,88,104],[96,82,96]],
    solids:[[46,56,74],[28,108,122],[190,86,52],[94,76,166]],hull:[250,250,246],drive:[20,150,140],shade:.42},
};
const mixed=(a,b,k)=>a.map((v,i)=>v+(b[i]-v)*k);
// Ambient drifts between a cool and a warm light as the ship moves through the chart.
function ambient(p) {
  const tint=mixed([.90,1.03,1.08],[1.10,.95,.84],p), d=inks.dark;
  const lit=c=>c.map((v,i)=>Math.min(255,v*tint[i]));
  return {clear:mixed([8,11,21],[23,11,20],p),stars:d.stars.map(lit),solids:d.solids.map(lit),hull:lit(d.hull),
    drive:mixed([120,236,214],[255,176,120],p),shade:.22};
}
function skyPalette(ship) {
  if (ship.theme==="dark") return -1;
  if (ship.theme==="light") return -2;
  const [x,y,z]=ship.position, home=rax.position;
  return .5+.3*Math.sin((x-home[0])*.11+(z-home[2])*.031)+.2*Math.sin((y-home[1])*.17-(z-home[2])*.10);
}

const add=(a,b,k=1)=>[a[0]+b[0]*k,a[1]+b[1]*k,a[2]+b[2]*k];
// Outside, the eye rides behind the ship; moored, it frames the ship against
// Rax. `gaze` turns the eye where it is, away from what it follows. The eye
// sways (half as much from the seat, where the reticle is the heading); the
// seat floats with the ship, and the eye outside holds still to watch it float.
export function cameraFor(ship,orbit,gaze,now=0) {
  // Partway between the seat and outside, the eye is on its way from one to the other (an eased swing).
  const swing=orbit.swing ?? Number(ship.camera==="exterior");
  if (swing>0 && swing<1) {
    const a=placeCamera({...ship,camera:"cockpit"},orbit,gaze,now), b=placeCamera({...ship,camera:"exterior"},orbit,gaze,now);
    const t=swing*swing*(3-2*swing), mix=(p,q)=>p+(q-p)*t;
    return {position:a.position.map((v,i)=>mix(v,b.position[i])),yaw:a.yaw+wrap(b.yaw-a.yaw)*t,pitch:mix(a.pitch,b.pitch)};
  }
  return placeCamera(swing===Number(ship.camera==="exterior") ? ship : {...ship,camera:swing>=1?"exterior":"cockpit"},orbit,gaze,now);
}
function placeCamera(ship,orbit,gaze,now) {
  const seat=ship.camera==="cockpit", drift=sway(now), k=seat?.5:1;
  const look=(position,yaw,pitch)=>({position,yaw:yaw+gaze.yaw+drift.yaw*k,pitch:clamp(pitch+gaze.pitch+drift.pitch*k,-88,88)});
  if (seat) return look(add(ship.position,float(ship,now)),ship.yaw,ship.pitch);
  const home = ship.docked ? bearing(difference(rax.position,ship.position)) : null;
  const yaw=(home?.yaw ?? ship.yaw)+orbit.yaw, pitch=clamp((home ? home.pitch+12 : ship.pitch)+orbit.pitch,-85,85);
  const target=add(ship.position,[0,1,0],.105);
  return look(add(target,vector(yaw,pitch),-orbit.distance),yaw,pitch);
}

export function drawSky(frame,ship,orbit,gaze,w,h,now,{pilot=null}={}) {
  const swing=orbit.swing ?? Number(ship.camera==="exterior");
  const camera=cameraFor(ship,orbit,gaze,now);
  const palette=skyPalette(ship);
  const ink=palette>=0?ambient(palette):inks[ship.theme];
  scene.begin(camera,w,h);
  frame.clear(...ink.clear);
  frame.sky(camera.yaw*RAD,camera.pitch*RAD,-scene.focal,scene.horizon,palette,0);
  const [ex,ey,ez]=scene.eye;
  for(const {point:p,r,alpha,tone} of stars) scene.glow(ex+p[0],ey+p[1],ez+p[2],r,ink.stars[tone],alpha);
  const authored=ship.theme!=="light"; // (on the light sky the MIMEs wear its own dark ink)
  scene.mimes=[];
  for(const place of places.list) {
    const [x,y,z]=place.at, color=authored?place.color:ink.stars[0], bright=place.star.bright;
    scene.glow(x,y,z,place.radius*3.2,color,bright?.22:.12);
    scene.glow(x,y,z,place.radius,color,bright?1:.8);
    const range=Math.hypot(x-ex,y-ey,z-ez);
    if(range<NAMED) { const at=scene.screen(x,y,z); if(at) scene.mimes.push({place,range,at}); }
  }
  scene.mimes.sort((a,b)=>a.range-b.range);
  emitField(scene,ink,now);
  emitRax(scene,ink);
  if(swing>.08) emitShip(scene,ship,ink,now,pilot);
  frame.splats(scene.sort());
  if(swing<.08) drawCanopy(frame,w,h,scene.horizon,ink);
  scene.batches=Number(scene.count>0);
  scene.rax=scene.screen(...rax.position);
  return scene;
}
