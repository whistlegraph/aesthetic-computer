// The Platonic solids, lit a face at a time. Rax is the cube: its faces carry
// the rax mark, and the mark's three axes run out through them.
import { raxMark, raxMarkTiny } from "../../../../rax/rax-mark.mjs";
import { rax, vector, float } from "./flight.mjs";

const sub=(a,b)=>[a[0]-b[0],a[1]-b[1],a[2]-b[2]];
const dot=(a,b)=>a[0]*b[0]+a[1]*b[1]+a[2]*b[2];
const cross=(a,b)=>[a[1]*b[2]-a[2]*b[1],a[2]*b[0]-a[0]*b[2],a[0]*b[1]-a[1]*b[0]];
const unit=a=>{ const l=Math.hypot(...a)||1; return [a[0]/l,a[1]/l,a[2]/l]; };

// A convex solid from its corners alone: a face is any plane through three
// of them with every other corner behind it.
function solid(points,round=true) {
  const reach=round?Math.max(...points.map(p=>Math.hypot(...p))):1;
  const verts=points.map(p=>p.map(n=>n/reach)), faces=[], seen=new Set();
  for(let i=0;i<verts.length;i++) for(let j=i+1;j<verts.length;j++) for(let k=j+1;k<verts.length;k++) {
    let n=cross(sub(verts[j],verts[i]),sub(verts[k],verts[i]));
    if(Math.hypot(...n)<1e-9) continue;
    n=unit(n);
    const side=verts.map(p=>dot(n,sub(p,verts[i])));
    if(side.some(d=>d>1e-6)) { if(side.some(d=>d<-1e-6)) continue; n=n.map(v=>-v); }
    const on=side.map((d,at)=>Math.abs(d)<1e-6?at:-1).filter(at=>at>=0), key=on.join(",");
    if(seen.has(key)) continue;
    seen.add(key);
    const c=[0,1,2].map(a=>on.reduce((sum,at)=>sum+verts[at][a],0)/on.length);
    const u=unit(sub(verts[on[0]],c)), v=cross(n,u);
    const loop=on.map(at=>[Math.atan2(dot(sub(verts[at],c),v),dot(sub(verts[at],c),u)),at]).sort((a,b)=>a[0]-b[0]).map(p=>p[1]);
    const tris=[];
    for(let t=1;t+1<loop.length;t++) tris.push(loop[0],loop[t],loop[t+1]);
    faces.push({n,c,tris});
  }
  return {verts:new Float32Array(verts.flat()),count:verts.length,faces};
}
const phi=(1+Math.sqrt(5))/2, signs=[-1,1];
const turns=(a,b,c)=>[[a,b,c],[c,a,b],[b,c,a]];
const tetra=solid([[1,1,1],[1,-1,-1],[-1,1,-1],[-1,-1,1]]);
const octa=solid(signs.flatMap(s=>turns(s,0,0)));
const icosa=solid(signs.flatMap(a=>signs.flatMap(b=>turns(0,a,b*phi))));
const dodeca=solid([...signs.flatMap(a=>signs.flatMap(b=>signs.map(c=>[a,b,c]))),
  ...signs.flatMap(a=>signs.flatMap(b=>turns(0,a/phi,b*phi)))]);
// (The cube is kept for Rax: no other body in the chart is one.)
const bodies=[tetra,octa,dodeca,icosa];

// One light for the whole chart, over the west: the dock looks at Rax's lit side.
const sun=unit([-.78,.56,-.28]);
// ✨ The sun's shine: a Blinn highlight, the half-way between the sun and the eye against a face's normal, in a warm
// white over the face's own colour. Only drawn: it lights nothing and moves nothing.
const glint=[255,240,214];
function shine(n,at,eye,power) {
  const v=unit(sub(eye,at)), h=unit([sun[0]+v[0],sun[1]+v[1],sun[2]+v[2]]);
  return Math.max(0,dot(n,h))**power*Number(dot(n,sun)>0);
}
const lit=(color,k,spec,amount)=>color.map((c,i)=>Math.min(255,c*k+glint[i]*spec*amount));
// And a cool light along a face seen edge on, as a body glows at its limb against the dark.
const limbInk=[150,176,255];
function limb(n,at,eye) { const v=unit(sub(eye,at)); return (1-Math.max(0,dot(n,v)))**3; }
const corners=new Float32Array(60);
// R: the body's own axes in the chart, as columns.
function emit(scene,body,x,y,z,size,R,color,alpha,shade,sortDepth) {
  const V=scene.view, e=scene.eye, m=corners;
  const ox=x-e[0], oy=y-e[1], oz=z-e[2];
  const tx=V[0]*ox+V[1]*oy+V[2]*oz, ty=V[3]*ox+V[4]*oy+V[5]*oz, tz=V[6]*ox+V[7]*oy+V[8]*oz;
  // M = view × R × size.
  const M=[0,0,0,0,0,0,0,0,0];
  for(let r=0;r<3;r++) for(let c=0;c<3;c++) M[r*3+c]=(V[r*3]*R[c]+V[r*3+1]*R[3+c]+V[r*3+2]*R[6+c])*size;
  const {verts,count,faces}=body;
  for(let i=0;i<count;i++) {
    const a=verts[i*3], b=verts[i*3+1], c=verts[i*3+2];
    m[i*3]=M[0]*a+M[1]*b+M[2]*c+tx; m[i*3+1]=M[3]*a+M[4]*b+M[5]*c+ty; m[i*3+2]=M[6]*a+M[7]*b+M[8]*c+tz;
  }
  // The sun in the body's own frame: one dot product a face.
  const lx=R[0]*sun[0]+R[3]*sun[1]+R[6]*sun[2], ly=R[1]*sun[0]+R[4]*sun[1]+R[7]*sun[2], lz=R[2]*sun[0]+R[5]*sun[1]+R[8]*sun[2];
  const depth=sortDepth??tz;
  for(const {n,c,tris} of faces) {
    const nx=M[0]*n[0]+M[1]*n[1]+M[2]*n[2], ny=M[3]*n[0]+M[4]*n[1]+M[5]*n[2], nz=M[6]*n[0]+M[7]*n[1]+M[8]*n[2];
    const cx=M[0]*c[0]+M[1]*c[1]+M[2]*c[2]+tx, cy=M[3]*c[0]+M[4]*c[1]+M[5]*c[2]+ty, cz=M[6]*c[0]+M[7]*c[1]+M[8]*c[2]+tz;
    if(nx*cx+ny*cy+nz*cz>=0) continue; // facing away
    const d=n[0]*lx+n[1]*ly+n[2]*lz, k=(d>0?shade+(1-shade)*d:shade*(1+.42*d));
    // (The face in the chart, for its shine: its normal R·n, its centre at the body's place.)
    const wn=[R[0]*n[0]+R[1]*n[1]+R[2]*n[2],R[3]*n[0]+R[4]*n[1]+R[5]*n[2],R[6]*n[0]+R[7]*n[1]+R[8]*n[2]];
    const spec=shine(wn,[x+wn[0]*size*.6,y+wn[1]*size*.6,z+wn[2]*size*.6],e,28);
    const [r,g,b]=lit(color,k,spec,.85).map(v=>v/255);
    for(let t=0;t<tris.length;t+=3) {
      const A=tris[t]*3, B=tris[t+1]*3, C=tris[t+2]*3;
      scene.surface(2,(m[A]+m[B]+m[C])/3,(m[A+1]+m[B+1]+m[C+1])/3,(m[A+2]+m[B+2]+m[C+2])/3,
        (m[B]-m[A])/2,(m[B+1]-m[A+1])/2,(m[B+2]-m[A+2])/2,(m[C]-m[A])/2,(m[C+1]-m[A+1])/2,(m[C+2]-m[A+2])/2,
        r,g,b,alpha,depth);
    }
  }
}

const tau=2*Math.PI, cell=16, reach=2;
function hash(x,y,z,seed) {
  let h=Math.imul(x,73856093)^Math.imul(y,19349663)^Math.imul(z,83492791)^seed;
  h=Math.imul(h^(h>>>16),0x7feb352d); h=Math.imul(h^(h>>>15),0x846ca68b);
  return ((h^(h>>>16))>>>0)/4294967296;
}
const spin=[0,0,0,0,0,0,0,0,0];
// Turn about the body's own axle, incline it, then give it a bearing:
// Ry(bearing) · Rx(tilt) · Ry(angle), rows first.
function turned(tilt,bearing,angle) {
  const ca=Math.cos(angle), sa=Math.sin(angle), ct=Math.cos(tilt), st=Math.sin(tilt), cb=Math.cos(bearing), sb=Math.sin(bearing);
  spin[0]=cb*ca-sb*ct*sa; spin[1]=sb*st; spin[2]=cb*sa+sb*ct*ca;
  spin[3]=st*sa; spin[4]=ct; spin[5]=-st*ca;
  spin[6]=-sb*ca-cb*ct*sa; spin[7]=cb*st; spin[8]=-sb*sa+cb*ct*ca;
  return spin;
}
function body(scene,ink,now,b,fade=1) {
  if(scene.free<64 || !scene.visible(b.x,b.y,b.z,b.size)) return;
  const depth=scene.depth(b.x,b.y,b.z), pixels=b.size*scene.focal/Math.max(.05,depth);
  if(pixels<.7) return;
  const color=ink.solids[b.hue];
  // Too small for faces: one point of its colour.
  if(pixels<2.4) { scene.glow(b.x,b.y,b.z,b.size*.7,color,fade*.8); return; }
  emit(scene,bodies[b.kind],b.x,b.y,b.z,b.size,turned(b.tilt,b.bearing,b.phase+now*b.rate),color,fade,ink.shade);
  // A soft light about it, as a lit body has seen from far off.
  scene.glow(b.x,b.y,b.z,b.size*1.9,color,fade*.08*halo(ink));
}
// Halos are lights on a dark sky; on Light's pale one they are kept faint.
const halo=ink=>ink.clear[0]+ink.clear[1]+ink.clear[2]>360?.35:1;
// A few bodies keep Rax company, set to either side of it as the dock sees it.
const [hx,hy,hz]=rax.position;
const neighbours=[
  {kind:3,hue:1,x:hx+4.2,y:hy+2.2,z:hz+23.5,size:1.5,tilt:.6,bearing:.4,phase:0,rate:.00006},
  {kind:1,hue:2,x:hx+10.3,y:hy-5.2,z:hz-4.6,size:1.05,tilt:1.1,bearing:2.1,phase:1,rate:-.00008},
  {kind:0,hue:3,x:hx+31,y:hy+1,z:hz-1,size:2.5,tilt:.3,bearing:1.2,phase:2,rate:.00004},
  {kind:2,hue:0,x:hx+24,y:hy-16,z:hz+36,size:3.4,tilt:.9,bearing:.2,phase:.5,rate:-.00003},
];
// Near bodies pass across far, large ones as the ship moves. Two cells in three are empty.
const fields=[{spacing:cell,scale:1,key:"",bodies:[]},{spacing:cell*7,scale:5,key:"",bodies:[]}];
function rebuild(field,cx,cy,cz) {
  const {spacing,scale}=field;
  field.bodies=[];
  for(let dz=-reach;dz<=reach;dz++) for(let dy=-reach;dy<=reach;dy++) for(let dx=-reach;dx<=reach;dx++) {
    const x=cx+dx,y=cy+dy,z=cz+dz,r=seed=>hash(x,y,z,seed+scale);
    if(r(9)>.34) continue;
    const b={x:spacing*(x+.2+.6*r(1)),y:spacing*(y+.2+.6*r(2)),z:spacing*(z+.2+.6*r(3)),
      size:scale*(.7+1.8*r(4)*r(4)),tilt:tau*r(5),bearing:tau*r(6),phase:tau*r(7),
      rate:(r(10)-.5)*.00016/scale,kind:Math.floor(4*r(8)),hue:Math.floor(4*r(11))};
    // Rax and its dock keep clear space around them.
    if(Math.hypot(b.x-hx,b.y-hy,b.z-hz)<b.size+(scale>1?60:19)) continue;
    field.bodies.push(b);
  }
}
export function emitField(scene,ink,now) {
  const [x,y,z]=scene.eye;
  for(const b of neighbours) body(scene,ink,now,b);
  for(const field of fields) {
    const {spacing}=field, cx=Math.floor(x/spacing),cy=Math.floor(y/spacing),cz=Math.floor(z/spacing);
    const key=cx+","+cy+","+cz;
    if(key!==field.key) { field.key=key; rebuild(field,cx,cy,cz); }
    for(const b of field.bodies) {
      const fade=Math.min(1,(reach+.3-Math.hypot(b.x-x,b.y-y,b.z-z)/spacing)*2.5);
      if(fade>0) body(scene,ink,now,b,fade);
    }
  }
}

// 🟥🟩🟦 Rax. A dark cube, half a side `half`, square to the chart's axes.
const half=.91, slate=[62,70,98];
const hex=c=>[parseInt(c.slice(1,3),16),parseInt(c.slice(3,5),16),parseInt(c.slice(5,7),16)];
// The mark as rows of one colour, read off rax's own drawing of it.
const mark=raxMark({shadow:false}), pitch=2*half*.8/mark.w;
const runs=[];
for(const p of [...mark.pixels].sort((a,b)=>a.y-b.y||a.x-b.x)) {
  const last=runs.at(-1);
  if(last && last.y===p.y && last.x+last.w===p.x && last.color===p.color) last.w++;
  else runs.push({x:p.x,y:p.y,w:1,color:p.color});
}
for(const run of runs) run.ink=hex(run.color);
// Its three axes, in the mark's own red, green and blue.
const axisInk=role=>hex(mark.pixels.find(p=>p.role===role).color);
const axes=[[[1,0,0],axisInk("x")],[[0,1,0],axisInk("y")],[[0,0,1],axisInk("z")]];
// Far off, the mark is its three letters as three colours (rax's tiny mark).
const tiny=raxMarkTiny(), letters=["r","a","X"].map(role=>hex(tiny.pixels.find(p=>p.role===role).color));
const walls=[[0,0,-1],[-1,0,0],[0,0,1],[1,0,0],[0,1,0],[0,-1,0]].map(n=>{
  const side=n[1]===0;
  // Read from outside, the mark runs toward the reader's right.
  const right=side?[n[2],0,-n[0]]:[1,0,0], up=side?[0,1,0]:[0,0,n[1]];
  return {n,side,right,up,center:[hx+n[0]*half,hy+n[1]*half,hz+n[2]*half]};
});
const scaled=(v,k)=>[v[0]*k,v[1]*k,v[2]*k];
const along=(c,a,i,b,j)=>[c[0]+a[0]*i+b[0]*j,c[1]+a[1]*i+b[1]*j,c[2]+a[2]*i+b[2]*j];
const arm=1.1;
export function emitRax(scene,ink) {
  if(!scene.visible(hx,hy,hz,half+arm+.6)) return;
  const e=scene.eye, depth=scene.depth(hx,hy,hz), px=scene.focal/Math.max(.05,depth);
  const toEye=[e[0]-hx,e[1]-hy,e[2]-hz];
  // An axis keeps a pixel of width however far it is.
  for(const [dir,color] of axes) for(const sign of [-1,1]) {
    const mid=along([hx,hy,hz],dir,sign*(half+arm/2),dir,0);
    const across=unit(cross(dir,sub(e,mid))), width=Math.max(.007,.6/px);
    scene.quad(mid,scaled(dir,arm/2),scaled(across,width),color,1,depth+(dot(dir,toEye)*sign>0?-.004:.004));
  }
  if(half*px<.6) return;
  // ✨ Rax glows: a wide soft light about the cube and a tighter one, behind its walls (drawn first, at its depth).
  const soft=halo(ink);
  scene.glow(hx,hy,hz,half*4.2,[110,130,230],.22*soft);
  scene.glow(hx,hy,hz,half*2.1,[190,205,255],.34*soft);
  // Each wall in tiles, each with the sun's shine for where the eye is, so a sheen slides over the faces as the
  // ship moves; more tiles the nearer it is. (Each a hair over its share, so no seam shows between them.)
  const tiles=Math.max(1,Math.min(14,Math.round(half*px/5)));
  for(const {n,side,right,up,center} of walls) {
    if(dot(n,sub(e,center))<=0) continue;
    const d=dot(n,sun), k=d>0?.34+.66*d:.34*(1+.42*d), step=2*half/tiles, cell=half/tiles*1.04;
    for(let i=0;i<tiles;i++) for(let j=0;j<tiles;j++) {
      const at=along(center,right,-half+step*(i+.5),up,-half+step*(j+.5));
      const rim=limb(n,at,e)*.55, color=lit(slate,k,shine(n,at,e,9),.95).map((c,ch)=>Math.min(255,c+limbInk[ch]*rim));
      scene.quad(at,scaled(right,cell),scaled(up,cell),color,1,depth);
    }
    // The sun itself in the wall, where its light comes off toward the eye: a star on the face, when it is on it.
    if(d>0) {
      const bounce=[2*d*n[0]-sun[0],2*d*n[1]-sun[1],2*d*n[2]-sun[2]], into=dot(n,bounce);
      const t=dot(n,sub(e,center))/into, spot=[e[0]-bounce[0]*t,e[1]-bounce[1]*t,e[2]-bounce[2]*t], off=sub(spot,center);
      if(into>0 && Math.abs(dot(off,right))<half && Math.abs(dot(off,up))<half) {
        const near=along(spot,n,.01,n,0);
        scene.glow(...near,half*.42,glint,.5);
        scene.glow(...near,half*.12,[255,255,255],.9);
      }
    }
    if(!side) continue;
    const dotPx=pitch*px;
    if(dotPx<.8) {
      // Three bars for three letters.
      if(half*px<3) continue;
      letters.forEach((color,i)=>scene.quad(along(center,right,(i-1)*half*.5,up,0),scaled(right,half*.17),scaled(up,half*.3),color,1,depth));
      continue;
    }
    const at=(x,y,w)=>along(center,right,(x+w/2-mark.w/2)*pitch,up,(mark.h/2-y-.5)*pitch);
    for(const {x,y,w,ink:color} of runs) scene.quad(at(x,y,w),scaled(right,w*pitch/2),scaled(up,pitch/2),color,1,depth);
  }
}

// The ship: four faces, a point forward. Starboard, up, forward.
// 🚀 The ship, in its own frame (x right, y up, z ahead), of convex parts: a long hull, two swept wings, two drives
// at the stern, and a glass canopy with the pilot's head in it, in their handle's colour.
const mirror=points=>points.map(([x,y,z])=>[-x,y,z]);
const wing=[[.06,.004,.08],[.06,.004,-.15],[.31,-.028,-.2],[.27,-.028,-.13],[.07,.022,-.04],[.07,-.012,-.04]];
const pod=[[.075,-.04,-.13],[.135,-.04,-.13],[.075,.012,-.13],[.135,.012,-.13],[.08,-.035,-.23],[.13,-.035,-.23],[.08,.008,-.23],[.13,.008,-.23]];
const shipParts={
  hull:solid([[0,-.005,.38],[-.075,0,.06],[.075,0,.06],[-.07,.0,-.2],[.07,.0,-.2],[0,.07,.02],[0,.06,-.2],[0,-.05,.05],[0,-.045,-.2]],false),
  wings:[solid(wing,false),solid(mirror(wing),false)],
  pods:[solid(pod,false),solid(mirror(pod),false)],
  glass:solid([[0,.05,.2],[-.042,.055,.06],[.042,.055,.06],[-.04,.062,-.07],[.04,.062,-.07],[0,.112,.01],[0,.104,-.06]],false),
  head:solid([[-1,-1,-1],[1,-1,-1],[-1,1,-1],[1,1,-1],[-1,-1,1],[1,-1,1],[-1,1,1],[1,1,1]].map(p=>p.map(n=>n*.02)),false),
};
const dart=shipParts.hull;
const frame=[0,0,0,0,0,0,0,0,0];
export function emitShip(scene,ship,ink,now,pilot=null) {
  const forward=vector(ship.yaw,ship.pitch), right=vector(ship.yaw-90,0), up=vector(ship.yaw,ship.pitch+90);
  for(let r=0;r<3;r++) { frame[r*3]=right[r]; frame[r*3+1]=up[r]; frame[r*3+2]=forward[r]; }
  const bob=float(ship,now), [x,y,z]=ship.position.map((n,i)=>n+bob[i]); // (drawn afloat; its place is still)
  const shade=Math.max(.3,ink.shade), trim=ink.hull.map(c=>c*.72);
  const at0=(a,b,c)=>[x+right[0]*a+up[0]*b+forward[0]*c,y+right[1]*a+up[1]*b+forward[1]*c,z+right[2]*a+up[2]*b+forward[2]*c];
  const V0=scene.view, e0=scene.eye, depthOf=p=>V0[6]*(p[0]-e0[0])+V0[7]*(p[1]-e0[1])+V0[8]*(p[2]-e0[2]);
  // (Each part sorted at its own middle, so a wing below the hull is drawn before it.)
  const part=(body,middle,color)=>emit(scene,body,x,y,z,1,frame,color,1,shade,depthOf(at0(...middle)));
  part(dart,[0,.005,.06],ink.hull);
  shipParts.wings.forEach((body,i)=>part(body,[(i?-1:1)*.17,-.01,-.1],trim));
  shipParts.pods.forEach((body,i)=>part(body,[(i?-1:1)*.105,-.014,-.18],trim.map(c=>c*.8)));
  // The pilot sits in the glass: the head drawn first, then the glass over it, each at the canopy's own depth.
  const seat=at0(0,.078,-.005), d=depthOf(seat);
  emit(scene,shipParts.head,...seat,1,frame,pilot||[236,170,200],1,.5,d+.004);
  emit(scene,shipParts.glass,x,y,z,1,frame,[150,205,255],.38,.6,d-.004);
  // A light at the stern of each drive, lit or not.
  for(const side of [-1,1]) scene.glow(...at0(side*.105,-.014,-.235),.035,ink.drive,.5);
  // The drive: a flame of one colour off the stern, as long as the ship is fast.
  const power=ship.course?1:Math.min(1,Math.hypot(...ship.velocity)/5);
  if(power<.03) return;
  const at=(a,b,c)=>[x+right[0]*a+up[0]*b+forward[0]*c,y+right[1]*a+up[1]*b+forward[1]*c,z+right[2]*a+up[2]*b+forward[2]*c];
  const tip=at(0,.02,-.2-(.1+.34*power)*(1+.08*Math.sin(now*.03))), base=[at(-.085,-.005,-.2),at(.085,-.005,-.2),at(0,.055,-.185)];
  const V=scene.view, e=scene.eye;
  const seen=p=>{ const a=p[0]-e[0],b=p[1]-e[1],c=p[2]-e[2]; return [V[0]*a+V[1]*b+V[2]*c,V[3]*a+V[4]*b+V[5]*c,V[6]*a+V[7]*b+V[8]*c]; };
  const t=seen(tip), corners=base.map(seen), depth=(t[2]+corners[0][2]+corners[1][2]+corners[2][2])/4;
  const [r,g,b]=ink.drive.map(v=>v/255);
  for(let i=0;i<3;i++) {
    const p=corners[i], q=corners[(i+1)%3];
    scene.surface(2,(p[0]+q[0]+t[0])/3,(p[1]+q[1]+t[1])/3,(p[2]+q[2]+t[2])/3,
      (q[0]-p[0])/2,(q[1]-p[1])/2,(q[2]-p[2])/2,(t[0]-p[0])/2,(t[1]-p[1])/2,(t[2]-p[2])/2,r,g,b,1,depth);
  }
}

// From the seat: two struts of the canopy, and rax's reticle on the heading.
const corner=[[-1,-1],[1,-1],[1,1],[-1,1]];
export function drawCanopy(frame,w,h,horizon,ink) {
  for(const side of [-1,1]) {
    const x=t=>side<0?w*t:w*(1-t);
    frame.ink(10,14,22,236);
    frame.shape([x(0),h*.7,x(.02),h*.8,x(.14),h,x(0),h]);
  }
  const cx=Math.round(w/2), cy=Math.round(horizon), reach=7, len=4;
  for(const [shade,color] of [[1,[24,24,24]],[0,[0,255,255]]]) {
    frame.ink(...color);
    for(const [dx,dy] of corner) {
      const x=cx+(dx<0?-reach-1:reach)+shade, y=cy+(dy<0?-reach-1:reach)+shade;
      frame.box(dx<0?x:x-len+1,y,len,1); frame.box(x,dy<0?y:y-len+1,1,len);
    }
    frame.box(cx-1+shade,cy-1+shade,2,2);
  }
}
