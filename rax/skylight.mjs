// The swimming hole in the hull, in deck coordinates. Its only window
// is the trampoline. All motion follows the same clock as the drain.
import { SKYLIGHT, WASH_END } from './bowl-ship.mjs';
import { BOWL_TRAMPOLINE } from './trampoline.mjs';
import { BOWL_MAT_SIDES } from './trampoline-props.mjs';
import { model, tint } from './paint.mjs';
import { OCEAN_SURFACE } from './skin.mjs';
import { screen } from './project.mjs';

const { rim, radius, level, ceiling, bottom } = SKYLIGHT;
const turn=2*Math.PI, {sin,cos}=Math;
const at=(a,r,y)=>[r*sin(a),y,r*cos(a)];
const gradient=(a,b)=>[a,b,b,a];

// Fill the spring slots over the last two seconds of bouncing. Count
// them back down over the open interval, turning amber as it ends.
let signal, lastCount;
export function skylightSignal(age) {
  const left=WASH_END-age, lead=SKYLIGHT.start-age;
  if (lead>=2 || left<=0) return null;
  const lit=Math.ceil(BOWL_MAT_SIDES*(lead>0 ? 1-lead/2 : left/(WASH_END-SKYLIGHT.start)));
  const count=left<=2 ? -lit : lit;
  if (count===lastCount) return signal;
  lastCount=count;
  const ink=left<=2 ? 0xffb84f : 0x72fff4;
  signal=screen(model(({quad})=>{
    const outer=BOWL_TRAMPOLINE.half-.01, step=turn/BOWL_MAT_SIDES;
    for (let i=0;i<lit;i++) {
      const a=i*step,b=a+step*.86;
      quad(at(a,rim,.009),at(a,outer,.009),at(b,outer,.009),at(b,rim,.009),ink);
    }
  }));
  return signal;
}

// Follow the same straight edges all the way down from the springs.
function band(quad,r,y,s,h,ink) {
  for (let i=0;i<BOWL_MAT_SIDES;i++) {
    const a=i*turn/BOWL_MAT_SIDES, b=(i+1)*turn/BOWL_MAT_SIDES;
    quad(at(a,r,y),at(a,s,h),at(b,s,h),at(b,r,y),ink);
  }
}

// Light falls on a tiled eight-point compass directly below the hole.
function mosaic({quad,tri}) {
  const p=(a,r)=>at(a,r,bottom);
  for (let i=0;i<64;i++) {
    const a=i*turn/64, b=(i+1)*turn/64;
    const edge=j=>j%4===0 ? (j%8===0 ? 3.2 : 2.4) : j%2 ? 1.36 : .96;
    const x=p(a,edge(i)), z=p(b,edge(i+1));
    const left=p(a,.57), right=p(b,.57);
    tri([0,bottom,0],left,right,[0xe7fff1,0x58ffeb,0x58ffeb]);
    quad(left,x,z,right,i%4<2 ? gradient(0x13899f,0x61fcdb) : gradient(0x1482ab,0x166aaa));
    quad(x,p(a,3.35),p(b,3.35),z,gradient(0x78ffe9,0x1ca9d7));
    if (i%4===0) {
      const tip=at(a,edge(i),bottom+.011), foot=at(a,.57,bottom+.011);
      tri(foot,at(a-.16,1.1,bottom+.011),tip,[0xffd185,0xffab56,0xfaffab]);
      tri(foot,at(a+.16,1.1,bottom+.011),tip,[0xfaffed,0xfaffc3,0xffd05c]);
    }
  }
  band(quad,.48,bottom+.012,.57,bottom+.012,0xfff0ae);
  band(quad,3.35,bottom,3.44,bottom,0xffd590);
  band(quad,3.44,bottom,radius+.45,bottom,gradient(0x147fad,0x071d45));
  const glazes=[0x1ba8d5,0x168ecd,0x127ab8,0x135ba1,0x0e4986,0x133b78,0x132a5b,0x0d1e4a];
  for (let j=0;j<8;j++) {
    const r=3.46+j*.54;
    for (let i=0;i<64;i++) {
      const a=(i+(j%2)*.5)*turn/64, b=a+turn/64-.003;
      const tile=tint(glazes[j],.85+.14*sin(i*146+j*61));
      quad(at(a,r,bottom+.008),at(a,r+.52,bottom+.008),
        at(b,r+.52,bottom+.008),at(b,r,bottom+.008),tile);
    }
  }
}

// Fanned coral silhouettes in the deep blue recesses between the ribs.
function reef({quad,tri},angle,seed) {
  const shape=(x,y,d)=>at(angle+x/radius,radius+d,bottom+y);
  const fan=(x,y,a,h,n)=>{
    const w=h*.13, top=x+sin(a)*h, high=y+cos(a)*h;
    const ink=seed%2 ? [0xffb36b,0xff665e,0xde407a,0x853272] :
      [0xffaecb,0xff61b1,0xa946ae,0x54276f];
    quad(shape(x-w,y,.07),shape(top-w*.52,high,.07),shape(top+w*.52,high,.07),shape(x+w,y,.07),
      gradient(ink[n],ink[Math.max(0,n-1)]));
    if (!n) return;
    fan(top,high,a*.6-.55+.31*sin(13*x+seed),h*.73,n-1);
    fan(top,high,a*.6+.57+.32*cos(16*x-seed),h*.82,n-1);
  };
  fan(.28*sin(seed),0,.35*cos(seed),.64+.18*sin(8*seed),3);
  for (let i=0;i<12;i++) {
    const x=1.47*sin(i*5+seed), w=.11+.09*cos(i);
    const h=(.66+.49*cos(i*25.7+seed))*(.5+Math.abs(x)*.64);
    const leaf=shape(x+.39*sin(i),h,.13), mid=shape(x,h*.38,.09);
    tri(shape(x-w,0,.06),mid,leaf,[0x08194b,0x00838f,0x2bffd5]);
    tri(shape(x+w,0,.06),mid,leaf,[0x102357,0x0a506d,0x42c8c8]);
  }
}

function arcade(mesh) {
  const {quad}=mesh;
  // Each arch spans a twelfth of the inner hull.
  for (let i=0;i<12;i++) {
    const angle=i*turn/12;
    const wall=(x,h,depth=0)=>at(angle+x/radius,radius+depth,bottom+h);
    const frame=(u,v,h,d,ink)=>quad(wall(u,h,.34),wall(u,d,.34),wall(v,d,.34),wall(v,h,.34),ink);
    const w=radius*turn/24;
    for (let j=-2;j<2;j++) {
      const a=w*j/2, b=a+w/2;
      frame(a,b,0,2.4,gradient(0x050c32,0x075b9e));
      frame(a,b,2.4,4.2,gradient(0x075b9e,0x20cde0));
    }
    const arch=(j,r)=>wall(r*cos(j*Math.PI/12),1.87+r*sin(j*Math.PI/12));
    for (let j=0;j<12;j++) {
      const u=j*Math.PI/12, v=(j+1)*Math.PI/12;
      quad(arch(j,1.73),arch(j,1.8),arch(j+1,1.8),arch(j+1,1.73),0x68ffe9);
      quad(arch(j,1.8),wall(w*cos(u),4.15),wall(w*cos(v),4.15),arch(j+1,1.8),
        gradient(j%2 ? 0x1e6085 : 0x19426e,0x061237));
    }
    for (const s of [-1,1]) {
      const pillar=(x,z,c)=>quad(wall(s*x,0),wall(s*z,0),wall(s*z,1.87),wall(s*x,1.87),c);
      pillar(1.73,1.8,0x68ffe9);
      pillar(1.8,w,gradient(0x185185,0x0b1f48));
      pillar(w-.08,w-.04,0xffaf5b);
    }
    reef(mesh,angle,i);
  }
}

let pool;
export function skylightPool() {
  // The mosaic and walls stay put. Only the separate surface above them
  // is translucent, so the card can keep this entire model.
  return pool ||= screen(model(mesh=>{
    const {quad}=mesh;
    mosaic(mesh);
    arcade(mesh);
    band(quad,radius+.45,ceiling,rim+.4,ceiling,gradient(0x071233,0x17416f));
    band(quad,rim+.4,ceiling,rim,ceiling,gradient(0x1d6895,0x69ffed));
    band(quad,rim,ceiling,rim,-.08,gradient(0x26bfd1,0x084981));
    band(quad,rim,-.08,rim,0,0x99ffed);
    band(quad,rim+.24,ceiling-.012,rim+.29,ceiling-.012,0xffce83);
    band(quad,radius-.01,bottom+.05,radius-.01,bottom+.1,0x59ffe2);
  }), true);
}

// The renderer measures translucency in eighths in the red channel.
function translucent(mesh,eighths) {
  for (let j=3;j<mesh.length;j+=6) mesh[j]+=2*(1+eighths);
  return mesh;
}

// The deck's ocean material also lights the clear water here. Negative
// foam distinguishes the glints on the surface from their image below.
export function skylightWater(time,hole,shaded,keep) {
  const t=time/(turn*10), phase=t-Math.floor(t);
  const water=model(({tri})=>{
    function disc(r,y,foam) {
      const field=[phase,hole/rim,foam];
      for (let i=0;i<BOWL_MAT_SIDES;i++) {
        const a=i*turn/BOWL_MAT_SIDES, b=(i+1)*turn/BOWL_MAT_SIDES;
        const p=at(a,r,y), q=at(b,r,y);
        if (shaded) tri([0,y,0],p,q,[field,field,field],
          {texture:OCEAN_SURFACE,uv:[[0,0],[p[0],p[2]],[q[0],q[2]]]});
        else tri([0,y,0],p,q,[0xc2fff6,0x16cfe9,0x1694de]);
      }
    }
    if (shaded) disc(radius,bottom+.027,-2);
    disc(rim,level,-1);
  },undefined,keep);
  return shaded ? water : translucent(water,3);
}

// The lens integrates the shafts up to the nearest surface, so they
// disappear behind a fish, an arm or the edge of the opening.
export function skylightRays(time,volumes) {
  const aqua=[.42,.96,1];
  for (let i=0;i<9;i++) {
    const a=i*turn/9+.12*sin(i*47+time*.45), r=2.2+.92*cos(19*i);
    const foot=[r*1.42*sin(a)+.72,bottom+.05,r*1.42*cos(a)-.39];
    volumes.beam(at(a,r,level),foot,.15+.08*cos(i*5),.86,aqua,.18+.04*sin(i+time),i+110);
  }
  volumes.glint([0,level,0],2.9,aqua,.38);
}
