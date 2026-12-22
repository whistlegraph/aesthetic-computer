// Pump House 06. Everything here is in metres. A detail shell wraps each
// solid in the server's map. Keep the rooms' meshes separate so the eye
// can cull tank bays behind it before submitting any triangles.
import { model } from './paint.mjs';

const iron=0x414d51, rust=0x803d28, cream=0xd7c99b, brass=0xa6773c;
const dark=0x18282d, rubber=0x10191d, paint=0x246060, yellow=0xe9ab32;
const tau=Math.PI*2;
const tint=(color,k)=>[16,8,0].reduce((sum,b)=>sum+(Math.min(255,((color>>b)&255)*k)<<b),0);
const rand=n=>Math.abs(Math.sin(78.233*n+12.9898)*43758.5453)%1;

// Successive profiles of a turned part. A profile is [depth, radius, finish].
// The optional frame supports lengths of pipe along any axis.
export function turned({quad,tri},place,profile,sides=12) {
  let last;
  for(const [z,r,c] of profile) {
    const ring=Array.from({length:sides},(_,i)=>place(r*Math.cos(tau*i/sides),r*Math.sin(tau*i/sides),z));
    if(last) for(let i=0;i<sides;i++) {
      const j=(i+1)%sides;
      const k=.75+.25*Math.sin(tau*(i+.5)/sides);
      if(!r) tri(last[i],last[j],ring[i],tint(c,k));
      else quad(last[i],last[j],ring[j],ring[i],tint(c,k));
    }
    last=ring;
  }
}

function stripes({quad},x,y,z,side,rows=6,step=.2) {
  for(let i=0;i<rows;i++) {
    const u=x+i*step;
    quad([u,y,z],[u+step*.45,y,z],[u+step*.45+side,y+.27,z],[u+side,y+.27,z],yellow);
  }
}

function housing(m,b) {
  const {box,quad}=m, x=(b.xMin+b.xMax)/2,z=(b.zMin+b.zMax)/2;
  const w=b.xMax-b.xMin,d=b.zMax-b.zMin,h=b.yMax-b.yMin,y=b.yMin+h/2;
  const shell=(c)=>box(x,y,z,w,h,d,c,tint(c,.8),tint(c,1.12));
  if(b.field==='tank') {
    // A pressure vessel, its hoops, inlet and a welded access panel.
    box(x,.135,z,w,.27,d,dark,rubber,iron);
    turned(m,(u,v,l)=>[x+u,l,z+v],[[.25,1],[.45,1.23,iron],[.54,1.23,brass],
      [3.03,1.23,paint],[3.14,1.24,brass],[3.46,.97,iron],[3.65,.46,iron],[3.65,.22,dark],[5.5,.22,rust]],16);
    for(const s of [-1,1]) {
      box(x,s>0?1.25:2.4,z,2.54,.12,.22,iron);
      box(x,1.37,z+1.23*s,.84,.83,.17,rust,dark,iron);
      for(let i=0;i<4;i++) box(x,1.2+.12*i,z+1.325*s,.56,.043,.025,dark);
    }
    return;
  }
  if(b.field==='pier') {
    shell(0x777e77);
    for(const s of [-1,1]) {
      box(x+.56*s,2.8,z,.085,5.6,1.33,iron,dark);
      stripes(m,x-.53,1.035,z+.655*s,.116,5);
    }
    for(const t of [.21,.97,1.35,3.8,5.17]) box(x,t,z,1.29,.1,1.4,t>1.4?iron:rust);
    box(x,.4,z,1.26,.8,1.36,paint,dark,iron);
    return;
  }
  if(b.field==='locker') {
    shell(dark);
    const side=w<d, f=side?-Math.sign(x):-Math.sign(z);
    for(let i=0;i<4;i++) {
      const gap=(i-1.5)*(side?d:w)/4, bar=side?d/4:w/4;
      const face=(a,t,depth,s,h,c)=>box(x+(side?f*(w/2+depth):gap+a),t,z+(side?gap+a:f*(d/2+depth)),side?.022:s,h,side?s:.022,c);
      face(0,1.35,.015,bar-.032,2.55,i%2?0x546063:0x5e6b6b);
      for(let j=0;j<5;j++)face(0,2.1+j*.069,.031,bar*.61,.028,dark);
      face(-bar*.32,1.17,.034,.052,.24,brass);
      face(0,1.89,.03,.18,.069,cream);
    }
    return;
  }
  if(b.field==='pump') {
    shell(0x38464a);
    box(x,.19,z,w+.16,.38,d+.13,dark,iron);
    for(const s of [-1,1]) {
      box(x,2.34,z+s*1.16,w,.16,.13,brass);
      for(let i=0;i<12;i++)box(x-.21+i*.15,1.32,z+s*1.17,.069,1.51,.08,dark,iron,iron);
      const at=(u,v,t)=>[x-.99+u,1.24+v,z+s*(1.157+t)];
      turned(m,at,[[0,.67],[.06,.67,iron],[.09,.6,brass],[.1,.51,rust],[.11,.47,iron],[.12,0,dark]]);
      turned(m,at,[[.1,.29],[.16,.34,iron],[.27,.34,0xad3527],[.27,.274,0xe44c27],[.16,.274,rust]]);
      for(let i=0;i<5;i++) {
        const a=i*tau/5;
        quad(at(0,.044,.203),at(.3*Math.cos(a),.3*Math.sin(a)+.044,.203),
          at(.3*Math.cos(a),.3*Math.sin(a)-.044,.203),at(0,-.044,.203),rust);
      }
    }
    return;
  }
  if (b.field==='floor') {
    shell(0x353f41);
    for (const sign of [-1,1]) {
      const x=sign*2.59;
      box(x,.003,0,.31,.006,25,dark,dark,rubber);
      for(let i=-40;i<=40;i++)box(x,.008,i*.304,.31,.01,.068,dark,dark,0x596565);
      for(let i=-9;i<=9;i++)if(i%4!==0)
        box(x-sign*.32,.003,i*1.3,.082,.006,1.14,brass,brass,tint(yellow,.5+.32*rand(i)));
    }
    return;
  }
  if (b.field==='ceiling') {
    shell(0x3a4546);
    for(let i=-3;i<=3;i++) box(0,5.45,i*3.62,25,.26,.29,iron,dark);
    for(const s of [-1,1]) for(const j of [0,1]) {
      const a=s*(2.72+.5*j), r=.131+.095*j;
      const at=(u,v,t)=>[a+u,5.01+v,t];
      turned(m,at,[[-12.5,r],[12.5,r,j?rust:paint]],10);
      for(let i=-3;i<=3;i++)turned(m,at,[[i*3.62-.089,r+.041],[i*3.62+.089,r+.041,iron]],10);
    }
    return;
  }
  // Unpainted clinker above a turquoise dado, split by a worn safety line.
  shell(0x84877b);
  const north=w>d;
  for(const [t,thick,c] of [[.78,1.54,0x315c60],[1.6,.084,cream],[.16,.32,iron],[4.1,.23,dark]])
    box(x,t,z,w+.022,thick,d+.022,c,tint(c,.91));
  if(!north)return;
  const s=Math.sign(z), face=z-s*.25;
  box(0,1.86,face,4.9,3.72,.12,iron);
  for(let i=0;i<22;i++)box(0,.08+i*.16,face-s*.08,4.74,.042,.095,dark,iron,0x788185);
  for(const side of [-1,1]) {
    box(2.5*side,1.86,face-s*.06,.18,3.72,.15,rust);
    box(2.5*side,1.2,face-s*.091,.126,2,.13,yellow);
  }
  stripes(m,-2.35,3.52,face-s*.091,.15,19,.24);
  // Stencilled bay number, face the entering player at either end.
  const glyphs=['1110111','1010100','1010111','1010101','1110111'];
  glyphs.forEach((row,j)=>[...row].forEach((v,i)=>{
    if(v==='1')box((3-i)*.26*s,2.52-j*.26,face-s*.142,.249,.25,.016,cream);
  }));
  box(0,4.02,face-s*.145,1.38,.235,.22,dark);
  box(0,4.02,face-s*.26,1.15,.098,.048,0xff4c1c);
}

export function pumpHouse(field) {
  return field.boxes.map(b=>model(m=>housing(m,b)));
}

export function pumpLights(volumes,t,still) {
  if(!volumes)return;
  for(const s of [-1,1]) {
    const z=s*12.19,k=still ? .6 : .64+.06*Math.sin(23*t)+.24*Math.cos(2*t);
    volumes.line([-.575,4.02,z],[.575,4.02,z],.11,[1,.078,.022],k);
    volumes.point([0,3.96,z-s*.4],2.28,[1,.075,.013],.24*k);
    volumes.glint([0,4.02,z],.33,[1,.16,.022],k*.97);
  }
}
