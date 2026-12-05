// One wind-carried field supplies the cloud silhouettes and the colour between them.
// Its detailed neighbourhood follows the eye; the outer geometry meets the sky.
import { airColor, blend } from './sky.mjs';
import { heading } from './air.mjs';
import { STAGE_CLOUD_TOP, STAGE_CLOUD_BOTTOM } from './stage-furniture.mjs';
import { keyOf } from './textures.mjs';

const TILE = 96, SIZE = 192;
const wrap = (v,n) => ((v%n)+n)%n;
const clamp = v => Math.max(0,Math.min(1,v));
const ease = v => { const a=clamp(v); return a*a*(3-2*a); };
const near = Array.from({length:25},(_,i)=>(i-12)*6);
const spans = [-3000,-480,-216,-144,-96,...near,96,144,216,480,3000];
const key = keyOf('fn:cloudbed:192'), hazeKey = keyOf('fn:cloudhaze:96');
let field;
function cloudField() {
  if (field) return field;
  const density = new Float32Array(SIZE*SIZE);
  function hash(x,z,k) {
    let h=Math.imul(x+31,1597334677)^Math.imul(z+53,3812015801)^Math.imul(k+9,1013904223);
    h=Math.imul(h^(h>>>16),2246822519);
    return ((h^(h>>>13))>>>0)/4294967296;
  }
  function noise(x,z,n,k) {
    const xx=x*n,zz=z*n,i=Math.floor(xx),j=Math.floor(zz),u=ease(xx-i),v=ease(zz-j);
    const a=wrap(i,n),b=(a+1)%n,c=wrap(j,n),d=(c+1)%n;
    return (1-v)*((1-u)*hash(a,c,k)+u*hash(b,c,k))+v*((1-u)*hash(a,d,k)+u*hash(b,d,k));
  }
  function domes(x,z,n,k) {
    const xx=x*n,zz=z*n,ix=Math.floor(xx),iz=Math.floor(zz);
    let cap=0;
    for(let j=-1;j<=1;j++) for(let i=-1;i<=1;i++) {
      const a=wrap(ix+i,n),b=wrap(iz+j,n);
      const dx=xx-ix-i-.18-.64*hash(a,b,k), dz=zz-iz-j-.18-.64*hash(a,b,k+1);
      const h=(.63+.37*hash(a,b,k+2))*Math.exp(-2.5*(dx*dx+dz*dz));
      cap=Math.max(cap,h);
    }
    return cap;
  }
  for(let j=0;j<SIZE;j++) for(let i=0;i<SIZE;i++) {
    const x=i/SIZE,z=j/SIZE, u=x+.11*noise(x,z,4,0),v=z+.10*noise(x,z,4,1);
    const bank=domes(u,v,4,7), turrets=domes(u,v,10,22), small=noise(u,v,23,3);
    density[j*SIZE+i]=.52*bank+.22*turrets+.14*noise(u,v,3,4)+.08*small+.04*noise(u,v,41,6);
  }
  const at=(i,j)=>density[wrap(j,SIZE)*SIZE+wrap(i,SIZE)];
  const shade=new Uint8ClampedArray(density.length);
  for(let j=0;j<SIZE;j++) for(let i=0;i<SIZE;i++) {
    const h=at(i,j), slope=(at(i+2,j+1)-at(i-2,j-1));
    // Sunlit, rounded edges above the neighbouring bank; softer blue underneath.
    const light=clamp(.48+(h-.5)*1.6+2.8*slope+.26*(h-at(i-5,j-4)));
    shade[j*SIZE+i]=Math.round(156+99*light);
  }
  return field={at,shade};
}
export function cloudTexture(pixels,w,h,seconds,contrast=1) {
  const {shade}=cloudField();
  for(let y=0;y<h;y++) for(let x=0;x<w;x++) {
    const k=4*(y*w+x), s=255-(255-shade[Math.floor(y/h*SIZE)*SIZE+Math.floor(x/w*SIZE)])*contrast;
    pixels[k]=s; pixels[k+1]=Math.min(255,s+3); pixels[k+2]=Math.min(255,s+8); pixels[k+3]=255;
  }
}
cloudTexture.still=true;
export const cloudHazeTexture = (pixels,w,h) => cloudTexture(pixels,w,h,0,.25);
cloudHazeTexture.still=true;

export const cloudImmersion = y => ease((STAGE_CLOUD_TOP-y)/(STAGE_CLOUD_TOP-STAGE_CLOUD_BOTTOM));
export function createCloudBed(model) {
  let previous, ox=0, oz=0, mesh, lastKey='';
  function rebuild(cx,cz,sky) {
    const {at,shade}=cloudField(), light=ease((sky.sun.y+.15)/.65);
    const shadow=blend(0x27314b,0x889cb4,light);
    const bright=blend(blend(0x5c698a,0xf4f2ec,light),sky.sunColor,.08*light);
    function vertex(x,z) {
      const r=Math.hypot(x,z), f=ease((r-45)/110);
      const d=at(Math.round((cx+x)*SIZE/TILE),Math.round((cz+z)*SIZE/TILE));
      const horizon=airColor(sky,{x:x/(r||1),y:0,z:z/(r||1)});
      const color=blend(shadow,bright,ease((d-.09)/.63));
      const lit=shade[wrap(Math.round((cz+z)*SIZE/TILE),SIZE)*SIZE+wrap(Math.round((cx+x)*SIZE/TILE),SIZE)]/255;
      const surface=blend(color,0x07142b,1-lit);
      const plain=blend(surface,horizon,f);
      const compensate = t => {
        const ch = shift => Math.min(255,Math.round(((plain>>shift)&255)/t));
        return (ch(16)<<16)|(ch(8)<<8)|ch(0);
      };
      return {p:[x,STAGE_CLOUD_TOP-2.2+5.8*(d-.45)*(1-f),z],ink:compensate(lit),haze:compensate(.75+.25*lit),plain};
    }
    const grid=spans.map(z=>spans.map(x=>vertex(x,z)));
    return model(({quad})=>{
      for(let j=0;j<spans.length-1;j++) for(let i=0;i<spans.length-1;i++) {
        const a=grid[j][i],b=grid[j][i+1],c=grid[j+1][i+1],d=grid[j+1][i];
        let wear=null;
        if(Math.max(Math.abs(spans[i]),Math.abs(spans[i+1]),Math.abs(spans[j]),Math.abs(spans[j+1]))<=96) {
          const u=wrap(cx+spans[i],TILE)/TILE,v=wrap(cz+spans[j],TILE)/TILE;
          const u1=u+(spans[i+1]-spans[i])/TILE,v1=v+(spans[j+1]-spans[j])/TILE;
          const close=Math.max(Math.abs(spans[i]+spans[i+1]),Math.abs(spans[j]+spans[j+1]))<110;
          wear={texture:close?key:hazeKey,uv:[[u,v],[u1,v],[u1,v1],[u,v1]]};
        }
        const face=wear ? wear.texture===key ? 'ink' : 'haze' : 'plain';
        quad(a.p,b.p,c.p,d.p,[a[face],b[face],c[face],d[face]],wear);
      }
    });
  }
  return function clouds(eye, weather, seconds, sky, skyStep) {
    const wind=heading(weather), speed=.45+.42*Math.max(0,weather?.wind||0);
    const dt=previous===undefined ? 0 : Math.max(0,seconds-previous);
    function drift(offset,velocity) {
      const target=wrap(velocity*seconds,TILE);
      if(previous===undefined) return target;
      const advected=offset+velocity*dt;
      // A newly received weather observation eases toward the shared clock phase.
      const change=wrap(target-advected+TILE/2,TILE)-TILE/2;
      return wrap(advected+change*(1-Math.exp(-dt/25)),TILE);
    }
    ox=drift(ox,wind.x*speed); oz=drift(oz,wind.z*speed);
    previous=seconds;
    const cx=Math.round((eye.x-ox)/24)*24,cz=Math.round((eye.z-oz)/24)*24;
    const cache=skyStep+':'+wrap(cx,TILE)+':'+wrap(cz,TILE);
    if(cache!==lastKey) {mesh=rebuild(cx,cz,sky); lastKey=cache;}
    return {mesh,x:cx+ox,z:cz+oz,driftX:ox,driftZ:oz};
  };
}

// Isolated veils just above the cloud tops soften their edge against the tower.
// World cells keep the same identities as the observer looks or flies around.
export function cloudWisps(eye, bed, seconds, visit) {
  const span=16, ix=Math.floor((eye.x-bed.driftX)/span), iz=Math.floor((eye.z-bed.driftZ)/span);
  for(let j=-2;j<=2;j++) for(let i=-2;i<=2;i++) {
    const a=ix+i,b=iz+j;
    const phase=wrap(a,6)*3.17+wrap(b,6)*11.23;
    const x=(a+.5+.27*Math.sin(phase))*span+bed.driftX;
    const z=(b+.5+.23*Math.cos(phase*1.31))*span+bed.driftZ;
    const distance=Math.hypot(x-eye.x,z-eye.z);
    if(distance>31 || Math.hypot(x,z)<12) continue;
    const y=STAGE_CLOUD_TOP-1.3+.85*Math.sin(phase+.16*seconds);
    if(Math.abs(eye.y-y)>32) continue;
    const size=10+2.7*Math.cos(phase);
    visit(x,y,z,size,phase,1-ease((distance-18)/13));
  }
}
