// The ceiling opens from the lip to the zenith. The same light clock also
// drives the stone inlays on WebGPU, WebGL and the software renderer.
import { flowerScore, flowerPulse } from './flower-score.mjs';
const clamp=x=>Math.max(0,Math.min(1,x));
const smooth=x=>clamp(x)**2*(3-2*clamp(x));
const tau=2*Math.PI;

export function flowerLights(f,time,still=false,bandBeat) {
  const score=flowerScore(f?.number);
  if (!score) return null;
  const age=time-f.startedAt, down=f.hp[4] ? -1 : time-f.hit[4];
  const open=smooth(age/.74)*(down<0 ? 1 : 1-smooth((down-1.4)/1.86));
  if (!open) return null;
  const beat=still ? 0 : bandBeat ?? age/score.beat;
  const pulse=still ? .4 : flowerPulse(beat);
  const charge=f.charge ? smooth((time-f.charge.at)/(f.charge.windup??.8)) : 0;
  const heat=still ? 0 : Math.max(charge,1-smooth((time-(f.spit??-Infinity))/.45));
  let broken=f.startedAt;
  for(let i=0;i<5;i++) if(!f.hp[i]) broken=Math.max(broken,f.hit[i]);
  const dt=time-broken;
  return {number:f.number,score,beat,pulse,heat,open,still,won:down>=0,
    wave:!still && dt>0 && dt<1.2 ? dt*18 : 0, power:open*(.8+.16*pulse+.04*heat)};
}

// Four families of ceiling, with a different number of ribs, curvature
// and orientation for each sculpture. Other games keep the house lights.
function ceiling(bands,number) {
  const style=(number-1)%4, ribs=number ? 5+(number*5%6) : 8;
  const turn=number ? tau*((number*.382)%1) : 0;
  const curl=number ? .8+.07*(number%9) : 1;
  const rays=new Float32Array(bands.length/2);
  for (let i=0,k=0;i<bands.length;i+=6) {
    const angle=Math.atan2(bands[i+2],bands[i]), h=clamp(bands[i+1]/2350);
    const bend=style===0 ? Math.sin(h*6)*2 : style===1 ? -h*13 :
      style===2 ? Math.cos(12*h)*3 : style===3 ? h*9 : h*3;
    const arch=Math.sin((angle-turn)*ribs+bend*curl);
    rays[k++]=.075+.83*(1-h)**2;
    rays[k++]=(.5+.5*arch)**2*(.82-.46*h);
    rays[k++]=(.5-.5*arch)**2*(.76-.28*h);
  }
  const all=[];
  const at=(a,h)=>[2350*Math.cos(h)*Math.cos(a),2350*Math.sin(h),2350*Math.cos(h)*Math.sin(a)];
  for(let b=0;b<ribs;b++) for(const side of [-1,1]) {
    let prev;
    for(let n=0;n<17;n++) {
      const t=n/16, h=.105+t*1.37, base=turn+tau*b/ribs;
      const loop=.021+.31*Math.sin(Math.PI*t**.83);
      // Petal arches, twin spirals, diamond lattice, braided waves.
      const path=style===0 ? side*loop*8/ribs :
        style===1 ? 1.65*t+side*.12 :
        style===2 ? side*(Math.abs((n%8)-4)/4-.5)*tau/ribs :
        style===3 ? -.99*t+side*.23*Math.sin(t*3*Math.PI) : side*loop;
      const a=base+path*curl;
      const r=(n%4===0 ? .018 : .008)/(1+.4*t);
      const w=r/Math.cos(h), s=(number ? .009 : .004+.003*Math.sin(3*t))/Math.cos(h);
      const points=[at(a-w,h),at(a,h+r*1.68),at(a+w,h),at(a,h-r*1.68)];
      const pair=[at(a-s,h),at(a+s,h)];
      const center=n%4===0 ? points[0].map((v,i)=>(v+points[2][i])*.5) : null;
      all.push({points,side,t,center,ribbon:prev && [prev[0],pair[0],pair[1],prev[1]]});
      prev=pair;
    }
  }
  return {rays,lamps:all,ribs,number};
}
let dome;
export function flowerDome(base,light,glint) {
  if (!light) return base;
  const {open,beat,pulse,heat,score:{rim,lamp},won}=light;
  const bands=base[0].slice(), number=light.number || 0;
  if (dome?.number!==number || dome.rays.length!==bands.length/2) dome=ceiling(bands,number);
  const {rays:weights,lamps,ribs}=dome;
  const power=.65+.11*pulse+.12*heat;
  for (let i=3,k=0;i<bands.length;i+=6) {
    const glow=weights[k++], left=weights[k++], right=weights[k++];
    for (let c=0;c<3;c++) {
      const beam=(lamp[c]*left+rim[c]*right)*power;
      const v=(c===0 ? .03 : c===1 ? .014 : .13)+(.46+.58*glow)*beam+
        glow*(c===2 ? .2 : c===1 ? .035 : .075)+(c===0 ? .22*heat : 0);
      bands[i+c]+=(v-bands[i+c])*open;
    }
  }
  const bulbs=new Float32Array(lamps.length*36), arcs=new Float32Array((lamps.length-2*ribs)*36);
  let k=0, j=0;
  for (const {points,ribbon,side,t,center} of lamps) {
    const u=.5+.5*Math.cos(tau*(t*(.75+.25*(number%4))-side*beat*.25));
    const accent=u**6, width=open*(.66+.56*accent);
    const color=side>0 ? lamp : rim;
    if (glint && center) glint(center,won ? [1,1,.22] : color,width*(.38+1.32*accent));
    for (const i of [0,1,2,0,2,3]) {
      for (let c=0;c<3;c++) {
        const mid=(points[0][c]+points[2][c])/2;
        bulbs[k+c]=mid+(points[i][c]-mid)*width;
        const dye=won ? (c===2 ? .22 : 1) : color[c];
        bulbs[k+c+3]=Math.min(1,.18+(.61+.21*accent)*dye+.4*accent);
        if (ribbon) {
          const p=ribbon[i][c], q=ribbon[3-i][c];
          arcs[j+c]=(p+q+(p-q)*open)*.5;
          arcs[j+c+3]=.055+dye*(.47+.32*accent+.11*pulse);
        }
      }
      k+=6;
      if (ribbon) j+=6;
    }
  }
  return [bands,arcs,bulbs];
}
