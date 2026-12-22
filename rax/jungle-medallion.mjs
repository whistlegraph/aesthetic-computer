// The medallion hangs from the moving collar. Its angles are measured
// across the shirt and out from the chest, in the trunk's own frame.
import { bend } from './spine.mjs';

const length=.3, rest=.42;
const clamp=(x,lo,hi)=>Math.min(hi,Math.max(lo,x));

export function swingMedallion(s,fl,now,life,still) {
  const {ox,oy,oz,cy,sy,cr,sr,cp,sp}=fl;
  // Follow a point just below the throat. This includes the body's
  // turn, lean, footsteps and landings, independently of the camera.
  const side=-1.3*sr, front=.05*cp+1.3*cr*sp;
  const x=ox+side*cy+front*sy, y=oy+1.3*cr*cp-.05*sp, z=oz+front*cy-side*sy;
  const dt=(now-s.time)/1000;
  if (still || s.life!==life || !Number.isFinite(dt) || dt<0 || dt>.2 ||
      Math.hypot(x-s.x,y-s.y,z-s.z)>.5+22*dt) {
    s.roll=s.out=s.vr=s.vo=s.vx=s.vy=s.vz=0;
  } else if (dt>0) {
    // A short velocity filter keeps individual network corrections
    // from throwing the chain. Gravity still acts at a standstill.
    const k=1-Math.exp(-dt/.055);
    const dx=k*((x-s.x)/dt-s.vx), dy=k*((y-s.y)/dt-s.vy), dz=k*((z-s.z)/dt-s.vz);
    s.vx+=dx; s.vy+=dy; s.vz+=dz;
    const lateral=clamp(-(dx*cy-dz*sy)*.29/dt,-26,26);
    const forward=clamp(-(dx*sy+dz*cy)*.35/dt,-32,32);
    const vertical=-9.81-clamp(dy*.46/dt,-32,35);
    const up=vertical*cp+forward*sp;
    const ax=lateral*cr+up*sr, ay=up*cr-lateral*sr, az=forward*cp-vertical*sp;
    // Project acceleration onto the two tangents to the pendulum.
    // The chain can slide sideways. The shirt stops the inward arc.
    const count=Math.ceil(dt*180), h=dt/count;
    for (let i=0;i<count;i++) {
      const c=Math.cos(s.roll), r=Math.sin(s.roll), b=rest+s.out;
      s.vr+=h*((ax*c+ay*r)/length-3.7*s.vr);
      s.vo+=h*((az*Math.cos(b)+(ay*c-ax*r)*Math.sin(b))/length-3.2*s.vo);
      s.roll+=h*s.vr;
      s.out+=h*s.vo;
      if (Math.abs(s.roll)>.51) { s.roll=Math.sign(s.roll)*.51; s.vr*=-.22; }
      if (s.out<0 || s.out>.68) { s.out=clamp(s.out,0,.68); s.vo*=-.18; }
    }
  } else return;
  s.time=now; s.life=life; s.x=x; s.y=y; s.z=z;
}

// Repose the original vertices in one draw per wearer, keeping the
// stone rigid. Every other link faces across the chain.
function pose(out,source,start,end,x,y,z,roll,pitch,stretch=1) {
  const cr=Math.cos(roll), sr=Math.sin(roll), cp=Math.cos(pitch), sp=Math.sin(pitch);
  for (let i=start;i<end;i+=6) {
    const u=source[i], v=source[i+1]*stretch, w=source[i+2];
    const h=u*sr+v*cr;
    out[i]=x+u*cr-v*sr;
    out[i+1]=y+h*cp-w*sp;
    out[i+2]=z+h*sp+w*cp;
  }
}

export function wornChain(source,offsets) {
  const point=[0,0,0];
  return (fl,now,life,still)=>{
    const s=fl.medallion ??= {mesh:source.slice()};
    const out=s.mesh;
    out.posed=true;
    swingMedallion(s,fl,now,life,still);
    bend(fl,0,1.027,.172,0,0,1,point,0);
    const b=rest+s.out, reach=length*Math.cos(b);
    const x=point[0]+reach*Math.sin(s.roll);
    const y=point[1]+length*Math.cos(rest)-reach*Math.cos(s.roll);
    const z=point[2]+length*(Math.sin(b)-Math.sin(rest));
    const roll=.72*s.roll, pitch=-.74*s.out;
    pose(out,source,offsets.at(-1),out.length,x,y,z,roll,pitch);
    // Both strands meet the eyelet above the jewel. Bow the chain
    // over the shirt, keeping the two far ends sewn to the collar.
    const ax=x-.123*Math.sin(roll), h=.123*Math.cos(roll);
    const ay=y+h*Math.cos(pitch), az=z+h*Math.sin(pitch);
    let i=0;
    for (const side of [-1,1]) {
      bend(fl,side*.118,1.291,.038,0,0,1,point,0);
      const dx=point[0]-ax, dy=point[1]-ay, dz=point[2]-az;
      for (let j=0;j<8;j++,i++) {
        const t=(j+.5)/8, slope=dz+.17*(1-2*t);
        const size=Math.hypot(dx,dy,slope) || 1;
        pose(out,source,offsets[i],offsets[i+1],ax+dx*t,ay+dy*t,az+dz*t+.17*t*(1-t),
          -Math.asin(dx/size),Math.atan2(slope,dy),size/.26);
      }
    }
    return out;
  };
}
