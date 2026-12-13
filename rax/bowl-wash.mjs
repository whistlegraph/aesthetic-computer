// The wave and drain are in the same deck coordinates as the skaters.
// Only a passing breaker needs a mesh. The open ocean stays in the lens.
import { bowlHeight, bowlRings } from './skate-bowl.mjs';
import { seaLevel, breaker, breakerRise } from './bowl-ship.mjs';
import { WALK } from './bowl-walk.mjs';

const turn=2*Math.PI;
function smooth(t) {
  t=Math.max(0,Math.min(1,t));
  return t*t*(3-2*t);
}
const point=(a,r,h)=>[Math.sin(a)*r,h,Math.cos(a)*r];
const water=[0x104555,0x13586b,0x156d80,0x198392,0x2097a2,0x37b4b7,0x66cdd0,0x93ddd8,0xbfeee4,0xe7fff6];
const shade=t=>water[Math.max(0,Math.min(water.length-1,Math.floor(t)))];
const court=[0,.28,.65,1.15,1.9,3,4.4,6,7.6,9,...bowlRings(WALK.inner).slice(1),15,WALK.outer];
const heights=court.map(r=>r>WALK.inner?WALK.y:bowlHeight(r,0,WALK.inner));
export const WASH_END=22;

// A cast metal grate, flush with the court. The slots end inside the rim.
export function paintDrain({quad,tri}) {
  for(let i=0;i<40;i++) {
    const a=i*turn/40,b=(i+1)*turn/40;
    tri([0,.012,0],point(a,.44,.012),point(b,.44,.012),0x10212d);
    for(const [inner,outer,y,color] of [[.44,.5,.013,0x263640],[.40,.47,.018,0x819297],[.38,.40,.019,0x45545e],[.08,.11,.02,0xaababc]]) {
      quad(point(a,inner,y),point(a,outer,y),point(b,outer,y),point(b,inner,y),color);
    }
    if(i%2===0) quad(point(a,.09,.019),point(a,.4,.019),point(b-.065,.4,.019),point(b,.09,.019),[0x596c77,0xb5c0bc,0x7a8c91,0x445362]);
    tri([0,.019,0],point(a,.09,.019),point(b,.09,.019),0x3f535d);
  }
}

function strip(quad,prev,row) {
  if(!prev) return;
  for(let i=1;i<row.length;i++) {
    const a=prev[i-1],b=prev[i],c=row[i],d=row[i-1];
    if(a.dry && b.dry && c.dry && d.dry) continue;
    quad(a.p,b.p,c.p,d.p,[a.ink,b.ink,c.ink,d.ink]);
  }
}

export function paintWash({quad,tri},course) {
  const t=course.wash.age, bow=-course.spin*Math.PI/180;
  if(t>=WASH_END) return;
  // Steepen the approaching face as it reaches the bow. Its base disappears
  // below the sea plane on both sides. Whitecaps follow the broken ridge.
  if(t<8) {
    let prev;
    for(let i=-32;i<=32;i++) {
      const a=i/32*1.48, angle=bow+a, x=Math.sin(angle),z=Math.cos(angle);
      const wave=breaker(t,a), {crest,height}=wave;
      const row=[];
      for(const d of [-9,-6,-4,-2.5,-1.2,-.5,0,.65,1.7,3,5,8,12,17,23]) {
        const r=Math.max(WALK.outer-.12,crest+d);
        const delta=r-crest, rise=breakerRise(wave,r);
        const f=height ? (rise+.4)/height : 0, froth=Math.sin(27*a+4*d-5*t)+Math.sin(11*a+2*t);
        const y=seaLevel(course,x*r,z*r)+rise;
        const ink=shade(1.1+4.4*f+.42*froth+(Math.abs(delta)<.9+.5*froth?3.8:0));
        row.push({p:[x*r,y,z*r],ink});
      }
      strip(quad,prev,row); prev=row;
    }
  }
  if(t<4) return;
  // Run down the near bank, across the court and up the opposite wall.
  // As the head falls the banks empty first, leaving a shrinking vortex.
  const remaining=Math.max(0,Math.min(1,(WASH_END-t)/10));
  const radius=WALK.outer*remaining**.78;
  const depth=.34*remaining*remaining;
  let prev;
  for(let i=0;i<=96;i++) {
    const a=turn*i/96, angle=a+bow, x=Math.sin(angle),z=Math.cos(angle);
    const row=[];
    for(let j=0;j<court.length;j++) {
      const r=court[j],h=heights[j],u=x*r,v=z*r;
      const travel=(WALK.outer-r*Math.cos(a))/6.1;
      const ripples=Math.sin(1.3*u+v+4*t)+Math.sin(1.7*v-u-3*t+.9*Math.cos(v+.6*t));
      const age=t-4.55-travel-.06*ripples;
      const surge=smooth(age/.48), edge=Math.exp(-((age-.42)**2)/.13);
      const retreat=smooth((radius+1.2-r+.24*ripples)/1.2);
      const spill=2.25*Math.exp(-((t-5.55)**2)/1.7)*Math.max(0,Math.cos(a))**4*(r/WALK.outer)**3;
      const whirl=Math.sin(4*angle+5.5*Math.log(1+r)+4*t)*(1-Math.exp(-r));
      const pool=depth*(1-.85*Math.exp(-r*r*3))+.034*remaining*(whirl+.4*ripples);
      const wet=surge*retreat*smooth((WASH_END-t)*1.4);
      const y=h+wet*(Math.max(.066,pool/(1+h))+.46*edge+spill)-.075*(1-wet);
      const foam=4.7*edge+1.1*whirl+.64*ripples+2.6*(1-retreat);
      row.push({p:[u,y,v],ink:shade(3.7+foam),dry:wet===0});
    }
    strip(quad,prev,row); prev=row;
  }
  // Lace on the advancing front. Each fleck runs with the water rather
  // than staying attached to a particular stone.
  if(t<11) for(let i=0;i<245;i++) {
    const x=16*Math.sin(i*17.34), z=WALK.outer-(t-5)*6.1+.72*Math.cos(i*31+t*2);
    const r=Math.hypot(x,z);
    if(r>WALK.outer) continue;
    const a=bow+Math.atan2(x,z), p=point(a,r,0);
    const h=r>WALK.inner?WALK.y:bowlHeight(p[0],p[2],WALK.inner);
    const y=h+.62+.23*Math.sin(i*21+t*3)+1.9*Math.exp(-((t-5.55)**2)/1.7)*Math.max(0,z/WALK.outer)**3;
    const w=.05+.15*Math.cos(i*3.85)**2, c=Math.cos(bow), s=Math.sin(bow);
    quad([p[0]-w*c,y,p[2]+w*s],[p[0],y+.055,p[2]+.04],[p[0]+w*c,y,p[2]-w*s],
      [p[0],y-.025,p[2]-.04],i%4?0xc9fff2:0xffffff);
  }
  // Broken foam lines accelerate around the grate and disappear into it.
  if(t>7) for(let arm=0;arm<6;arm++) {
    let last;
    for(let i=0;i<=42;i++) {
      const f=(i+1)/43, r=.12+f*f*Math.min(radius*.86,8);
      const a=arm*turn/6-1.5*Math.log(r)-t*1.6;
      const y=depth*(1-.85*Math.exp(-r*r*3))+.085;
      const w=(.018+.073*f)*smooth((t-7)/2)*smooth((WASH_END-t)/2);
      const pair=[point(a,r-w,y),point(a,r+w,y)];
      if(last && Math.sin(i*.72+arm*5+t*5)>-.55)
        quad(last[0],last[1],pair[1],pair[0],shade(7.5+1.7*Math.sin(arm+i*.42+t*3)));
      last=pair;
    }
  }
  // Spray leaves the crest in ballistic arcs and falls back into the bowl.
  if(t<8) for(let i=0;i<156;i++) {
    const age=(t+i*.618)%1.2, start=t-age;
    if(start<4.65 || start>6.6) continue;
    const a=Math.sin(37*i)*.78, r=WALK.outer-age*(4+2*Math.cos(i*17));
    const y=WALK.y+1+age*(4+2*Math.sin(i*13))-5*age*age-2*a*a;
    const p=point(a+bow,r,y), w=.025+.06*Math.cos(i*9)**2;
    tri([p[0]-w,y,p[2]],[p[0],y+w*2,p[2]+w],[p[0]+w,y,p[2]-w],0xd6fff5);
  }
}
