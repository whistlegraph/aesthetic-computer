// A fringe of grass and little redrawings at the foot of the sculpture.
// They never enter the hit mesh. Each plant in the bed instances the same
// 3D pen path, even while it is growing.
import { model } from './paint.mjs';
import { plainFlower } from './flower-finish.mjs';
import { flowerLevel } from './flower-cast.mjs';
import { flowerSeeds } from './flower-seeds.mjs';
import { flowerScore, flowerPulse } from './flower-score.mjs';

const seeds=[];
const clamp=x=>Math.max(0,Math.min(1,x));
const ease=x=>clamp(x)**2*(3-2*clamp(x));
const stages=8;

function seed(number) {
  const data=Uint8Array.from(atob(flowerSeeds[number]),c=>c.charCodeAt(0));
  const points=[];
  for (let i=0;i<data.length;i+=8) {
    const [x,y,z,r,red,g,b,t]=data.subarray(i,i+8);
    points.push({x:-x,y,z:-z,r:r*.4,ink:red<<16|g<<8|b,at:t&127,lift:t>=128});
  }
  const xs=points.map(p=>p.x),ys=points.map(p=>p.y),zs=points.map(p=>p.z);
  const mid=a=>(Math.min(...a)+Math.max(...a))*.5;
  const x0=mid(xs),y0=Math.min(...ys),z0=mid(zs);
  const unit=1/Math.max(1,Math.max(...ys)-y0,Math.max(...xs)-x0);
  const ends=new Array(stages).fill(0);
  const plant=model(({quad})=>{
    let count=0;
    for (let j=1;j<points.length;j++) {
      const a=points[j-1],b=points[j];
      if (b.lift) continue;
      // Keep a ribbon legible from the stone, including a dab straight
      // into the drawing. A dab still has depth in the original path.
      const dx=b.x-a.x,dy=b.y-a.y,len=Math.hypot(dx,dy);
      const u=len ? -dy/len : 1, v=len ? dx/len : 0;
      const at=(p,side)=>{
        const w=side*Math.max(.018,Math.min(.12,p.r*unit));
        return [(p.x-x0)*unit+u*w,(p.y-y0)*unit+v*w,(p.z-z0)*unit];
      };
      quad(at(a,1),at(b,1),at(b,-1),at(a,-1),[a.ink,b.ink,b.ink,a.ink]);
      count+=36;
      for (let i=Math.floor(b.at*stages/128);i<stages;i++) ends[i]=count;
    }
  });
  // Keep the full, resident mesh for the entire fight. Short prefixes
  // are shared too, only while the recording is drawing itself in.
  plainFlower(plant);
  return seeds[number]=ends.map(end=>end===plant.length ? plant : plainFlower(plant.subarray(0,end)));
}

let tuft;
function grass() {
  return tuft??=plainFlower(model(({tri,quad})=>{
    for (let j=0;j<7;j++) {
      const a=j*2.4, x=.39*Math.sin(a), z=.39*Math.cos(a);
      const h=.41+.18*Math.sin(j*8), side=.075+.015*Math.cos(j);
      const l=[x-side,0,z],r=[x+side,0,z],p=[1.4*x,h*.6,1.27*z];
      const m=[p[0]-side*.64,p[1],p[2]], n=[p[0]+side*.64,p[1],p[2]];
      const green=j%2 ? 0x61cd50 : 0x1fac66;
      quad(l,m,n,r,[0x142a34,green,green,0x184344]);
      tri(m,[1.82*x,h,1.48*z],n,[green,j%3 ? 0xd1ff57 : 0x77ffed,green]);
    }
  }));
}

export function drawFlowerGarden(draw,f,time,light,still=false,sparse=false) {
  const score=flowerScore(f.number);
  if (!score) return;
  const age=time-f.startedAt, fade=f.hp[4] ? 1 : 1-ease((time-f.hit[4]-.45)/1.15);
  if (age<=0 || !fade) return;
  const rows=seeds[f.number] || seed(f.number), rank=flowerLevel(f.number)-1, level=rank/15;
  const pulse=still ? 0 : light?.pulse ?? flowerPulse(age/score.beat);
  const beat=still ? 0 : light?.beat ?? age/score.beat;
  const pairs=2+Math.floor(rank/5), tufts=5+Math.floor(3*level);
  const width=2.85+level*1.86;
  // Keep the central lane clear so the stem is always easy to read.
  // Drop alternate instances at a distance or under frame pressure.
  // Positions stay stable when the renderer adjusts detail mid-fight.
  const stride=sparse ? 2 : 1;
  for (let side=-1;side<=1;side+=2) {
    for (let j=0;j<tufts;j+=stride) {
      const phase=j*.75+side*.42;
      const grow=ease((age-.065*j)/.45)*fade;
      if (!grow) continue;
      const x=side*width*(.08+.85*j/(tufts-1)), z=.94*Math.sin(j*2.4+side*.46);
      const wave=still ? 0 : Math.sin(beat*1.57-phase);
      const scale=grow*(.91+.41*level+.21*Math.cos(3*j+side)+.15*pulse);
      draw(grass(),.13+x,0,5.73+z,.24*j,0,scale,.13*wave,false);
    }
    for (let j=pairs-1;j>=0;j-=stride) {
      const t=clamp((age-.18-.13*j)/1.05), phase=j*1.7+.41*side;
      const mesh=rows[Math.min(stages-1,Math.floor(t*stages))];
      if (!mesh.length || !t) continue;
      const x=side*width*(.36+.64*j/(pairs-1)), z=1.18*Math.cos(phase*2.3);
      const scale=ease(t)*fade*(.94+.36*level+.17*Math.cos(phase)+.085*pulse);
      const bow=still ? 0 : .13*Math.sin(beat*1.57-phase);
      draw(mesh,.13+x,.045,5.73+z,(f.gaze?.yaw||0)*.23-.18*side,0,scale,bow,false);
    }
  }
}
