// World-space blood in the pump house. Ground pools come from the room's
// shared stains. A hit also sends a short spray along the incoming shot.
// Each drop lands once, on the floor or the first wall it can actually hit.
import { BLACKOUT, battlefield } from './battlefields.mjs';
import { model } from './paint.mjs';
import { rayBox } from './world.mjs';
import { drawFallen } from './blackout-enemies.mjs';

const inks=[0x940813,0x790512,0x630613], tau=2*Math.PI;
const clamp=x=>Math.max(0,Math.min(x,1));
function random(seed) {
  let s=Math.floor(seed*15731)>>>0;
  return ()=>((s=(Math.imul(1664525,s)+1013904223)>>>0)/4294967296);
}
function pool({tri},at,x,y,r,w,ink,next,n=12) {
  const centre=at(x,y), rim=[];
  for(let i=0;i<n;i++){
    const a=i*tau/n,k=.78+next()*.47;
    rim.push(at(x+r*k*Math.cos(a),y+w*k*Math.sin(a)));
  }
  for(let i=0;i<n;i++) tri(centre,rim[i],rim[(i+1)%n],ink);
}

export function wetFloor(stains) {
  return model(m=>{
    for(const [x,z,size,shade] of stains) {
      if (shade>2 || size<=0) continue;
      const next=random(x*153+z*571), level=.015+next()*.007;
      const at=(u,v)=>[x+u,level,z+v], r=size*.54;
      pool(m,at,0,0,r,r*.83,inks[shade],next,size>.62 ? 23 : 10);
      for(let i=0;i<(size>.62 ? 12 : 4);i++) {
        const a=tau*next(), d=r*(.81+next()*.75), w=.01+next()**2*r*.27;
        pool(m,at,Math.sin(a)*d,Math.cos(a)*d,w,w*.9,inks[shade],next,6);
      }
    }
  });
}

// For a vertical obstacle solve horizontal entry first, then evaluate
// gravity at that time. Small ducts and warning stripes share a wall.
export function bloodFlight(origin,v,boxes) {
  let end=(v.y+Math.sqrt(v.y*v.y+19.62*Math.max(0,origin.y)))/9.81;
  let wall;
  const planar={x:v.x,y:0,z:v.z};
  for(const b of boxes) {
    if (b.field==='floor' || b.field==='ceiling') continue;
    const t=rayBox(origin,planar,b,end);
    if (!(t>0 && t<end)) continue;
    const y=origin.y+v.y*t-4.905*t*t;
    if (y<b.yMin || y>b.yMax) continue;
    end=t;
    wall=b;
  }
  return {end,wall};
}

function wallPaint(at,wall,v,r,next) {
  const onX=Math.min(Math.abs(at.x-wall.xMin),Math.abs(at.x-wall.xMax))<.0001;
  const axis=onX ? 'z' : 'x', side=onX ? 'x' : 'z', h=at[axis];
  const lo=wall[axis+'Min'], hi=wall[axis+'Max'];
  // The shutter, its number and the lower wall bands stand proud of the box.
  const depth=wall.field==='wall' && !onX && Math.abs(h)<2.55 ? .23 :
    wall.field==='locker' ? .08 : wall.field==='pump' ? .06 : .031;
  const face=at[side]-Math.sign(v[side])*depth;
  const point=(x,y)=>{
    const u=Math.max(lo,Math.min(hi,h+x)), b=Math.max(.008,Math.min(wall.yMax,at.y+y));
    return onX ? [face,b,u] : [u,b,face];
  };
  return model(m=>{
    pool(m,point,0,0,r,r*.81,inks[0],next,19);
    for(let i=0;i<11;i++) {
      const a=next()*tau,d=(.8+next()*1.86)*r,w=.011+next()**2*.055;
      const x=Math.cos(a)*d,y=Math.sin(a)*d;
      pool(m,point,x,y,w,w*(1+next()),inks[1],next,6);
      if (i%3===0) {
        const length=.065+.38*next();
        m.tri(point(x-.012,y),point(x+.012,y),point(x,y-length),inks[1]);
        pool(m,point,x,y-length,.013,.027,inks[0],next,5);
      }
    }
  });
}

export class BlackoutBlood {
  drops=[];
  marks=[];
  bodies=[];
  clear() {
    this.drops.length=this.marks.length=this.bodies.length=0;
  }
  hit(e,now,still=false) {
    const lethal=e.type==='gib', origin=e.hit || e.at, dir=e.dir;
    const boxes=battlefield(BLACKOUT.key).boxes;
    const next=random(e.id+e.tick*13);
    if (lethal) {
      let gap=2;
      for (const b of boxes) gap=Math.min(gap,rayBox(e.at,{...dir,y:0},b,gap));
      this.bodies.push({...e,start:now,gap});
      if (this.bodies.length>5) this.bodies.shift();
    }
    const count=lethal ? e.zone==='head' ? 112 : 84 : 42;
    let prints=0;
    for(let i=0;i<count;i++) {
      const a=next()*tau, speed=i%5 ? 1.5+next()*11 : -.4-next()*3.8;
      const width=.35+next()*3.8;
      const v={x:dir.x*speed+Math.sin(a)*width,y:dir.y*speed+next()*6-1.6,z:dir.z*speed+Math.cos(a)*width};
      const {end,wall}=bloodFlight(origin,v,boxes);
      if (wall && end<.8 && prints<4 && wall.field!=='tank') {
        const at={x:origin.x+v.x*end,y:origin.y+v.y*end-4.905*end*end,z:origin.z+v.z*end};
        this.marks.push({at:now+end*1000,mesh:wallPaint(at,wall,v,.071+.16*next(),next)});
        prints++;
      }
      if (!still) this.drops.push({origin,v,start:now,end,r:.009+.036*next()**2,ink:i%4 ? 0xbf0917 : 0xef2821});
    }
    if (this.marks.length>28) this.marks.splice(0,this.marks.length-28);
    if (this.drops.length>400) this.drops.splice(0,this.drops.length-400);
  }
  draw(draw,now,still=false) {
    for (const mark of this.marks) if (now>=mark.at) draw(mark.mesh);
    while(this.bodies.length && now-this.bodies[0].start>14000) this.bodies.shift();
    for(const e of this.bodies) drawFallen(draw,e,still ? 1 : (now-e.start)/1000);
    if (!this.drops.length) return;
    // Two crossed streaks per drop retain a silhouette at any angle.
    const mesh=model(({tri})=>{
      let n=0;
      for(const d of this.drops) {
        const {origin:o,v,r,ink}=d, t=(now-d.start)/1000;
        if (t>=d.end) continue;
        this.drops[n++]=d;
        const point=a=>[o.x+v.x*a,o.y+v.y*a-4.905*a*a,o.z+v.z*a];
        const a=point(Math.max(0,t-.036)),b=point(Math.max(0,t));
        const k=r*(1-.44*clamp(t/d.end));
        tri(a,[b[0]-k,b[1],b[2]],[b[0]+k,b[1],b[2]],ink);
        tri(a,[b[0],b[1]-k,b[2]-k],[b[0],b[1]+k,b[2]+k],ink);
      }
      this.drops.length=n;
    });
    if(mesh.length) draw(mesh);
  }
}
