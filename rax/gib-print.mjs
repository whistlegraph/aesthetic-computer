// Reconstruct one local impact. No decals, text, other seats or game canvas
// participate. A fixed timestep makes the pose independent of display FPS.
import { Gore } from './gore.mjs';
import { Projector } from './project.mjs';
import { model } from './paint.mjs';
import { gibT, placement } from './gib-t-product.mjs';

const patch = placement(gibT.width,gibT.height-gibT.dpi);
const aspect = patch.width/patch.height;
const sum = (a,b,k=1) => ({x:a.x+b.x*k, y:a.y+b.y*k, z:a.z+b.z*k});
const point = (a,axis,r) => [a.x+axis[0]*r,a.y+axis[1]*r,a.z+axis[2]*r];

export function impactParts(event, body) {
  // Put the impact in free space. Preserve velocity, orientation and hit
  // location relative to the body, including a hit below the tower.
  let seed = Math.imul(event.tick+1,2654435761) ^ Math.imul(event.seat+1,1597334677);
  const random = () => ((seed=(Math.imul(1664525,seed)+1013904223)>>>0)/4294967296);
  const gore=new Gore({random});
  const offset={x:-body.x, y:5-body.base, z:-body.z};
  const at=sum(event.at,offset);
  const dir=event.fell ? {x:0,y:1,z:0} : event.dir || {x:0,y:0,z:1};
  if (event.kind==='landing') {
    gore.land({...event,at,support:undefined});
  } else {
    gore.gib({...event,at,dir,hit:event.hit && sum(event.hit,offset)},
      {...body,x:0,base:5,z:0,vy:event.fell?0:body.vy});
  }
  if (event.kind!=='blast') {
    const length=Math.hypot(dir.x,dir.y,dir.z)||1;
    gore.firework(at,{dir:{x:dir.x/length,y:dir.y/length,z:dir.z/length},
      seat:event.seat,count:9,blood:18,speed:7,parts:event.mirror?['glass']:['meat'],sound:0});
  }
  const first=gore.draws();
  for (let i=0;i<(event.kind==='blast'?5:8);i++) gore.step(1/60,[],256);
  return {first,parts:gore.draws()};
}

// A field of light behind the fragments. Each streak runs along a
// simulated part's displacement from the hit to the exposure.
function exposure(p,center,span,first,parts) {
  const origin=point(center,p.forward,span*1.6);
  const far=(angle,r)=>origin.map((v,i)=>v+r*span*(p.right[i]*Math.cos(angle)+p.up[i]*Math.sin(angle)));
  const bands=[[0,0xfff3b2],[.52,0xffb746],[.85,0xff5339],[.98,0xf3214f],
    [1.08,0x811339],[1.14,0xff6552],[1.16,0xff9568],[1.18,0x621339],
    [1.53,0x290e35],[1.92,0x130b20],[3,0x070713]];
  return model(({quad,tri})=>{
    for (let i=0;i<112;i++) {
      const a=2*Math.PI*i/112,b=2*Math.PI*(i+1)/112;
      for(let k=1;k<bands.length;k++) {
        const [r,c]=bands[k-1], [s,d]=bands[k];
        quad(far(a,r),far(b,r),far(b,s),far(a,s),[c,c,d,d]);
      }
    }
    for(let i=0;i<parts.length;i++) {
      const b=parts[i], a=first[i];
      if (!a || b.part!==a.part || !b.part.startsWith('gib-')) continue;
      const edge=span*(b.part==='gib-meat'?.014:.022);
      tri(point(a,p.up,0),point(b,p.up,edge),point(b,p.up,-edge),
        [0xff983d,0xffefe2,0xff8566]);
    }
  });
}

export function renderImpact(host, gib, event, body, figure, models, life, room) {
  const {first,parts}=impactParts(event,body);
  const subject=parts.filter(g=>g.part!=='drop'&&g.part!=='gib-meat');
  if (!subject.length) return;
  const bounds=key=>[Math.min(...subject.map(g=>g[key])),Math.max(...subject.map(g=>g[key]))];
  const [xmin,xmax]=bounds('x'),[ymin,ymax]=bounds('y'),[zmin,zmax]=bounds('z');
  const center={x:(xmax+xmin)/2,y:(ymax+ymin)/2,z:(zmax+zmin)/2};
  const span=Math.max(1.15,(ymax-ymin)*.55+.37,Math.hypot(xmax-xmin,zmax-zmin)*.57+.4);
  const yaw=body.yaw*Math.PI/180+.32;
  const eye=sum(center,{x:Math.sin(yaw),y:.25,z:Math.cos(yaw)},span*2.8);
  const p=new Projector(host.scene);
  p.planet=p.lens=0;
  p.stretch=1;
  p.camera(eye,center,aspect,-.215,43);
  p.frame();
  p.draw(exposure(p,center,span,first,parts));
  for(const part of parts) {
    const m=figure[part.part] || models[part.part];
    if (m) p.draw(m,part.x,part.y,part.z,part.yaw,part.pitch,part.scale,part.roll);
  }
  gib.capture(host,{clear:[.024,.02,.06,1],hudRuns:[],
    lens:{sx:p.sx,sy:p.sy,wide:1,lens:0,range:p.range,mist:0,time:event.tick/60}},
    event.seat,life,room,{kind:'air',area:patch});
}
