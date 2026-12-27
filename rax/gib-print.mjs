// The shop gets its own square camera. Only the room, sky, sea and the
// local player's impact are drawn into it. No pixels come from the game UI.
import { Gore } from './gore.mjs';
import { Projector } from './project.mjs';
import { oceanGrid, waterSurface } from './bowl-ship.mjs';
import { WALK } from './bowl-walk.mjs';
import { setSkin } from './skin.mjs';

export function impactMotion(event, body, captured) {
  // The event fixes the impact in room metres, even when the last rendered
  // pose was several ticks behind. The same death always has the same pose.
  let seed = Math.imul(event.tick+1,2654435761) ^ Math.imul(event.seat+1,1597334677);
  const random = () => ((seed=(Math.imul(1664525,seed)+1013904223)>>>0)/4294967296);
  // A captured hit goes on as it did live, strings and bubbles and all. A print stays as it was always printed.
  const gore=new Gore({random,sticky:!!captured?.sticky});
  if (captured) {
    const {sticky,...state}=structuredClone(captured);
    if (sticky) Object.assign(gore.sticky,sticky);
    return Object.assign(gore,state);
  }
  const {at}=event;
  const dir=event.fell ? {x:0,y:1,z:0} : event.dir || {x:0,y:0,z:1};
  if (event.kind==='landing') {
    gore.land(event);
  } else {
    const spike=event.item==='spike';
    gore.gib({...event,dir},{...body,x:at.x,base:at.y-(spike ? .9 : .8),z:at.z,
      vy:event.fell||spike ? 0 : body.vy});
  }
  if (event.kind!=='blast') {
    const length=Math.hypot(dir.x,dir.y,dir.z)||1;
    gore.firework(at,{dir:{x:dir.x/length,y:dir.y/length,z:dir.z/length},
      seat:event.seat,count:9,blood:18,speed:7,parts:event.mirror?['glass']:['meat'],sound:0});
  }
  return gore;
}

export function impactTick(event,body) {
  // A fast-moving ragdoll can leave the hit behind in a few ticks.
  const speed=Math.hypot(body.vx || 0,body.vy || 0,body.vz || 0);
  let ticks=event.kind==='blast' ? 5 : 8;
  if (event.kind!=='blast' && event.kind!=='landing' && speed>0)
    ticks=Math.max(1,Math.min(ticks,Math.floor(35/speed)));
  return ticks;
}

export function impactParts(event, body, {solids=[],half,slab}={}) {
  const gore=impactMotion(event,body);
  const ticks=impactTick(event,body);
  for (let i=0;i<ticks;i++) gore.step(1/60,solids,half,slab);
  // Doll meshes pivot at the feet. Frame the actual joints and any
  // detached limbs, leaving the smaller fragments free to fly out of shot.
  const points=gore.dolls.flatMap(d=>Object.values(d.points).map(p=>p.at));
  for (const g of gore.gibs) if (g.kind!=='meat' && g.kind!=='bit') points.push(g.at);
  return {points,parts:gore.draws()};
}

// Drowning has no server gib. Stage the print's burst at the surface over
// the swimmer, before the descent changes the view or the control axes.
export function seaImpact(player,course,seat,tick) {
  const {x,z}=player;
  const y=waterSurface(course,x,z,-1);
  return {kind:'blast',water:true,seat,tick,at:{x,y:y+.72,z},
    hit:{x,y,z},dir:{x:0,y:1,z:0}};
}

function frameImpact(p,points,yaw,lift) {
  const bounds=k=>[Math.min(...points.map(v=>v[k])),Math.max(...points.map(v=>v[k]))];
  const [x0,x1]=bounds('x'),[y0,y1]=bounds('y'),[z0,z1]=bounds('z');
  const aim={x:(x0+x1)/2,y:(y0+y1)/2,z:(z0+z1)/2};
  const span=Math.max(1.15,(y1-y0)*.56+.29,Math.hypot(x1-x0,z1-z0)*.53+.28);
  const distance=span*3/Math.hypot(1,lift);
  p.camera({x:aim.x+Math.sin(yaw)*distance,y:aim.y+lift*distance,z:aim.z+Math.cos(yaw)*distance},
    aim,1,-.1,43);
  p.frame();
}

// A small depth test before the expensive print pass. Count the visible
// body and solid scenery separately. Sky, blood drops and UI don't count.
export function visibleImpact({vertices:v,triangleCount},bodyEnd) {
  if (!bodyEnd || bodyEnd>=triangleCount) return false;
  const n=32, depth=new Float32Array(n*n).fill(Infinity), front=new Uint8Array(n*n);
  for(let i=0;i<triangleCount;i++) {
    const a=i*18,b=a+6,c=b+6;
    const ax=(1+v[a])*n/2-.5, ay=(1+v[a+1])*n/2-.5;
    const bx=(1+v[b])*n/2-.5, by=(1+v[b+1])*n/2-.5;
    const cx=(1+v[c])*n/2-.5, cy=(1+v[c+1])*n/2-.5;
    const area=(bx-ax)*(cy-ay)-(by-ay)*(cx-ax);
    if(!area) continue;
    const x0=Math.max(0,Math.ceil(Math.min(ax,bx,cx))), x1=Math.min(n-1,Math.max(ax,bx,cx));
    const y0=Math.max(0,Math.ceil(Math.min(ay,by,cy))), y1=Math.min(n-1,Math.max(ay,by,cy));
    for(let y=y0;y<=y1;y++) for(let x=x0;x<=x1;x++) {
      const u=((by-cy)*(x-cx)+(cx-bx)*(y-cy))/area;
      const w=((cy-ay)*(x-cx)+(ax-cx)*(y-cy))/area;
      if(u<0 || w<0 || u+w>1) continue;
      const z=u*v[a+2]+w*v[b+2]+(1-u-w)*v[c+2], k=y*n+x;
      if(z<depth[k]) { depth[k]=z; front[k]=i<bodyEnd?1:2; }
    }
  }
  let body=0,room=0;
  for(let y=4;y<n-4;y++) for(let x=4;x<n-4;x++) {
    const hit=front[y*n+x];
    if(hit===1) body++;
    if(hit===2) room++;
  }
  return body>=12 && room>=60;
}

// Both cameras need their own light in eye coordinates. Without a lamp
// the material pass leaves only ambient light on the face and clothes.
export function filmLight(camera) {
  const axes=[camera.right,camera.up,camera.forward];
  const up=axes.map(axis=>axis[1]);
  return {layer:-1,east:axes.map(axis=>axis[0]),up,
    lamp:[up[0]-.45,up[1]+.22,up[2]-.95],power:.72};
}

export function sameImpact({event,world,life,room,seat}) {
  return !!world?.parts.length && world.life===life && world.room===room &&
    world.seat===seat && event.seat===seat;
}

export function renderImpact(host,gib,record,figure,models,textures,gpu) {
  if (!sameImpact(record)) return;
  const {event,body,world,life,room,seat}=record;
  const {points,parts}=impactParts(event,body,world);
  if(!points.length || !points.every(p=>Number.isFinite(p.x+p.y+p.z))) return;
  const p=new Projector(host.scene);
  p.planet=p.lens=0;
  p.worldOnly=true;
  p.stretch=1;
  p.card=gpu;
  p.textures=key=>textures.resolve(key);
  const draw=g=>{
    const m=figure[g.part] || models[g.part];
    if(m) p.draw(m,g.x,g.y,g.z,g.yaw,g.pitch,g.scale,g.roll);
  };
  const debris=g=>g.part==='drop' || g.part.startsWith('splat') || g.part==='gib-meat' || g.part==='gib-glass';
  // Look along the rim from the sea, and back down at the bowl from a fall.
  const {x,y,z}=event.at;
  const high=world.course && y>7;
  const yaw=event.water ? Math.atan2(x,z)+Math.asin(Math.min(.97,WALK.outer/Math.hypot(x,z))) :
    high ? Math.atan2(x,z) : (body.yaw || 0)*Math.PI/180+.32;
  const lift=event.water ? .14 : high ? Math.min(5,y/7) : .34;
  const sea=world.course && oceanGrid();
  if(sea) setSkin(sea.vertices,sea.skin);
  for(const [turn,angle] of [[0,lift],[1.8,.55],[-1.8,.85],[Math.PI,2]]) {
    host.beginFrame();
    host.resident?.begin();
    frameImpact(p,points,yaw+turn,angle);
    for(const g of parts) if(!debris(g)) draw(g);
    const bodyEnd=host.scene.triangleCount;
    for(const part of world.parts) p.draw(...part);
    if(sea) p.draw(sea.update(world.course,p.eye,gpu));
    if(!visibleImpact(host.scene,bodyEnd)) continue;
    for(const g of parts) if(debris(g)) draw(g);
    p.replaySky(world.dome);
    gib.capture(host,{clear:world.sky,metal:filmLight(p),lens:{sx:p.sx,sy:p.sy,range:p.range,time:world.time}},
      seat,life,room,event.water?'water':'air');
    // Keep the unobstructed side of the impact for the shop's second camera.
    return {yaw:yaw+turn,lift:angle};
  }
}
