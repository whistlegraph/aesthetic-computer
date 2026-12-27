import test from 'node:test';
import assert from 'node:assert/strict';
import { captureImpact, gibBursts, gibLead, gibReplay, gibSample } from '../gib-replay.mjs';
import { gooFields, gooShapes, packGoo, packedShapes, unpackGoo } from '../gore-goo.mjs';
import { Gore } from '../gore.mjs';
import { drawSabers } from '../saber-model.mjs';
import { setSkin, skinOf } from '../skin.mjs';
import { impactParts } from '../gib-print.mjs';
import { gibDisplay } from '../midlife-view.mjs';
import { drawShop, samples } from '../gib-showroom.mjs';
import { shopCentre } from '../gib-place.mjs';
import { Projector } from '../project.mjs';
import { HZ, slabOf } from '../world.mjs';

const seat=2, life=8, room='origin';
const body={yaw:10,pitch:0,vx:1,vy:-1,vz:2};
const event={tick:120,seat,kind:'blast',at:{x:3,y:.8,z:0},dir:{x:1,y:.1,z:0}};
const world={room,life,seat,parts:[[new Float32Array(18)]],solids:[],half:8,slab:slabOf(8)};
const source={seat,life,room,body,world,event,lead:[]};
const sample=(tick,p={})=>({tick,players:[{secret:true},null,
  {life,alive:true,x:0,y:1.7,z:0,pitch:0,yaw:350,...p}],visual:{hud:'private'},members:[{handle:'someone'}]});

test('the lead keeps just this seat and life, interpolates and meets the impact',()=>{
  const snaps=[sample(0),sample(49,{life:life-1}),sample(57,{alive:false}),sample(61,{midlife:{}}),
    sample(63),sample(93,{x:2,yaw:10}),sample(120),sample(127)];
  snaps[4].bikes=[[1,0,0,0,0,seat],[2,0,0,0,0,0]];
  const lead=gibLead(snaps,event,life);
  assert.deepEqual(lead.map(s=>s.tick),[63,93]);
  snaps[4].players[seat].x=50;
  const film=gibReplay({...source,lead},{seat,handle:'player',colors:[1,2,3]});
  const first=film.read(0);
  assert.equal(first.players[seat].x,0);
  assert.equal(first.bikes.length,1);
  assert.equal(first.players.filter(Boolean).length,1);
  assert.deepEqual(first.members.map(m=>m.handle),['player']);
  assert.ok(!first.hud && !first.actors && !first.visual && !first.scenery.members);
  assert.equal(film.read(1),first);
  const middle=film.read(334).players[seat];
  assert.ok(Math.abs(middle.x-1)<.001);
  assert.equal(middle.yaw,360);
  const near=film.read(1980).players[seat];
  assert.ok(near.x>2.98 && near.x<3);
  const hit=film.read(2000);
  assert.ok(hit.parts.some(p=>p.part==='gib-torso'));
  assert.equal(hit.players.length,0);
  assert.equal(hit.time,event.tick/HZ);
  assert.ok(Math.abs(film.read(2500).time-hit.time-.1)<1e-8);
  const loop=film.read(6167); // First 30 fps frame past the 6.15 s cut.
  assert.ok(loop.players[seat].x<.1);
  film.restart();
  assert.deepEqual(film.read(20000),first);
});

test('incoming fire travels between samples by id, without keeping the shooter',()=>{
  const a=sample(63), b=sample(93);
  a.bullets=[{id:1,x:12,y:1,z:1,owner:7},{id:2,x:4,y:3,z:2,owner:1}];
  b.bullets=[{id:2,x:0,y:1,z:0,owner:1}];
  a.rockets=[{id:3,x:8,y:0,z:0,dir:{x:-1,y:0,z:0},owner:7}];
  b.rockets=[{...a.rockets[0],x:4}];
  const film=gibReplay({...source,lead:gibLead([a,b],event,life)});
  a.rockets[0].dir.x=0;
  const frame=film.read(0);
  assert.ok(!('owner' in frame.rockets[0]));
  const middle=film.read(334);
  assert.deepEqual(middle.bullets,[{id:1,x:12,y:1,z:1},{id:2,x:2,y:2,z:1}]);
  assert.equal(middle.rockets[0].x,6);
  assert.equal(middle.rockets[0].dir.x,-1);
});

test('the draw history is bounded, holds the lead during follow-through and resets on a new clock',()=>{
  const frames=[], p=sample(0).players[seat];
  for (let n=0;n<1000;n+=2) gibSample(frames,n,p);
  assert.ok(frames.length<60 && frames[0].tick<=998-HZ*1.2);
  const oldest=frames[0];
  assert.equal(gibSample(frames,998,p),undefined);
  const hit={tick:1000};
  for(let n=1000;n<2000;n+=2) gibSample(frames,n,p,hit);
  assert.equal(frames[0],oldest);
  assert.ok(frames.at(-1).tick<=hit.tick+1.25*HZ && !frames.at(-1).at);
  gibSample(frames,2,p);
  assert.deepEqual(frames.map(f=>f.tick),[2]);
});

test('slow motion uses the sampled skin, weapon animation, flare and camera target',()=>{
  const frames=[], a=sample(63), b=sample(93,{x:2});
  const indices=new Uint32Array([0]), skin=new Float32Array([7]), flash=new Float32Array(18);
  const draw=(mesh,x)=>[mesh,x,1,2,x?-.1:.1,0,1,0];
  for(const s of [a,b]){
    const p=s.players[seat], f=gibSample(frames,s.tick,p);
    const gun=new Float32Array(18).fill(p.x);
    setSkin(gun,skin);
    f.body.push(draw({indices,skin,vertices:new Float32Array(6).fill(p.x)},p.x));
    f.gear.push(draw(gun,p.x));
    if(s===a) f.gear.push(draw(flash,0));
  }
  const after=gibSample(frames,event.tick,null,event);
  after.fx.push(draw(flash,3));
  const film=gibReplay({...source,world:{...world,frames},lead:gibLead([a,b],event,life)});
  const start=film.read(0), mid=film.read(334);
  assert.equal(start.actors[0],frames[0].body[0]);
  assert.equal(mid.shot.aim.x,1);
  assert.equal(mid.actors[0][0].indices,indices);
  assert.equal(mid.actors[0][0].vertices[0],1);
  assert.equal(mid.actors[1][0][0],1);
  assert.equal(skinOf(mid.actors[1][0]),skin);
  assert.equal(mid.actors[1][1],1);
  assert.ok(Math.abs(mid.actors[1][4])<1e-7);
  assert.equal(mid.actors[2][0],flash);
  const hit=film.read(2000);
  assert.ok(!hit.actors && hit.parts.length);
  assert.equal(hit.fx[0][0],flash);
  assert.ok(!film.read(3000).fx,'a particle cannot freeze after leaving the room');
  assert.deepEqual(film.read(334),mid);
  assert.equal(start.actors[1][0][0],0);
});

test('the real saber and its animated sweep stay with the local hand only',()=>{
  const own=[],other=[],grips=new Map(),p=sample(63).players[seat];
  const duel={holders:[1,seat],moves:[null,{at:60,name:'slash'}]};
  drawSabers((...part)=>other.push(part),duel,[null,p],p,seat,65,grips,false,(...part)=>own.push(part));
  assert.equal(other.length,1);
  assert.equal(own.length,2);
  assert.notEqual(own[0][0],other[0][0]);
  assert.ok(own[1][0].length>0);
  assert.equal(own[0][1],grips.get(seat).pose.x);
});

test('a confirmed rocket reaches its blast between packets and carries no shooter or hit list',()=>{
  const before=sample(108), dir={x:-1,y:0,z:0}, at={...event.at};
  const rocket={id:24,born:90,dir,owner:7,weaponId:'rocket-fight-0'};
  before.rockets=[{...rocket,x:9,y:.8,z:0}];
  const blast={type:'blast',id:26,seat:7,tick:120,at,rocket:{...rocket,hits:[{seat}]}};
  const log=[before,{tick:122,events:[blast,blast]}];
  const lead=gibLead(log,event,life),bursts=gibBursts(log,event.tick);
  dir.x=50; at.x=50;
  assert.deepEqual(bursts,[{tick:120,at:event.at,rocket:{id:24,born:90,dir:{x:-1,y:0,z:0}}}]);
  const film=gibReplay({...source,lead,bursts});
  film.read(0);
  const mid=film.read(500);
  assert.equal(mid.rockets[0].x,6);
  assert.equal(mid.rockets[0].weaponId,'rocket-fight-0');
  assert.equal(mid.rockets[0].born,90);
  assert.deepEqual(mid.bursts,[]);
  const lit=film.read(1500);
  assert.ok(Math.abs(lit.bursts[0].age-.1)<1e-7);
  assert.deepEqual(film.read(1500,true).bursts,[]);
  assert.deepEqual(film.read(1500),lit);
});

test('the hit starts with the live pieces, independent of other deaths, seeks and the shirt',()=>{
  const gore=new Gore({random:()=>.48});
  const p={...body,x:2.9,base:.1,z:.02};
  gore.gib({...event,seat:4,tick:40},p);
  const impact=captureImpact(gore,()=>gore.gib(event,p));
  assert.equal(impact.drops.length,70);
  assert.ok(impact.gibs.length && impact.gibs.every(g=>g.seat===seat));
  const live=gore.draws().filter(g=>g.seat===seat);
  gore.step(1/HZ,[],8,world.slab);
  const film=gibReplay({...source,world:{...world,hit:event,impact}});
  assert.deepEqual(film.read(0).parts.filter(g=>g.seat===seat),live);
  const moved=film.read(300);
  assert.deepEqual(film.read(300,true).parts,impactParts(event,body,world).parts);
  assert.deepEqual(film.read(300),moved);
  film.restart();
  assert.deepEqual(film.read(6000).parts.filter(g=>g.seat===seat),live);
});

test('the paused frame is the shirt exposure, including high-speed hits and falls',()=>{
  for(const cause of [{kind:'blast'},{kind:'shot',zone:'leg-left'},{kind:'impact'},
      {kind:'landing',heading:.3,yaw:10,up:-.6,mph:48},{kind:'blast',water:true}]) {
    const hit={...event,...cause}, fast={...body,vx:36};
    const reel=gibReplay({...source,event:hit,body:fast});
    const still=reel.read(0,true);
    assert.deepEqual(still.parts,impactParts(hit,fast,world).parts);
    assert.equal(still,reel.read(1e6,true));
    const end=reel.read(4000,false);
    assert.ok(end.parts.every(p=>Number.isFinite(p.x+p.y+p.z)));
    assert.deepEqual(reel.read(1e7,true),still);
  }
});

test('slow motion interpolates between steps and stays deterministic across stalls and seeks',()=>{
  const reel=gibReplay(source,null,{yaw:1.4,lift:.65});
  const first=reel.read(0);
  const torso=live=>live.parts.find(p=>p.part==='gib-torso');
  const second=reel.read(17,false,true);
  const next=reel.read(84,false,true);
  for(const k of ['x','y','z']) assert.ok(Math.abs(torso(second)[k]-
    (.8*torso(first)[k]+.2*torso(next)[k]))<1e-7);
  assert.notEqual(torso(first).x,torso(second).x);
  assert.ok(reel.read(86400000).parts.length);
  assert.deepEqual(reel.read(17,false,true),second);
});

test('stale scenery cannot become a film and a film cannot become a print',()=>{
  for(const wrong of [{room:'elsewhere'},{life:2},{seat:1},{parts:[]}])
    assert.equal(gibReplay({...source,world:{...world,...wrong}}),null);
  assert.equal(gibReplay({...source,event:{...event,seat:3}}),null);
  const display=gibDisplay({register(){}});
  const film=gibReplay(source);
  display.film(source,film);
  const card=display.frame;
  assert.ok(!card.printable);
  display.clear();
  display.enter(card,0,'shop');
  assert.equal(display.frame.reel,film);
  assert.equal(display.frame.seat,0);
  assert.equal(film.read(200).parts[0].seat,seat);
  display.clear();
  assert.ok(!display.hall(0,life+1,'shop','air').reel);
});

test('the wall only plays in view and leaves shop targets alone',()=>{
  const p=new Projector(), body={x:0,y:1.7,z:11.65-shopCentre};
  const frame={kind:'air',meshes:samples(),hits:[]};
  p.draw=()=>{};
  p.camera(body,{...body,z:body.z+1},16/10);
  let draws=0;
  const play=(film,now,still,aspect)=>{
    draws++;
    assert.equal(film,frame.reel);
    assert.equal(now,3);
    assert.ok(still && aspect>2);
    return false;
  };
  const draw=()=>drawShop(p,body,frame,null,3,true,play);
  draw();
  assert.equal(draws,0);
  const hits=frame.hits.slice();
  frame.reel=gibReplay(source);
  draw();
  assert.equal(draws,1);
  assert.ok(frame.screenHit.left<0 && frame.screenHit.right>0);
  assert.deepEqual(frame.hits,hits);
  p.camera(body,{...body,z:body.z-1},16/10);
  draw();
  assert.equal(draws,1);
  assert.equal(frame.screenHit,null);
});

test('a live, sticky hit is replayed sticky: strings, bubbles and bleeding, and never on the shirt',()=>{
  const gore=new Gore({sticky:true,random:()=>.48}), p={...body,x:2.9,base:.1,z:.02};
  gore.gib({...event,seat:4,tick:40},p);
  const others=new Set([...gore.sticky.strings,...gore.sticky.bubbles]);
  const impact=captureImpact(gore,()=>gore.gib(event,p));
  assert.ok(impact.sticky.strings.length && impact.sticky.strings.length===gore.sticky.strings.filter(s=>!others.has(s)).length);
  const film=gibReplay({...source,world:{...world,hit:event,impact}});
  const first=film.read(0);
  assert.ok(first.gore.sticky);
  let wet=0,bubbles=0,drops=0;
  for (let ms=0;ms<6000;ms+=50) {
    const live=film.read(ms);
    if (!live.gore) continue;
    const {fields}=gooFields(live.gore,live.shot.eye);
    wet=Math.max(wet,fields.length); bubbles=Math.max(bubbles,live.gore.sticky.bubbles.length); drops=Math.max(drops,live.gore.drops.length);
    assert.ok(live.parts.every(g=>Number.isFinite(g.x+g.y+g.z)));
  }
  assert.ok(wet>4 && bubbles>0 && drops>70,`${wet} fields, ${bubbles} bubbles, ${drops} drops`);
  assert.equal(film.read(300,true).gore,undefined);
  assert.deepEqual(film.read(300,true).parts,impactParts(event,body,world).parts);
});

test('the wet of a frame is kept in numbers and comes back the same, or as round shapes',()=>{
  const gore=new Gore({sticky:true,random:()=>.48});
  gore.gib(event,{...body,x:2.9,base:.1,z:.02});
  for (let i=0;i<60;i++) gore.step(1/HZ,[],8,world.slab);
  const {fields}=gooFields(gore,{x:0,y:2,z:4}), kept=packGoo(fields), back=unpackGoo(kept);
  assert.equal(back.length,fields.length);
  assert.ok(kept.goo.byteLength<48*1024);
  for (const [i,f] of fields.entries()) {
    assert.equal(back[i].material,f.material);
    assert.ok(Math.abs(back[i].blend-f.blend)<1e-6);
    for (const [j,b] of f.balls.entries()) {
      const q=back[i].balls[j];
      for (const k of [0,1,2]) { assert.ok(Math.abs(q.center[k]-b.center[k])<1e-4); assert.ok(Math.abs(q.color[k]-b.color[k])<1e-3); }
      assert.ok(Math.abs(q.radius-b.radius)<1e-5); assert.equal(!!q.flat,!!b.flat);
    }
  }
  const shapes=gooShapes(back);
  assert.equal(packedShapes(kept),packedShapes(kept));
  assert.deepEqual(packedShapes(kept),shapes);
  assert.ok(shapes.length && shapes.length%18===0 && shapes.every(Number.isFinite));
  // Every side faces out: its winding is that of the other models.
  const [ax,ay,az,,,,bx,by,bz,,,,cx,cy,cz]=shapes, first=back.flatMap(f=>f.balls.filter(b=>!b.flat || f.material==='bubble' && b.radius>.03))[0].center;
  const n=[(by-ay)*(cz-az)-(bz-az)*(cy-ay),(bz-az)*(cx-ax)-(bx-ax)*(cz-az),(bx-ax)*(cy-ay)-(by-ay)*(cx-ax)];
  assert.ok(n[0]*(ax-first[0])+n[1]*(ay-first[1])+n[2]*(az-first[2])>0);
});
