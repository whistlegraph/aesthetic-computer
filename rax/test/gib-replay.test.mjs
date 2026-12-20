import test from 'node:test';
import assert from 'node:assert/strict';
import { gibLead, gibReplay } from '../gib-replay.mjs';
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
