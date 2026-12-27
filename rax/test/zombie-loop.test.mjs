import test from 'node:test';
import assert from 'node:assert/strict';
import { FOUNDRY } from '../partitions.mjs';
import { battlefield, fieldSpawn, FOUNDRY_MAT } from '../battlefields.mjs';
import { HALLS } from '../zombie-loop.mjs';
import { drawZombieGates, fieldModel, foundryLight } from '../battlefield-art.mjs';
import { CFG, HZ, MAX_PLAYERS, STAGE, halfOf, move, roofBoxes, spawn, surfaceHit } from '../world.mjs';
import { Trampoline } from '../trampoline.mjs';
import { Match } from '../match.mjs';
import { rackFor } from '../armory.mjs';
import { ZombieWaves } from '../zombie-waves.mjs';
import { survivalObjective } from '../zombie-art.mjs';
import { canStep, windowFrame } from '../window-view.mjs';
import { homeWindow } from '../bowl-windows.mjs';

const room='foundry-zombies', court=battlefield(room);
function game(count=1) {
  const m=new Match();
  m.half=halfOf(room);
  m.setWalls(roofBoxes(m.half,room));
  m.survival=new ZombieWaves(court);
  m.spawnAt=seat=>fieldSpawn(m.survival.field,seat,CFG.eyeHeight);
  m.trampoline=new Trampoline([],FOUNDRY_MAT);
  m.setObjects(rackFor(room));
  for (let i=0;i<count;i++) m.join();
  m.step();
  return m;
}
const body=(m,seat=0)=>m.seats[seat].player;
const exit=w=>w.field.gates.find(g=>g.wave===w.wave+1);
function before(gate,back=1.6) {
  return {x:gate.x-gate.dx*back,z:gate.z-gate.dz*back,y:CFG.eyeHeight,vx:0,vy:0,vz:0,onGround:true,
    yaw:Math.atan2(gate.dx,gate.dz)*180/Math.PI,pitch:0};
}
// The same walk the server and the page run, straight at the door.
function walkAt(m,gate) {
  const from=before(gate);
  let p={...spawn(0),...from};
  for (let i=0;i<40;i++) p=move(p,{seq:i,yaw:from.yaw,pitch:0,fwd:1,right:0,buttons:0},[],i/HZ,m.walls,false,null,m.half);
  return p;
}
const shot=(m,gate)=>surfaceHit(before(gate),{x:gate.dx,y:0,z:gate.dz},3,[],0,m.half,null,m.slab);
const clear=m=>{ m.survival.foes.length=0; m.survival.step(m); };
const until=(m,phase,most=10*HZ)=>{ for (let i=0;i<most && m.survival.phase!==phase;i++) m.step(); assert.equal(m.survival.phase,phase); };

test('a run goes through five rooms and home, each door opening ahead and shutting behind',()=>{
  const m=game(), w=m.survival, names=[];
  for (let wave=1;wave<=5;wave++) {
    until(m,'fight');
    assert.equal(w.wave,wave);
    assert.equal(w.field.open,false);
    assert.equal(m.slab,w.field.slab);
    assert.equal(m.half,halfOf(room,w.snapshot().space));
    // Shut in: every way out stops a body and a shot, and every foe can come.
    for (const g of w.field.gates) {
      assert.ok(Math.abs(shot(m,g).t-1.6)<.001,g.name);
      assert.ok(!g.open);
    }
    assert.ok(w.foes.length && w.foes.every(z=>w.field.through(z)),'a foe outside the room on wave '+wave);
    assert.ok(w.paths.parent.every(id=>id>=0),'unreachable floor on wave '+wave);
    clear(m);
    assert.equal(w.phase,'break');
    const g=exit(w);
    names.push(g.name);
    assert.ok(g.open);
    assert.equal(shot(m,g),null,g.name+' blocks a shot');
    for (let i=0;i<8*HZ;i++) m.step(); // nobody is hurried before the first is through
    assert.equal(w.field.open,true);
    const card=survivalObjective(w.snapshot(),m.tick,body(m),w.field);
    assert.ok(card.action.includes(g.home ? 'yard' : g.name) && card.action.includes(g.side));
    const p=walkAt(m,g);
    assert.ok(p.onGround && Math.abs(p.y-CFG.eyeHeight)<.001);
    assert.ok(w.field.through(p),'walked to '+p.x+','+p.z);
    Object.assign(body(m),{x:p.x,y:p.y,z:p.z,vx:0,vy:0,vz:0});
    w.step(m);
    assert.equal(w.field.open,false);
    const behind=w.field.gates.filter(g=>g.shut);
    assert.ok(behind.length);
    for (const b of behind) assert.ok(shot(m,b),'the door behind leaks');
  }
  assert.deepEqual(names,[...HALLS,'Yard']);
  assert.equal(w.phase,'won');
  assert.equal(m.half,FOUNDRY.half);
});

test('the winners stay in the yard until they leave by the south window, or a minute is up',()=>{
  const m=game(), w=m.survival;
  w.wave=4;
  w.start(m,[body(m)]);
  Object.assign(body(m),fieldSpawn(w.field,0,CFG.eyeHeight));
  clear(m);
  Object.assign(body(m),walkAt(m,exit(w)));
  m.step();
  assert.equal(w.phase,'won');
  assert.equal(m.fieldReturnAt,0);
  assert.equal(w.ended,false);
  const seat=0, home=homeWindow(room), r={key:room,match:m};
  assert.match(survivalObjective(w.snapshot(),m.tick,body(m),w.field).action,/South window/);
  Object.assign(body(m),{x:home.home.x,z:home.home.z+1.5,y:CFG.eyeHeight});
  assert.ok(canStep(r,seat,home));
  const end=w.until;
  assert.equal(end-m.tick,60*HZ);
  while (m.tick<end-1) m.step();
  assert.equal(m.fieldReturnAt,0);
  m.step();
  assert.equal(m.fieldReturnAt,end);
  m.leave(0);
  assert.equal(w.phase,'ready');
  assert.equal(w.snapshot().space,1);
  assert.equal(m.fieldReturnAt,0);
});

test('a door waits for the living team, then brings in whoever is late',()=>{
  const m=game(3), w=m.survival;
  w.start(m,[0,1,2].map(i=>body(m,i)));
  clear(m);
  const g=exit(w), inside=walkAt(m,g);
  Object.assign(body(m,0),{x:inside.x,z:inside.z,y:inside.y});
  m.step();
  assert.equal(w.field.open,true);
  const run=w.snapshot();
  assert.equal(run.waiting,2);
  assert.match(survivalObjective(run,m.tick,body(m,0),w.field).action,/Waiting for 2/);
  assert.match(survivalObjective(run,m.tick,body(m,1),w.field).action,/Forge/);
  // One dies on the way. They come back on the far side of the door.
  m.damage(1,100,-1);
  for (let i=0;i<2*HZ;i++) m.step();
  assert.ok(body(m,1).alive && w.field.through(body(m,1)));
  assert.equal(w.snapshot().waiting,1);
  while (m.tick<w.until-1) m.step();
  assert.equal(w.field.open,true);
  m.step();
  assert.equal(w.field.open,false);
  assert.ok([0,1,2].every(i=>w.field.through(body(m,i))));
  until(m,'fight');
  for (let i=0;i<HZ;i++) m.step();
  assert.ok([0,1,2].every(i=>body(m,i).y>1),'nobody fell');
});

test('guns go round with the team, and a late arrival is armed in the right room',()=>{
  const m=game(), w=m.survival, held=m.held(0);
  assert.ok(held);
  for (const wave of [2,3,4,5]) {
    w.wave=wave-1;
    w.start(m,[body(m)]);
    Object.assign(body(m),fieldSpawn(w.field,0,CFG.eyeHeight));
    assert.equal(held.holder,0);
    for (const it of m.items.values()) if (it.holder<0) assert.ok(w.field.through(it),it.id+' left behind');
    // A fresh list from the store puts no gun back in the yard.
    m.setObjects(rackFor(room));
    for (const it of m.items.values()) if (it.holder<0) assert.ok(w.field.through(it));
  }
  const seat=m.join();
  for (let i=0;i<HZ/2;i++) m.step();
  assert.ok(w.field.through(body(m,seat)) && m.held(seat)?.ammo>0);
  m.damage(seat,100,-1);
  for (let i=0;i<1.5*HZ;i++) m.step();
  assert.ok(body(m,seat).alive && w.field.through(body(m,seat)) && m.held(seat));
});

test('each hall has 16 clear places to stand, and foes reach a player at all of them',()=>{
  const shapes=new Set();
  for (let wave=2;wave<=5;wave++) {
    const m=game(MAX_PLAYERS), w=m.survival, field=battlefield(room,2*wave-1);
    assert.equal(field.starts.length,MAX_PLAYERS);
    w.wave=wave-1;
    w.start(m,[body(m)]);
    for (let seat=0;seat<MAX_PLAYERS;seat++) {
      const at=fieldSpawn(field,seat,CFG.eyeHeight);
      let p={...spawn(0),...at};
      for (let i=0;i<HZ/2;i++) p=move(p,{seq:i,yaw:0,pitch:0,fwd:0,right:0,buttons:0},[],i/HZ,m.walls,false,null,m.half);
      assert.ok(p.onGround && Math.hypot(p.x-at.x,p.z-at.z)<.01 && Math.abs(p.y-CFG.eyeHeight)<.001);
      Object.assign(body(m),at,{alive:true,health:100});
      w.wave=wave-1; w.foes=[]; w.start(m,[body(m)]);
      assert.ok(w.foes.every(z=>Math.hypot(z.x-at.x,z.z-at.z)>4));
      for (let j=0;j<HZ*45 && w.foes.length;j++) {
        m.tick++;
        w.paths.aim([body(m)]);
        for (const z of w.foes) w.pursue(m,z,[body(m)]);
        w.foes=w.foes.filter(z=>!z.wind);
      }
      assert.equal(w.foes.length,0,field.gates[0].name+' has a blocked path to '+at.x+','+at.z);
    }
    shapes.add(JSON.stringify(field.boxes.filter(b=>!['wall','floor'].includes(b.field)).map(b=>[b.field,b.yMax])));
  }
  assert.equal(shapes.size,4,'every hall has a layout of its own');
});

test('the hill in the Mill is walked over from either end, and the Forge has a low roof',()=>{
  const field=battlefield(room,7);
  for (const [a,face] of [[-9,1],[24,-1]]) {
    // (k = 2: along is -x and out is -z. The marker on the top is passed to one side.)
    let p={...spawn(0),x:-a,z:-25,y:CFG.eyeHeight,yaw:-90*face}, top=0;
    for (let i=0;i<9*HZ;i++) {
      p=move(p,{seq:i,yaw:-90*face,pitch:0,fwd:1,right:0,buttons:0},[],i/HZ,field.boxes,false,null,field.half);
      top=Math.max(top,p.y);
    }
    assert.ok(Math.abs(top-CFG.eyeHeight-3.6)<.02,'climbed to '+top);
    assert.ok(Math.abs(p.y-CFG.eyeHeight)<.02 && (-p.x-7)*face>13,'came down at '+p.x+','+p.y);
  }
  const roof=battlefield(room,3).boxes.filter(b=>b.field==='ceiling');
  assert.ok(roof.length===1 && roof[0].yMin===4.6);
});

test('no gap opens between two rooms of different depths',()=>{
  for (let space=2;space<=10;space+=2) {
    const field=battlefield(room,space), walls=field.boxes.filter(b=>b.field==='wall'), floors=field.boxes.filter(b=>b.field==='floor');
    const over=(b,x,z)=>x>=b.xMin && x<=b.xMax && z>=b.zMin && z<=b.zMax;
    // Flood the floor at chest height from the first start: it never reaches an edge.
    const seen=new Set(), n=2*field.half*4, start=field.starts[0], queue=[[Math.round((start.x+field.half)*4),Math.round((start.z+field.half)*4)]];
    while (queue.length) {
      const [i,j]=queue.pop(), key=i*1000+j, x=i/4-field.half, z=j/4-field.half;
      if (seen.has(key) || walls.some(b=>b.yMin<1 && over(b,x,z))) continue;
      seen.add(key);
      assert.ok(i>0 && j>0 && i<n && j<n && floors.some(b=>over(b,x,z)),'space '+space+' is open at '+x+','+z);
      queue.push([i+1,j],[i-1,j],[i,j+1],[i,j-1]);
    }
  }
});

test('every hall has a sky and a set of colours of its own',()=>{
  const fields=[3,5,7,9].map(space=>battlefield(room,space));
  assert.equal(new Set([court,...fields].map(f=>f.sun)).size,5);
  assert.equal(battlefield(room,1).weather,court.weather);
  assert.ok(fields.every(f=>f.weather.rain===0));
});

test('all eleven spaces draw finite shapes and light',()=>{
  for (let space=1;space<=11;space++) {
    const field=battlefield(room,space);
    assert.equal(field.space,space);
    assert.equal(battlefield(room,space),field);
    assert.ok(fieldModel(field).every(Number.isFinite));
    let n=0;
    const lights={line:(a,b,...r)=>assert.ok([...a,...b].every(Number.isFinite)),glint(){},beam(){}};
    drawZombieGates((mesh,...pose)=>{ n++; assert.ok(mesh.length && mesh.every(Number.isFinite) && pose.every(Number.isFinite)); },field,lights);
    foundryLight(field,lights);
    assert.ok(n>=2);
  }
  assert.equal(battlefield(FOUNDRY.key,5),battlefield(FOUNDRY.key));
  assert.equal(battlefield(room,99).space,11);
});

test('the bowl window always looks into the yard, and a full run can be won with ordinary shots',()=>{
  const m=game(), w=m.survival;
  w.wave=2; w.start(m,[body(m)]);
  const frame=windowFrame({key:room,match:m,members:[]},homeWindow(room),false,{x:0,y:1.7,z:0});
  assert.equal(frame.survival.space,1);
  m.leave(0); m.join();
  for (let i=0;i<240*HZ && !['won','lost'].includes(w.phase);i++) {
    const p=body(m), gun=m.held(0);
    if (p.alive && w.field.open) Object.assign(p,walkAt(m,exit(w)),{life:p.life,seat:p.seat});
    else if (p.alive && gun && m.tick>=gun.ready) {
      let aim, nearest=Infinity;
      for (const z of w.foes) {
        const x=z.x-p.x,y=z.y-p.y,dz=z.z-p.z,d=Math.hypot(x,y,dz);
        if (d>=nearest || surfaceHit(p,{x:x/d,y:y/d,z:dz/d},d,m.objects,m.tick/HZ,m.half,null,m.slab)) continue;
        nearest=d; aim={yaw:Math.atan2(x,dz)*180/Math.PI,pitch:Math.atan2(y,Math.hypot(x,dz))*180/Math.PI};
      }
      if (aim) m.fireGun(Object.assign(p,aim),gun,{});
    }
    m.step();
  }
  assert.equal(w.phase,'won');
  assert.equal(w.kills,40);
});
