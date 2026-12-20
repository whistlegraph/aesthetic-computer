import test from 'node:test';
import assert from 'node:assert/strict';
import { walkBoxes } from '../bowl-walk.mjs';
import { Match } from '../match.mjs';
import { CFG, DT, PAX_PULL_TICKS, move, slabOf, spawn, STAGE_HALF as half } from '../world.mjs';
import { bowlHeight, footing, strideScale } from '../skate-bowl.mjs';
import { deckFeel, voyage } from '../bowl-ship.mjs';
import { ANKLE, LEG, newRig, stepRig, standOf } from '../gait.mjs';

const walls = [{...slabOf(half),round:half,ship:true}];
const at = z => ({...spawn(0),x:0,y:bowlHeight(0,z,half)+CFG.eyeHeight,z,onGround:true,yaw:0});
const step = (p,fwd=1,sea) => move(p,{yaw:0,pitch:0,fwd,right:0,buttons:0},[],0,walls,false,null,half,null,null,sea);

test('the grounded stride responds to the grade along the path and the moving deck',()=>{
  const bank=footing(0,12,half);
  assert.equal(strideScale(bank,1,0),1);
  assert.ok(strideScale(bank,0,1)<.6);
  assert.ok(strideScale(bank,0,-1)>strideScale(bank,0,1));
  assert.ok(step(at(11),-1).vz < step(at(0),-1).vz);
  assert.ok(step(at(12),1).vz < step(at(0),1).vz);
  assert.notEqual(step(at(0),1,1).vz,step(at(0),1,8).vz);
  assert.equal(step(at(0),0,1).vz,0);
  // In the air the stride is not a climb: over the bank it is the stride over the flat. What the sea changes there is the fall itself, by the deck's own pull (bowl-ship.mjs deckFeel, 2026-12-20; before it an airborne body felt no sea, and this line held the two seas equal).
  const air={...at(12),onGround:false,vy:3};
  assert.equal(step(air,1).vz,step({...at(0),onGround:false,vy:3},1).vz);
  for (const sea of [1,8]) assert.equal(step(air,0,sea).vz,deckFeel(voyage(sea),0,12).z*CFG.gravity*DT);
  assert.notEqual(step(air,0,1).vz,step(air,0,8).vz);
});

test('a full-speed approach slows into a climb, crests and follows the bank back down',()=>{
  let p=at(9), ticks=0;
  for(;p.z<13.65 && ticks<180;ticks++){
    const q=step(p);
    assert.ok(q.onGround && q.z>p.z && q.y>=p.y && q.y-p.y<.12);
    assert.ok(Math.abs(q.y-CFG.eyeHeight-bowlHeight(0,q.z,half))<1e-6);
    p=q;
  }
  assert.ok(ticks>75 && ticks<150);
  for(let i=0;i<120 && p.z>10;i++){
    p=step(p,-1);
    assert.ok(p.onGround);
  }
  assert.ok(p.z<=10);
});

test('entering the wall at speed from the flat rim keeps a bounded descent',()=>{
  let p={...at(13.98),vz:-10};
  for(let i=0;i<18;i++) {
    const q=step(p,-1);
    assert.ok(q.z < p.z && q.onGround && p.y-q.y <= CFG.runSpeed*1.5*DT + 1e-6);
    p=q;
  }
});

test('feet on a traverse find separate heights with full-length thigh and shin',()=>{
  const p={...at(12.1),yaw:90}, bank=footing(p.x,p.z,half), rig=newRig(p,0);
  const length=(a,b)=>Math.hypot(...a.map((n,i)=>n-b[i]));
  for(let i=0;i<35;i++){
    stepRig(rig,p,i*16,bank);
    const {legs}=standOf(rig,p,p.y-CFG.eyeHeight,i*16);
    for(const leg of legs) {
      assert.ok(Math.abs(length(leg.hip,leg.knee)-LEG[0])<1e-6);
      assert.ok(Math.abs(length(leg.knee,leg.ankle)-LEG[1])<1e-6);
      if(!leg.down) continue;
      const [x,y,z]=leg.ankle;
      assert.ok(Math.abs(y-ANKLE-bowlHeight(x,z,half))<.001);
      assert.ok(Math.abs(leg.roll)>.4);
    }
    assert.ok(Math.abs(legs[0].ankle[1]-legs[1].ankle[1])>.12);
  }
  assert.ok(Math.abs(rig.tilt)>.05);
});

test('an attached wrist goes dark on death and returns with the next life',()=>{
  const m=new Match(), a=m.join(), b=m.join();
  m.setWalls(walls);
  const life=m.seats[a].player.life;
  assert.equal(m.hasWrist(a),true);
  m.damage(a,1000,b);
  assert.equal(m.hasWrist(a),false);
  assert.equal(m.snapshot().players[a].wrist,false);
  assert.equal(m.snapshot().players[b].wrist,true);
  m.input(a,[{seq:1,yaw:0,pitch:0,fwd:0,right:0,raxRadio:82}]);
  m.step();
  assert.ok(!m.snapshot().players[a].raxRadio);
  assert.equal(m.hasWrist(a),false);
  m.tick=m.seats[a].player.respawnAt-1;
  m.input(a,[{seq:2,yaw:0,pitch:0,fwd:0,right:0}]);
  m.step();
  const reborn=m.snapshot().players[a];
  assert.equal(reborn.life,life+1);
  assert.equal(reborn.wrist,true);
  assert.equal(m.seats[a].player.wrist,true);
  m.leave(a);
  assert.equal(m.hasWrist(a),false);
});

test('the optional wrist belongs to one wearer until dropped and has a pickup cooldown',()=>{
  const m=new Match(), a=m.join(), b=m.join();
  m.wristMode='off';
  m.setObjects([]);
  assert.equal(m.snapshot().players[a].wrist,false);
  assert.equal(m.items.has('bowl-wrist'),false);
  m.wristMode='pickup';
  m.random=()=>0;
  m.washWrist(10);
  m.driftAshore(8);
  Object.assign(m.items.get('bowl-wrist'),{x:4,z:4,y:0});
  Object.assign(m.seats[a].player,{x:4,z:4,onGround:true});
  m.step();
  assert.equal(m.snapshot().players[a].wrist,true);
  assert.equal(m.snapshot().players[b].wrist,false);
  assert.equal(m.held(a),null);
  m.seats[a].player.raxRadio=82;
  m.setObjects([]);
  assert.equal(m.snapshot().items.find(i=>i.kind==='wrist').wearer,a);
  m.input(a,[{seq:1,yaw:0,pitch:0,fwd:0,right:0,drop:true}]);
  m.step();
  assert.ok(m.hasWrist(a) && m.seats[a].player.paxPull);
  for(let i=0;i<PAX_PULL_TICKS;i++) m.step();
  assert.ok(!m.seats[a].player.paxPull);
  const item=m.items.get('bowl-wrist');
  assert.equal(m.hasWrist(a),false);
  assert.equal(m.seats[a].player.raxRadio,undefined);
  Object.assign(item,{x:4,y:0,z:4,vx:0,vy:0,vz:0});
  m.step();
  assert.equal(item.wearer,-1);
  m.tick += 120;
  m.stepItems();
  assert.equal(item.wearer,-1, 'standing still does not reclaim the dropped wrist');
  Object.assign(m.seats[b].player,{x:4,z:4,onGround:true});
  m.step();
  assert.equal(item.wearer,b);
  m.seats[b].player.alive=false;
  assert.equal(m.hasWrist(b),false);
  m.stepItems();
  assert.equal(item.wearer,-1);
});

test('the bowl starts empty and a wash can bring one wearable, never a second',()=>{
  const m=new Match(), a=m.join();
  m.wristMode='pickup';
  m.setObjects([]);
  assert.equal(m.items.size,0);
  m.random=()=>.9;
  m.washWrist(10);
  assert.equal(m.items.size,0);
  m.random=()=>0;
  m.washWrist(70);
  m.driftAshore(1);
  const item=m.items.get('bowl-wrist');
  assert.ok(item.drifting && Math.hypot(item.x,item.z)>5);
  m.driftAshore(8);
  assert.ok(!item.drifting);
  m.setWalls([...walls,...walkBoxes()]);
  Object.assign(m.seats[a].player,{x:item.x,z:item.z,y:item.y+CFG.eyeHeight,swimming:false,onGround:true});
  m.stepItems();
  assert.ok(m.hasWrist(a));
  m.washWrist(130);
  assert.equal(m.items.size,1);
  assert.equal(item.wearer,a);
  m.leave(a);
  m.random=()=>.8;
  m.washWrist(190);
  assert.equal(m.items.size,0);
});
