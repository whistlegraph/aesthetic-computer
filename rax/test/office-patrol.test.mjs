import test from 'node:test';
import assert from 'node:assert/strict';

// Match the physical chamber on the production round roof.
const runner = process.env.NODE_TEST_CONTEXT;
delete process.env.NODE_TEST_CONTEXT;
const {CFG,HZ,STAGE,STAGE_HALF,TOWER_OFFICE,bodyBox,roofBoxes} = await import('../world.mjs');
if (runner !== undefined) process.env.NODE_TEST_CONTEXT = runner;
const {Match} = await import('../match.mjs');
const {command} = await import('../net.mjs');
const eye = TOWER_OFFICE.floor + CFG.eyeHeight;
const forward = {x:0,y:0,z:1};
function setup(mode = 'practice') {
  const m = new Match();
  m.half = STAGE_HALF;
  m.stageChanged = () => m.setWalls(roofBoxes(STAGE_HALF, STAGE, m.stageScheme));
  m.setStageScheme(mode);
  return m;
}
function stand(m,seat,x,y,z) {
  Object.assign(m.seats[seat].player, {x,y,z,yaw:0,pitch:0,vx:0,vy:0,vz:0,onGround:true});
}
function ticks(m,n) { for (let i=0;i<n;i++) m.step(); }
function place(s,x,z) { Object.assign(s,{x,z}); s.box=bodyBox(s); }

test('patrol starts at entry, shares one run, and rearms only after the last visitor leaves', () => {
  const m=setup(), a=m.join(), b=m.join();
  m.watchers=[{eye:'spectator',x:0,y:eye,z:0}];
  stand(m,a,0,eye,TOWER_OFFICE.stairZ);
  m.step();
  assert.equal(m.snapshot().officePatrol,undefined);
  stand(m,a,0,eye,-8);
  m.step();
  const started = m.snapshot().officePatrol;
  assert.equal(started.phase,'active');
  assert.deepEqual(started.participants,[a]);
  assert.equal(started.soldiers.length,3);
  stand(m,b,0,eye,-7);
  m.step();
  const joined = m.snapshot().officePatrol;
  assert.deepEqual(joined.participants,[a,b]);
  assert.deepEqual(joined.soldiers.map(s=>s.id), started.soldiers.map(s=>s.id));
  assert.deepEqual(started.participants,[a]);
  m.seats[b].player.health=36;
  m.leave(a);
  assert.equal(m.seats[b].player.health,36);
  assert.deepEqual(m.snapshot().officePatrol.participants,[b]);
  stand(m,b,0,eye,TOWER_OFFICE.stairZ);
  m.step();
  assert.equal(m.snapshot().officePatrol,undefined);
  stand(m,b,0,eye,-8);
  m.step();
  assert.equal(m.snapshot().officePatrol.run,started.run+1);
});

test('a participant can finish a patrol with bare-hand input and real shots behind cover are blocked', () => {
  const m=setup('tower-trampoline'), a=m.join(), outsider=m.join();
  stand(m,a,0,eye,0);
  m.step();
  const state=m.officePatrol, target=state.soldiers[0], seat=m.seats[a];
  place(target,0,.9);
  assert(command({seq:1,fwd:0,right:0,yaw:0,pitch:0,use:true,lock:'soldier:'+target.id}).lock);
  assert(m.lockAim('soldier:'+target.id,seat.player,forward,seat.player,Infinity));
  assert.equal(m.lockAim('soldier:'+target.id,m.seats[outsider].player,forward,seat.player,Infinity),null);
  m.input(a,[{seq:1,fwd:0,right:0,punch:1,yaw:0,pitch:0}]);
  ticks(m,1+Math.round(HZ*.1));
  assert.equal(target.hp,2);
  assert(m.events.some(e=>e.type==='soldierHit' && e.attacker===a));
  assert(m.events.some(e=>e.type==='punchHit'));
  const under={x:0,y:eye-.3,z:0};
  m.railShot({...under,z:.45}, forward, outsider);
  assert.equal(target.hp,2);
  place(target,7,.4);
  const deskHeight=TOWER_OFFICE.floor+.76;
  m.railShot({x:7,y:deskHeight,z:-5},forward,a);
  assert.equal(target.hp,2);
  for (const soldier of [...state.soldiers]) {
    place(soldier,0,1.5);
    for (let i=0;i<soldier.max;i++) m.railShot(under,forward,a);
  }
  assert.equal(m.snapshot().officePatrol.phase,'cleared');
  assert.deepEqual(state.soldiers,[]);
  assert.equal(seat.kills,3);
  assert.equal(m.events.filter(e=>e.type==='officeClear').length,1);
  ticks(m,20);
  assert.equal(state.run,1);
  assert.equal(state.phase,'cleared');
});

test('the rooftop can change schemes without moving visitors, and heads and soldier strikes stay on their floors', () => {
  const m=setup(), a=m.join(), b=m.join();
  stand(m,a,0,eye,0); stand(m,b,1,eye,0);
  m.step();
  const run=m.officePatrol.run;
  for (const mode of ['tower-trampoline','flying-heads']) {
    m.setStageScheme(mode);
    assert.deepEqual([m.seats[a].player.y,m.seats[b].player.y],[eye,eye]);
    m.step();
    assert.equal(m.officePatrol.run,run);
  }
  m.openingWaveAt=m.tick;
  m.step();
  assert.equal(m.stageScheme,'flying-heads');
  assert.equal(m.wave,0);
  stand(m,b,0,CFG.eyeHeight,2);
  m.step();
  assert.equal(m.wave,1);
  for (const soldier of m.officePatrol.soldiers) {
    place(soldier,0,.7);
    soldier.ready=m.tick;
  }
  m.seats[a].player.health=18;
  m.step();
  assert.equal(m.seats[a].player.alive,false);
  assert.equal(m.seats[b].player.health,100);
  assert.equal(m.snapshot().officePatrol,undefined);
  assert(m.events.some(e=>e.type==='soldierStrike' && e.seat===a));
});

test('a gun carried downstairs can fire between rooftop waves and the round survives a roof change', () => {
  const m=setup('flying-heads'), a=m.join();
  stand(m,a,0,eye,-4);
  m.step();
  const soldier=m.officePatrol.soldiers[0];
  place(soldier,0,5);
  m.setObjects([{id:'test-gun',item:'shoot',x:0,z:0}]);
  m.items.get('test-gun').holder=a;
  assert(m.gunSafe);
  m.input(a,[{seq:1,fwd:0,right:0,pitch:0,yaw:0,use:true,lock:'soldier:'+soldier.id}]);
  m.step();
  assert.equal(m.bullets.length,1);
  m.setStageScheme('practice');
  assert.equal(m.bullets.length,1);
  ticks(m,HZ/2);
  assert.equal(soldier.hp,2);
});
