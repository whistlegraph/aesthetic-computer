import test from 'node:test';
import assert from 'node:assert/strict';

// Use the real Origin court, with the curved bank and the tide.
const context=process.env.NODE_TEST_CONTEXT;
delete process.env.NODE_TEST_CONTEXT;
const { Match, ROCKET_CLIP, ROCKET_SECONDS } = await import('../match.mjs');
const { CFG, HZ, STAGE_HALF, STAGE, SCHEME_LEAD, SCHEME_IDLE, roofBoxes } = await import('../world.mjs');
const { ROCKET_BUTTON, rackApproach, atRack, saberFor, duelState, launchers, isLauncher } = await import('../raxette.mjs');
const { DuelPlayback, canPlayDuel } = await import('../raxette-playback.mjs');
const { duelObjective } = await import('../scheme-line.mjs');
const { Room } = await import('../room.mjs');
const { roxState, roxDisplay } = await import('../rox-model.mjs');
if (context !== undefined) process.env.NODE_TEST_CONTEXT=context;

function court(count=3) {
  const m=new Match();
  m.half=STAGE_HALF;
  m.now=()=>Date.UTC(2026,11,13);
  m.setWalls(roofBoxes(STAGE_HALF,STAGE));
  m.setStageScheme('practice');
  for (let i=0;i<count;i++) Object.assign(m.seats[m.join()].player,{
    ...rackApproach(i,'rocket'),y:CFG.eyeHeight,onGround:true,skyEntry:false,vx:0,vy:0,vz:0,health:54});
  return m;
}
const take=(m,id)=>m.pressStone('rocket',id,m.bowlTurn);
const press=(m,id=0,extra={})=>m.useItem(m.seats[id],{use:true,...extra});
function fight() {
  const m=court();
  assert.ok(take(m,0) && take(m,1));
  for (let n=0;n<SCHEME_LEAD;n++) m.step();
  return m;
}
function clear(m) {
  assert.ok(![...m.items.keys()].some(isLauncher));
  assert.ok(!m.rockets.some(r=>isLauncher(r.weaponId)));
  assert.deepEqual(m.duel.holders,[null,null]);
  assert.equal(m.bowlScheme,null);
}

test('both automatic approaches can reach the stone even if the walk stops .35 m short',()=>{
  const m=court(2);
  for (const s of m.seats.filter(Boolean)) {
    const p=s.player, dx=p.x-ROCKET_BUTTON.x, dz=p.z-ROCKET_BUTTON.z;
    const margin=.35/Math.hypot(dx,dz);
    assert.ok(atRack({...p,x:p.x+dx*margin,z:p.z+dz*margin},ROCKET_BUTTON));
  }
});

test('only a free hand in reach can reserve the rocket stone, and X releases its turn',()=>{
  const m=court(), p=m.seats[0].player, turn=m.bowlTurn;
  assert.ok(atRack(p,ROCKET_BUTTON));
  for (const mod of [{x:0},{y:16},{boat:true},{frozen:true},{bike:true},{skyEntry:true}]) {
    const before={...p};
    Object.assign(p,mod);
    assert.equal(take(m,0),false);
    Object.assign(p,before);
    for (const k in mod) if (!(k in before)) delete p[k];
  }
  m.seats[0].trial=true;
  assert.equal(take(m,0),false);
  delete m.seats[0].trial;
  m.seats[0].grab='gun';
  assert.equal(take(m,0),false);
  delete m.seats[0].grab;
  Object.assign(p,{swimming:true,onGround:false,y:3.03});
  assert.ok(take(m,0));
  assert.equal(take(m,0),false);
  assert.equal(m.bowlScheme,'rocket');
  assert.equal(m.canPlay('saber'),false);
  assert.equal(m.held(0).id,launchers[0]);
  assert.equal(m.held(0).code ?? m.tapeObjects.find(o=>o.id===launchers[0]).code,'rox');
  assert.equal(saberFor(m.duel,0),undefined);
  assert.equal(p.health,54);
  press(m);
  assert.equal(m.rockets.length,1);
  press(m,0,{drop:true});
  clear(m);
  assert.equal(m.pressStone('rocket',1,turn),false);
  assert.ok(take(m,1));
  m.tick+=SCHEME_IDLE;
  m.duel.step(m);
  clear(m);
});

test('one player can fire at the floor and rocket jump without a rival or a countdown',()=>{
  const m=court(1), s=m.seats[0];
  assert.equal(m.phase,'waiting');
  assert.ok(take(m,0));
  const {duel,tick,players}=m.snapshot();
  const state=duelState(duel,tick,players,0);
  assert.equal(state.phase,'solo');
  assert.equal(state.opponent,null);
  assert.equal(state.fighters.length,1);
  const card=duelObjective(duel,[],0,players,tick,'RT');
  assert.equal(card.progress,'Solo');
  assert.equal(card.action,'RT to fire');
  for (const extra of [{punch:true},{repeatUse:true},{use:false}]) press(m,0,extra);
  assert.equal(m.rockets.length,0);
  const {y,health}=s.player;
  s.player.pitch=-89;
  press(m);
  press(m);
  assert.equal(m.rockets.length,1);
  assert.ok(m.liveLauncher(m.rockets[0]));
  assert.equal(m.held(0).ammo,ROCKET_CLIP-1);
  let top=y;
  for (let i=0;i<HZ;i++) {
    m.step();
    top=Math.max(top,s.player.y);
  }
  assert.ok(top-y>CFG.jumpVelocity**2/(2*CFG.gravity));
  assert.ok(s.player.health<health && s.player.health>0);
  assert.deepEqual(m.events.find(e=>e.type==='blast').rocket.hits,[{seat:0,dmg:health-s.player.health}]);
  assert.equal(m.duel.result,null);
  assert.ok(m.held(0));
  press(m,0,{drop:true});
  clear(m);
});

test('solo shots pass through visitors and disappear when the second player joins',()=>{
  for (const id of [0,1]) {
    const m=court(), other=1-id, p=m.seats[id].player, visitor=m.seats[2].player;
    assert.ok(take(m,id));
    Object.assign(p,{x:0,z:-6,yaw:0,pitch:0});
    Object.assign(visitor,{x:0,z:-3});
    press(m,id);
    const shot=m.rockets[0];
    for (let i=0;i<10;i++) m.step();
    assert.ok(shot.z>visitor.z);
    m.explode({...shot,x:visitor.x,y:visitor.y-.7,z:visitor.z},2);
    assert.equal(visitor.health,54);
    assert.equal(visitor.vy,0);
    assert.equal(m.rockets.length,1);
    assert.ok(take(m,other));
    assert.equal(m.rockets.length,0);
    assert.ok(!m.liveLauncher(shot));
    assert.equal(m.held(id).ammo,ROCKET_CLIP);
    assert.equal(m.snapshot().items.find(it=>it.id===m.held(id).id).shotAt,undefined);
    assert.equal(m.held(other).ammo,ROCKET_CLIP);
    assert.equal(m.seats[id].player.health,100);
    m.explode(shot,other);
    assert.equal(m.seats[other].player.health,100);
    press(m,id);
    assert.equal(m.rockets.length,0,'a fresh three-count protects both players');
    m.tick+=SCHEME_LEAD;
    press(m,id);
    assert.equal(m.rockets.length,1);
  }
});

test('solo practice releases the court on inactivity or self-knockout without a win',()=>{
  for (const cause of ['idle','knockout']) {
    const m=court(1), p=m.seats[0].player, score=p.score;
    assert.ok(take(m,0));
    m.tick+=SCHEME_IDLE-1;
    press(m);
    assert.equal(m.duel.lastAction,m.tick);
    m.tick++;
    m.duel.step(m);
    assert.ok(m.held(0));
    if (cause==='idle') {
      m.tick+=SCHEME_IDLE-1;
      m.duel.step(m);
    } else {
      p.health=1;
      m.explode({...m.rockets[0],x:p.x,y:p.y-.7,z:p.z},-1);
      assert.equal(p.alive,false);
    }
    clear(m);
    assert.equal(p.score,score);
    assert.equal(m.duel.result,null);
    assert.ok(!m.events.some(e=>e.type==='duelWon'));
  }
});

test('the second launcher starts a three-count 15 metres apart, without blade playback',()=>{
  const m=court();
  assert.ok(take(m,1) && take(m,0));
  assert.equal(take(m,2),false);
  const {players,duel,tick}=m.snapshot();
  assert.equal(duel.kind,'rocket');
  assert.deepEqual(duel.holders,[0,1]);
  assert.equal(players[1].x-players[0].x,15);
  assert.deepEqual(players.slice(0,2).map(p=>p.health),[100,100]);
  const state=duelState(duel,tick,players,0);
  assert.equal(state.phase,'countdown');
  assert.equal(state.count,3);
  assert.equal(state.opponent,1);
  assert.deepEqual(state.fighters.map(f=>f.launcher),launchers);
  const v=new DuelPlayback(), meta={seat:0,life:players[0].life,ack:0,tick,now:0};
  v.receive(duel,meta);
  assert.equal(v.duel,null);
  assert.ok(!canPlayDuel({...meta,tick:tick+1,blades:[],duel},{duel,tick,players},0,1));
  m.tick+=SCHEME_LEAD-1;
  press(m);
  assert.equal(m.rockets.length,0);
  m.tick++;
  const card=duelObjective(duel,[],0,players,m.tick,'RT');
  assert.equal(card.name,'ROCKET FIGHT');
  assert.equal(card.action,'RT to fire');
  assert.equal(card.progress,'100 v 100');
  assert.deepEqual(m.duel.moves,[null,null]);
});

test('a launcher fires once per press, respects cooldown and takes an extra beat to refill',()=>{
  const m=fight(), gun=m.held(0), cadence=Math.round(HZ*ROCKET_SECONDS);
  const display=()=>m.snapshot().items.find(it=>it.id===gun.id);
  assert.equal(display().shotAt,undefined,'countdown is not a reload');
  for (const extra of [{drop:true},{punch:true},{repeatUse:true},{use:false}]) press(m,0,extra);
  assert.equal(m.rockets.length,0);
  for (let n=1;n<=ROCKET_CLIP;n++) {
    press(m);
    const ready=m.tick+(n===ROCKET_CLIP ? 2 : 1)*cadence;
    assert.equal(gun.ready,ready);
    assert.equal(gun.ammo,n===ROCKET_CLIP ? ROCKET_CLIP : ROCKET_CLIP-n);
    const item=display();
    assert.equal(item.shotAt,m.tick);
    const fired=roxState(item,m.tick), half=roxState(item,(ready+m.tick)/2);
    assert.deepEqual(fired,{face:'squint',cells:ROCKET_CLIP-n,charge:0});
    assert.equal(half.charge,4);
    assert.equal(half.cells,n===ROCKET_CLIP ? 2 : gun.ammo);
    assert.equal(roxState(item,m.tick,true).face,'o');
    const mesh=roxDisplay(item,m.tick);
    assert.ok(mesh.every(Number.isFinite));
    assert.equal(mesh,roxDisplay(item,m.tick),'replay the same face');
    assert.notEqual(mesh,roxDisplay(item,ready));
    m.tick=ready-1;
    press(m);
    assert.equal(m.rockets.length,n);
    m.tick++;
    assert.equal(display().shotAt,undefined);
    assert.deepEqual(roxState(display(),m.tick,true),{face:'smile',cells:gun.ammo,charge:8});
  }
  press(m);
  assert.equal(gun.ammo,ROCKET_CLIP-1);
  assert.ok(m.rockets.every(r=>r.weaponId===gun.id && r.owner===0));
  assert.equal(m.flight()?.rockets.length || 0,0);
});

test('a real round takes flight, passes through spectators and ends the duel once',()=>{
  for (const owner of [0,1]) {
    const m=fight(), other=1-owner, a=m.seats[owner], b=m.seats[other], visitor=m.seats[2];
    Object.assign(visitor.player,{x:0,y:CFG.eyeHeight,z:0,health:100});
    const score=a.player.score;
    press(m,owner);
    const {id,born,dir}=m.rockets[0];
    assert.equal(m.events.find(e=>e.type==='launch').launcher,true);
    for (let n=0;n<20;n++) m.step();
    assert.equal(m.rockets.length,1);
    assert.equal(b.player.health,100);
    assert.equal(visitor.player.health,100);
    Object.assign(visitor.player,{x:b.player.x,y:b.player.y,z:b.player.z+.6});
    for (let n=0;n<18 && m.duel.startedAt!=null;n++) m.step();
    assert.equal(visitor.player.health,100);
    assert.equal(a.player.health,100);
    assert.equal(b.player.alive,false,JSON.stringify({owner,yaw:a.player.yaw,shot:m.rockets[0]}));
    assert.equal(a.player.score,score);
    assert.deepEqual(m.snapshot().duel.result,{winner:owner,loser:other,endedAt:m.tick});
    assert.equal(m.events.filter(e=>e.type==='duelWon').length,1);
    const blast=m.snapshot().events.find(e=>e.type==='blast');
    assert.deepEqual(blast.rocket,{id,born,dir,hits:[{seat:other,dmg:100,direct:true,ko:true}]});
    assert.equal(m.seats[owner].kills,1);
    assert.equal(m.seats[other].deaths,1);
    clear(m);
  }
});

test('a shot banked off the open trampoline can pass a spectator and knock out the rival',()=>{
  for (const owner of [0,1]) {
    const m=fight(), other=1-owner, visitor=m.seats[2];
    Object.assign(visitor.player,{x:owner ? -5 : 5,y:CFG.eyeHeight,z:0,health:100});
    m.seats[owner].player.pitch=-12;
    press(m,owner);
    const {id,born,dir}=m.rockets[0];
    assert.ok(dir.y<0);
    for (let i=0;i<HZ && m.rockets.length;i++) m.step();
    const blast=m.events.find(e=>e.type==='blast');
    assert.equal(blast.seat,owner);
    assert.deepEqual(blast.rocket,{id,born,dir:{...dir,y:-dir.y},
      hits:[{seat:other,dmg:100,direct:true,ko:true}]});
    assert.equal(visitor.player.health,100);
    assert.equal(m.duel.result.winner,owner);
    clear(m);
  }
});

test('shooting down can backfire in the same step, even when the mat dips underfoot',()=>{
  for (const wait of [0,HZ]) {
    const m=fight(), s=m.seats[0];
    Object.assign(s.player,{x:0,z:0});
    for (let i=0;i<wait;i++) m.step();
    if (wait) assert.ok(s.player.trampoline.top<0);
    s.player.pitch=-80;
    press(m);
    assert.ok(m.rockets[0].dir.y<0);
    m.step();
    const blast=m.events.find(e=>e.type==='blast');
    assert.ok(blast?.rocket.dir.y>0);
    assert.deepEqual(blast.rocket.hits,[{seat:0,dmg:100,direct:true,ko:true}]);
    assert.deepEqual(m.duel.result,{winner:1,loser:0,endedAt:m.tick});
    assert.equal(s.kills || 0,0);
    clear(m);
  }
});

test('a shot can backfire between mat contacts while the muzzle is still below the court',()=>{
  const m=fight(), s=m.seats[0];
  m.trampoline.heights.fill(-.25);
  Object.assign(s.player,{x:.64,y:CFG.eyeHeight-.19,z:0,yaw:90,pitch:-84,vy:1,onGround:false});
  assert.ok(!s.player.trampoline);
  press(m);
  const shot=m.rockets[0];
  assert.ok(shot.dir.y<0);
  m.step();
  assert.equal(shot.bounces,1);
  assert.ok(shot.dir.y>0);
  assert.deepEqual(m.events.find(e=>e.type==='blast')?.rocket.hits,
    [{seat:0,dmg:100,direct:true,ko:true}]);
  assert.equal(m.duel.result.winner,1);
  clear(m);
});

test('in solo practice a rebound can catch its shooter several ticks later',()=>{
  const m=court(1), s=m.seats[0];
  assert.ok(take(m,0));
  Object.assign(s.player,{x:0,y:3.5,z:0,yaw:0,pitch:-85,onGround:false,health:100});
  press(m);
  for (let i=0;i<HZ && m.rockets[0]?.dir.y<0;i++) m.step();
  assert.ok(m.rockets[0]?.dir.y>0);
  assert.equal(s.player.health,100);
  for (let i=0;i<HZ && m.rockets.length;i++) m.step();
  const blast=m.events.find(e=>e.type==='blast');
  assert.deepEqual(blast?.rocket.hits,[{seat:0,dmg:100,direct:true,air:true,ko:true}]);
  assert.equal(m.duel.result,null);
  clear(m);
});

test('a sidestep after launch dodges the shot, and a rematch cannot inherit it',()=>{
  const m=fight(), b=m.seats[1];
  const turn=m.bowlTurn;
  press(m);
  const shot=m.rockets[0];
  for (let i=0;i<40;i++) {
    m.input(1,[{seq:b.ack+1,yaw:270,pitch:0,fwd:0,right:1}]);
    m.step();
  }
  assert.ok(Math.abs(b.player.z)>2);
  assert.equal(b.player.health,100);
  assert.equal(m.duel.fighting(1),true);
  m.duel.leave(1);
  clear(m);
  for (const i of [0,1]) Object.assign(m.seats[i].player,{
    ...rackApproach(i,'rocket'),vx:0,vy:0,vz:0,y:CFG.eyeHeight,onGround:true});
  assert.equal(m.pressStone('rocket',0,turn),false);
  assert.ok(take(m,0) && take(m,1));
  m.tick+=SCHEME_LEAD;
  m.explode(shot,1);
  assert.equal(b.player.health,100);
  assert.ok(m.duel.fighting(1));
  assert.equal(m.held(0).ammo,ROCKET_CLIP);
});

test('cover stops both the projectile and splash, and public attacks cannot hit either fighter',()=>{
  const m=fight();
  m.walls.push({xMin:5.8,xMax:5.95,yMin:0,yMax:6,zMin:-3,zMax:3});
  press(m);
  for (let i=0;i<40;i++) m.step();
  assert.equal(m.rockets.length,0);
  const explosion=m.events.find(e=>e.type==='blast');
  assert.ok(explosion && explosion.at.x<=5.8);
  assert.deepEqual(explosion.rocket.hits,[]);
  const q=m.seats[1].player;
  assert.equal(q.health,100);
  m.explode({...q,owner:2},1);
  assert.equal(m.events.findLast(e=>e.type==='blast').rocket,undefined);
  m.hit(q,2,34,{x:1,y:1,z:0},8,'poke');
  assert.equal(q.health,100);
  assert.equal(q.vx,0);
});

test('a bystander can only push a duelist with a pool noodle after the round',()=>{
  for (const kind of ['rocket','saber']) {
    const m=court();
    for (const id of [0,1]) {
      Object.assign(m.seats[id].player,rackApproach(id,kind));
      assert.ok(m.pressStone(kind,id,m.bowlTurn));
    }
    m.tick+=SCHEME_LEAD;
    const q=m.seats[1].player;
    Object.assign(m.seats[2].player,{x:q.x,y:q.y,z:q.z-1,yaw:0,pitch:0});
    const swing=()=>{
      m.items.set('foam',{id:'foam',noodle:true,holder:2,swingAt:m.tick-HZ});
      m.stepNoodles();
    };
    swing();
    assert.equal(q.vz,0);
    assert.ok(!m.events.some(e=>e.type==='noodleBop' && e.seat===1));
    m.duel.leave(0);
    swing();
    assert.ok(q.vz>0);
  }
});

test('a close burst throws its owner with half damage and simultaneous lethal splash awards one win',()=>{
  const m=fight(), p=m.seats[0].player, q=m.seats[1].player;
  press(m);
  const burst={...m.rockets.pop(),x:p.x,y:p.y-.7,z:p.z};
  m.explode(burst,-1);
  assert.equal(p.health,60);
  assert.deepEqual(m.events.findLast(e=>e.type==='blast').rocket.hits,[{seat:0,dmg:40}]);
  assert.ok(p.vy>0);
  assert.equal(q.health,100);
  p.health=1;
  Object.assign(q,{x:p.x+.4,z:p.z,health:1});
  m.explode(burst,-1);
  assert.equal(p.health,1);
  assert.equal(m.duel.result.winner,0);
  assert.deepEqual(m.events.findLast(e=>e.type==='blast').rocket.hits,[{seat:1,dmg:1,ko:true}]);
  assert.equal(m.deaths.length,1);
  clear(m);
});

test('rocket reports carry the actual health lost, the pre-impact jump and both splash victims',()=>{
  const m=fight(), p=m.seats[0].player, q=m.seats[1].player;
  press(m);
  const r=m.rockets.pop();
  Object.assign(q,{x:p.x+4,z:p.z});
  m.explode({...r,x:p.x+2,y:p.y-.7,z:p.z},-1);
  assert.deepEqual(m.events.findLast(e=>e.type==='blast').rocket.hits,
    [{seat:1,dmg:40},{seat:0,dmg:20}]);
  Object.assign(q,{onGround:false,vy:4});
  m.explode({...r,x:q.x,y:q.y,z:q.z},1);
  assert.deepEqual(m.events.findLast(e=>e.type==='blast').rocket.hits,
    [{seat:1,dmg:60,direct:true,air:true,ko:true}]);
});

test('idle, stage change, parking and departure disarm in-flight rounds without a knockout',()=>{
  for (const cause of ['idle','stage','park','leave']) {
    const m=fight();
    press(m);
    const rocket=m.rockets[0], q=m.seats[1].player;
    if (cause==='idle') {
      m.tick=m.duel.lastAction+SCHEME_IDLE;
      m.duel.step(m);
    } else if (cause==='stage') m.setStageScheme('flying-heads');
    else if (cause==='park') {
      const room=new Room(()=>{});
      room.match=m;
      m.handover(0);
      assert.equal(m.rockets.length,1);
      room.park({seat:0,ws:{},handle:'pilot'});
    } else m.leave(0);
    if (cause==='stage') m.setStageScheme('practice');
    clear(m);
    m.explode(rocket,1);
    assert.equal(q.health,100,cause);
    assert.equal(m.duel.snapshot(),null);
    assert.ok(!m.events.some(e=>e.type==='duelWon'));
  }
});
