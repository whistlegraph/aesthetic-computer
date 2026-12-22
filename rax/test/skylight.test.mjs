import test from 'node:test';
import assert from 'node:assert/strict';

// Exercise the same bare roof and collision geometry as the shipped bowl.
const runner=process.env.NODE_TEST_CONTEXT;
delete process.env.NODE_TEST_CONTEXT;
const { Match }=await import('../match.mjs');
const { STAGE, STAGE_HALF:H, CFG, HZ, move, spawn, roofBoxes, insideRaxball, seatRaxball }=await import('../world.mjs');
const { DRAIN_AT, WASH_END, SEA_PERIOD, SKYLIGHT, skylightRadius, voyage, matOpening, waterSurface, oceanGrid }=await import('../bowl-ship.mjs');
const { Trampoline, BOWL_TRAMPOLINE:mat }=await import('../trampoline.mjs');
const { retractingMat }=await import('../trampoline-props.mjs');
const { skylightPool, skylightWater, skylightSignal }=await import('../skylight.mjs');
const { skylightLife }=await import('../pool-life.mjs');
const { skinOf, OCEAN_SURFACE }=await import('../skin.mjs');
const { WaterMotion, contactLevelAt }=await import('../water-motion.mjs');
const { reconcile }=await import('../net.mjs');
if (runner!==undefined) process.env.NODE_TEST_CONTEXT=runner;

const epoch=Date.UTC(2026,11,13), roof=roofBoxes(H,STAGE);
const sea=(age,focused=false)=>voyage(epoch/1000+age,focused);
const body=(x=0,z=0)=>({...spawn(0),seat:0,x,z,y:CFG.eyeHeight,onGround:true,yaw:0,pitch:0});
const idle={yaw:0,pitch:0,fwd:0,right:0,buttons:0};
const bed=()=>new Trampoline([],mat);
const distance=p=>Math.hypot(p.x,p.z);

function swim(start,age,cloth=bed()) {
  let p=start,tick=0;
  return (n=1,cmd={})=>{
    for (let i=0;i<n;i++) {
      const input={...idle,...cmd,seq:++tick};
      p=move(p,input,[],tick/HZ,roof,false,null,H,null,cloth,sea(age+tick/HZ));
      cloth?.step([p],1/HZ);
    }
    return p;
  };
}

test('cloth opens only at full drain and folds back before the dry court',()=>{
  const {start,rim}=SKYLIGHT;
  assert.equal(start,DRAIN_AT+5);
  assert.equal(matOpening(start-1),1);
  for (const cycle of [0,1,289]) {
    const hole=t=>skylightRadius(sea(cycle*SEA_PERIOD+t).wash);
    for (const age of [0,12,DRAIN_AT,start,WASH_END,SEA_PERIOD-.01]) assert.equal(hole(age),0);
    assert.equal(hole(start+.5),rim/2);
    assert.equal(hole(WASH_END-.5),rim/2);
    for (const age of [start+1,52,WASH_END-1]) assert.equal(hole(age),rim);
  }
  assert.equal(skylightRadius(sea(50,true).wash),0);
  assert.equal(skylightSignal(start-2),null);
  assert.ok(skylightSignal(start-1).length<skylightSignal(start).length);
  assert.ok(skylightSignal(start).length>skylightSignal(WASH_END-1).length);
  assert.equal(skylightSignal(WASH_END),null);
  assert.ok(!swim(body(),50,null)(HZ).skylight);
  assert.ok(swim(body(3.4),50)(HZ).onGround);
  assert.ok(swim(body(),WASH_END)(HZ).trampoline);
});

test('walking in from the bank starts a swim while wheels keep the court',()=>{
  const p=swim(body(0,-4),51)(HZ,{fwd:1});
  assert.ok(p.skylight && p.swimming && !p.seaTicks);
  const board=['skateboard-1',0,CFG.eyeHeight,-3.2,0,-1,-1];
  const start=move(body(0,-3.2),{...idle,bike:true},[],0,roof,false,null,H,board,bed(),sea(52));
  const ride=swim({...start,vz:8,monowheel:{...start.monowheel,speed:8}},52);
  const crossing=ride(Math.round(.4*HZ));
  assert.ok(distance(crossing)<1 && crossing.bike && !crossing.skylight);
});

test('a held bounce drops into the water and only a new jump under the light launches out',()=>{
  const step=swim(body(),SKYLIGHT.start-.2);
  const p=step(2*HZ,{buttons:1});
  assert.ok(p.skylight && p.swimming && !p.onGround && p.y < -1.8);
  assert.ok(!p.trampoline && !p.trampolineBeat && !p.seaTicks);
  step(1,{noInput:true});
  assert.ok(step(1,{buttons:1,jumpPressed:false}).swimming);
  const deep=step(HZ,{buttons:2});
  assert.ok(deep.y < -2.9 && deep.y>=SKYLIGHT.bottom+1.55);
  const bank=step(4*HZ,{fwd:1,pitch:40,bike:true});
  assert.ok(Math.abs(distance(bank)-(SKYLIGHT.radius-CFG.playerRadius))<.001);
  assert.ok(bank.y<SKYLIGHT.ceiling && !bank.bike && !bank.boat);
  assert.equal(waterSurface(sea(54),bank.x,bank.z,bank.y),SKYLIGHT.level);
  assert.equal(contactLevelAt(sea(54),STAGE,bank),SKYLIGHT.level);
  assert.ok(step(1,{buttons:1}).swimming);
  const back=step(3*HZ,{fwd:-1});
  assert.ok(distance(back)<1);
  const closed=step(2*HZ);
  assert.ok(closed.swimming && closed.skylight && !closed.seaTicks);
  const out=step(Math.round(.55*HZ),{buttons:1});
  assert.ok(out.y>4 && !out.swimming && !out.skylight);
  assert.ok(step(Math.round(.78*HZ)).trampoline);
});

test('a forward jump clears a still open hole and the next wave surfaces a lingering swimmer',()=>{
  const step=swim(body(),48);
  const diver=step(HZ);
  assert.ok(diver.skylight);
  step(HZ/2,{fwd:1});
  const bank=step(1.5*HZ,{fwd:1,buttons:1});
  assert.ok(!bank.skylight && distance(bank)>mat.half);
  const stay=swim({...diver,x:4},SEA_PERIOD-1);
  const wrapped=stay(3*HZ);
  assert.ok(wrapped.skylight && wrapped.swimming && !wrapped.seaTicks);
  const up=stay(5*HZ);
  assert.ok(!up.skylight && !up.seaTicks && up.y>=CFG.eyeHeight);
  const locked={...diver};
  assert.equal(insideRaxball(locked),false);
  seatRaxball(locked,true);
  assert.ok(!locked.skylight && !locked.swimming && locked.onGround);
});

test('the swimmer splashes once in each direction, even with a second player on the returned mat',()=>{
  const cloth=bed(), water=new WaterMotion(()=>.5), hits=[];
  let diver=body(), guest=body(1.4);
  for (let tick=0;tick<=HZ*3;tick++) {
    const t=tick/HZ, course=sea(WASH_END-1.5+t);
    const step=(p,jump=false)=>move(p,{...idle,buttons:jump?1:0},[],t,roof,false,null,H,null,cloth,course);
    if (tick) diver=step(diver,tick===HZ*2.5);
    if (t>1.5) guest=step(guest);
    cloth.step([diver,guest],1/HZ);
    water.advance(t*1000,STAGE,course,p=>contactLevelAt(course,STAGE,p),e=>hits.push(e));
    water.body(0,diver);
    if (t===2) {
      assert.ok(diver.swimming && diver.skylight && guest.trampoline && !guest.skylight);
      assert.ok(water.particles.some(p=>p.air && p.y<SKYLIGHT.level));
    }
  }
  assert.deepEqual(hits.map(e=>[e.kind,e.y]),[['entry',SKYLIGHT.level],['jump',SKYLIGHT.level]]);
  assert.ok(diver.y>CFG.eyeHeight && !diver.skylight);
});

test('authoritative play, late joins, prediction and a reconnect agree below the mat',()=>{
  const m=new Match(), zero=epoch+(SKYLIGHT.start-.5)*1000;
  m.now=()=>zero+m.tick*1000/HZ;
  m.half=H;
  m.setStageScheme('practice');
  m.setWalls(roof);
  const seat=m.join(), initial=body();
  Object.assign(m.seats[seat].player,initial);
  m.phase='playing';
  const inputs=[];
  for (let seq=1;seq<=3*HZ;seq++) {
    const c={...idle,seq,fwd:seq>2*HZ?1:0};
    inputs.push(c);
    m.input(seat,[c]);
    m.step();
  }
  const p=m.snapshot().players[seat];
  assert.ok(p.swimming && p.skylight && p.alive && !p.seaTicks);
  const predicted=reconcile(initial,inputs,0,[],0,roof,false,null,H,null,bed(),[],zero).player;
  assert.ok(predicted.skylight && predicted.swimming);
  for (const k of ['x','y','z','vy','vz']) assert.ok(Math.abs(p[k]-predicted[k])<.001,k);
  const saved=m.returnPose(p), other=m.seats[m.join()];
  assert.ok(!m.restorePose(other,{...saved,x:10}));
  m.now=()=>epoch+(SEA_PERIOD+2)*1000;
  assert.ok(m.restorePose(other,saved) && other.player.skylight);
  const wrapped=m.returnPose(other.player);
  assert.equal(wrapped.skylightCycle,saved.skylightCycle);
  m.now=()=>epoch+(SEA_PERIOD+WASH_END+1)*1000;
  assert.equal(m.restorePose(other,wrapped),false);
  m.now=()=>zero+m.tick*1000/HZ;
  m.setFocusedBowl(true);
  for (const s of m.seats.filter(Boolean)) assert.ok(!s.player.skylight && s.player.y>=CFG.eyeHeight);
  assert.equal(m.restorePose(other,saved),false);
});

test('no invisible spring remains for rockets or for feet passing through a half-open mat',()=>{
  const m=new Match();
  m.half=H;
  m.now=()=>epoch+(SKYLIGHT.start+.5)*1000;
  m.setStageScheme('practice');
  m.setWalls(roof);
  const owner=m.join();
  m.rockets.push({x:0,y:.1,z:0,dir:{x:0,y:-1,z:0},owner,born:m.tick,id:1,rox:true});
  m.stepRockets();
  assert.ok(!m.trampoline.active && !m.rockets.length);
  assert.ok(swim(body(),SKYLIGHT.start+.5)(1).skylight);
  assert.ok(!swim(body(2),SKYLIGHT.start+.5)(1).skylight);
});

test('the folded video, water and ocean leave an unobstructed view into the hull',()=>{
  const hole=SKYLIGHT.rim/2, cloth=retractingMat(hole,7);
  for (let i=0;i<cloth.length;i+=6) {
    const r=Math.hypot(cloth[i],cloth[i+2]);
    assert.ok(r>=hole-.001 && r<=SKYLIGHT.rim+.001);
  }
  assert.equal(skinOf(cloth)[0],7);
  const surface=skylightWater(53,hole,true);
  assert.equal(skinOf(surface)[0],OCEAN_SURFACE);
  for (const mesh of [skylightPool(),surface,skylightWater(53,hole,false)]) {
    assert.ok(mesh.length && mesh.every(Number.isFinite));
  }
  assert.equal(skylightPool(),skylightPool());
  const grid=oceanGrid();
  for (const [age,y] of [[52,5],[62,-2]]) {
    const ocean=grid.update(sea(age),{x:0,y,z:0});
    for (let i=0;i<ocean.length;i+=6) if (Math.hypot(ocean[i],ocean[i+2])<SKYLIGHT.radius)
      assert.ok(ocean[i+1]<SKYLIGHT.bottom);
    for (const fish of skylightLife(age))
      assert.ok(distance(fish)<SKYLIGHT.radius && fish.y>SKYLIGHT.bottom && fish.y<SKYLIGHT.level);
  }
});
