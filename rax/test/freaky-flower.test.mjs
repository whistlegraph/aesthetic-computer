import test from 'node:test';
import assert from 'node:assert/strict';
// Use the same Origin bowl geometry as the public client.
const context = process.env.NODE_TEST_CONTEXT;
delete process.env.NODE_TEST_CONTEXT;
const { STAGE, STAGE_HALF, CFG, HZ, roofBoxes } = await import('../world.mjs');
const { Match } = await import('../match.mjs');
const { houseSmg } = await import('../armory.mjs');
const { command } = await import('../net.mjs');
const { actorRay } = await import('../boss-shape.mjs');
const { lockDirection, sightDirection, moving } = await import('../hitboxes.mjs');
const { FLOWER_BUTTON, atFlower } = await import('../bank-stone.mjs');
const { OBBY_BUTTON } = await import('../obby.mjs');
const { SERVE } = await import('../bowl-soccer.mjs');
const { flagstones } = await import('../flagstones.mjs');
const { bowlHeight, BOWL_COURT } = await import('../skate-bowl.mjs');
const {
  FLOWER_COUNT, FLOWER_HP, FIRE_RADIUS, RESET_SECONDS, IDLE_SECONDS, flowerStats, flowerTitle, fireDirections, drawFlower, fireballAt, flowerFoot, flowerFrame, isFlowerGun, trackFlower,
  drawFlowerNumber, flowerStage, flowerTargets, plantFlower, resetAt, strikeFlower,
} = await import('../freaky-flower.mjs');
const { flowerRig, flowerPose, flowerRelief } = await import('../flower-rig.mjs');
if (context !== undefined) process.env.NODE_TEST_CONTEXT = context;

const { ScoreStore } = await import('../scores.mjs');
const firstHP = flowerStats({number:1}).hp;
const legacy = startedAt => ({startedAt,hp:[...FLOWER_HP],hit:Array(5).fill(null)});
const atStone = {x:0, y:CFG.eyeHeight, z:-10.05, onGround:true, skyEntry:false, vx:0, vy:0, vz:0};
function origin() {
  const m = new Match();
  m.flowerRandom = () => 0;
  m.half = STAGE_HALF;
  m.now = () => Date.UTC(2026,11,13);
  m.setWalls(roofBoxes(STAGE_HALF,STAGE));
  m.setStageScheme('practice');
  Object.assign(m.seats[m.join()].player,atStone);
  return m;
}

function room() {
  const m = origin();
  assert.ok(m.pressFlower(0));
  for (let i=0;i<HZ;i++) m.step();
  return m;
}

function draw(f, t) {
  const calls = [];
  drawFlower((mesh,x,y,z,yaw,pitch,scale,roll) => calls.push({mesh,x,y,z,yaw,pitch,scale,roll}), f, t);
  return calls;
}

test('the planted Wand ribbons and their hit triangles agree through a full flap', () => {
  let original=0;
  flowerRelief(mesh => original+=mesh.length/18);
  assert.equal(original,218);
  const f = legacy(-1), initial = flowerTargets(f, 0);
  for (const t of [0, .18, .4, .84, 1.15, 1.56]) {
    const parts = flowerTargets(f, t), calls = draw(f, t);
    assert.equal(calls.reduce((n,c) => n+c.mesh.length/18, 0), original+8); // white above and below the pupils
    calls.splice(3,1); // Three hand-drawn motion lines are only ink.
    const stem=parts.at(-1).collider.mesh, rest=initial.at(-1).collider.mesh;
    assert.deepEqual(stem.slice(0,5*18),rest.slice(0,5*18)); // anchored through the foot
    if (t>0) assert.notDeepEqual(stem.slice(5*18),rest.slice(5*18));
    assert.equal(moving({flower:f, time:t}).length, 5);
    for (const [i, part] of parts.entries()) {
      const {mesh,x,y,z,yaw,pitch,scale,roll} = calls[i];
      assert.deepEqual([yaw,pitch,scale], [0,0,1]);
      const c = Math.cos(roll), s = Math.sin(roll), hit = part.collider.mesh;
      for (let j=0,k=0; j<mesh.length; j+=6,k+=3) {
        assert.ok(Math.abs(hit[k]   - (x + mesh[j]*c - mesh[j+1]*s)) < 1e-6);
        assert.ok(Math.abs(hit[k+1] - (y + mesh[j]*s + mesh[j+1]*c)) < 1e-6);
        assert.ok(Math.abs(hit[k+2] - (z + mesh[j+2])) < 1e-6);
      }
      for (const x of [-1.2,0,1.2]) {
        const eye = {...atStone,x};
        const dir = sightDirection(part, eye);
        const nearest = parts.map(other => actorRay(eye,dir,other));
        assert.ok(Number.isFinite(nearest[i]));
        assert.equal(nearest[i], Math.min(...nearest), 'clear shot from x='+x+' to '+part.name);
      }
    }
  }
});

test('petals can break in any order, protected ink stops shots and falling ink lets them through', () => {
  const m = room(), eye = m.seats[0].player;
  const before = m.snapshot();
  assert.deepEqual(before.flower.hp, firstHP);
  assert.equal(m.gunSafeFor(0), false);
  assert.ok(m.walls.includes(flowerFoot));
  const shoot = part => m.railShot(eye, sightDirection(part,eye), 0, 'test-rail');
  const [left,top,right,face,stem] = m.flowerParts();
  assert.equal(m.flowerTarget(face.id), undefined);
  shoot(stem);
  shoot(face);
  assert.equal(m.events.at(-1).type, 'ricochet');
  assert.equal(m.flower, before.flower);
  for (const petal of [top,right,left]) {
    for (let n=0; n<petal.max; n++) shoot(petal);
    assert.equal(m.flowerTarget(petal.id), undefined);
    const through = m.projectileContact(eye, sightDirection(petal,eye), 20, m.tick/HZ, 0);
    assert.equal(through.zombie, null);
    assert.equal(m.seats[0].kills || 0, 0);
  }
  assert.equal(flowerStage(m.flower), 'face');
  assert.equal(m.flowerTarget(face.id).id, 'flower:face');
  assert.equal(strikeFlower(m.flower, 4, 0), m.flower);
  assert.deepEqual(before.flower.hp, firstHP);
  for (let n=0; n<face.max; n++) shoot(face);
  assert.equal(flowerStage(m.flower), 'stem');
  assert.equal(m.flowerParts().length, 1);
  for (let n=0; n<stem.max+2; n++) shoot(stem);
  assert.equal(flowerStage(m.flower), 'down');
  assert.equal(m.gunSafeFor(0), true);
  assert.equal(m.walls.includes(flowerFoot), false);
  assert.equal(m.flowerParts().length, 0);
  assert.equal(m.snapshot().players[0].kills, 1);
  assert.equal(m.events.filter(e => e.type === 'bossdown').length, 1);
  assert.ok(draw(m.flower, m.tick/HZ+.4).length > 5);
  assert.deepEqual(draw(m.flower, m.tick/HZ+4), []);
  assert.equal(resetAt(m.flower), m.tick/HZ+3.5);
});

test('clearing First Freak by sight or lock leaves Simple Screamer asleep until a new press', () => {
  for (const locked of [false,true]) {
    const m = room();
    const gun = [...m.items.values()].find(it => it.holder === 0);
    assert.ok(gun.auto);
    const full = gun.ammo;
    // Hold fire at exposed paint and sidestep once on each inhale.
    let until=0, side=1, last, dodges=0;
    for (let seq=1;seq<15*HZ && m.flower?.hp[4];seq++) {
      const player=m.seats[0].player, part=m.flowerParts().find(t => t.exposed);
      assert.ok(player.alive && part);
      const d=sightDirection(part,player);
      const yaw=Math.atan2(d.x,d.z)*180/Math.PI, pitch=Math.asin(d.y)*180/Math.PI;
      if (m.flower.charge && m.flower.charge.at!==last) {
        last=m.flower.charge.at;
        until=m.tick+23;
        side=-side;
        dodges++;
      }
      m.input(0,[{seq,yaw,pitch,fwd:0,right:m.tick<until ? side : 0,use:true,...(locked && {lock:part.id})}]);
      m.step();
    }
    assert.ok(dodges>=1);
    assert.equal(m.seats[0].player.health,100);
    assert.ok(gun.ammo>0 && gun.ammo<=full);
    assert.equal(m.seats[0].kills, 1);
    assert.equal(flowerStage(m.flower), 'down');
    assert.deepEqual(m.snapshot().flower.clearedBy,[0]);
    assert.equal(m.held(0),null);
    const end = Math.round(resetAt(m.flower)*HZ);
    while (m.tick < end-1) m.step();
    assert.equal(flowerStage(m.flower), 'down');
    assert.equal(m.pressFlower(0), false);
    for (let i=0;i<=2*HZ;i++) m.step();
    assert.equal(m.flower,null);
    assert.equal(m.held(0),null);
    assert.equal(m.walls.includes(flowerFoot), false);
    Object.assign(m.seats[0].player,atStone);
    assert.ok(m.pressFlower(0));
    assert.equal(m.flower.number,2);
    assert.deepEqual(m.flower.hp,flowerStats(m.flower).hp);
    assert.ok(isFlowerGun(m.held(0).id));
    assert.equal(m.gunSafeFor(0), false);
  }
});

test('the extra lock names and solo fire only work for exposed flower parts in the room', () => {
  const m = room(), eye = m.seats[0].player, away = {x:0,y:0,z:-1};
  const c = lock => command({seq:1,fwd:0,right:0,yaw:0,pitch:0,use:true,lock});
  assert.equal(c('flower:top').lock, 'flower:top');
  assert.equal(c('flower:all').lock, undefined);
  assert.equal(m.lockAim('flower:face',eye,away,eye), null);
  assert.deepEqual(m.lockAim('flower:top',eye,away,eye), lockDirection(m.flowerTarget('flower:top'),eye,away,eye));
  assert.ok(m.lockAim('flower:top',eye,away,eye)?.y > .35);
  const ordinary = new Match();
  ordinary.join();
  assert.equal(ordinary.gunSafe, true);
  assert.equal(ordinary.lockAim('flower:top',eye,away,eye), null);
  assert.equal(Object.hasOwn(ordinary.snapshot(),'flower'), false);
  assert.equal(ordinary.walls.includes(flowerFoot), false);
});

test('south stone fits the real grout alongside the serve and butterfly stones', () => {
  const edges = [], stones = [SERVE,OBBY_BUTTON,FLOWER_BUTTON];
  flagstones(STAGE_HALF, (x,z)=>bowlHeight(x,z,STAGE_HALF), {court:BOWL_COURT,
    socket:stones.map((p,i)=>({...p,capture:(_,edge)=>{ edges[i]=edge; }}))});
  for (const [i,p] of stones.entries()) assert.deepEqual(edges[i],p.edge);
  assert.ok(FLOWER_BUTTON.z < -BOWL_COURT);
  assert.ok(atFlower({...atStone,alive:true}));
});

test('Origin stays quiet until a nearby live player presses. Never grow a solid through a player', () => {
  const m=origin(), p=m.seats[0].player;
  assert.ok(!m.flower);
  assert.equal(m.pressFlower(5),false);
  for (const bad of [{alive:false},{y:5},{z:0},{skyEntry:true},{seaTicks:1},{frozen:true}]) {
    Object.assign(p,atStone,{alive:true,seaTicks:0,frozen:false},bad);
    assert.equal(m.pressFlower(0),false);
    assert.ok(!m.flower);
  }
  Object.assign(p,{frozen:false});
  const q = m.seats[m.join()].player;
  Object.assign(q,atStone,{z:5.72});
  assert.ok(m.pressFlower(0));
  assert.equal(m.pressFlower(0),false);
  assert.ok(isFlowerGun(m.held(1)?.id));
  assert.deepEqual(m.flowerPlayers().map(p=>p.seat),[0,1]);
  assert.equal(m.flowerParts().length,0);
  assert.deepEqual(draw(m.flower,m.tick/HZ),[]);
  const bud = draw(m.flower,m.tick/HZ+.5)[0];
  assert.ok(bud.scale>0 && bud.scale<1);
  assert.ok(Math.abs(bud.z + bud.scale*5.73-5.73) < .0001);
  for (let i=0;i<HZ;i++) m.step();
  assert.equal(m.flowerParts().length,5);
  assert.equal(m.walls.includes(flowerFoot),false);
  Object.assign(m.seats[1].player,atStone,{x:.9});
  m.step();
  assert.ok(m.walls.includes(flowerFoot));
  const current=m.flower;
  assert.equal(m.pressFlower(1),false);
  assert.equal(m.flower,current);
  assert.ok(isFlowerGun(m.held(1).id));
  m.leave(1);
  assert.equal(m.flower,current);
  assert.equal(m.held(1),null);
  m.setStageScheme('flying-heads');
  assert.ok(!m.flower);
  assert.equal(m.pressFlower(0),false);
  assert.equal(m.held(0),null);
});

test('a single press equips every occupied seat in one broadcast and leaves opt-outs alone', () => {
  const m=origin(), all=[0];
  for (let seat; (seat=m.join())>=0;) all.push(seat);
  const updates=[];
  m.onBowlGuns=guns=>{updates.push(guns.length); m.setObjects(guns);};
  assert.ok(m.pressFlower(0));
  assert.deepEqual(updates,[all.length]);
  assert.deepEqual(m.flowerPlayers().map(p=>p.seat),all);
  assert.equal(new Set(all.map(i=>m.held(i).id)).size,all.length);
  assert.ok(all.every(i=>isFlowerGun(m.held(i).id)));
  const other=m.seats[1];
  m.useItem(other,{drop:true});
  assert.ok(!m.held(1));
  m.step();
  assert.equal(m.flower.number,1);
  assert.equal(m.held(1),null);
  assert.deepEqual(updates,[all.length]);
  Object.assign(other.player,atStone);
  assert.ok(m.pressFlower(1));
  assert.ok(isFlowerGun(m.held(1).id));
  assert.deepEqual(updates,[all.length]);
  m.clearFlower();
  assert.deepEqual(updates,[all.length,0]);
  assert.equal(m.items.size,0);
});

test('a loan waits for landing, never transfers to a replacement, and late arrivals can join', () => {
  const m=origin(), landing=m.join(true), leaving=m.join(true);
  assert.ok(m.pressFlower(0));
  assert.equal(m.held(landing),null);
  assert.equal(m.held(leaving),null);
  m.leave(leaving);
  assert.equal(m.join(),leaving);
  Object.assign(m.seats[landing].player,atStone,{x:1.6});
  m.step();
  assert.ok(isFlowerGun(m.held(landing)?.id));
  assert.equal(m.held(leaving),null);
  Object.assign(m.seats[leaving].player,atStone,{x:-1.6});
  assert.ok(m.pressFlower(leaving));
  assert.ok(isFlowerGun(m.held(leaving)?.id));
  assert.equal(m.flowerWaiting.size,0);
});

test('the borrowed SMG stows one carried item, then restores or drops it exactly once', () => {
  for (const exit of ['drop','win','finish','idle','scheme','death','leave']) {
    const m=origin(), seat=m.join(), s=m.seats[seat];
    Object.assign(s.player,atStone,{x:1.5});
    m.setObjects([houseSmg({id:'old',x:-2,z:4})]);
    const old=m.items.get('old');
    Object.assign(old,{holder:seat,ammo:7});
    s.autoFire={gun:old};
    if (exit==='finish') m.flowerRandom=()=>.999999;
    assert.ok(m.pressFlower(0));
    const gun=m.held(seat);
    assert.ok(isFlowerGun(gun.id));
    assert.equal(s.autoFire,undefined);
    assert.ok(old.awayUntil>m.tick && old.holder<0);
    assert.equal(m.snapshot().items.find(it=>it.id==='old').away,true);
    m.step();
    if (exit==='drop') m.useItem(s,{drop:true,use:true});
    if (exit==='win' || exit==='finish') {
      m.flower.hp=[0,0,0,0,1];
      m.hitFlower({flowerPart:4,id:'flower:stem'},{x:0,y:1,z:5,owner:0},{x:0,y:0,z:1});
      assert.deepEqual(m.flower.clearedBy,[0]);
    }
    if (exit==='idle') { m.tick=IDLE_SECONDS*HZ-1; m.step(); }
    if (exit==='scheme') m.setStageScheme('flying-heads');
    if (exit==='death') { m.damage(seat,100,-1); m.stepItems(); }
    if (exit==='leave') m.leave(seat);
    const dropped=exit==='death' || exit==='leave';
    assert.equal(m.held(seat),dropped ? null : old,exit);
    assert.equal(s.flowerStowed,undefined,exit);
    assert.equal(old.holder,dropped ? -1 : seat,exit);
    assert.equal(old.ammo,7,exit);
    assert.equal(old.awayUntil,0,exit);
    assert.ok(old.y>0,exit);
    assert.ok(gun.holder<0,exit);
    assert.equal([...m.items.values()].filter(it=>it.holder===seat).length,dropped ? 0 : 1);
  }
});

test('the next tide keeps a spray can stowed behind a flower gun', () => {
  const m=origin(), seat=m.join();
  m.soccer=true;
  m.onWaveItems=items=>m.setObjects(items.concat(m.flowerGuns));
  m.washAshore(1);
  const can=m.items.get(m.waveItems[0].id), pigment=can.sprayColor;
  can.holder=seat;
  assert.ok(m.pressFlower(0));
  assert.ok(isFlowerGun(m.held(seat).id));
  m.washAshore(2);
  assert.equal(m.waveItems.filter(o=>!o.noodle).length,4); // (🍝 the wave's noodles come with them: noodle.test.mjs)
  assert.ok(m.snapshot().items.find(it=>it.id===can.id)?.away);
  m.useItem(m.seats[seat],{drop:true});
  assert.equal(m.held(seat),can);
  assert.equal(can.sprayColor,pigment);
  m.washAshore(3);
  assert.equal(m.held(seat),can);
  assert.equal(m.waveItems.filter(o=>!o.noodle).length,4);
});

test('the loan passes through friends, cannot be thrown at them, and expires when abandoned', () => {
  const m = room(), p = m.seats[0].player, gun=m.held(0);
  const q = m.seats[m.join()].player;
  Object.assign(q,atStone,{z:-6});
  const health=q.health;
  const shot=() => m.fireGun({...p,yaw:0,pitch:-5},gun,{});
  shot();
  for(let i=0;i<=HZ;i++) m.step();
  assert.equal(m.seats[1].player.health,health);
  assert.equal(m.bullets.length,0);
  assert.deepEqual(m.flower.hp,firstHP);
  gun.ammo=1;
  shot();
  assert.ok(gun.ammo>1);
  m.useItem(m.seats[0],{drop:true,use:true});
  assert.equal(m.held(0),null);
  assert.equal(gun.thrownBy,-1);
  assert.ok(gun.awayUntil>m.tick);
  assert.equal(m.pressFlower(0),true);
  m.tick = IDLE_SECONDS*HZ-1;
  m.step();
  assert.equal(m.flower,null);
  assert.equal(m.held(0),null);
  assert.equal(m.bullets.length,0);
  assert.ok(!m.items.has(gun.id));
});

test('the pupils lead the head, blink and flinch without detaching from the painted whites', () => {
  const f = legacy(0);
  const eyes = (x,time,flower=f) => {
    const rig = flowerRig(flowerPose({...flower,gaze:{x,y:6,z:-5,yaw:0,pitch:0}},time),time);
    const {mesh,ends} = rig.part(3);
    const strip = j => mesh.subarray(ends[j-1],ends[j]);
    const bounds = (m,k) => {
      const v=m.filter((_,i) => i%6===k);
      return [Math.min(...v),Math.max(...v)];
    };
    return [1,6].map(i => {
      const [x0,x1] = bounds(mesh.subarray(ends[i-1],ends[i+4]),0);
      const [l,r] = bounds(strip(i+4),0);
      const [b,t] = bounds(strip(i+4),1);
      assert.ok(l>=x0 && r<=x1);
      return {x:(l+r)/2,height:t-b};
    });
  };
  const a=eyes(-3,1), b=eyes(3,1), shut=eyes(3,1.7);
  const broken=strikeFlower({...f,hp:[1,...f.hp.slice(1)]},0,1);
  const hurt=eyes(3,1.075,broken);
  for (const i of [0,1]) {
    assert.ok(b[i].x-a[i].x>.25);
    assert.ok(shut[i].height<b[i].height*.2 && hurt[i].height<b[i].height*.2);
  }
});

test('the stem can turn all the way around and gather above a player without hiding the face', () => {
  let f=legacy(0);
  for (const d of [15,2,1]) for (const angle of [0,1.2,2.9,-2.9,-1.2]) {
    const eye={...atStone,seat:0,x:.13+d*Math.sin(angle),z:5.73-d*Math.cos(angle)};
    for (let i=0;i<120;i++) f=trackFlower(f,[eye],0,1/HZ);
    assert.ok(Math.cos(f.gaze.yaw-angle)>.999);
    const parts=flowerTargets(f,1.2);
    for (const [i,part] of parts.entries()) {
      const dir=sightDirection(part,eye);
      const distances=parts.map(other=>actorRay(eye,dir,other));
      assert.ok(Number.isFinite(distances[i]));
      assert.equal(distances[i],Math.min(...distances),part.name+' at '+angle);
    }
    const hit=strikeFlower({...f,hp:[1,...f.hp.slice(1)]},0,1.2);
    const first=draw(hit,1.2)[0];
    const v=parts[0].collider.mesh;
    for(let k=0;k<v.length;k++) {
      const delta=v[k]-[first.x,first.y,first.z][k%3]-first.mesh[Math.floor(k/3)*6+k%3];
      assert.ok(Math.abs(delta)<1e-6,'no snap at detachment');
    }
  }
});

function until(m,condition,ticks=3*HZ) {
  for (let i=0; i<ticks && !condition(); i++) m.step();
  assert.ok(condition());
}

test('a fireball leaves the animated mouth, flies straight to the warned spot and misses a sidestep', () => {
  const m=room();
  until(m,()=>m.flower.charge);
  const warned=m.snapshot().flower, aim=warned.charge;
  assert.equal(aim.seat,0);
  m.seats[0].player.x=2;
  until(m,()=>m.flower.ball);
  const {ball}=m.flower;
  assert.ok(Math.abs(ball.at-aim.at-aim.windup)<1/HZ);
  assert.equal(m.flower.gaze.x,2);
  assert.ok(m.flower.gaze.yaw>.08,'head follows the player during the warning');
  assert.equal(warned.charge.x,0);
  assert.ok(!warned.ball);
  const mouth=flowerRig(flowerPose(m.flower,ball.at),ball.at).mouth;
  assert.ok(Math.hypot(ball.x-mouth.x,ball.y-mouth.y,ball.z-mouth.z)<.001);
  const distance=Math.hypot(aim.x-ball.x,aim.y-ball.y,aim.z-ball.z);
  const at=fireballAt(ball,ball.at+distance/ball.speed);
  assert.ok(Math.hypot(at.x-aim.x,at.y-aim.y,at.z-aim.z)<.0001);
  until(m,()=>!m.flower.ball);
  assert.equal(m.seats[0].player.health,100);
  assert.ok(m.events.some(e=>e.type==='flowerpop'));
});

test('an out-of-range borrower cannot silence a flower in reach of another player',()=>{
  let f=plantFlower(0,12);
  const near={...atStone,seat:1}, far={...atStone,seat:0,z:-32};
  for(let i=0;i<1.5*HZ;i++) f=trackFlower(f,[far,near],i/HZ,1/HZ);
  assert.equal(f.gaze.seat,1);
  assert.equal(f.charge.seat,1);
  f=trackFlower(f,[far],1.51,1/HZ);
  assert.equal(f.gaze.seat,0);
  assert.ok(!f.charge);
});

test('a high miss can finish flying without delaying the next warning or hurting twice',()=>{
  const m=room(), now=m.tick/HZ;
  const miss={x:0,y:7,z:3,speed:15,seat:0,dir:{x:0,y:.3,z:-.954},at:now,crossing:now+.62};
  m.flower={...plantFlower(0,16),spit:now,volley:1,last:0,ball:miss};
  until(m,()=>m.flower.charge);
  const c=m.flower.charge;
  assert.ok(c.at>=miss.crossing && c.at<miss.crossing+.04);
  assert.ok(c.windup<flowerStats(m.flower).windup);
  until(m,()=>m.flower.ball?.at>now);
  assert.equal(m.flower.older.length,1);
  assert.equal(m.flower.older[0].at,miss.at);
  const snapshot=m.snapshot().flower;
  assert.equal(m.events.filter(e=>e.type==='flowerspit').length,1);
  until(m,()=>!m.flower.older);
  assert.equal(snapshot.older[0].at,miss.at);
  assert.equal(m.seats[0].player.health,100-flowerStats(m.flower).damage);
});

test('breaking the face extinguishes any seeds already in flight',()=>{
  const m=room();
  until(m,()=>m.flower.ball);
  for(let i=0;i<=3;i++) while(m.flower.hp[i]) m.flower=strikeFlower(m.flower,i,m.tick/HZ);
  assert.equal(flowerStage(m.flower),'stem');
  assert.ok(!m.flower.charge && !m.flower.ball && !m.flower.older);
  for(let i=0;i<2*HZ;i++) m.step();
  assert.equal(m.seats[0].player.health,100);
});

test('swimmers can dodge the smaller seed with one held stroke, but idling still costs a hit',()=>{
  for (const dodge of [false,true]) {
    const m=room();
    m.now=()=>Date.UTC(2026,11,13,0,0,17)+1000*m.tick/HZ;
    m.flower=plantFlower(m.tick/HZ,16);
    until(m,()=>m.flower.charge);
    const {charge}=m.flower, stats=flowerStats(m.flower);
    assert.ok(m.seats[0].player.swimming);
    assert.ok(charge.windup>stats.windup);
    assert.ok(charge.radius>0 && charge.radius<FIRE_RADIUS);
    assert.equal(m.events.find(e=>e.type==='flowercharge').windup,charge.windup);
    for(let i=1;i<=.75*HZ;i++) {
      m.input(0,[{seq:i,yaw:0,pitch:0,fwd:0,right:dodge && i>12 && i<=42 ? 1 : 0}]);
      m.step();
    }
    until(m,()=>m.flower.ball);
    assert.equal(m.flower.ball.radius,charge.radius);
    until(m,()=>m.tick/HZ>charge.at+charge.windup+1);
    assert.equal(m.seats[0].player.health,dodge ? 100 : 100-stats.damage);
  }
});

test('standing still loses FF 128 and the stone draws again after a wipe', () => {
  const m=origin();
  m.flowerRandom=()=>.999999;
  assert.ok(m.pressFlower(0));
  assert.equal(m.flower.number,FLOWER_COUNT);
  for (let i=0;i<HZ;i++) m.step();
  const stats=flowerStats(m.flower);
  let hits=0, last=100;
  for(let seq=1;seq<=10*HZ && m.flower;seq++) {
    const eye=m.seats[0].player, part=m.flowerParts().find(t=>t.exposed);
    const d=sightDirection(part,eye);
    m.input(0,[{seq,yaw:Math.atan2(d.x,d.z)*180/Math.PI,pitch:Math.asin(d.y)*180/Math.PI,
      fwd:0,right:0,use:true,lock:part.id}]);
    m.step();
    const hp=m.seats[0].player.health;
    if (hp!==last) {
      assert.equal(hp,Math.max(0,last-stats.damage));
      last=hp;
      hits++;
    }
  }
  assert.equal(hits,Math.ceil(100/stats.damage));
  assert.equal(m.flower,null);
  assert.equal(m.held(0),null);
  assert.equal(m.seats[0].deaths,1);
  assert.equal(m.seats[0].kills || 0,0);
  assert.ok(!m.bullets.some(b=>isFlowerGun(b.weaponId)));
  until(m,()=>m.seats[0].player.alive);
  Object.assign(m.seats[0].player,atStone);
  assert.ok(m.pressFlower(0));
  assert.equal(m.flower.number,FLOWER_COUNT-1);
  assert.deepEqual(m.flower.hp,stats.hp);
});

test('the flower alternates between borrowers, ignores spectators and keeps going after a teammate falls', () => {
  const m=room();
  const second=m.join(), spectator=m.join();
  Object.assign(m.seats[second].player,atStone,{x:1});
  Object.assign(m.seats[spectator].player,atStone,{z:-8.5});
  assert.ok(m.pressFlower(second));
  m.seats[0].player.health=1;
  until(m,()=>m.flower.charge);
  assert.equal(m.flower.charge.seat,0);
  until(m,()=>!m.seats[0].player.alive);
  assert.equal(m.seats[spectator].player.health,100);
  assert.equal(m.held(0),null);
  assert.ok(isFlowerGun(m.held(second).id));
  until(m,()=>m.flower.charge);
  assert.equal(m.flower.charge.seat,second);
  m.useItem(m.seats[second],{drop:true,use:true});
  m.step();
  assert.ok(!m.flower.gaze && !m.flower.charge && !m.flower.ball);
  assert.equal(m.seats[second].player.health,100);
});

test('breaking the face cancels the inhale and leaves a harmless stem', () => {
  const m=room();
  until(m,()=>m.flower.charge);
  for (let i=0;i<4;i++) while (m.flower.hp[i]) m.flower=strikeFlower(m.flower,i,m.tick/HZ);
  assert.ok(!m.flower.charge);
  for(let i=0;i<3*HZ;i++) m.step();
  assert.equal(flowerStage(m.flower),'stem');
  assert.ok(!m.flower.ball);
  assert.equal(m.seats[0].player.health,100);
});


test('late joiners see the same falling pieces and older recordings can use hit times alone', () => {
  const m=room(), when=m.tick/HZ;
  m.flower=strikeFlower({...m.flower,hp:[1,...m.flower.hp.slice(1)]},0,when);
  const transmitted=JSON.parse(JSON.stringify(m.snapshot().flower));
  assert.deepEqual(draw(transmitted,when+.1),draw(m.flower,when+.1));
  const {hp,hit,startedAt}=transmitted;
  assert.ok(draw({hp,hit,startedAt},when+.15).length);
  const expired=flowerFrame(m.flower,when+4);
  assert.ok(!expired.breaks);
  assert.ok(m.flower.breaks);
  assert.deepEqual(draw(expired,when+4),draw(m.flower,when+4));
});

test('FF 0 is the sign. All living rigs put the locks on visible, breakable paint', () => {
  assert.equal(FLOWER_COUNT,128);
  assert.equal(flowerTitle(0),'Title Sign');
  assert.equal(flowerTitle(1),'First Freak');
  assert.equal(flowerTitle(16),'Snack Back');
  assert.equal(flowerTitle(80),'Low Poly');
  assert.equal(flowerTitle(128),'Squiggle Destroyer Ultimate');
  const eye={...atStone,seat:0};
  for (let number=1;number<=FLOWER_COUNT;number++) {
    let f=plantFlower(0,number);
    for (let j=0;j<HZ;j++) f=trackFlower(f,[eye],j/HZ,1/HZ);
    const stats=flowerStats(f);
    if (number>16) {
      assert.deepEqual(stats,flowerStats({number:16}));
    } else if (number>1) {
      const prev=flowerStats({number:number-1});
      assert.ok(stats.hp.reduce((a,b)=>a+b)>prev.hp.reduce((a,b)=>a+b));
      assert.ok(stats.wait<prev.wait && stats.windup<prev.windup);
      assert.ok(stats.damage>prev.damage && stats.speed>prev.speed);
    }
    for (const time of [1,1.7,2.2]) {
      const parts=flowerTargets(f,time), meshes=draw(f,time);
      assert.equal(parts.length,5);
      for (const [i,part] of parts.entries()) {
        const v=part.collider.mesh, ink=meshes[i].mesh;
        assert.equal(part.max,stats.hp[i]);
        assert.equal(ink.length,2*v.length);
        for (let j=0;j<v.length;j++) assert.equal(v[j],ink[j+(j-j%3)]);
        const dir=sightDirection(part,eye), d=actorRay(eye,dir,part);
        assert.ok(Number.isFinite(d),'FF '+number+' '+part.name);
        if (part.exposed) for (const other of parts)
          assert.ok(actorRay(eye,dir,other)>=d-.001,'FF '+number+' '+part.name+' behind '+other.name);
      }
    }
  }
});

test('small targets catch close shots through all five stages without enlarging protected parts',()=>{
  const eye={x:0,y:1.65,z:-10.05};
  for (let number=1;number<=FLOWER_COUNT;number++) {
    const f={...plantFlower(0,number),gaze:{...eye,yaw:0,pitch:-.3,tuck:0}};
    for (const stage of [0,3,4]) {
      f.hp.fill(0,0,stage);
      f.hit.fill(0,0,stage);
      const parts=flowerTargets(f,4);
      assert.equal(parts.length,5-stage);
      for (const p of parts) {
        const {margin}=p.collider;
        if (!p.exposed) {
          assert.equal(margin,undefined);
          continue;
        }
        assert.ok(margin>=.08 && margin<=.30);
        // Circle the lock with real sight rays, including all nearer ink.
        let hits=0;
        for (let j=0;j<24;j++) {
          const a=j*Math.PI/12;
          const dir=sightDirection({...p,x:p.x+.2*Math.sin(a),y:p.y+.2*Math.cos(a)},eye);
          const d=actorRay(eye,dir,p);
          if (Number.isFinite(d) && parts.every(q=>q===p || actorRay(eye,dir,q,d)>=d)) hits++;
        }
        const floor=[4,6,7,78,108,117].includes(number) ? 20 : 9;
        assert.ok(hits>=floor,'FF '+number+' '+p.name+' caught '+hits+'/24');
      }
    }
  }
});

test('a graze waits for the painted edge and never steals a direct shot or fills a large gap',()=>{
  const dir={x:0,y:0,z:1}, from={x:0,y:0,z:0};
  const box={xMin:-2,xMax:2,yMin:-2,yMax:2,zMin:2.8,zMax:3.2};
  const mesh=new Float32Array([.1,-1,3, .1,1,3, 1,0,3, -1,-1,3, -1,1,3, -2,0,3]);
  const collider={box,mesh,margin:.2,ink:[]};
  assert.equal(actorRay(from,dir,{collider},2.99),Infinity);
  assert.equal(actorRay(from,dir,{collider},3),3);
  assert.equal(actorRay({...from,x:-.5},dir,{collider}),Infinity);
  // Even if the other part is a whole simulation step farther away.
  collider.ink.push({box:{...box,zMin:4,zMax:4},mesh:new Float32Array([-1,-1,4,1,-1,4,0,1,4])});
  assert.equal(actorRay(from,dir,{collider},3.1),Infinity);
});

test('ordinary hits wince and spring back on the shared rig without moving the foot',()=>{
  const f=plantFlower(0,7);
  for (const i of [0,1,2,3,4]) {
    const start=i<3 ? 0 : i;
    f.hp.fill(0,0,start);
    f.hit.fill(0,0,start);
    const hurt=strikeFlower(f,i,4);
    const pose=flowerPose(hurt,4.06);
    if (i<4) assert.ok(pose.blink>.3 && pose.talk>.6);
    assert.ok(pose.recoil[i]>.8);
    const rest=flowerTargets(f,4.06), moved=flowerTargets(hurt,4.06);
    const mesh=parts=>parts.find(p=>p.flowerPart===i).collider.mesh;
    assert.notDeepEqual(mesh(moved),mesh(rest));
    if (i===4) for (let j=0;j<mesh(rest).length;j+=3) {
      if (mesh(rest)[j+1]<.16) assert.deepEqual(mesh(moved).slice(j,j+3),mesh(rest).slice(j,j+3));
    }
    // The body settles while the mouth is still finishing the line.
    assert.equal(flowerPose(hurt,4.3).recoil,undefined);
    assert.deepEqual(flowerPose(hurt,5.1),flowerPose(f,5.1));
  }
});

test('Plane Pals keeps both lower loops shootable while the head talks and recoils', () => {
  for (const [yaw,pitch] of [[-.2,-.32],[0,-.3],[.2,-.33],[.1,-.48],[0,-.2]]) {
    const eye={x:Math.tan(yaw)*15.78,y:1.7,z:pitch<-.4 ? -5.5 : -10.05};
    const f={...plantFlower(0,14),gaze:{...eye,yaw,pitch,tuck:0}};
    for (const t of [1,1.1,1.2,1.5,1.7,1.9,2,2.3,2.6,2.9]) {
      const state=t<1.5 ? f : t<2 ? {...f,charge:{at:1.48,windup:.6}} : {...f,spit:2};
      const targets=flowerTargets(state,t);
      for (const loop of targets.slice(0,2)) {
        const dir=sightDirection(loop,eye), d=actorRay(eye,dir,loop);
        assert.ok(Number.isFinite(d));
        for (const other of targets) if (loop!==other)
          assert.ok(actorRay(eye,dir,other)>=d-.001,loop.name+' behind '+other.name);
      }
    }
  }
});

test('the draw picks unseen flowers, then unfinished flowers, then rematches', () => {
  const all=Array.from({length:FLOWER_COUNT},(_,i)=>i+1);
  for (const number of all) {
    const draw=()=>(number-.5)/FLOWER_COUNT;
    assert.equal(drawFlowerNumber(null,null,draw), number);
    assert.equal(drawFlowerNumber({fought:all,beaten:all},null,draw), number);
    assert.notEqual(drawFlowerNumber(null,number,draw), number);
  }
  const missing=(...ids)=>all.filter(n=>!ids.includes(n));
  const some={fought:missing(7,44),beaten:missing(3,7,44)};
  assert.equal(drawFlowerNumber(some,3,()=>0),7);
  assert.equal(drawFlowerNumber(some,3,()=>.9999),44);
  assert.equal(drawFlowerNumber({fought:all,beaten:missing(3,44)},44,()=>.99),3);
  assert.equal(drawFlowerNumber({fought:all,beaten:missing(44)},44,()=>0),44);
});

test('a dodging borrower can beat all 128 in shuffled order with one press each', () => {
  const m=origin(), store=new ScoreStore(null), id='a'.repeat(64);
  m.flowerBook=()=>({id,progress:store.flowers.get(id),record:(n,won)=>store.recordFlower(id,n,won)});
  let seed=812;
  m.flowerRandom=()=>(seed=seed*16807%2147483647)/2147483647;
  assert.ok(m.pressFlower(0));
  const gun=m.held(0), starts=[], clears=[], volleys=new Map();
  let sign=1, until=0, lastCharge, lastShot, end;
  for (let seq=1;seq<(20*FLOWER_COUNT+RESET_SECONDS)*HZ && m.flower;seq++) {
    const {number,charge,ball}=m.flower;
    if (number!==starts.at(-1)) {
      starts.push(number);
      assert.equal(new Set(starts).size,starts.length);
      assert.ok(store.flowers.get(id).fought.includes(number));
      assert.ok(isFlowerGun(m.held(0).id));
      assert.deepEqual(m.flower.hp,flowerStats(m.flower).hp);
      assert.ok(!charge && !ball);
    }
    if (charge && charge.at!==lastCharge) {
      lastCharge=charge.at;
      sign=-sign;
      until=m.tick+Math.round(.25*HZ); // same length as an accessible sidestep
    }
    if (ball && ball.at!==lastShot) {
      lastShot=ball.at;
      const dirs=fireDirections(ball);
      assert.equal(dirs.length,number<5 ? 1 : number<9 ? 2 : 3);
      for (const {x,y,z} of dirs) assert.ok(Math.abs(Math.hypot(x,y,z)-1)<1e-6);
      volleys.set(number,(volleys.get(number)||0)+1);
    }
    const target=m.flowerParts().find(part=>part.exposed);
    const player=m.seats[0].player;
    assert.ok(player.alive,'died on FF '+number);
    const dir=target && sightDirection(target,player);
    m.input(0,[{seq,yaw:dir ? Math.atan2(dir.x,dir.z)*180/Math.PI : 0,
      pitch:dir ? Math.asin(dir.y)*180/Math.PI : 0,fwd:0,right:m.tick<until ? sign : 0,
      use:!!target,lock:target?.id}]);
    m.step();
    if (m.flower && flowerStage(m.flower)==='down' && clears.at(-1)!==number) {
      clears.push(number);
      assert.deepEqual(m.snapshot().flower.clearedBy,[0]);
      assert.equal(m.seats[0].kills,clears.length);
      assert.ok(store.flowers.get(id).beaten.includes(number));
      assert.equal(m.held(0),null);
      end=m.tick;
    }
    if (!m.flower && clears.length<FLOWER_COUNT) {
      assert.ok(!m.items.has(gun.id));
      Object.assign(m.seats[0].player,atStone);
      assert.equal(m.held(0),null,'empty hands after FF '+number);
      assert.ok(m.pressFlower(0),'draw after FF '+number);
    }
  }
  const all=Array.from({length:FLOWER_COUNT},(_,i)=>i+1);
  assert.deepEqual(store.flowers.get(id),{fought:all,beaten:all});
  assert.notDeepEqual(starts,all);
  assert.deepEqual([...starts].sort((a,b)=>a-b),all);
  assert.deepEqual(clears,starts);
  assert.equal(volleys.size,FLOWER_COUNT);
  assert.ok(volleys.get(16)>volleys.get(1));
  assert.equal(m.flower,null);
  assert.equal(m.tick,end+HZ*3.5);
  assert.ok(!m.items.has(gun.id));
  Object.assign(m.seats[0].player,atStone);
  assert.ok(m.pressFlower(0));
  assert.notEqual(m.flower.number,starts.at(-1));
  assert.deepEqual(store.flowers.get(id),{fought:all,beaten:all});
});

test('every new fight draws on press, even after a delay or another game', () => {
  for (const action of ['resume','leave','expire','scheme']) {
    const m=room();
    for (const part of m.flowerParts()) for (let i=0;i<part.max;i++)
      m.hitFlower(part,{x:part.x,y:part.y,z:part.z,owner:0},{x:0,y:0,z:1});
    assert.equal(m.held(0),null);
    m.tick=Math.round(resetAt(m.flower)*HZ)-1;
    m.step();
    assert.equal(m.flower,null);
    let draws=0;
    m.flowerRandom=()=>{draws++; return .75;};
    if (action==='leave') { m.leave(0); m.join(); }
    if (action==='expire') m.tick+=IDLE_SECONDS*HZ;
    if (action==='scheme') { m.setStageScheme('flying-heads'); m.setStageScheme('practice'); }
    Object.assign(m.seats[0].player,atStone);
    assert.ok(m.pressFlower(0));
    assert.equal(m.flower.number,97);
    assert.equal(draws,1);
  }
});

test('a spread sweeps each path, spares bystanders and only hits each borrower once', () => {
  const m=room(), buddy=m.join(), onlooker=m.join();
  Object.assign(m.seats[buddy].player,atStone,{x:.45});
  assert.ok(m.pressFlower(buddy));
  m.flower=plantFlower(0,16);
  until(m,()=>m.flower.ball);
  const ball=m.flower.ball;
  const [main,side]=fireDirections(ball);
  const spot=dir=>fireballAt(ball,ball.at+(-10.05-ball.z)/dir.z/ball.speed,dir);
  const to=spot(side), center=spot(main);
  assert.ok(Math.abs(to.x-center.x)>3);
  Object.assign(m.seats[buddy].player,atStone,{x:to.x});
  Object.assign(m.seats[onlooker].player,atStone,{z:-8});
  until(m,()=>!m.flower.ball);
  const after=100-flowerStats(m.flower).damage;
  assert.equal(m.seats[0].player.health,after);
  assert.equal(m.seats[buddy].player.health,after);
  assert.equal(m.seats[onlooker].player.health,100);
  assert.equal(m.events.filter(e=>e.type==='flowerpop').length,3);
});

test('each living sculpture tracks with its own eye strokes and blinks', async () => {
  const {flowerModel}=await import('../flower-cast.mjs');
  for (let number=1;number<=FLOWER_COUNT;number++) {
    const f=plantFlower(0,number), face=flowerModel(number).parts[3];
    const eye=(side,x,t)=>{
      // Hold the neck still between gaze samples to isolate the eye motion.
      const gaze={x,y:5,z:-4,yaw:0,pitch:0};
      const {mesh}=flowerRig(flowerPose({...f,gaze},t),t).part(3);
      const pupil='pupil'+side;
      const ink=face.runs.some(r=>r.name===pupil) ? pupil : 'eye'+side;
      const first=face.runs.findIndex(r=>r.name===ink), last=face.runs.findLastIndex(r=>r.name===ink);
      const v=mesh.subarray(face.ends[first-1],face.ends[last]);
      const xs=v.filter((_,i)=>i%6===0), ys=v.filter((_,i)=>i%6===1);
      return {x:(Math.min(...xs)+Math.max(...xs))*.5,height:Math.max(...ys)-Math.min(...ys)};
    };
    for (const side of ['L','R']) {
      const left=eye(side,-3,1.5), right=eye(side,3,1.5), shut=eye(side,3,1.7);
      assert.ok(right.x>left.x+.01,'FF '+number+' gaze '+side);
      assert.ok(shut.height<right.height*.35,'FF '+number+' blink '+side);
    }
  }
});
