import test from 'node:test';
import assert from 'node:assert/strict';
import { FOUNDRY, SILT, PARTITIONS } from '../partitions.mjs';
import { BLACKOUT, battlefield, fieldSpawn, fieldCommand, fieldWord, zombieField, FOUNDRY_MAT } from '../battlefields.mjs';
import { CFG, HOME_ROOM, HZ, MAX_PLAYERS, halfOf, placeFor, roofBoxes, bodyBox, surfaceHit } from '../world.mjs';
import { Trampoline } from '../trampoline.mjs';
import { Match } from '../match.mjs';
import { rackFor } from '../armory.mjs';
import { ZombieWaves } from '../zombie-waves.mjs';
import { sampleSurvival, survivalObjective, drawZombie } from '../zombie-art.mjs';

const up={x:0,y:0,z:1};
function game(part,count=1) {
  const room=part===BLACKOUT ? part.key : part.name+'-zombies', field=battlefield(room);
  const m=new Match();
  m.half=halfOf(room);
  m.setWalls(roofBoxes(m.half,room));
  m.spawnAt=seat=>fieldSpawn(field,seat,CFG.eyeHeight);
  if (part===FOUNDRY) m.trampoline=new Trampoline([],FOUNDRY_MAT);
  m.survival=new ZombieWaves(field);
  m.setObjects(rackFor(room));
  for (let i=0;i<count;i++) m.join();
  m.step();
  return m;
}
const players=m=>m.seats.filter(Boolean).map(s=>s.player);
function start(m,wave=1) {
  const w=m.survival;
  w.wave=wave-1;
  w.start(m,players(m));
  return w;
}
function pose(z,x,zAt,floor) {
  Object.assign(z,{x,y:floor+CFG.eyeHeight,z:zAt,yaw:180,ready:0});
  z.box=bodyBox(z);
  return z;
}
function advance(m,n) { for(let i=0;i<n;i++) m.step(); }

test('Raxbowl chat and AC words resolve to isolated co-op rooms',()=>{
  assert.equal(placeFor('zombies'),'foundry-zombies');
  assert.equal(fieldCommand('/zombies',HOME_ROOM,HOME_ROOM),'foundry-zombies');
  assert.equal(fieldCommand('hello /zombies',HOME_ROOM,HOME_ROOM),null);
  assert.equal(fieldCommand('/zombies alone',HOME_ROOM,HOME_ROOM),null);
  for (const part of [FOUNDRY,SILT]) {
    const key=part.name+'-zombies';
    assert.equal(fieldCommand('/'+part.name,HOME_ROOM,HOME_ROOM),part.key);
    assert.equal(fieldCommand('/bowl',key,HOME_ROOM),HOME_ROOM);
    assert.equal(fieldCommand('/zombies',part.key,HOME_ROOM),key);
    assert.equal(fieldCommand(' /ZOMBIES  '+part.name,HOME_ROOM,HOME_ROOM),key);
    assert.equal(fieldCommand('/'+part.name+' zombies',HOME_ROOM,HOME_ROOM),key);
    assert.equal(placeFor(key,true),key);
    assert.equal(placeFor(key,false),key);
    assert.equal(fieldWord(key),key);
    assert.equal(fieldWord(part.key),part.name);
    assert.equal(zombieField(part.key),null);
    assert.equal(zombieField(key),part);
    assert.ok(!PARTITIONS.some(p=>p.key===key));
    assert.equal(battlefield(key),battlefield(part.key));
    assert.equal(halfOf(key),part.half);
  }
});

for (const part of [FOUNDRY,SILT]) {
  const name=part.name+' · ';
  test(name+'all 16 starts can be hunted from both levels without walking through the floor',()=>{
    const m=game(part), w=m.survival, nav=w.paths;
    const p=players(m)[0];
    nav.aim([p]);
    assert.ok(nav.parent.every(i=>i>=0));
    const [x,z,height]=part===FOUNDRY ? [0,4.3,3.6] : [4.3,0,3];
    const lo=nav.map.closest(x,CFG.eyeHeight,z), hi=nav.map.closest(x,CFG.eyeHeight+height,z);
    assert.equal(lo.y,CFG.eyeHeight);
    assert.equal(hi.y,CFG.eyeHeight+height);
    assert.ok(!lo.edges.includes(hi.id));
    for(let i=0;i<MAX_PLAYERS;i++) {
      Object.assign(p,m.spawnAt(i));
      start(m,5);
      // Each attacker leaves the chase when it gets a clear attack.
      for(let j=0;j<HZ*32 && w.foes.length;j++) {
        m.tick++;
        w.step(m);
        w.foes=w.foes.filter(z=>!z.wind);
      }
      assert.equal(w.foes.length,0,'blocked path to seat '+i);
    }
  });

  test(name+'the countdown scales to the team and leaves room around every spawn',()=>{
    for (const n of [1,2,MAX_PLAYERS]) {
      const m=game(part,n), w=m.survival;
      assert.equal(w.phase,'ready');
      assert.equal(m.gunSafe,false);
      assert.ok(players(m).every(p=>m.held(p.seat)?.ammo>0));
      m.tick=w.until-2;
      m.step();
      assert.equal(w.foes.length,0);
      m.step();
      const snap=m.snapshot().survival;
      assert.equal(snap.phase,'fight');
      assert.equal(snap.wave,1);
      assert.equal(snap.foes.length,Math.min(16,2+n*2));
      assert.equal(new Set(w.foes.map(z=>z.node)).size,w.foes.length);
      for(const z of w.foes) {
        assert.ok(players(m).every(p=>Math.hypot(z.x-p.x,z.y-p.y,z.z-p.z)>4));
        assert.equal(z.kind,'walker');
      }
      assert.equal(m.flight(),null);
      assert.doesNotThrow(()=>JSON.stringify(snap));
    }
  });

  test(name+'shots pass through allies, kill once, reload and leave park walkers alone',()=>{
    const m=game(part,2), w=start(m), [p,ally]=players(m);
    const steel=part===FOUNDRY, x=steel ? 0 : 4.3, floor=steel ? 0 : 3;
    Object.assign(p,{x,y:floor+CFG.eyeHeight,z:-5,yaw:0,pitch:0});
    Object.assign(ally,{x,y:p.y,z:2});
    const z=pose(w.foes[0],x,3,floor);
    // Hold the victim still during flight, as it would be while winding up.
    z.wind={start:m.tick,end:m.tick+HZ,seat:0,life:p.life};
    w.foes=[z];
    const gun=m.held(0);
    gun.ammo=1;
    m.fireGun(p,gun,{});
    assert.ok(gun.ammo>1);
    advance(m,30);
    assert.equal(w.kills,1);
    assert.equal(m.seats[0].kills,1);
    assert.equal(w.phase,'break');
    assert.equal(m.seats[1].player.health,100);
    assert.equal(m.events.filter(e=>e.type==='gib' && e.zombie).length,1);
    assert.ok(!m.events.some(e=>e.type==='hit' && e.seat===1));
    assert.deepEqual(m.zombieKills,[]);
    m.hitCreature(z,{...z,owner:0},up);
    assert.equal(w.kills,1);
    m.hit(m.seats[1].player,0,100,up,6,'kick');
    m.damage(1,100,0);
    assert.equal(m.seats[1].player.health,100);
    assert.equal(m.seats[1].player.vz,0);
  });

  test(name+'a teammate respawns armed, a wipe holds the result until departure',()=>{
    const m=game(part,2), w=start(m), old=m.held(0);
    Object.assign(m.seats[0].player,{x:0,z:0,y:CFG.eyeHeight});
    m.damage(0,100,-1);
    m.step();
    assert.equal(old.holder,-1);
    assert.equal(old.x,old.home.x);
    assert.equal(w.phase,'fight');
    advance(m,HZ);
    assert.ok(m.seats[0].player.alive && m.held(0)?.ammo>0);
    m.damage(1,100,-1);
    m.damage(0,100,-1);
    m.step();
    assert.equal(w.phase,'lost');
    assert.equal(w.foes.length,0);
    assert.equal(m.fieldReturnAt,m.tick+5*HZ);
    advance(m,7*HZ);
    assert.equal(w.phase,'lost');
    assert.equal(w.wave,1);
    assert.equal(w.kills,0);
    assert.ok(players(m).every(p=>!p.alive && !p.midlife));
    m.leave(0);
    assert.equal(w.phase,'lost');
    assert.equal(m.fieldReturnAt,w.until);
    m.leave(1);
    assert.equal(w.phase,'ready');
    assert.equal(w.foes.length,0);
    assert.equal(w.until,0);
    assert.equal(survivalObjective(w.snapshot(),m.tick,null).action,'Sign in to play');
  });
}

test('spitters telegraph a fixed spot, respect cover, and can be dodged',()=>{
  const m=game(SILT),w=start(m,2),[p]=players(m);
  const z=w.foes.find(z=>z.kind==='spitter');
  pose(z,0,-5,3);
  Object.assign(p,{x:0,z:-9,y:4.7});
  w.pursue(m,z,[p]);
  assert.ok(!z.wind,'market screen blocks the spit');
  pose(z,4.3,-4,3);
  p.x=4.3;
  w.pursue(m,z,[p]);
  const snap=w.snapshot();
  assert.deepEqual(snap.foes.find(f=>f.id===z.id).wind.aim,[4.3,3,-9]);
  assert.match(survivalObjective(snap,m.tick,p).action,/dodge/i);
  p.x+=2;
  assert.doesNotMatch(survivalObjective(snap,m.tick,p).action,/dodge/i);
  m.tick=z.wind.end;
  w.pursue(m,z,[p]);
  assert.equal(p.health,100);
  p.x=4.3;
  m.tick=z.ready;
  w.pursue(m,z,[p]);
  m.tick=z.wind.end;
  w.pursue(m,z,[p]);
  assert.equal(p.health,85);
});

test('a walker holds striking distance during cooldown and cannot bite through a bridge',()=>{
  const m=game(SILT),w=start(m),[p]=players(m);
  Object.assign(p,{x:4.3,y:4.7,z:0});
  const z=pose(w.foes[0],4.3,0,0);
  w.pursue(m,z,[p]);
  assert.ok(!z.wind);
  pose(z,4.3,1,3);
  w.pursue(m,z,[p]);
  assert.ok(z.wind);
  m.tick=z.wind.end;
  w.pursue(m,z,[p]);
  assert.equal(p.health,86);
  for(let i=0;i<30;i++){ m.tick++; w.pursue(m,z,[p]); }
  assert.equal(z.z,1);
  m.tick=z.ready;
  w.pursue(m,z,[p]);
  p.life++;
  m.tick=z.wind.end;
  w.pursue(m,z,[p]);
  assert.equal(p.health,86,'an attack cannot follow a player into a new life');
});

test('rocket splash clears an exposed group and stops at Foundry cover',()=>{
  const m=game(FOUNDRY),w=start(m);
  const [near,far,hidden]=w.foes;
  pose(near,4.4,-2,0);
  pose(far,2.1,-2,0);
  pose(hidden,4.4,1.9,0);
  w.foes=[near,far,hidden];
  m.explode({x:4.4,y:1,z:-1.1,owner:0},-1);
  assert.equal(w.kills,1);
  assert.equal(far.shots,1);
  assert.equal(hidden.shots,2);
});

test('all four silhouettes render, interpolate across north, and disappear on the killing tick',()=>{
  const w=start(game(SILT),4);
  const a=w.snapshot();
  assert.deepEqual(new Set(a.foes.map(f=>f.kind)),new Set(['walker','runner','brute','spitter']));
  const b=w.snapshot();
  Object.assign(a.foes[0],{yaw:350,x:0});
  Object.assign(b.foes[0],{yaw:10,x:1,hp:1});
  b.foes.find(z=>z.kind==='spitter').wind={start:10,end:20,aim:[0,3,0]};
  b.foes.pop();
  const frame=sampleSurvival([{tick:10,survival:a},{tick:20,survival:b}],15);
  assert.equal(frame.foes[0].yaw,360);
  assert.equal(frame.foes[0].x,.5);
  assert.equal(frame.foes[0].hp,1);
  assert.equal(frame.foes.length,b.foes.length);
  for(const z of frame.foes) {
    let calls=0;
    drawZombie((mesh,...pose)=>{
      calls++;
      assert.ok(mesh.length && mesh.every(Number.isFinite));
      assert.ok(pose.every(Number.isFinite));
    },z,15);
    assert.equal(calls,z.wind?.aim ? 8 : 6);
  }
});

test('a clear heals survivors and holds the final score for the trip back to Raxbowl',()=>{
  const m=game(SILT), w=start(m), p=players(m)[0];
  p.health=57;
  for(let i=1;i<=5;i++){
    assert.equal(w.wave,i);
    for(const z of [...w.foes]) {
      m.hitCreature(z,{...z,owner:0,power:5},up);
    }
    w.step(m);
    assert.equal(w.phase,i===5 ? 'won' : 'break');
    assert.equal(p.health,i===1 ? 87 : 100);
    assert.equal(w.until-m.tick,(i===5 ? 5 : 4)*HZ);
    if(i===5) assert.equal(w.kills,40);
    m.tick=w.until;
    w.step(m);
  }
  assert.equal(w.kills,40);
  assert.equal(w.wave,5);
  assert.equal(w.phase,'won');
  assert.equal(w.foes.length,0);
  assert.equal(m.fieldReturnAt,m.tick);
  assert.match(survivalObjective(w.snapshot(),m.tick-3*HZ,p).action,/40 kills.*Bowl in 3/);
  m.leave(0);
  assert.equal(m.fieldReturnAt,0);
  assert.equal(w.phase,'ready');
});

test('a player can complete each court with ordinary shots, respecting cover and fire rate',()=>{
  for(const part of [FOUNDRY,SILT,BLACKOUT]) {
    const m=game(part),w=m.survival;
    for(let i=0;i<120*HZ && !['won','lost'].includes(w.phase);i++) {
      const p=m.seats[0].player, gun=m.held(0);
      if (p.alive && gun && m.tick>=gun.ready) {
        let aim, nearest=Infinity;
        for (const z of w.foes) {
          const x=z.x-p.x,y=z.y-p.y,dz=z.z-p.z,d=Math.hypot(x,y,dz);
          if (d>=nearest || surfaceHit(p,{x:x/d,y:y/d,z:dz/d},d,m.objects,m.tick/HZ,m.half,null,m.slab)) continue;
          nearest=d;
          aim={yaw:Math.atan2(x,dz)*180/Math.PI,pitch:Math.atan2(y,Math.hypot(x,dz))*180/Math.PI};
        }
        if (aim) m.fireGun(Object.assign(p,aim),gun,{});
      }
      m.step();
    }
    assert.equal(w.phase,'won',part.name);
    assert.equal(w.kills,40);
    assert.equal(m.phase,'waiting');
  }
});
