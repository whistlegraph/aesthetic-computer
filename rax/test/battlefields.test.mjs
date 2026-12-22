import test from 'node:test';
import assert from 'node:assert/strict';
import { FOUNDRY, SILT, PARTITIONS, clearOfOrigin, crossing, roundRouter } from '../partitions.mjs';
import { middle } from '../lattice.mjs';
import { battlefield, fieldSpawn, FOUNDRY_MAT } from '../battlefields.mjs';
import { fieldModel, foundryBed } from '../battlefield-art.mjs';
import { CFG, HOME_ROOM, HORIZON, HZ, MAX_PLAYERS, halfOf, move, placeFor, roofBoxes,
  spawn, surfaceHit, worldPlace } from '../world.mjs';
import { Trampoline } from '../trampoline.mjs';
import { Match } from '../match.mjs';
import { rackFor } from '../armory.mjs';
import { Rounds } from '../rounds.mjs';

const steel = battlefield(FOUNDRY.key), stone = battlefield(SILT.key);
const close = (a,b) => assert.ok(Math.abs(a-b) < .001, a+' should be '+b);

function game(field, seats = 2) {
  const m = new Match();
  m.half = halfOf(field.key);
  m.setWalls(roofBoxes(m.half,field.key));
  m.spawnAt = seat => fieldSpawn(field,seat,CFG.eyeHeight);
  if (field === steel) m.trampoline = new Trampoline([],FOUNDRY_MAT);
  m.setObjects(rackFor(field.key));
  for (let i=0; i<seats; i++) m.join();
  m.step();
  return m;
}

// Feed ordinary movement commands to the same solver on the server and page.
function walk(field, x, z, floor, yaw, ticks, control = () => ({fwd:1}), bed) {
  let p = {...spawn(0),x,z,y:floor+CFG.eyeHeight,yaw};
  const path = [];
  for (let i=0; i<ticks; i++) {
    const cmd = {seq:i,yaw,pitch:0,fwd:0,right:0,buttons:0,...control(i)};
    p = move(p,cmd,[],i/HZ,field.boxes,false,null,field.half,undefined,bed);
    bed?.step([p],1/HZ);
    path.push(p);
  }
  return path;
}

for (const part of [FOUNDRY,SILT]) {
  const field = battlefield(part.key), name = part.name;
  test(name+' has a named and numbered address and a continuous edge for drones and rounds', () => {
    assert.ok(PARTITIONS.includes(part) && clearOfOrigin(part.cube));
    for (const address of [part.name,part.key,part.address]) {
      assert.equal(placeFor(address,true),part.key);
      assert.equal(placeFor(address,false),part.key);
    }
    assert.equal(worldPlace(part.key),false);
    assert.equal(halfOf(part.key),part.half);
    assert.equal(roofBoxes(part.half,part.key),field.boxes);
    const {z} = middle(part.cube);
    const here = {x:part.half+.5,y:5,z:0};
    assert.deepEqual(crossing(HOME_ROOM,HOME_ROOM,{...here,z}), {to:part.key,at:here});
    assert.equal(crossing(part.key,HOME_ROOM,here),null);
    const out = {...here,x:part.half+4};
    assert.deepEqual(crossing(part.key,HOME_ROOM,out), {to:HOME_ROOM,at:{...out,z}});
    const route = roundRouter(HOME_ROOM,HOME_ROOM,HORIZON);
    assert.equal(route({x:0,y:4,z:z*.4}),null);
    assert.equal(route({x:0,y:4,z:z*.6}).to,part.key);
  });

  test(name+' has a stable, armed start for every seat and respawns on the right storey', () => {
    const m = game(field, MAX_PLAYERS);
    assert.equal(field.starts.length,MAX_PLAYERS);
    assert.equal(m.items.size,MAX_PLAYERS);
    for (let seat=0; seat<MAX_PLAYERS; seat++) {
      const {x,y,z} = fieldSpawn(field,seat,CFG.eyeHeight);
      const p = m.seats[seat].player;
      close(p.x,x); close(p.y,y); close(p.z,z);
      assert.ok(p.alive && p.onGround);
      const gun = m.held(seat);
      assert.ok(field === steel ? gun.rocket : gun.auto || gun.scatter);
    }
    // Both these spawns have floors above the player.
    const seat = field === steel ? 4 : 6;
    m.roofBound = true;
    m.damage(seat,100,0);
    m.seats[seat].player.gibbed = true;
    m.linger(seat,true);
    m.linger(seat,false);
    for (let i=0; i<=HZ; i++) m.step();
    const p = m.seats[seat].player;
    assert.ok(p.alive && p.onGround && !p.skyEntry && !p.sitting);
    close(p.y,CFG.eyeHeight);
    assert.equal(m.toRoof.length,0);
  });

  test(name+' has solid overhead cover and separate pickup floors', () => {
    const [x,z,under,top] = field === steel ? [0,4.3,3.25,3.6] : [-4.3,0,2.55,3];
    const m = game(field,1);
    assert.equal(m.gunSafe,false);
    const p = m.seats[0].player;
    Object.assign(p,{x,z,y:CFG.eyeHeight,yaw:0,pitch:0});
    const ceiling = surfaceHit(p,{x:0,y:1,z:0},10,[],0,m.half,null,m.slab);
    close(ceiling.t,under-CFG.eyeHeight);
    assert.equal(ceiling.normal.y,-1);
    const jump = walk(field,x,z,0,0,40,i=>({buttons:+(i===0)}));
    close(Math.max(...jump.map(q=>q.y)),under-.2);
    const gun = m.held(0);
    m.release(gun,p,0,0);
    p.y += top;
    for (let i=0; i<2*HZ; i++) m.step();
    assert.equal(gun.holder,-1);
    assert.ok(gun.y >= 0 && gun.y < .02);
    m.seats[0].player.y = CFG.eyeHeight;
    m.step();
    assert.equal(gun.holder,0);
  });

  test(name+' scores an open shot and stops point-blank fire on the near face of cover', () => {
    for (const covered of [true,false]) {
      const m = game(field);
      const a = m.seats[0].player, b = m.seats[1].player;
      const [x,z,end,floor] = field === steel
        ? (covered ? [4.6,-1.45,2.25,0] : [0,-5,4,0])
        : (covered ? [0,-7.35,-5.15,3] : [4.3,-7,4,3]);
      Object.assign(a,{x,y:floor+CFG.eyeHeight,z,yaw:0,pitch:0});
      Object.assign(b,{x,y:a.y,z:end});
      const gun = m.held(0);
      m.fireGun(a,gun,{});
      if (covered && field === stone) {
        const predicted = new Rounds();
        predicted.fire(a,100,gun.muzzle,90,[],null,null,m.slab);
        close(predicted.mine[0].z,m.bullets[0].z);
        for (const t of [100,120]) predicted.step(t,[],0,m.half,null,m.slab);
        assert.ok(predicted.mine[0].vz < 0 && predicted.mine[0].z < -6.9);
      }
      for (let i=0; i<30; i++) m.step();
      assert.equal(m.seats[1].player.health,covered ? 100 : 0);
      assert.equal(m.seats[0].kills || 0,covered ? 0 : 1);
      if (covered && field === steel) {
        const blast = m.events.find(e=>e.type==='blast');
        assert.ok(blast.at.z < -1 && blast.at.z > -1.1);
        assert.ok(m.seats[0].player.health < 100);
      }
    }
  });

  test(name+' renders finite triangles with a small distant model', () => {
    const near = fieldModel(field), far = fieldModel(field,true);
    for (const model of [near,far]) {
      assert.ok(model.length && model.length%18===0 && model.every(Number.isFinite));
    }
    assert.ok(far.length/18 < 300 && far.length*10 < near.length);
  });
}

test('both pairs of stairs can be walked up and down without jumping', () => {
  for (const s of [1,-1]) {
    const up = s===1 ? 0 : 180, down = 180-up;
    for (const [field,x,z,start,face,ticks,goal] of [
      [steel,-11.7*s,-8*s,0,up,73,3.6], [steel,-11.7*s,3*s,3.6,down,74,0],
      [stone,15.5*s,s,0,up,66,3], [stone,15.5*s,12*s,3,down,78,0],
    ]) {
      const p = walk(field,x,z,start,face,ticks).at(-1);
      close(p.y,goal+CFG.eyeHeight);
      assert.ok(p.onGround);
      assert.ok(field === stone && goal===3 ? p.z*s > 10 : p.z*z < 0);
    }
  }
});

test('Silt has two gate crossings, a continuous lower route and a drop through the well', () => {
  for (const s of [1,-1]) {
    const gate = walk(stone,s*4.3,-s*13,3,s>0 ? 0 : 180,156);
    assert.ok(gate.every(p=>p.onGround) && gate.at(-1).z*s > 9);
    const canal = walk(stone,-s*13,0,0,90*s,166);
    assert.ok(canal.every(p=>p.onGround) && canal.at(-1).x*s > 14);
  }
  const fall = walk(stone,-4.3,0,3,90,62).at(-1);
  close(fall.y,CFG.eyeHeight);
  assert.ok(fall.onGround && fall.x > 4);
});

test('Foundry springs to the bridge and reaches the high landing on a second bounce', () => {
  for (const [delay,run,height] of [[48,26,3.6],[120,85,6.7]]) {
    const mat = new Trampoline([],FOUNDRY_MAT);
    const path = walk(steel,0,0,0,0,230,i=>({
      buttons:+(i<16), fwd:+(i>=delay && i<delay+run),
    }),mat);
    assert.ok(path.every(p=>Math.abs(p.z)<steel.half && p.alive));
    assert.ok(path.some(p=>p.y < CFG.eyeHeight-.32 && p.trampoline));
    const end = path.at(-1);
    assert.ok(end.onGround);
    close(end.y,height+CFG.eyeHeight);
  }
});

test('a rocket jump from the gallery clears the gap to the upper landing', () => {
  const m = game(steel,1), s = m.seats[0];
  Object.assign(s.player,{x:3,y:3.6+CFG.eyeHeight,z:-9.4,yaw:180,pitch:-85});
  m.useItem(s,{use:true});
  for (let seq=1; seq<90; seq++) {
    m.input(0,[{seq,yaw:180,pitch:0,buttons:+(seq===1),fwd:+(seq>=15 && seq<41),right:0}]);
    m.step();
  }
  const p = s.player;
  assert.ok(p.health>0 && p.health<100 && p.onGround && p.z < -11.7);
  close(p.y,6.7+CFG.eyeHeight);
});

test('a Foundry rocket banks off the same moving bed seen on the page', () => {
  const m = game(steel,1);
  const before = foundryBed(m.trampoline);
  const shot = {x:0,y:.05,z:0,owner:0,rox:true,born:m.tick,id:123,dir:{x:.6,y:-.8,z:0}};
  m.rockets.push(shot);
  m.stepRockets();
  assert.equal(m.rockets[0],shot);
  assert.ok(shot.dir.y > 0 && shot.y > 0 && m.trampoline.active);
  m.trampoline.step([],1/HZ);
  const snapshot = m.trampoline.snapshot();
  assert.notDeepEqual(foundryBed(snapshot),before);
  assert.deepEqual(foundryBed(snapshot),foundryBed(new Trampoline(snapshot,FOUNDRY_MAT)));
});
