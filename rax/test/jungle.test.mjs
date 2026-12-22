// node --test rax/test/jungle.test.mjs
import test from 'node:test';
import assert from 'node:assert/strict';
// Use the shipped Origin geometry and stones (as bowl-scheme.test.mjs does).
const context = process.env.NODE_TEST_CONTEXT;
delete process.env.NODE_TEST_CONTEXT;
const { Match, SCATTER_CLIP, SCATTER } = await import('../match.mjs');
const { HZ, move, halfOf, roofBoxes, placeFor, STAGE, STAGE_HALF } = await import('../world.mjs');
const { rackFor } = await import('../armory.mjs');
const { isRideBoard } = await import('../monowheel.mjs');
const { JUNGLE, JUNGLE_ROOM, JUNGLE_DOOR, JUNGLE_HOLE, JUNGLE_COINS, JUNGLE_DENS, JUNGLE_CHEST, trailX, trailY, jungleProgress, jungleComplete, hasCoin, jungleGun, inHole, jungleSpawn, jungleBoxes, jungleTrees } = await import('../jungle.mjs');
const { atJungleStone, popOut } = await import('../jungle-door.mjs');
if (context !== undefined) process.env.NODE_TEST_CONTEXT = context;

const EYE = 1.7;
const inside = (b, x, z, r = 0.3) => x > b.xMin - r && x < b.xMax + r && z > b.zMin - r && z < b.zMax + r;

test('the jungle is a room with a size and solids of its own: one trail, walled both sides', () => {
  assert.equal(placeFor(JUNGLE_ROOM), JUNGLE_ROOM);
  assert.equal(halfOf(JUNGLE_ROOM), JUNGLE.half);
  const boxes = roofBoxes(halfOf(JUNGLE_ROOM), JUNGLE_ROOM);
  assert.ok(boxes[0].slab, 'its block is under everything');
  for (const b of jungleBoxes()) assert.ok(boxes.includes(b));
  assert.ok(jungleTrees().length >= 10);
  assert.equal(JUNGLE_COINS.length,60);
  assert.ok(JUNGLE_COINS.at(-1).z < JUNGLE_CHEST.z && JUNGLE_CHEST.z < JUNGLE_HOLE.z);
  for (let z = JUNGLE_DOOR.z + 1; z < JUNGLE_HOLE.z; z += .15) {
    // Follow the coin line, pass to the right of the chest, then head home.
    const x = Math.abs(z-JUNGLE_CHEST.z)<1.6 ? -1.95 : trailX(z);
    for (const b of jungleBoxes()) assert.ok(!inside(b,x,z,.4) || b.stair, `trail clear at ${z}`);
    for (const side of [-1,1]) assert.ok(jungleBoxes().some(b => b.jungle==='thicket' && inside(b,side*(JUNGLE.trail+1),z,0)));
  }
  for (const c of JUNGLE_DENS)
    for (const b of jungleBoxes()) assert.ok(!inside(b,c.x,c.z,.55) || b.stair);
});

test('the way home is backed by a solid stone and the treasure hole is a separate exit', () => {
  assert.ok(jungleBoxes().some(b=>b.jungle==='window' && inside(b,0,JUNGLE_DOOR.z-.1)));
  assert.ok(inHole({ x: JUNGLE_HOLE.x, z: JUNGLE_HOLE.z }) && !inHole({ x: JUNGLE_HOLE.x, z: JUNGLE_HOLE.z - 2 }));
  for (let seat = 0; seat < 16; seat++) {
    const at = jungleSpawn(seat);
    for (const b of jungleBoxes()) assert.ok(!inside(b, at.x, at.z), `seat ${seat} arrives clear of ${b.jungle}`);
  }
});

test('returning from a bite or the treasure puts a new arrival by the palm just once', () => {
  const m = new Match();
  m.half = STAGE_HALF;
  m.setWalls(roofBoxes(STAGE_HALF, STAGE));
  m.setStageScheme('practice');
  const seat = m.join();
  const body = () => m.seats[seat].player;
  const stand = (at) => Object.assign(body(), { skyEntry: false, alive: true, ...at });
  assert.ok(m.slab.ship, 'the bowl');
  stand({ x: 0, z: 0, y: EYE });
  assert.equal(atJungleStone(body()),false);
  const before = popOut();
  stand({ x: before.x, z: before.z, y: before.y + EYE });
  assert.ok(atJungleStone(body()));
  assert.ok(m.bikes.every(isRideBoard), 'no retired cabin bike beside the palm');
  for (let k=0;k<7*HZ;k++) m.step();
  assert.equal(m.snapshot().jungleDoor,undefined);
  assert.equal(m.popFromJungle(seat), false, 'not a body that has been here a while');
  const back = m.join();
  assert.equal(m.popFromJungle(back), true);
  const came = m.seats[back].player;
  assert.ok(Math.hypot(came.x - before.x, came.z - before.z) < 0.01 && !came.skyEntry);
  assert.ok(atJungleStone(came));
  assert.equal(m.popFromJungle(back), false, 'once');
});

function trail(award) {
  const m = new Match();
  m.half = halfOf(JUNGLE_ROOM);
  m.setWalls(roofBoxes(m.half, JUNGLE_ROOM));
  m.startJungle(award);
  m.setObjects(rackFor(JUNGLE_ROOM));
  return m;
}

function command(m, seat, input) {
  m.input(seat, [{seq:m.seats[seat].ack+1, fwd:0, right:0, yaw:0, pitch:0, ...input}]);
}

test('each ridge supports jumps both ways and a dropped shotgun can be retrieved at the summit', () => {
  const m=trail(), seat=m.join(), s=m.seats[seat];
  m.jungle.cats.fill(null);
  for (const [start,summit,end,height] of [[-35,-25,-13,2.4],[-9,4,22,3.3],[26,39,55,3.6]]) {
    assert.ok(Math.abs(trailY(summit)-height)<.001);
    for (const fwd of [1,-1]) {
      let z=fwd>0 ? start-5 : end+5;
      let p={...s.player,x:0,z,y:EYE,vz:10*fwd,onGround:true};
      for (let t=0;t<2*HZ;t++) {
        const jump=t%42===0;
        p=move(p,{buttons:+jump,jumpPressed:jump,yaw:0,pitch:0,fwd,right:0},[],t/HZ,m.walls,false,null,m.half);
        assert.ok(p.y-EYE>=trailY(p.z)-.001,'above ground at '+p.z);
      }
      assert.ok(fwd*(p.z-z)>16);
    }
    const gun=m.held(seat);
    Object.assign(s.player,{x:0,z:summit,y:height+EYE});
    command(m,seat,{drop:true});
    m.step();
    s.player.x=-3.75;
    for (let i=0;i<2*HZ;i++) m.step();
    assert.ok(Math.abs(gun.y-trailY(gun.z))<.04);
    assert.equal(gun.holder,-1);
    Object.assign(s.player,{x:gun.x,z:gun.z,y:trailY(gun.z)+EYE});
    m.step();
    assert.equal(m.held(seat),gun);
  }
});

test('one shotgun per runner, a full tube at entry, and no wave timer', () => {
  const m = trail();
  const seat = m.join();
  const gun = m.held(seat);
  assert.equal(gun.id, jungleGun(seat));
  assert.ok(gun.scatter && !gun.auto);
  assert.equal(gun.ammo, SCATTER_CLIP);
  assert.equal(m.snapshot().items.length, 1);
  assert.equal(m.snapshot().jungle.cats.length, JUNGLE_DENS.length);
  assert.equal(m.snapshot().wave, undefined);
  assert.equal(m.snapshot().bikes, undefined, 'no vehicle parked on the trail');
  assert.equal(m.snapshot().heads, undefined);
  assert.equal(m.waves, false);
  for (let k=0; k<5*HZ; k++) m.step();
  assert.ok(m.jungle.cats.every(cat => cat.phase === 0), 'the arrival is safe');
  command(m,seat,{fire:true});
  m.step();
  assert.equal(m.rockets.length,0,'legacy fire uses the shotgun too');
  assert.equal(m.bullets.length, SCATTER);
  assert.equal(gun.ammo, SCATTER_CLIP-1);
  m.setObjects(rackFor(JUNGLE_ROOM));
  command(m,seat,{use:true});
  m.step();
  assert.equal(m.held(seat).ammo, SCATTER_CLIP-1, 'pumping');
  assert.equal(m.events.filter(e=>e.type==='shot').length, 1);
  gun.ammo=0;
  command(m,seat,{use:true});
  m.step();
  assert.equal(m.held(seat),gun,'a dry shot keeps the gun');
  m.leave(seat);
  assert.equal(m.bullets.length, 0);
  assert.equal(m.snapshot().items.length, 0);
  assert.equal(m.join(),seat);
  assert.equal(m.held(seat).ammo,SCATTER_CLIP);
});

test('a loaned shotgun can be dropped and recovered only by its runner', () => {
  const m=trail(), a=m.join(), b=m.join();
  const gun=m.held(a);
  gun.ammo=2;
  command(m,a,{drop:true,use:true});
  command(m,b,{drop:true});
  m.step();
  assert.equal(gun.thrownBy,-1);
  assert.ok(!m.held(a) && !m.held(b));
  Object.assign(m.seats[a].player,{x:-4,z:-63});
  Object.assign(m.seats[b].player,{x:gun.x,z:gun.z+1});
  for (let i=0;i<2*HZ;i++) m.step();
  assert.equal(gun.holder,-1);
  assert.ok(!m.events.some(e=>e.type==='explode'));
  Object.assign(m.seats[a].player,{x:gun.x,z:gun.z});
  m.step();
  assert.equal(m.held(a),gun);
  assert.equal(gun.ammo,2);
});

test('gold refills a shell, once per coin per runner, even across both halves of the trail', () => {
  const m = trail();
  const a=m.join(), b=m.join();
  const first=m.seats[a], second=m.seats[b];
  const gun=m.held(a);
  gun.ammo=0;
  const stand = (s,i) => {
    const {x,z}=JUNGLE_COINS[i];
    Object.assign(s.player,{x,z,y:trailY(z)+EYE});
    m.step();
  };
  const before=m.snapshot().jungle.runners[a];
  stand(first,0);
  stand(first,0);
  assert.equal(gun.ammo,1);
  assert.equal(first.run.gold,1);
  assert.ok(!hasCoin(before,0),'an old snapshot is immutable');
  assert.equal(second.run.gold,0);
  stand(second,0);
  assert.equal(second.run.gold,1);
  assert.equal(m.held(b).ammo,SCATTER_CLIP);
  for (const i of [31,32,59]) stand(first,i);
  assert.equal(first.run.gold,4);
  const snapshot = JSON.parse(JSON.stringify(m.snapshot().jungle));
  JUNGLE_COINS.forEach((coin,i) => assert.equal(hasCoin(snapshot.runners[a],i),[0,31,32,59].includes(i)));
  assert.equal(m.events.filter(e=>e.type==='jungle-coin').length,5);
  m.leave(a);
  assert.equal(m.join(),a);
  assert.equal(m.seats[a].run.gold,0);
  assert.equal(second.run.gold,1);
});

test('shot passes a teammate, stops at solid cover, and clears a cat for both runners', () => {
  const m = trail();
  const a=m.join(), b=m.join();
  const cat=m.jungle.cats[0], x=cat.x;
  Object.assign(m.seats[a].player,{x,z:cat.z-11});
  Object.assign(m.seats[b].player,{x,z:cat.z-8});
  const wall = {type:'box',xMin:-4,xMax:4,yMin:0,yMax:4,zMin:cat.z-6,zMax:cat.z-5};
  m.setWalls([...roofBoxes(m.half,JUNGLE_ROOM),wall]);
  command(m,a,{use:true,lock:'head:'+cat.id});
  for (let k=0;k<16;k++) m.step();
  assert.equal(m.bullets.length,0);
  assert.equal(m.jungle.cats[0],cat);
  assert.equal(m.seats[b].player.health,100);
  m.setWalls(roofBoxes(m.half,JUNGLE_ROOM));
  command(m,b,{use:true});
  for (let k=0;k<20;k++) m.step();
  assert.equal(m.jungle.cats[0],null);
  assert.equal(m.seats[b].kills,1);
  assert.equal(m.events.filter(e=>e.type==='jungle-hit').length,1);
  m.leave(b);
  m.step();
  assert.equal(m.jungle.cats[0],null,'still clear for the other runner');
  m.leave(a);
  m.step();
  const next=m.jungle.cats[0];
  assert.notEqual(next.id,cat.id);
  assert.equal(next.phase,0);
});

test('a missed pounce lands and the cat returns to its den when the trail empties', () => {
  const m=trail(), seat=m.join(), cat=m.jungle.cats[0];
  const p=m.seats[seat].player;
  Object.assign(p,{x:cat.x,z:cat.z-4});
  for (let k=0;k<HZ && cat.phase!==3;k++) m.step();
  assert.equal(cat.phase,3);
  assert.ok(cat.y>.9);
  Object.assign(m.seats[seat].player,{z:-62});
  m.step();
  assert.equal(cat.phase,0);
  assert.equal(cat.y,.9);
  m.leave(seat);
  m.step();
  assert.equal(m.jungle.cats[0].z,JUNGLE_DENS[0].z);
});

for (const kind of ['tiger','panther']) test('one '+kind+' bite ends a full-health run and skips the respawn', () => {
  const m = trail();
  const seat=m.join(), s=m.seats[seat];
  const den = JUNGLE_DENS.find(c=>c.kind===kind);
  Object.assign(s.player, {x:den.x,z:den.z-6,y:trailY(den.z-6)+EYE});
  const phases = new Set();
  for (let k=0; k<HZ*3 && s.player.alive; k++) {
    assert.equal(s.player.health,100);
    m.step();
    phases.add(m.jungle.cats[JUNGLE_DENS.indexOf(den)].phase);
  }
  assert.ok(phases.has(1) && phases.has(3),'crouch, then pounce');
  assert.equal(s.player.health,0);
  assert.equal(s.player.alive,false);
  assert.equal(s.player.midlife,undefined);
  assert.equal(s.run.bitten,kind);
  assert.ok(s.run.returnAt>m.tick && s.run.returnAt<=m.tick+HZ/2);
  assert.equal(s.run.opened,0);
  assert.equal(s.deaths,1);
  for(let k=0;k<HZ*3;k++) m.step();
  assert.equal(s.player.alive,false);
  assert.equal(s.deaths,1);
  assert.equal(m.snapshot().jungle.runners[seat].bitten,kind);
});

function takeGold(m,s,skip=-1) {
  JUNGLE_COINS.forEach(({x,z},i)=>{
    if (i===skip) return;
    Object.assign(s.player,{x,z,y:trailY(z)+EYE});
    m.jungle.collect(m,s);
  });
}
function approachChest(s) {
  Object.assign(s.player,{x:JUNGLE_CHEST.x,z:JUNGLE_CHEST.z-2,y:EYE+JUNGLE_CHEST.y});
}

test('seven cats and 59 coins keep the chest locked until the missed coin is recovered', () => {
  const awards=[], m=trail((...args)=>awards.push(args));
  const a=m.join(), b=m.join(), first=m.seats[a], second=m.seats[b];
  m.jungle.cats.fill(null);
  takeGold(m,first,32);
  takeGold(m,second);
  approachChest(first); approachChest(second);
  m.step();
  const [waiting,won]=m.snapshot().jungle.runners;
  assert.equal(waiting.gold,59);
  const info=jungleProgress(waiting,first.player,6);
  assert.deepEqual([info.coins,info.cats,info.icon,info.status],['59/60','7/7','lock','locked']);
  assert.match(info.hint,/^coin \d+m back$/);
  assert.equal(waiting.opened,0);
  assert.ok(m.held(a) && !first.medallion);
  assert.ok(won.opened && second.medallion);
  assert.deepEqual(awards,[[b,60]]);
  const coin=JUNGLE_COINS[32];
  Object.assign(first.player,{x:coin.x,z:coin.z,y:EYE+trailY(coin.z)});
  m.step();
  assert.equal(first.run.gold,60);
  assert.equal(m.jungle.cleared,7,'no respawn while backtracking');
  assert.equal(first.run.opened,0,'the runner must still return to the chest');
  approachChest(first);
  m.step(); m.step();
  assert.deepEqual(awards,[[b,60],[a,60]]);
  assert.ok(first.medallion && !m.held(a));
  const c=m.join();
  const fresh=m.snapshot().jungle.runners;
  assert.equal(fresh[c].cleared,0);
  assert.equal(fresh[a].cleared,7,'a winner keeps a finished score');
  assert.equal(fresh[b].cleared,7);
});

test('60 coins cannot bypass a living cat, even with previous kills on the scoreboard', () => {
  const awards=[], m=trail((...args)=>awards.push(args));
  const seat=m.join(), s=m.seats[seat], gun=m.held(seat);
  m.jungle.cats.fill(null,1);
  s.kills=10;
  takeGold(m,s);
  approachChest(s);
  gun.ammo=0; gun.ready=m.tick+1;
  for (let k=0;k<2*HZ;k++) m.step();
  const run=m.snapshot().jungle.runners[seat];
  assert.equal(run.cleared,6);
  assert.equal(jungleComplete(run.gold,run.cleared),false);
  assert.equal(run.opened,0);
  assert.equal(gun.ammo,0);
  assert.equal(jungleProgress(run,s.player,gun.ammo).hint,'reloading');
  m.step();
  assert.equal(gun.ammo,1,'one spare shell after the final coin');
  assert.equal(jungleProgress(run,s.player,gun.ammo).hint,'defeat every cat');
  assert.match(jungleProgress(run,s.player,gun.ammo,m.snapshot().jungle.cats).hint,/^cat [0-9]+m back$/);
  assert.ok(!s.medallion && !awards.length);
  const b=m.join();
  assert.equal(m.snapshot().jungle.runners[b].cleared,6,'a new teammate joins this hunt');
  m.jungle.cats[0]=null;
  m.step();
  assert.ok(s.medallion);
  assert.deepEqual(awards,[[seat,60]]);
  assert.equal(m.seats[b].run.opened,0);
  assert.equal(m.seats[b].run.gold,0);
});

test('run the entire coin line, shoot both species and open the treasure once', () => {
  const awards=[], m=trail((...args)=>awards.push(args));
  const seat=m.join(), s=m.seats[seat];
  const shots=[], hits=[];
  let last=0;
  // Aim the shotgun at the approaching cat and steer across its sight
  // line to follow the gold. No teleports, automatic hits or gate skips.
  for (let frame=0; frame<25*HZ && s.player.alive && !s.run.opened; frame++) {
    const p=s.player, cat=m.jungle.cats.find(c=>c && c.z>p.z);
    const d=cat ? Math.hypot(cat.x-p.x,cat.z-p.z) : Infinity;
    const aim=d<15 ? Math.atan2(cat.x-p.x,cat.z-p.z) : 0;
    const travel=Math.atan2(trailX(p.z+1.45)-p.x,1.45);
    command(m,seat,{
      fwd:Math.cos(travel-aim), right:-Math.sin(travel-aim),
      yaw:aim*180/Math.PI, pitch:d<15 ? Math.atan2(cat.y-p.y,d)*180/Math.PI : 0,
      use:d<12 && m.held(seat).ready<=m.tick+1,
    });
    m.step();
    for (const e of m.events) if (e.id>last) {
      last=e.id;
      if (e.type==='shot') shots.push(e);
      if (e.type==='jungle-hit') hits.push(e.kind);
      assert.ok(!['wave','boss','mission'].includes(e.type));
    }
  }
  assert.equal(s.player.alive,true);
  assert.deepEqual(hits,JUNGLE_DENS.map(den=>den.kind));
  assert.ok(shots.every(e=>e.scatter));
  assert.equal(s.run.gold,JUNGLE_COINS.length);
  assert.ok(s.run.opened);
  assert.ok(m.snapshot().players[seat].medallion);
  assert.ok(!m.held(seat),'the gun goes away for the treasure');
  assert.deepEqual(awards,[[seat,JUNGLE_COINS.length]]);
  const other=m.join();
  for (let k=0;k<HZ;k++) m.step();
  assert.equal(awards.length,1);
  assert.equal(m.seats[other].run.opened,0);
  assert.ok(!m.snapshot().players[other].medallion);
  m.leave(seat);
  assert.equal(m.join(),seat);
  assert.ok(!m.snapshot().players[seat].medallion);
});
