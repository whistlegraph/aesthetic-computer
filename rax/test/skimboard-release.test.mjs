import test from 'node:test';
import assert from 'node:assert/strict';
import { Match } from '../match.mjs';
import { STAGE_HALF, slabOf, HZ } from '../world.mjs';
import { WASH_AT, WASH_END, voyage, waterSurface, bowlSurface } from '../bowl-ship.mjs';

function pool() {
  const m = new Match();
  m.half = STAGE_HALF;
  m.setStageScheme('practice');
  m.setWalls([{...slabOf(STAGE_HALF), round:STAGE_HALF, ship:true}]);
  const start = Date.UTC(2026,11,13);
  let age = WASH_AT + 9;
  m.now = () => start + age*1000;
  const swimmer = (x,z,y=3.03) => {
    const seat = m.join();
    Object.assign(m.seats[seat].player, {x,y,z,vx:0,vy:0,vz:0,
      swimming:true,onGround:false,skyEntry:false});
    return seat;
  };
  const step = (seat,seq,keys={}) => {
    m.input(seat,[{seq,yaw:0,pitch:0,fwd:0,right:0,buttons:0,...keys}]);
    age += 1/HZ;
    m.step();
    return m.seats[seat].player;
  };
  const decks = () => m.snapshot().items.filter(it => it.kind === 'skimboard');
  return {m,swimmer,step,decks,drain() { age = WASH_END+1; m.step(); }};
}

test('jumping off leaves the same floating skimboard for another swimmer', () => {
  const {m,swimmer,step,decks,drain} = pool();
  m.soccer = true;
  m.washAshore(0,m.now()/1000-9);
  m.driftAshore(9);
  const [wave] = decks();
  const rider = swimmer(wave.x,wave.z);
  assert.ok(step(rider,1).boat);
  assert.equal(decks().length,0);
  const jump = step(rider,2,{buttons:1,fwd:1});
  assert.ok(jump.leapt && !jump.boat && jump.vy > 0);
  const [loose] = decks();
  assert.equal(loose.id,wave.id);
  assert.equal(loose.holder,-1);
  // It floats on the leaning pool, not at the level of a still one.
  assert.ok(Math.abs(loose.y-bowlSurface(voyage(m.now()/1000).wash,loose.x,loose.z))<.01);
  assert.ok(Math.hypot(loose.x-jump.x,loose.z-jump.z)<.5);
  const other = swimmer(loose.x,loose.z);
  assert.ok(step(other,1).boat);
  assert.equal(decks().length,0);
  assert.ok(step(other,2,{bike:true}).swimming);
  assert.ok(step(other,3).swimming);
  assert.deepEqual(decks().map(it => it.id),[wave.id]);
  drain();
  assert.equal(decks().length,0);
});

test('two swimmers can jump off separate boards without overwriting either deck', () => {
  const {swimmer,step,decks} = pool();
  const a = swimmer(-3,0), b = swimmer(3,0);
  for (const seat of [a,b]) {
    assert.ok(step(seat,1,{bike:true}).boat);
    assert.ok(step(seat,2,{buttons:1}).leapt);
  }
  assert.equal(decks().length,2);
  assert.equal(new Set(decks().map(it => it.id)).size,2);
  assert.ok(decks().some(it => it.x < -2));
  assert.ok(decks().some(it => it.x > 2));
});

test('a reused seat cannot recall a distant deck or inherit the pickup delay', () => {
  const {m,swimmer,step,decks} = pool();
  const rider = swimmer(-4,0);
  assert.ok(step(rider,1,{bike:true}).boat);
  assert.ok(step(rider,2,{bike:true}).swimming);
  const [original] = decks();
  m.leave(rider);
  const replacement = swimmer(4,0);
  assert.equal(replacement,rider);
  assert.ok(step(replacement,1,{bike:true}).boat);
  assert.deepEqual(decks().map(it => it.id),[original.id]);
  assert.ok(step(replacement,2,{buttons:1}).leapt);
  assert.equal(new Set(decks().map(it => it.id)).size,2);
  m.leave(replacement);
  const nearby = swimmer(original.x,original.z);
  assert.equal(nearby,rider);
  assert.ok(step(nearby,1).boat);
  assert.equal(decks().length,1);
  assert.notEqual(decks()[0].id,original.id);
});

test('an offshore board follows the swell and expires after disconnect', () => {
  const {m,swimmer,step,decks} = pool();
  const x = STAGE_HALF + 8, z = 0;
  const y = waterSurface(voyage(m.now()/1000),x,z);
  const rider = swimmer(x,z,y+.48);
  assert.ok(step(rider,1,{bike:true}).boat);
  assert.ok(step(rider,2,{buttons:1}).leapt);
  const [released] = decks();
  assert.ok(released && released.x > STAGE_HALF);
  m.leave(rider);
  m.step();
  const [floating] = decks();
  assert.equal(floating.id,released.id);
  assert.ok(Math.abs(floating.y-waterSurface(voyage(m.now()/1000),floating.x,floating.z,released.y))<.001);
  for (let i=1;i<30*HZ;i++) m.step();
  assert.equal(decks().length,0);
});
