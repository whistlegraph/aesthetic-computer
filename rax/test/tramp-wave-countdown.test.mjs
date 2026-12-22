import test from 'node:test';
import assert from 'node:assert/strict';
import { DRAIN_AT, FULL_AT, SEA_PERIOD, matCountdown, tide } from '../bowl-ship.mjs';
import { trampRing } from '../bowl-wash.mjs';
import { BOWL_TRAMPOLINE } from '../trampoline.mjs';
import { createVideotramp, TRAMP_SOURCES } from '../videotramp.mjs';
import { keyOf } from '../texture-keys.mjs';

const clock = (cycle, age) => matCountdown({cycle, age});
const mat = () => createVideotramp({hint() {}, resolve() { return -1; }});
function show(player, cycle, age) {
  player.update(clock(cycle,age).round);
  return player.code;
}

test('the center mat changes once per drain bell, including for a late arrival', () => {
  const player = mat();
  assert.deepEqual([0,1,2,3].map(c => show(player,c,DRAIN_AT)), ['bop','roz','berz','bop']);
  for (let cycle=-3; cycle<=4; cycle++) {
    const before = show(player,cycle,DRAIN_AT-.01);
    const next = show(player,cycle,DRAIN_AT);
    assert.ok(Object.hasOwn(TRAMP_SOURCES,next));
    assert.notEqual(before,next);
    assert.deepEqual(clock(cycle,DRAIN_AT), {round:cycle, left:SEA_PERIOD});
    assert.equal(show(mat(),cycle,DRAIN_AT+1), next);
    assert.equal(show(player,cycle+1,FULL_AT), next);
    assert.equal(show(player,cycle+1,DRAIN_AT-.01), next);
  }
});

test('the ring and score keep the same time through the sea clock wrap', () => {
  const end = clock(7,SEA_PERIOD-.01), start = clock(8,0);
  assert.equal(end.round,start.round);
  assert.ok(Math.abs(end.left-start.left-.01)<1e-9);
  assert.equal(start.left,DRAIN_AT);
  assert.equal(clock(8,FULL_AT).left,DRAIN_AT-FULL_AT);
  const seconds = Date.UTC(2026,11,13)/1000 + 7*SEA_PERIOD + DRAIN_AT;
  for (let i=0; i<SEA_PERIOD; i++)
    assert.deepEqual(matCountdown(tide(seconds+i)), {round:7, left:SEA_PERIOD-i});
});

test('the rim sits outside the drain and spends exactly one segment per second', () => {
  const ring = trampRing(SEA_PERIOD);
  assert.equal(trampRing(SEA_PERIOD-.25), ring, 'reuse the mesh within each second');
  for (let i=0; i<ring.length; i+=6)
    assert.ok(Math.hypot(ring[i],ring[i+2]) > BOWL_TRAMPOLINE.half + BOWL_TRAMPOLINE.ring);
  for (const seconds of [SEA_PERIOD,142,85,30,6,5,1]) {
    const mesh = trampRing(seconds);
    let lit = 0;
    // One quad per second. Sample the green channel of its first vertex.
    for (let i=4; i<mesh.length; i+=36) if (mesh[i] > .5) lit++;
    assert.equal(lit,seconds);
  }
  assert.deepEqual(trampRing(clock(8,DRAIN_AT).left),ring);
});

test('a start link, a return after missing a bell and a chat choice expire on the next bell', () => {
  const player = mat();
  player.select('roz');
  assert.equal(show(player,2,DRAIN_AT+1),'roz');
  assert.equal(show(player,3,DRAIN_AT),'bop');
  player.select('berz',clock(4,DRAIN_AT+2).round);
  assert.equal(show(player,4,DRAIN_AT+3),'berz');
  assert.equal(show(player,5,DRAIN_AT-.01),'berz');
  player.command('/tramp $bop',clock(5,DRAIN_AT-.01).round);
  assert.equal(show(player,5,DRAIN_AT-.01),'bop');
  assert.equal(show(player,5,DRAIN_AT),'berz');
  // A valid selection of the already displayed score still claims this round.
  player.command('/tramp $berz',clock(6,DRAIN_AT+1).round);
  assert.equal(show(player,6,DRAIN_AT+2),'berz');
  player.command('/tramp $unknown',clock(7,DRAIN_AT).round);
  assert.equal(show(player,7,DRAIN_AT),'roz');
});

test('a covered mat queues no texture and reduced motion never reveals a moving fallback', () => {
  const hints = [], resident = new Set([keyOf('$bop:128')]);
  const player = createVideotramp({ hint:k => hints.push(k), resolve:k => resident.has(k) ? 1 : -1 });
  show(player,0,DRAIN_AT+10);
  assert.equal(player.resolve(1),keyOf('$bop:128'));
  show(player,1,DRAIN_AT);
  assert.deepEqual(hints,[keyOf('$bop:128')]);
  assert.equal(player.resolve(1,true),null);
  assert.equal(hints.at(-1),keyOf('$roz:still:128'));
  resident.add(keyOf('$roz:still:128'));
  assert.equal(player.resolve(1,true),keyOf('$roz:still:128'));
});
