import test from 'node:test';
import assert from 'node:assert/strict';
import { ZombieEars } from '../zombie-voice.mjs';

const foe = (id, more = {}) => ({ id, x: 0, y: 1.7, z: 4, kind: 'walker', hp: 2, max: 2, ...more });
const ear = { x: 0, y: 1.7, z: 0 };
const calls = heard => heard.map(h => h.call);

test('a zombie is heard hurt, attacking and dying, once each', () => {
  const ears = new ZombieEars(() => 1);
  const read = (foes, tick, phase = 'fight') => calls(ears.read({ phase, foes }, ear, 0, tick));
  assert.deepEqual(read([foe('a'), foe('b')], 0), []);
  assert.deepEqual(read([foe('a', { hp: 1 }), foe('b')], 1), ['hurt']);
  assert.deepEqual(read([foe('a', { hp: 1 }), foe('b')], 2), []);
  const wind = { start: 3, end: 20 };
  assert.deepEqual(read([foe('a', { hp: 1, wind }), foe('b')], 2), ['lunge']);
  assert.deepEqual(read([foe('a', { hp: 1, wind }), foe('b')], 3), []);
  assert.deepEqual(read([foe('a', { hp: 1 }), foe('b', { kind: 'spitter', wind: { start: 9, end: 60, aim: [0, 0, 0] } })], 8), ['spit']);
  assert.deepEqual(read([foe('b')], 10), ['die']);
  assert.deepEqual(read([], 11, 'break'), ['die'], 'the last of a wave dies aloud');
});

test('a wipe clears the wave without death cries', () => {
  const ears = new ZombieEars();
  ears.read({ phase: 'fight', foes: [foe('a'), foe('b')] }, null, 0, 0);
  assert.deepEqual(ears.read({ phase: 'lost', foes: [] }, null, 0, 1), []);
});

test('a full wave moans a few at a time, near ones only', () => {
  const ears = new ZombieEars(() => 0);
  const foes = Array.from({ length: 16 }, (_, i) => foe('w' + i, { x: i }));
  let ends = [], most = 0, total = 0;
  for (let now = 0; now < 20; now += 1 / 30) {
    const heard = ears.read({ phase: 'fight', foes }, ear, now, 0);
    assert.ok(heard.length <= 1);
    ends = ends.filter(end => end > now);
    for (const h of heard) { ends.push(now + h.seconds); total++; }
    most = Math.max(most, ends.length);
  }
  assert.ok(total > 20 && most <= 4, total + ' moans, ' + most + ' at once');
  const away = new ZombieEars(() => 0);
  for (let now = 0; now < 5; now += .1) assert.deepEqual(away.read({ phase: 'fight', foes: [foe('a', { x: 40 })] }, ear, now, 0), []);
});
