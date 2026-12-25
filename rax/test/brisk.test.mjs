import test from 'node:test';
import assert from 'node:assert/strict';
import { Brisk } from '../brisk.mjs';
import { FrameQuality } from '../screen-lod.mjs';
import { browserModules } from '../browser-modules.mjs';

const run = (b, frames, gap, from = 0) => {
  let t = from; const due = [0, 0];
  for (let i = 0; i < frames; i++) { b.step(t += gap); for (const s of [0, 1]) if (b.due(s)) due[s]++; }
  return { t, due };
};
test('at 60 a second everything is made in every picture', () => {
  assert.deepEqual(run(new Brisk(), 200, 16.7).due, [200, 200]);
});
test('at 120 a second each slot has every second picture, and never both', () => {
  const b = new Brisk(), { t } = run(b, 60, 8.3);
  assert.deepEqual(run(b, 200, 8.3, t).due, [100, 100]);
  assert.notEqual(b.due(0), b.due(1));
});
test('one hitch does not end it, a slow screen does, and it can be refused', () => {
  const b = new Brisk(); let { t } = run(b, 60, 8.3);
  b.step(t += 200); assert.equal(b.on, true);
  ({ t } = run(b, 60, 16.7, t)); assert.equal(b.on, false);
  ({ t } = run(b, 60, 8.3, t)); assert.equal(b.on, true);
  assert.equal(b.step(t + 8.3, false), false);
  assert.ok(b.due(0) && b.due(1));
});
test('a 120 Hz phone sheds the work that costs it the rate, keeps its picture, and does not swing', () => {
  const q = new FrameQuality(); q.quick = true; let t = 0;
  const go = (n) => { for (let i = 0; i < n; i++) q.sample(t += i % 3 ? 16.6 : 8.3, true, 8, i % 6 ? 0 : 12); };
  go(600); assert.equal(q.level, 3); assert.equal(q.picture, 0);
  go(3000); assert.equal(q.level, 3);
  for (let i = 0; i < 6000; i++) q.sample(t += 8.3, true, 4, 0);
  assert.equal(q.level, 0, 'and has its detail back when there is room');
});
test('any other screen is judged as before', () => {
  const q = new FrameQuality(); let t = 0;
  for (let i = 0; i < 900; i++) q.sample(t += i % 3 ? 16.6 : 8.3, true, 8, 0);
  assert.equal(q.level, 0);
});
test('the page is served the module', () => assert.ok(JSON.stringify([...browserModules]).includes('brisk')));

// A card at 120 Hz: a marker every six frames, heard when it is done. `cost`: its milliseconds a frame at each picture step.
function card(q, seconds, cost, hiccup = null, hz = 120) {
  const gap = 1000 / hz, out = []; let done = 0, tick = 0, from = q.last ?? 0, held = 0, next = from + (hiccup?.every || Infinity);
  for (let t = from + gap; t < from + seconds * 1000; t += gap) {
    if (t > next) { held = t + hiccup.ms; next += hiccup.every; }
    let max = 0;
    if (t >= held) while (out.length && out[0][1] <= t) max = Math.max(max, t - out.shift()[0]);
    q.sample(t, true, 5, max, out.length);
    done = Math.max(done, t) + cost(q.picture);
    if (tick++ % 6 === 0) out.push([t, done + 4]);
  }
}
test('a 120 Hz card that keeps up has its whole picture back, small hiccups or not', () => {
  for (const hiccup of [null, { every: 5000, ms: 60 }, { every: 5000, ms: 90 }, { every: 3000, ms: 80 }]) {
    const q = new FrameQuality(); q.quick = true; q.picture = 4;
    card(q, 60, () => 6, hiccup);
    assert.equal(q.picture, 0, JSON.stringify(hiccup));
  }
});
test('a 120 Hz card that cannot carry the whole picture still gives it up, soon, and settles where it can', () => {
  const q = new FrameQuality(); q.quick = true;
  card(q, 1, () => 6); // (its pace is known)
  const cost = (picture) => [11, 10, 7.5, 6, 5][Math.min(4, picture)];
  card(q, 4, cost);
  assert.ok(q.picture >= 2, `picture ${q.picture} after four seconds`);
  card(q, 20, cost);
  assert.ok(q.picture >= 1 && q.picture <= 3, `picture ${q.picture}`);
});
