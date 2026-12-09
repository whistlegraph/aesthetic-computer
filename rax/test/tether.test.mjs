// 🪁 The line from the wrist to the device (device.mjs tetherStep): a chain under gravity, held at both ends, reeled by the watch.
import test from 'node:test';
import assert from 'node:assert/strict';
import { TETHER, tetherStep } from '../device.mjs';

const run = (line, from, to, seconds, opts) => { for (let t = 0; t < seconds; t += 1 / 60) line = tetherStep(line, from, to, 1 / 60, opts); return line; };
const lengthOf = (at) => at.slice(1).reduce((sum, p, i) => sum + Math.hypot(p[0] - at[i][0], p[1] - at[i][1], p[2] - at[i][2]), 0);
const sagOf = (line, from, to) => Math.max(...line.at.map((p, i) => { const t = i / TETHER.points; return from[1] + (to[1] - from[1]) * t - p[1]; }));

test('held at the wrist and the device, it hangs under the straight line and comes to rest', () => {
  const wrist = [0, 1, 0], device = [0, 2.4, 3];
  const line = run(null, wrist, device, 4);
  assert.equal(line.at.length, TETHER.points + 1);
  assert.deepEqual(line.at[0], wrist);
  assert.deepEqual(line.at[TETHER.points], device);
  assert.ok(sagOf(line, wrist, device) > 0.05, 'it sags');
  assert.ok(Math.abs(lengthOf(line.at) - line.length) < 0.05, `its beads keep their spacing (${lengthOf(line.at).toFixed(3)} of ${line.length.toFixed(3)})`);
  const still = line.at.map((p) => [...p]), next = tetherStep(line, wrist, device, 1 / 60);
  assert.ok(next.at.every((p, i) => Math.hypot(p[0] - still[i][0], p[1] - still[i][1], p[2] - still[i][2]) < 2e-3), 'at rest it is still');
});

test('a sudden pull draws it taut; coming back leaves a loop that is wound in slowly', () => {
  const wrist = [0, 1, 0];
  let line = run(null, wrist, [0, 2, 3], 3);
  const rested = line.length;
  for (let k = 1; k <= 15; k++) line = tetherStep(line, wrist, [0, 2, 3 + 6 * k / 15], 1 / 60); // (out six metres in a quarter second)
  assert.ok(sagOf(line, wrist, [0, 2, 9]) < 0.25, `pulled away fast it runs nearly straight (${sagOf(line, wrist, [0, 2, 9]).toFixed(2)})`);
  line = run(line, wrist, [0, 2, 9], 3);
  const out = line.length;
  assert.ok(out > rested + 5, 'paid out');
  for (let k = 1; k <= 30; k++) line = tetherStep(line, wrist, [0, 2, 9 - 6 * k / 30], 1 / 60); // (and back in half a second)
  assert.ok(line.length > out - 1.5, 'taken in slower than it went out');
  assert.ok(sagOf(line, wrist, [0, 2, 3]) > 1, 'so the slack hangs in a loop');
  line = run(line, wrist, [0, 2, 3], 6);
  assert.ok(Math.abs(line.length - rested) < 0.02, 'and in the end is wound back to its rest');
});

test('a loop lies on the ground, a jump starts it afresh, and nothing runs away', () => {
  const wrist = [0, 0.6, 0];
  let line = run(null, wrist, [0, 0.8, 12], 2);
  line = run(line, wrist, [0, 0.8, 1], 0.6, { floor: 0 });
  assert.ok(line.at.every((p) => p[1] >= 0), 'not under the floor');
  line = run(line, [20, 1, 0], [20, 2, 3], 1 / 60);
  assert.ok(Math.abs(line.length - (3.16 * TETHER.slack + TETHER.extra)) < 0.05, 'a jump: a new line at its rest length');
  for (let k = 0; k < 600; k++) line = tetherStep(line, [Math.sin(k / 7), 1, 0], [Math.cos(k / 5) * 3, 2 + Math.sin(k / 3), 4], 1 / 60);
  assert.ok(line.at.flat().every(Number.isFinite), 'shaken about, every bead is a number');
  assert.ok(line.at.every((p) => Math.abs(p[0]) < 30 && Math.abs(p[1]) < 30 && Math.abs(p[2]) < 30), 'and near');
});
