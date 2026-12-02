// 🖥️ A + B + X + Y held is full screen (controller.mjs): it fires once after
// HOLD_MS.full, and while all four are down none of them is its own hold.
import test from 'node:test';
import assert from 'node:assert/strict';
import { Controller, HOLD_MS } from '../controller.mjs';

const blank = () => ({ id: 'Xbox test pad', index: 0, connected: true, mapping: 'standard', axes: [0, 0, 0, 0], buttons: Array.from({ length: 17 }, () => ({ pressed: false, value: 0 })) });

function pad() {
  const c = new Controller(), p = blank();
  let t = 1000;
  c.sample([p], true, t);
  return {
    set: (i, v = 1) => { p.buttons[i] = { pressed: v > 0.5, value: v }; },
    at: (ms) => c.sample([p], true, (t = ms)),
  };
}

test('A + B + X + Y held fills the screen once, with a meter', () => {
  const { set, at } = pad();
  for (const i of [0, 1, 2, 3]) set(i);
  const start = at(2000);
  assert.equal(start.fullProgress, 0);
  assert.ok(!start.swap);
  const half = at(2000 + HOLD_MS.full / 2);
  assert.ok(half.fullProgress > 0.4 && half.fullProgress < 0.6);
  assert.ok(!half.swap);
  const done = at(2000 + HOLD_MS.full);
  assert.ok(done.swap, 'full screen once the meter is full');
  const after = at(2000 + HOLD_MS.full * 3);
  assert.ok(!after.swap, 'only once per hold');
  assert.equal(after.fullProgress, 1);
});

test('while the chord is down, no face button is its own hold', () => {
  const { set, at } = pad();
  for (const i of [0, 1, 2, 3]) set(i);
  const got = at(2000);
  for (const k of ['hold', 'backHeld', 'paintHeld', 'cameraHeld']) assert.equal(got[k], false, k);
  // Letting one go keeps them quiet until all four are up.
  set(1, 0);
  const partial = at(2100);
  for (const k of ['hold', 'paintHeld', 'cameraHeld']) assert.equal(partial[k], false, k);
  for (const i of [0, 2, 3]) set(i, 0);
  at(2200);
  set(3);
  assert.equal(at(2300).camera, true, 'a lone Y is the camera again');
});

test('three of the four do nothing to the screen', () => {
  const { set, at } = pad();
  for (const i of [0, 1, 2]) set(i);
  at(2000);
  const got = at(2000 + HOLD_MS.full * 2);
  assert.equal(got.fullProgress, null);
  assert.ok(!got.swap);
});

test('let go and held again, it toggles again', () => {
  const { set, at } = pad();
  for (const i of [0, 1, 2, 3]) set(i);
  at(2000);
  assert.ok(at(2000 + HOLD_MS.full).swap);
  for (const i of [0, 1, 2, 3]) set(i, 0);
  at(3000);
  for (const i of [0, 1, 2, 3]) set(i);
  at(4000);
  assert.ok(at(4000 + HOLD_MS.full).swap);
});
