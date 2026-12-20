// 🚪 Back (View) + Start held signs the view's player out (controller.mjs): it
// fires once after HOLD_MS.signOut, and while both are down neither acts alone.
import test from 'node:test';
import assert from 'node:assert/strict';
import { Controller, BUTTON, HOLD_MS } from '../controller.mjs';

const blank = () => ({ id: 'Xbox test pad', index: 0, connected: true, mapping: 'standard', axes: [0, 0, 0, 0], buttons: Array.from({ length: 17 }, () => ({ pressed: false, value: 0 })) });

function pad() {
  const c = new Controller(), p = blank();
  let t = 1000;
  c.sample([p], true, t);
  return {
    set: (i, v = 1) => { p.buttons[i] = { pressed: v > 0.5, value: v }; },
    at: (ms, focused = true) => c.sample([p], focused, (t = ms)),
  };
}
const both = (set, v = 1) => { set(BUTTON.VIEW, v); set(BUTTON.START, v); };

test('Back + Start held signs out once, with a meter', () => {
  const { set, at } = pad();
  both(set);
  const start = at(2000);
  assert.equal(start.signOutProgress, 0);
  assert.ok(!start.signOut);
  const half = at(2000 + HOLD_MS.signOut / 2);
  assert.ok(half.signOutProgress > 0.4 && half.signOutProgress < 0.6);
  assert.ok(!half.signOut);
  const done = at(2000 + HOLD_MS.signOut);
  assert.ok(done.signOut, 'signed out once the meter is full');
  const after = at(2000 + HOLD_MS.signOut * 3);
  assert.ok(!after.signOut, 'only once per hold');
  assert.equal(after.signOutProgress, 1);
});

test('it is a long hold: longer than leaving, and a short press of both does nothing', () => {
  assert.ok(HOLD_MS.signOut >= HOLD_MS.leave * 2);
  const { set, at } = pad();
  both(set);
  at(2000);
  const nearly = at(2000 + HOLD_MS.signOut - 50);
  assert.ok(!nearly.signOut);
  both(set, 0);
  const up = at(2000 + HOLD_MS.signOut);
  assert.ok(!up.signOut);
  assert.equal(up.signOutProgress, null);
  // Neither release is a tap of its own after the pair.
  assert.equal(up.start, false);
  assert.equal(up.swap, false);
  assert.equal(up.fullscreen, false);
});

test('while both are down, Start is not the hold that leaves and Back changes nothing', () => {
  const { set, at } = pad();
  both(set);
  at(2000);
  const got = at(2000 + HOLD_MS.leave + 50);
  assert.equal(got.startHeld, false);
  assert.equal(got.densityHeld, false);
  assert.equal(got.fullscreen, false);
});

test('one of the two alone never signs out', () => {
  for (const one of [BUTTON.VIEW, BUTTON.START]) {
    const { set, at } = pad();
    set(one);
    at(2000);
    const got = at(2000 + HOLD_MS.signOut * 2);
    assert.equal(got.signOutProgress, null);
    assert.ok(!got.signOut);
  }
});

test('a window that loses focus starts the hold over', () => {
  const { set, at } = pad();
  both(set);
  at(2000);
  const away = at(2000 + HOLD_MS.signOut / 2, false);
  assert.ok(!away.signOut);
  const back = at(2000 + HOLD_MS.signOut + 10);
  assert.ok(!back.signOut, 'the time away does not count');
  const again = at(2000 + HOLD_MS.signOut + 30); // (the hold begins on the first frame fully in focus)
  assert.equal(again.signOutProgress, 0);
  assert.ok(!at(2000 + HOLD_MS.signOut * 2).signOut);
  assert.ok(at(2000 + HOLD_MS.signOut * 2 + 30).signOut);
});

test('let go and held again, it can sign out again', () => {
  const { set, at } = pad();
  both(set);
  at(2000);
  assert.ok(at(2000 + HOLD_MS.signOut).signOut);
  both(set, 0);
  at(6000);
  both(set);
  at(6100);
  assert.ok(at(6100 + HOLD_MS.signOut).signOut);
});
