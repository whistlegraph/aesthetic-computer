import test from 'node:test';
import assert from 'node:assert/strict';
import {spawn, move} from '../world.mjs';
import {command, reconcile} from '../net.mjs';
import {SPIN, spinRpm} from '../spin.mjs';

const step = (p, raw = {}) => move(p, {yaw:0, pitch:0, right:0, fwd:0, ...raw}, [], 0, []);
const hold = (p, raw, ticks) => { for (let i = 0; i < ticks; i++) p = step(p, raw); return p; };
const flick = (p, right) => hold(hold(p, {right}, 4), {}, 2);
const start = () => ({...spawn(0), x:0, z:0, onGround:true});
const winds = (p, n, side = -1) => { for (let k = 0; k < n; k++) p = flick(p, side); return p; };
const wound = () => winds(start(), SPIN.taps);

test('a direction tapped twice fast starts a spin that way; once does not, nor left then right; further taps add to it, and the other way twice turns it round', () => {
  let p = winds(start(), SPIN.taps - 1);
  assert.equal(p.spinRate, undefined);
  let q = start();
  for (let k = 0; k < 8; k++) q = flick(q, k % 2 ? 1 : -1);
  assert.equal(q.spinRate, undefined, 'alternating is only strafing now');
  p = wound();
  assert.ok(p.spinRate > 0 && spinRpm(p) > 60);
  assert.equal(p.spinSide, -1);
  assert.ok(p.spinTurn > 0); // (a spin to the left turns the yaw up)
  assert.equal(winds(start(), SPIN.taps, 1).spinSide, 1);
  const before = p.spinRate;
  p = flick(p, -1);
  assert.ok(p.spinRate > before);
  assert.equal(p.yaw, 0); // (the aim is its own: only the turn leaves it)
  for (let i = 0; i < 40; i++) p = flick(p, -1);
  assert.ok(p.spinRate <= SPIN.top);
  const one = flick(p, 1);
  assert.equal(one.spinSide, -1, 'one tap the other way leaves it');
  assert.equal(flick(one, 1).spinSide, 1, 'two turn it round');
  const slow = hold(hold(flick(start(), -1), {}, SPIN.window + 2), {right: -1}, 4);
  assert.equal(slow.spinRate, undefined, 'two taps too far apart are two taps');
});

test('slow strafing back and forth is no spin', () => {
  let p = start();
  for (let i = 0; i < 6; i++) p = hold(hold(p, {right: i % 2 ? 1 : -1}, 20), {}, 20);
  assert.equal(p.spinRate, undefined);
  assert.equal(p.spinGesture, undefined);
});

test('a spin runs down on its own and settles back onto the aim', () => {
  let p = hold(wound(), {}, 60 * 8);
  assert.equal(p.spinRate, undefined);
  assert.equal(p.spinTurn, undefined);
  assert.equal(p.spinGesture, undefined);
});

test('crouch held is the brake', () => {
  const free = hold(wound(), {}, 30), braked = hold(wound(), {buttons:2}, 30);
  assert.ok(free.spinRate > 300);
  assert.equal(braked.spinRate, undefined);
  assert.equal(hold(braked, {buttons:2}, 40).spinTurn, undefined);
});

test('a direction held from before the spin drifts the body along the aim, whichever way it faces', () => {
  // (The third flick, never let go: the spin starts under it.)
  const held = (p) => hold(winds(p, SPIN.taps - 1), {right:-1}, 44);
  const p = held(start()), walked = hold(start(), {right:-1}, 40);
  assert.ok(p.spinRate > 0 && !p.spinGesture.frame);
  assert.ok(Math.sign(p.x) === Math.sign(walked.x) && Math.abs(p.x) > .5);
  assert.ok(Math.abs(p.z) < 1e-6);
});

test('let go mid-spin, the next push goes the way the view has turned by then, in a straight line; from the drone behind, the way the drone points', () => {
  const coasting = hold(wound(), {}, 20), turn = coasting.spinTurn;
  const heading = (a, b) => Math.atan2(b.x - a.x, b.z - a.z) * 180 / Math.PI;
  const off = (a, b) => Math.abs(((a - b + 540) % 360) - 180);
  const pushed = hold(coasting, {fwd:1}, 30);
  assert.ok(pushed.spinRate > 0 && Math.abs(pushed.spinTurn - turn) > 90, 'it has turned on a long way since');
  assert.ok(off(heading(coasting, pushed), turn) < 3, `along the view at the push (${heading(coasting, pushed)} for ${turn})`);
  const later = hold(pushed, {fwd:1}, 20);
  assert.ok(off(heading(pushed, later), turn) < 3, 'and on along that line while it is held');
  // Let go and pushed again: the view's line by then.
  const rested = hold(later, {}, 6), again = hold(rested, {fwd:1}, 20);
  assert.ok(off(again.spinGesture.frame, rested.spinTurn) < 12 && off(again.spinGesture.frame, turn) > 30);
  // Third person: the drone does not turn with the spin.
  const behind = hold(coasting, {fwd:1, outside:true}, 30);
  assert.ok(behind.spinRate > 0 && off(heading(coasting, behind), 0) < 3, `along the aim (${heading(coasting, behind)})`);
  assert.equal(command({seq:1, fwd:0, right:0, yaw:0, pitch:0, outside:true}).outside, true);
});

test('pending inputs replay the same spin', () => {
  const seqs = Array.from({length:40}, (_, i) => command({seq:i+1, yaw:0, pitch:0, fwd:0, right: i % 6 < 4 ? -1 : 0}));
  let p = start();
  for (const c of seqs) p = step(p, c);
  assert.ok(p.spinRate > 0);
  assert.deepEqual(reconcile(start(), seqs, 0).player, p);
});
