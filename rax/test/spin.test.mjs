import test from 'node:test';
import assert from 'node:assert/strict';
import {spawn, move} from '../world.mjs';
import {command, reconcile} from '../net.mjs';
import {SPIN, spinRpm} from '../spin.mjs';

const step = (p, raw = {}) => move(p, {yaw:0, pitch:0, right:0, fwd:0, ...raw}, [], 0, []);
const hold = (p, raw, ticks) => { for (let i = 0; i < ticks; i++) p = step(p, raw); return p; };
const flick = (p, right) => hold(hold(p, {right}, 4), {}, 2);
const start = () => ({...spawn(0), x:0, z:0, onGround:true});
const wound = () => flick(flick(flick(start(), -1), 1), -1);

test('left-right-left winds a body up into a spin, and further flicks add to it', () => {
  let p = flick(flick(start(), -1), 1);
  assert.equal(p.spinRate, undefined);
  p = wound();
  assert.ok(p.spinRate > 0 && spinRpm(p) > 60);
  assert.equal(p.spinSide, -1);
  assert.ok(p.spinTurn > 0); // (a spin to the left turns the yaw up)
  const before = p.spinRate;
  p = flick(p, 1);
  assert.ok(p.spinRate > before);
  assert.equal(p.yaw, 0); // (the aim is its own: only the turn leaves it)
  for (let i = 0; i < 40; i++) p = flick(p, i % 2 ? 1 : -1);
  assert.ok(p.spinRate <= SPIN.top);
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

test('a direction held mid-spin drifts the body along the aim, whichever way it faces', () => {
  const p = hold(wound(), {right:1}, 40), walked = hold(start(), {right:1}, 40);
  assert.ok(p.spinRate > 0);
  assert.ok(Math.sign(p.x - 0) === Math.sign(walked.x - 0) && Math.abs(p.x) > .5);
  assert.ok(Math.abs(p.z) < 1e-6);
});

test('pending inputs replay the same spin', () => {
  const seqs = Array.from({length:40}, (_, i) => command({seq:i+1, yaw:0, pitch:0, fwd:0, right: i % 6 < 4 ? (Math.floor(i / 6) % 2 ? 1 : -1) : 0}));
  let p = start();
  for (const c of seqs) p = step(p, c);
  assert.ok(p.spinRate > 0);
  assert.deepEqual(reconcile(start(), seqs, 0).player, p);
});
