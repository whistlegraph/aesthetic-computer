import test from 'node:test';
import assert from 'node:assert/strict';
import { backflipPose, trickHints, trickResult, TRICK_SHOWN_MS } from '../trick-hud.mjs';
import { FOOTWORK } from '../footwork.mjs';

const player = { life: 1, alive: true, onGround: true, vx: 0, vz: 0 };
test('each seat gets bindings for its movement context and input device', () => {
  assert.deepEqual(trickHints({ ...player, vx: 8 }, 'keys'), ['hold {shift} to slide']);
  assert.deepEqual(trickHints({ ...player, vx: 8 }, 'pad'), ['hold [B] to slide']);
  assert.doesNotMatch(trickHints({ ...player, vx: 8 }, 'pad', null, true).join(), /slide/);
  assert.match(trickHints({ ...player, hopChain: 2, hopWindow: 4 }, 'pad').join(), /\[A\].*triple/);
  assert.match(trickHints({ ...player, crouchT: 1 }, 'keys').join(), /shift.*s.*space.*backflip/);
  assert.deepEqual(trickHints({ ...player, footTrick: 'wall run' }, 'keys'), ['{space} kick off wall']);
  assert.deepEqual(trickHints(player, 'touch', 'tap'), []);
  const bike = { ...player, bike: true };
  assert.deepEqual(trickHints(bike, 'touch', 'tap'), []);
  assert.match(trickHints(bike, 'touch', 'sticks').join(), /stick/);
  assert.match(trickHints({ ...bike, bikeSpinLeft: 130, bikeGesture: { holding: true } }, 'pad').join(), /180.*360/);
  assert.deepEqual(trickHints({ ...bike, bikeSpinLeft: 130, bikeGesture: { extended: true } }, 'pad'), []);
});
test('confirmed trick names belong to one seat and life and expire without replaying', () => {
  const state = {};
  const see = (p, t, seat = 0) => trickResult(state, p, seat, t);
  assert.equal(see({ ...player, footAward: { seq: 3, name: 'slide' } }, 0), null);
  const current = { ...player, footAward: { seq: 5, name: 'wall jump' } };
  assert.equal(see(current, 100), 'wall jump');
  assert.equal(see(current, 100 + TRICK_SHOWN_MS + 100), null);
  const next = { ...current, bikeAward: { seq: 7, name: '360' } };
  assert.equal(see(next, 100 + TRICK_SHOWN_MS + 400), '360');
  const reconnected = { ...player, inputEpoch: 1 };
  assert.equal(see(reconnected, 1620), null);
  assert.equal(see({ ...reconnected, bikeAward: { seq: 2, name: '180' } }, 1640), '180');
  assert.equal(see(next, 1700, 1), null);
  assert.equal(see({ ...next, life: 2 }, 1800, 1), null);
});
test('a backflip turns the full rig about its hips and ends at its normal orientation', () => {
  const p = { ...player, x: 2, y: 4, z: 3, yaw: 0, footTrick: 'backflip', footFrames: FOOTWORK.backflipTicks / 2 };
  const pose = backflipPose(p, 1.2);
  const feet = pose(2, 1.2, 3), hip = pose(2, 2.1, 3), left = pose(2.2, 2.1, 3);
  assert.ok(Math.abs(feet[1] - 3) < 1e-6);
  assert.deepEqual(hip.slice(0, 3), [2, 2.1, 3]);
  assert.deepEqual(left.slice(0, 3), [2.2, 2.1, 3]);
  assert.equal(backflipPose({ ...p, footFrames: FOOTWORK.backflipTicks }, 1.2), null);
});
test('a sideflip turns the body over its front, its top going the way it leaps', () => {
  const p = { ...player, x: 0, y: 4, z: 0, yaw: 0, footTrick: 'sideflip', flipSide: 1, footFrames: FOOTWORK.backflipTicks / 2 };
  const pose = backflipPose(p, 1.2);
  const head = pose(0, 3, 0), feet = pose(0, 1.2, 0);
  assert.ok(head[1] < feet[1], 'upside down halfway');
  const quarter = backflipPose({ ...p, footFrames: Math.round(FOOTWORK.backflipTicks * 0.35) }, 1.2)(0, 3, 0);
  assert.ok(quarter[0] < 0, 'its top goes to its right, (-cos, sin) of its yaw');
});
