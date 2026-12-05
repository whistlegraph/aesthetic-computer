import test from 'node:test';
import assert from 'node:assert/strict';
import { Match } from '../match.mjs';
import { command, reconcile } from '../net.mjs';
import { HZ, move, spawn } from '../world.mjs';

const stick = (seq, changes = {}) => command({ seq, yaw: 15, pitch: 22, fwd: 0, right: 0, freeWalk: true, ...changes });

test('all eight stick directions turn relative to the camera and preserve analog movement', () => {
  const initial = { ...spawn(0), yaw: 355 };
  for (const [fwd, right, offset] of [[1,0,0], [1,-1,45], [0,-1,90], [-1,-1,135], [-1,0,180], [-1,1,225], [0,1,270], [1,1,315]]) {
    const input = stick(1, { fwd: fwd * .4, right: right * .4 });
    let body = initial, aimed = initial;
    for (let i = 0; i < HZ / 2; i++) {
      body = move(body, input);
      aimed = move(aimed, { ...input, freeWalk: false });
    }
    assert.equal(body.yaw, (15 + offset) % 360);
    assert.equal(body.pitch, 0);
    for (const key of ['x', 'z', 'vx', 'vz']) assert.equal(body[key], aimed[key], key);
  }
  assert.equal(move(initial, stick(1, { fwd: 1 })).yaw, 5, 'short turn through north');
  assert.equal(stick(1, { freeWalk: 'true' }).freeWalk, undefined);
});

test('a snapshot mid-turn replays identically and a quiet link holds facing', () => {
  const match = new Match(), seat = match.join(), slot = match.seats[seat];
  const inputs = Array.from({ length: 32 }, (_, i) => stick(i + 1, i < 25 ? { fwd: -1 } : { yaw: 120 }));
  let mid;
  for (const input of inputs) {
    match.input(seat, [input]);
    match.step();
    if (input.seq === 6) mid = structuredClone(match.snapshot().players[seat]);
  }
  const local = reconcile(mid, inputs, 6, [], 6, [], false, null, match.half).player;
  assert.equal(slot.player.yaw, 195);
  for (const key of ['yaw', 'pitch', 'x', 'z', 'freeWalk']) assert.equal(local[key], slot.player[key], key);
  for (let i = 0; i < 10; i++) match.step();
  assert.equal(slot.player.yaw, 195);
  match.input(seat, [stick(33, { freeWalk: undefined })]);
  match.step();
  assert.equal(slot.player.freeWalk, undefined);
  assert.equal(slot.player.yaw, 15);
  assert.equal(slot.player.pitch, 22);
});
