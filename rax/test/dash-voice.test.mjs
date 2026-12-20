import test from 'node:test';
import assert from 'node:assert/strict';
import { move, spawn } from '../world.mjs';
import { trickWatch, callLine } from '../trick-calls.mjs';

function runner() {
  const seat = { player: { ...spawn(0), x: 0, z: 0, yaw: 0, alive: true, onGround: true } };
  const watch = trickWatch();
  let seq = 0;
  watch([seat]);
  return input => {
    seat.player = move(seat.player, { yaw: 0, pitch: 0, fwd: 0, right: 0, buttons: 0, seq: ++seq, ...input }, [], 0, [], false, null, 128);
    return { player: seat.player, calls: watch([seat]) };
  };
}

test('double-tap and controller dashes trigger the existing Prutti side dash call once', () => {
  for (const inputs of [[{ right: 1 }, {}, { right: 1 }], [{ fwd: 1, dashPressed: true }]]) {
    const step = runner();
    for (const input of inputs.slice(0, -1)) assert.deepEqual(step(input).calls, []);
    const { player, calls } = step(inputs.at(-1));
    assert.equal(player.onGround, false);
    assert.deepEqual(player.footAward, { name: 'side dash', seq: inputs.length });
    assert.deepEqual(calls, [{ kind: 'trick', name: 'side dash', count: 1, seat: 0, keys: ['t-side-dash'] }]);
    assert.equal(callLine(calls[0].keys[0]).text, 'Side dash!');
    for (let i = 0; i < 60; i++) assert.deepEqual(step({}).calls, []);
    const repeat = step({ right: -1, dashPressed: true });
    assert.equal(repeat.player.footAward.seq, inputs.length + 61);
    assert.deepEqual(repeat.calls, [], 'the same plain trick rests between announcements');
  }
});

test('a directionless click and an ordinary jump do not announce a dash', () => {
  const step = runner();
  assert.deepEqual(step({ dashPressed: true }).calls, []);
  assert.deepEqual(step({ fwd: 1, buttons: 1, jumpPressed: true }).calls, []);
  const airborne = step({ right: 1, dashPressed: true });
  assert.equal(airborne.player.footAward, undefined);
  assert.deepEqual(airborne.calls, []);
});
