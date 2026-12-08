import test from 'node:test';
import assert from 'node:assert/strict';
import { MovementInput } from '../movement-input.mjs';
import { Match } from '../match.mjs';

const cmd = seq => ({ seq, yaw: 0, pitch: 0, fwd: 1, right: 0, buttons: 0 });

test('early, duplicated and delayed inputs produce one authoritative walk', () => {
  const direct = new Match(), mixed = new Match(), input = new MovementInput();
  const seat = direct.join();
  assert.equal(mixed.join(), seat);
  for (let seq = 1; seq <= 90; seq += 3) {
    const batch = [cmd(seq), cmd(seq + 1), cmd(seq + 2)];
    direct.input(seat, batch);
    input.receive(mixed, seat, 1, [batch[2]], true);
    if (seq % 7) input.receive(mixed, seat, 1, [batch[0], batch[1]], true);
    input.receive(mixed, seat, 1, batch, false);
    for (let tick = 0; tick < 3; tick++) {
      direct.step();
      mixed.step();
      assert.equal(mixed.seats[seat].ack, direct.seats[seat].ack);
      assert.deepEqual(mixed.seats[seat].player, direct.seats[seat].player);
    }
  }
});

test('missing input holds later commands and a new seat discards the old window', () => {
  const match = new Match(), input = new MovementInput(), seat = match.join();
  input.receive(match, seat, 1, [cmd(2), cmd(3), cmd(100), {seq:4}], true);
  assert.deepEqual([...input.waiting.keys()], [2, 3]);
  assert.equal(match.seats[seat].queue.length, 0);
  input.receive(match, seat, 2, [cmd(1)], false);
  assert.deepEqual(match.seats[seat].queue.map(c => c.seq), [1]);
  assert.equal(input.waiting.size, 0);
});
