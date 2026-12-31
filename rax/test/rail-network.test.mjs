import assert from 'node:assert/strict';
import test from 'node:test';
import { rackFor } from '../armory.mjs';
import { Match } from '../match.mjs';
import { MovementInput } from '../movement-input.mjs';

function duel() {
  const match = new Match();
  const rail = rackFor('origin').find((item) => item.rail);
  const guns = [0, 1].map((seat) => ({ ...rail, id: 'rail-' + seat, x: 0, z: seat ? 4 : -4 }));
  match.setObjects(guns);
  const lanes = guns.map((gun) => {
    const seat = match.join();
    match.items.get(gun.id).holder = seat;
    Object.assign(match.seats[seat].player, { x: 0, z: gun.z, yaw: seat ? 180 : 0 });
    return new MovementInput();
  });
  function input(seat, seq, extra) {
    const command = { seq, fwd: 0, right: 0, yaw: seat ? 180 : 0, pitch: 0, buttons: 0, ...extra };
    lanes[seat].receive(match, seat, 1, [command], true);
    lanes[seat].receive(match, seat, 1, [command], false);
  }
  return { match, input };
}

const fire = (seat) => ({ use: true, sight: { x: 0, y: 1.25, z: seat ? -4 : 4 } });

test('a delayed rail trigger checks the current position of a strafing opponent', () => {
  for (const delay of [0, 24]) {
    const { match, input } = duel();
    for (let t = 1; t <= delay; t++) {
      input(1, t, { right: 1 });
      match.step();
    }
    input(0, 1, fire(0));
    match.step();
    const shots = match.events.filter((e) => e.type === 'shot');
    assert.equal(shots.length, 1);
    assert.ok(shots[0].beam && shots[0].tick === match.tick);
    assert.equal(match.bullets.length, 0);
    assert.equal(match.seats[1].player.alive, delay > 0);
    if (delay) assert.ok(Math.abs(match.seats[1].player.x) > 1, 'target cleared the original sightline');
  }
});

test(
  'reversing seat assignments preserves the outcome of simultaneous lethal rail shots',
  { todo: 'Same-tick rail damage currently resolves in seat order.' },
  () => {
    const outcomes = [];
    for (const seats of [
      [0, 1],
      [1, 0],
    ]) {
      const { match, input } = duel();
      for (const seat of seats) input(seat, 1, fire(seat));
      match.step();
      assert.ok(match.events.some((e) => e.type === 'shot' && e.beam));
      assert.ok(match.seats.some((s) => s && !s.player.alive));
      assert.deepEqual(
        match.seats.slice(0, 2).map((s) => s.ack),
        [1, 1],
      );
      outcomes.push(seats.map((seat) => match.seats[seat].player.alive));
    }
    assert.deepEqual(outcomes[0], outcomes[1]);
  },
);
