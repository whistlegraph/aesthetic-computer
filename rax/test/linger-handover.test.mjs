// 🪽 A death watched from heaven keeps the body down only while a screen watches
// it: handed to the drone (or another screen) mid-show, the body stands again as
// any other (2026-12-05: a drone taken mid-fall left the body down for 30 s).
import assert from 'node:assert/strict';
import test from 'node:test';
import { Match } from '../match.mjs';
import { HZ } from '../world.mjs';

const down = () => {
  const m = new Match();
  const seat = m.join();
  m.join(); // (two, so the round plays)
  for (let i = 0; i < 5; i++) m.step();
  const p = m.seats[seat].player;
  Object.assign(p, { alive: false, health: 0, respawnAt: m.tick + 1 });
  m.linger(seat, true);
  return { m, seat };
};

test('a lingering body stays down while its screen watches', () => {
  const { m, seat } = down();
  for (let i = 0; i < HZ * 5; i++) m.step();
  assert.equal(m.seats[seat].player.alive, false);
});

test('handed over mid-show, the body stands again at once', () => {
  const { m, seat } = down();
  m.step();
  m.handover(seat);
  for (let i = 0; i < HZ * 3; i++) m.step();
  assert.equal(m.seats[seat].player.alive, true);
});
