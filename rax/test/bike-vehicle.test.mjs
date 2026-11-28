// 🛵 A bike is a thing in the room: stood beside, got in to; left where it is, and it falls.
import assert from 'node:assert/strict';
import test from 'node:test';
import { Match } from '../match.mjs';
import { command } from '../net.mjs';
import { BOARD, lidAt, LID_TICKS, boardable } from '../bike.mjs';

const cmd = (seq, more = {}) => command({ seq, yaw: 0, pitch: 0, fwd: 0, right: 0, buttons: 0, ...more });
function room() {
  const g = new Match(), seat = g.join();
  let seq = 0;
  const run = (n, more) => { for (let i = 0; i < n; i++) { g.input(seat, [cmd(++seq, typeof more === 'function' ? more(i) : more)]); g.step(); } return g.seats[seat].player; };
  return { g, seat, run };
}

test('a bike stands parked for whoever arrives; B far from it does nothing, B beside it gets in at its seat', () => {
  const { g, seat, run } = room();
  run(30);
  const b = g.bikes[0];
  assert.ok(b && b.rider === -1, 'one bike, parked');
  let p = run(1, { bike: true });
  p = run(10);
  assert.ok(!p.bike, 'too far from it: still on foot');
  // Walk to it (yaw toward it each step), then B.
  for (let i = 0; i < 400 && Math.hypot(b.x - p.x, b.z - p.z) > BOARD - 0.8; i++) p = run(1, { yaw: (Math.atan2(b.x - p.x, b.z - p.z) * 180) / Math.PI, fwd: 1 });
  assert.ok(Math.hypot(b.x - p.x, b.z - p.z) < BOARD, `beside it: ${Math.hypot(b.x - p.x, b.z - p.z)}`);
  assert.equal(boardable(g.snapshot().bikes, p)?.[0], b.id);
  p = run(1, { bike: true });
  assert.ok(p.bike && b.rider === seat, 'in it');
  assert.ok(Math.hypot(b.x - p.x, b.z - p.z) < 0.5, 'at its seat');
  assert.ok(g.snapshot().bikes[0][6] >= 0, 'and its cabin is open');
});

test('got out of in the air, the bike is left there and falls to the ground; the body falls too', () => {
  const { g, seat, run } = room();
  run(5);
  const b = g.bikes[0];
  let p = g.seats[seat].player;
  g.seats[seat].player = { ...p, x: b.x - 1, z: b.z };
  p = run(1, { bike: true });
  assert.ok(p.bike);
  p = run(120, { buttons: 1 }); // (up)
  assert.ok(p.y > 8 && Math.abs(b.y - p.y) < 0.01, `up, the bike with it: ${p.y}`);
  const high = b.y;
  p = run(1, { bike: true });
  assert.ok(!p.bike && b.rider === -1, 'out of it');
  run(240);
  assert.ok(b.y < high - 5 && b.vy === 0, `the bike came down and rests: ${b.y}`);
  assert.ok(g.seats[seat].player.onGround, 'and so did the body');
});

test('the cabin goes up quickly, is held, and comes down', () => {
  assert.equal(lidAt(-1), 0);
  assert.equal(lidAt(0), 0);
  assert.equal(lidAt(20), 1);
  assert.ok(lidAt(45) > 0 && lidAt(45) < 1);
  assert.equal(lidAt(LID_TICKS), 0);
});
