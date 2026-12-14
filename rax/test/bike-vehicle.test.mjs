// 🛵 A bike is a thing in the room: stood beside, got in to; left where it is, and it falls.
import assert from 'node:assert/strict';
import test from 'node:test';
import { CFG, move, slabOf, STAGE_HALF } from '../world.mjs';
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

test('getting in is a hop from where the body stood, and getting out a hop off the side', async () => {
  const { hopAt, HOP_FROM, HOP_TO } = await import('../bike.mjs');
  const { g, seat, run } = room();
  run(5);
  const b = g.bikes[0];
  g.seats[seat].player = { ...g.seats[seat].player, x: b.x - 1.8, z: b.z };
  const stood = { ...g.seats[seat].player };
  let p = run(1, { bike: true });
  let row = g.snapshot().bikes[0];
  assert.deepEqual(row.slice(7, 10), [stood.x, stood.y, stood.z].map((v) => Math.round(v * 100) / 100), 'the snapshot says where it stood');
  const start = hopAt([...row.slice(0, 6), HOP_FROM, ...row.slice(7)], p), mid = hopAt([...row.slice(0, 6), (HOP_FROM + HOP_TO) / 2, ...row.slice(7)], p);
  assert.ok(Math.abs(start.x - stood.x) < 0.01 && Math.abs(start.y - stood.y) < 0.01, 'it begins there');
  assert.ok(mid.y > Math.max(stood.y, p.y) + 0.3 && mid.x > stood.x && mid.x < p.x, 'and is in the air between, on its way');
  assert.equal(hopAt([...row.slice(0, 6), HOP_TO, ...row.slice(7)], p), null);
  run(70);
  assert.equal(g.snapshot().bikes[0].length, 7, 'said only while it matters');
  p = run(1, { bike: true });
  assert.ok(!p.bike && p.vy > 3 && Math.hypot(p.vx, p.vz) > 2, `thrown up and out: vy ${p.vy}`);
});

test('the room releases the skateboard and agrees with the predicted jump without a sideways kick', () => {
  const g = new Match();
  g.setStageScheme('practice');
  g.half = STAGE_HALF;
  g.setWalls([{ ...slabOf(STAGE_HALF), round: STAGE_HALF }]);
  const seat = g.join(), p = g.seats[seat].player;
  const board = { id:'skateboard-wave-1', x:0, y:CFG.eyeHeight, z:0, yaw:0, rider:seat, lidAt:-999 };
  g.bikes.push(board);
  Object.assign(p, { x: board.x, y: CFG.eyeHeight, z: board.z, yaw: 0, onGround: true,
    bike: true, monowheel: { type: 'skateboard', speed: 6, roll: 0 }, vx: 0, vy: 0, vz: 6 });
  const jump = cmd(1, { bike: true, buttons: 1, jumpPressed: true });
  const predicted = move(p, jump, g.objects, 0, g.walls, false, g.open, g.half);
  g.input(seat, [jump]);
  g.step();
  const actual = g.seats[seat].player;
  assert.equal(board.rider, -1);
  assert.ok(!actual.bike && !actual.monowheel && !actual.onGround && actual.vy > 9);
  for (const key of ['vx', 'vy', 'vz', 'x', 'y', 'z']) assert.equal(actual[key], predicted[key], key);
});
