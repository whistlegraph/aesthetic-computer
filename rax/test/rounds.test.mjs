import test from 'node:test';
import assert from 'node:assert/strict';
import { Rounds, handOf, ROUND_SPEED } from '../rounds.mjs';
import { Match } from '../match.mjs';
import { HZ, HOME_ROOM, HORIZON, slabOf } from '../world.mjs';
import { partitionKey, roundRouter } from '../partitions.mjs';
import { laklokBoxes } from '../laklok.mjs';

// 🔫 Rounds keep flying through a quiet stretch, fired rounds show at once,
// and a fired round hides the server's twin until the server's one ends.
test('a round flies on through a gap in snapshots instead of standing still', () => {
  const r = new Rounds();
  r.heard([{ id: 1, owner: 1, x: 0, y: 1.5, z: 0, vx: 0, vy: 0, vz: ROUND_SPEED }], 0, 0);
  r.step(0, [], 0);
  for (let t = 16; t <= 160; t += 16) r.step(t, [], 0);
  const [b] = r.step(160, [], 0);
  assert.ok(b.z > 4.5 && b.z < 5.5, `flew ${b.z.toFixed(2)} m in 160 ms`);
});

test('a round off a wall comes back', () => {
  const r = new Rounds();
  r.heard([{ id: 1, owner: 1, x: 0, y: 1.5, z: 0, vx: 0, vy: 0, vz: ROUND_SPEED }], 0, 0);
  const wall = { id: 'w', x: 0, z: 2, geometry: { name: 'Wall', boxes: [{ x: 0, y: 1.5, z: 0, w: 6, h: 3, d: 0.4 }] } };
  r.step(0, [wall], 0);
  for (let t = 16; t <= 200; t += 16) r.step(t, [wall], 0);
  const [b] = r.step(200, [wall], 0);
  assert.ok(b.vz < 0 && b.z < 2, 'bounced back off the wall');
});

test('your own shot shows at once and hides the server round that answers it', () => {
  const r = new Rounds();
  const me = { x: 0, y: 1.6, z: 0, yaw: 0, pitch: 0 };
  assert.equal(r.fire(me, 0), true);
  assert.equal(r.fire(me, 100), false, 'still cooling');
  let shown = r.step(0, [], 0);
  assert.equal(shown.length, 1);
  assert.deepEqual([shown[0].x, shown[0].z].map((v) => +v.toFixed(3)), [handOf(me).x, handOf(me).z].map((v) => +v.toFixed(3)));
  // The server's round for it arrives a round trip later: still one round drawn.
  r.heard([{ id: 9, owner: 0, x: 0, y: 1, z: 1, vx: 0, vy: 0, vz: ROUND_SPEED }], 0, 160);
  shown = r.step(160, [], 0);
  assert.equal(shown.length, 1);
  assert.match(String(shown[0].id), /^mine-/);
  // The server's round ends (it hit someone): ours ends with it.
  r.heard([], 0, 200);
  assert.equal(r.step(200, [], 0).length, 0);
});

test('a shot the server never answers is dropped', () => {
  const r = new Rounds();
  r.fire({ x: 0, y: 1.6, z: 0, yaw: 0, pitch: 0 }, 0);
  assert.equal(r.step(1300, [], 0).length, 0);
});

test('snapshots carry each round\'s owner and each item\'s kind', () => {
  const m = new Match();
  m.join(); m.join(); m.phase = 'playing';
  m.setObjects([{ id: 'g', x: 0, z: 0, item: 'shoot', geometry: { name: 'Gun', boxes: [{ x: 0, y: 0.1, z: 0, w: 0.2, h: 0.2, d: 0.4 }] } }]);
  Object.assign(m.seats[0].player, { x: 0, z: 0 });
  for (let k = 0; k < HZ / 2; k++) m.step();
  const snap = m.snapshot();
  assert.equal(snap.items[0].kind, 'shoot');
  assert.equal(snap.items[0].holder, 0);
  m.seats[0].ack = 0;
  m.input(0, [{ seq: 1, fwd: 0, right: 0, yaw: 0, pitch: 0, use: true }]);
  m.step();
  const fired = m.snapshot().bullets;
  assert.equal(fired.length, 1);
  assert.equal(fired[0].owner, 0);
});

// 🎯 A scarecrow stands, takes the hit, and the match says how much.
const scarecrow = { id: 's', x: 0, z: 6, target: true, geometry: { name: 'Scarecrow', boxes: [{ x: 0, y: 0.9, z: 0, w: 0.8, h: 1.8, d: 0.4 }] } };
const gun = { id: 'g', x: 0, z: 0, item: 'shoot', geometry: { name: 'Gun', boxes: [{ x: 0, y: 0.1, z: 0, w: 0.2, h: 0.2, d: 0.4 }] } };
function armed() {
  const m = new Match();
  m.join(); m.join(); m.phase = 'playing';
  m.setObjects([gun, scarecrow]);
  Object.assign(m.seats[0].player, { x: 0, z: 0, yaw: 0, pitch: 0 });
  Object.assign(m.seats[1].player, { x: 8, z: -8 });
  for (let k = 0; k < HZ / 2; k++) m.step();
  return m;
}
const damages = (m) => m.events.filter((e) => e.type === 'damage');

test('a round into a scarecrow strikes it and goes no further', () => {
  const m = armed();
  assert.equal(m.held(0)?.kind, 'shoot');
  m.input(0, [{ seq: 1, fwd: 0, right: 0, yaw: 0, pitch: -6, use: true }]);
  let hits = [];
  for (let k = 0; k < HZ && !hits.length; k++) { m.step(); hits = damages(m); }
  assert.equal(hits.length, 1, 'struck once');
  assert.equal(hits[0].target, 's');
  assert.equal(hits[0].attacker, 0);
  assert.equal(hits[0].amount, 34);
  assert.equal(m.bullets.length, 0, 'the round stopped there');
  assert.equal(m.targets[0].total, 34);
});

test('a round to the top of a scarecrow is a headshot', () => {
  const m = armed();
  m.input(0, [{ seq: 1, fwd: 0, right: 0, yaw: 0, pitch: 5, use: true }]);
  let hits = [];
  for (let k = 0; k < HZ && !hits.length; k++) { m.step(); hits = damages(m); }
  assert.equal(hits[0]?.amount, 100);
  assert.equal(hits[0]?.crit, true);
});

test('a poke reaches a scarecrow in front', () => {
  const m = new Match();
  m.join(); m.join(); m.phase = 'playing';
  m.setObjects([{ ...gun, item: 'poke' }, { ...scarecrow, z: 1.5 }]);
  Object.assign(m.seats[0].player, { x: 0, z: 0, yaw: 0, pitch: 0 });
  Object.assign(m.seats[1].player, { x: 8, z: -8 });
  for (let k = 0; k < HZ / 2; k++) m.step();
  m.input(0, [{ seq: 1, fwd: 0, right: 0, yaw: 0, pitch: 0, use: true }]);
  m.step();
  assert.equal(damages(m)[0]?.amount, 34);
});

test('a round this page flies stops at a scarecrow instead of bouncing off it', () => {
  const r = new Rounds();
  r.fire({ x: 0, y: 1.6, z: 0, yaw: 0, pitch: 0 }, 0);
  r.step(0, [scarecrow], 0);
  for (let t = 16; t <= 400; t += 16) r.step(t, [scarecrow], 0);
  assert.equal(r.step(400, [scarecrow], 0).length, 0);
});

// 🏙️ Instagib: one round ends a body; it comes apart and is queued for the roof.
test('one round anywhere ends a body, gibs it, and queues it for the roof', () => {
  const m = new Match();
  m.join(); m.join(); m.phase = 'playing';
  m.roofBound = true;
  m.setObjects([gun]);
  Object.assign(m.seats[0].player, { x: 0, z: 0, yaw: 0, pitch: 0 });
  Object.assign(m.seats[1].player, { x: -0.3, z: 6 });
  for (let k = 0; k < HZ / 2; k++) m.step();
  Object.assign(m.seats[1].player, { x: -0.3, z: 6, vx: 0, vz: 0 });
  m.input(0, [{ seq: 1, fwd: 0, right: 0, yaw: 0, pitch: -8, use: true }]);
  let gib = null;
  for (let k = 0; k < HZ && !gib; k++) { m.step(); gib = m.events.find((e) => e.type === 'gib'); }
  assert.ok(gib, 'came apart');
  assert.equal(gib.seat, 1);
  assert.equal(m.seats[1].player.alive, false);
  for (let k = 0; k < HZ + 2; k++) m.step();
  assert.deepEqual(m.toRoof, [1], 'queued for the roof');
  // Not taken up: back here a second later.
  m.toRoof.length = 0;
  for (let k = 0; k < HZ + 2; k++) m.step();
  assert.equal(m.seats[1].player.alive, true);
});

test('a round that meets a watcher\'s drone blows it up', () => {
  const m = new Match();
  m.join(); m.join(); m.phase = 'playing';
  m.setObjects([gun]);
  Object.assign(m.seats[0].player, { x: 0, z: 0, yaw: 0, pitch: 0 });
  Object.assign(m.seats[1].player, { x: 8, z: -8 });
  for (let k = 0; k < HZ / 2; k++) m.step();
  m.watchers = [{ eye: 'abc12345', x: -0.3, y: 1.15, z: 5 }];
  m.input(0, [{ seq: 1, fwd: 0, right: 0, yaw: 0, pitch: 0, use: true, sight:{x:-.3,y:1.15,z:5} }]);
  let downed = null;
  for (let k = 0; k < HZ && !downed; k++) { m.step(); downed = m.events.find((e) => e.type === 'downed'); m.watchers = m.watchers.length ? m.watchers : []; }
  assert.equal(downed?.eye, 'abc12345');
  assert.ok(m.events.some((e) => e.type === 'blast'));
});

// 🌐 Over an open side a round leaves for the room beside; at a wall it ricochets.
test('a round flies out over an open side, and ricochets off a closed one', () => {
  const m = armed();
  m.setObjects([gun]);
  m.open = ['north'];
  Object.assign(m.seats[0].player, { x: 0, z: 0, yaw: 0, pitch: 0 }); // facing north (+z)
  Object.assign(m.seats[1].player, { x: 7, z: -7 });
  m.input(0, [{ seq: 1, fwd: 0, right: 0, yaw: 0, pitch: 0, use: true }]);
  for (let k = 0; k < HZ && !m.outbound.length; k++) m.step();
  assert.equal(m.outbound.length, 1, 'out over the north side');
  assert.equal(m.outbound[0].side, 'north');
  assert.ok(m.outbound[0].vz > 30);
  const n = new Match();
  n.join(); n.join(); n.phase = 'playing';
  n.setObjects([gun]);
  n.open = [];
  Object.assign(n.seats[0].player, { x: 0, z: 0, yaw: 0, pitch: 0 });
  Object.assign(n.seats[1].player, { x: 7, z: -7 });
  for (let k = 0; k < HZ / 2; k++) n.step();
  n.input(0, [{ seq: 1, fwd: 0, right: 0, yaw: 0, pitch: 0, use: true }]);
  let bounced = false;
  for (let k = 0; k < HZ; k++) { n.step(); if (n.events.some((e) => e.type === 'ricochet')) bounced = true; }
  assert.ok(bounced && !n.outbound.length, 'a closed side is a wall');
});

test('an incoming round ricochets off the tower pillar before it can hit a player behind it', () => {
  const tower = new Match();
  tower.join();
  const player = tower.seats[0].player;
  Object.assign(player, { x: -5, y: 1.7, z: 7.3 });
  tower.setWalls([slabOf(8), ...laklokBoxes()]);
  tower.routeRound = roundRouter(partitionKey('laklok'), HOME_ROOM, HORIZON);
  tower.takeRound({ x: -9, y: 1.4, z: 7.3, vx: ROUND_SPEED, vy: 0, vz: 0,
    from: { room: HOME_ROOM, seat: 0 }, by: '@walker' });
  for (let i = 0; i < 15; i++) tower.stepBullets();
  assert.equal(player.alive, true);
  assert.ok(tower.bullets[0]?.vx < 0);
  assert.equal(tower.credits.length, 0);
});
