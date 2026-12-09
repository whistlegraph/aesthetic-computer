import test from 'node:test';
import assert from 'node:assert/strict';
import { Match } from '../match.mjs';
import { HZ, CFG, STAGE, bodyBox, rayBox } from '../world.mjs';
import { rackFor, wingsFor, phonesFor } from '../armory.mjs';
import { PHONES, headWarp, easeLoud, phonesLink } from '../phones.mjs';
import { bodyBoxes, bodyRay, NECK } from '../hitboxes.mjs';
import { command } from '../net.mjs';
import { wristThreats } from '../wrist.mjs';
import { GEAR_TABLE, stageFurnitureBoxes } from '../stage-furniture.mjs';

test('the warp is the same for the same loudness, tick and seat, and stays small', () => {
  assert.deepEqual(headWarp(80, 1234, 2), headWarp(80, 1234, 2));
  assert.notDeepEqual(headWarp(80, 1234, 2), headWarp(80, 1234, 3), 'no two seats sway alike');
  assert.deepEqual(headWarp(0, 99, 1), { x: 0, y: 0, z: 0 });
  assert.deepEqual(headWarp(undefined, 99, 1), { x: 0, y: 0, z: 0 });
  let most = 0, side = 0;
  for (let tick = 0; tick < HZ * 60; tick += 7) for (const seat of [0, 1, 5]) {
    const w = headWarp(100, tick, seat);
    most = Math.max(most, Math.hypot(w.x, w.y, w.z));
    side = Math.max(side, Math.abs(w.x), Math.abs(w.z));
    assert.ok(Math.abs(w.y) <= PHONES.most / 2 + 1e-9);
  }
  assert.ok(side <= PHONES.most + 1e-9);
  assert.ok(most <= 0.15 && most > 0.08, `at most 15 cm (${most})`);
  // (Over the top it is held to full loudness; halfway, half as far.)
  assert.deepEqual(headWarp(500, 77, 0), headWarp(100, 77, 0));
  const half = headWarp(50, 77, 0), full = headWarp(100, 77, 0);
  assert.ok(Math.abs(half.x * 2 - full.x) < 1e-12);
  // (A fractional tick, the screen's clock, falls between the room's whole ones.)
  const a = headWarp(100, 10, 0), b = headWarp(100, 11, 0), m = headWarp(100, 10.5, 0);
  assert.ok(Math.abs(m.x - (a.x + b.x) / 2) < 0.01);
});

test('a loud wearer is two boxes to a round: the trunk and the thrown head', () => {
  const p = { x: 1, y: CFG.eyeHeight, z: 2, yaw: 0, seat: 1, phones: 1, loud: 100 };
  assert.deepEqual(bodyBoxes({ ...p, phones: undefined }), [bodyBox(p)]);
  assert.deepEqual(bodyBoxes({ ...p, loud: 0 }), [bodyBox(p)]);
  const [trunk, head] = bodyBoxes(p, 300), w = headWarp(100, 300, 1);
  assert.equal(trunk.yMax, p.y - NECK);
  assert.ok(Math.abs((head.xMin + head.xMax) / 2 - (p.x + w.x)) < 1e-9);
  assert.ok(Math.abs((head.zMin + head.zMax) / 2 - (p.z + w.z)) < 1e-9);
  assert.ok(Math.abs(head.yMin - (p.y - NECK + w.y)) < 1e-9);
  assert.ok(head.xMax - head.xMin < bodyBox(p).xMax - bodyBox(p).xMin, 'narrower than the body');
  // A round just past the skull's side, at eye height: it would have met the plain body, and it misses the loud head whenever it is thrown the other way.
  const from = { x: p.x + 0.25, y: p.y - 0.05, z: p.z - 5 }, dir = { x: 0, y: 0, z: 1 };
  assert.ok(rayBox(from, dir, bodyBox(p), 20) < 20);
  let misses = 0;
  for (let tick = 0; tick < HZ * 10; tick++) if (!(bodyRay(from, dir, p, 20, tick) < 20)) misses++;
  assert.ok(misses > 0 && misses < HZ * 10, `misses some of the time (${misses})`);
});

// One body in a room with a gun, the wing bag and a pair of headphones lying apart, walked over each.
function geared() {
  const m = new Match(), seat = m.join();
  const gun = { ...rackFor('lobby')[0], x: -3, z: 0 }, bag = { ...wingsFor(STAGE)[0], x: 0, z: 3 }, pair = { ...phonesFor(STAGE)[1], x: 3, z: 0 };
  m.setObjects([gun, bag, pair]);
  const stand = (x, z = 0) => { Object.assign(m.seats[seat].player, { x, z, yaw: 0, pitch: 0 }); for (let k = 0; k < HZ / 4; k++) m.step(); };
  return { m, seat, stand, gun: m.items.get(gun.id), bag: m.items.get(bag.id), pair: m.items.get(pair.id) };
}
const send = (m, seat, more) => { m.input(seat, [{ seq: m.seats[seat].ack + 1, fwd: 0, right: 0, yaw: 0, pitch: 0, ...more }]); m.step(); };

test('walking over the headphones puts them on the head, beside a gun and the wings', () => {
  const { m, seat, stand, gun, bag, pair } = geared();
  stand(3);
  assert.equal(m.worn(seat, 'phones'), pair);
  assert.equal(m.held(seat), null, 'not in the hand');
  assert.equal(m.seats[seat].player.phones, 2);
  const it = m.snapshot().items.find((i) => i.id === pair.id);
  assert.deepEqual([it.wearer, it.tint, it.holder], [seat, 2, -1]);
  stand(-3);
  stand(0, 3);
  assert.equal(m.held(seat), gun);
  assert.equal(m.worn(seat, 'wings'), bag);
  assert.equal(m.worn(seat, 'phones'), pair);
  // X: the gun, then the bag, then the headphones.
  send(m, seat, { drop: true });
  assert.equal(gun.holder, -1);
  send(m, seat, { drop: true });
  assert.equal(m.worn(seat, 'wings'), null);
  assert.equal(m.worn(seat, 'phones'), pair);
  send(m, seat, { drop: true });
  assert.equal(m.worn(seat, 'phones'), null);
  assert.equal(pair.wearer, -1);
  assert.equal(m.seats[seat].player.phones, undefined);
});

test('the loudness rides the commands, only while a pair is on, and the snapshot carries it', () => {
  const { m, seat, stand, pair } = geared();
  assert.equal(command({ seq: 1, fwd: 0, right: 0, yaw: 0, pitch: 0, loud: 64 }).loud, 64);
  assert.equal(command({ seq: 1, fwd: 0, right: 0, yaw: 0, pitch: 0, loud: 101 }).loud, undefined);
  assert.equal(command({ seq: 1, fwd: 0, right: 0, yaw: 0, pitch: 0, loud: 3.5 }).loud, undefined);
  send(m, seat, { loud: 70 });
  assert.equal(m.seats[seat].player.loud, undefined, 'no pair, no loudness');
  stand(3);
  send(m, seat, { loud: 70 });
  assert.equal(m.seats[seat].player.loud, 70);
  assert.equal(m.snapshot().players[seat].loud, 70);
  send(m, seat, {}); // (a command without it keeps the last)
  assert.equal(m.seats[seat].player.loud, 70);
  send(m, seat, { drop: true });
  assert.equal(pair.wearer, -1);
  assert.equal(m.seats[seat].player.loud, undefined);
});

test('a dying wearer lets the pair go', () => {
  const { m, seat, stand, pair } = geared();
  stand(3);
  Object.assign(m.seats[seat].player, { alive: false, respawnAt: m.tick + HZ * 10 });
  m.step();
  assert.equal(pair.wearer, -1);
  assert.equal(m.seats[seat].player.phones, undefined);
});

test('three pairs sit on the gear table, which stands on the roof', () => {
  const pairs = phonesFor(STAGE);
  assert.deepEqual(pairs.map((p) => p.tint), [1, 2, 3]);
  assert.ok(pairs.every((p) => p.item === 'phones' && p.house && p.shelf === GEAR_TABLE.height && p.geometry));
  assert.deepEqual(phonesFor('lobby'), []);
  const table = stageFurnitureBoxes().filter((b) => b.fixture === 'gearTable');
  assert.ok(table.length);
  for (const p of pairs) assert.ok(table.some((b) => p.x > b.xMin && p.x < b.xMax && p.z > b.zMin && p.z < b.zMax), 'over the table');
  assert.ok(!stageFurnitureBoxes().some((b) => b.fixture !== 'gearTable' && table.some((t) => b.xMin < t.xMax && b.xMax > t.xMin && b.zMin < t.zMax && b.zMax > t.zMin && b.yMin < t.yMax && b.yMax > t.yMin)), 'clear of the other furniture');
});

test('in headphones the watch hears heads from further off', () => {
  const me = { x: 0, y: 1.7, z: 0, yaw: 0 }, far = [['h', 0, 1.7, 18]];
  assert.equal(wristThreats(me, far).lights, 0);
  assert.notEqual(wristThreats(me, far, 0, PHONES.reach).lights, 0);
  assert.deepEqual(wristThreats(me, [['h', 0, 1.7, 5]]), wristThreats(me, [['h', 0, 1.7, 5]], 0, 14));
});

test('the loudness eases quick up and slow down', () => {
  let up = 0, down = 1;
  for (let k = 0; k < 6; k++) { up = easeLoud(up, 1, 1 / 60); down = easeLoud(down, 0, 1 / 60); }
  assert.ok(up > 1 - down, 'up faster than down');
});

test('the pair hear the watch over Bluetooth: worn or near it holds, shot down or past its range it drops', () => {
  const head = { x: 0, y: 1.6, z: 0 };
  assert.deepEqual(phonesLink({ watch: { x: 0.3, y: 1, z: 0.2 }, head }).linked, true);
  const near = phonesLink({ watch: { x: 0, y: 1.6, z: 3 }, head }), far = phonesLink({ watch: { x: 0, y: 1.6, z: 10 }, head });
  assert.ok(near.linked && far.linked && near.signal > far.signal, 'the signal thins with distance');
  assert.deepEqual(phonesLink({ watch: { x: 0, y: 1.6, z: PHONES.range + 0.5 }, head }), { linked: false, why: 'range', signal: 0 });
  assert.deepEqual(phonesLink({ watch: { x: 0, y: 1.6, z: 1 }, head, down: true }), { linked: false, why: 'down', signal: 0 });
  assert.equal(phonesLink({ head }).why, 'none');
});
