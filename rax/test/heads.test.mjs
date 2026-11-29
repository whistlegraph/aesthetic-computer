import test from 'node:test';
import assert from 'node:assert/strict';
import { Match, HEAD } from '../match.mjs';
import { HZ } from '../world.mjs';
import { rackFor } from '../armory.mjs';

const stage = () => {
  const m = new Match(), seat = m.join();
  m.waves = true; m.random = () => 0.25;
  m.setObjects(rackFor('origin'));
  Object.assign(m.seats[seat].player, { x: 0, z: 0 }); // (on the gun)
  return { m, seat };
};

test('the gun in the middle of the stage is the pistol or the SMG, one at a time, dealt again each time it comes back', () => {
  const guns = rackFor('origin');
  assert.deepEqual(guns.map((g) => [g.x, g.z, g.item, !!g.auto]), [[0, 0, 'shoot', false], [0, 0, 'shoot', true]]);
  const out = (m) => [...m.items.values()].filter((it) => !it.awayUntil);
  for (const [roll, auto] of [[0.25, false], [0.75, true]]) {
    const m = new Match(), seat = m.join();
    m.random = () => roll; m.setObjects(guns);
    assert.deepEqual(out(m).map((it) => it.auto), [auto], 'one lies there');
    Object.assign(m.seats[seat].player, { x: 0, z: 0 });
    for (let k = 0; k < HZ; k++) m.step();
    assert.equal(m.held(seat).auto, auto, 'and it is the one taken up');
    // Emptied and dropped, it breaks, and the other may come back in its place.
    const it = [...m.items.values()].find((i) => i.holder === seat);
    m.random = () => 1 - roll;
    Object.assign(it, { holder: -1, spent: true, x: 6, y: 0, z: 6 });
    Object.assign(m.seats[seat].player, { x: 8, z: 8 });
    for (let k = 0; k < HZ * 5; k++) m.step();
    assert.deepEqual(out(m).map((i) => [i.auto, i.x, i.y, i.z]), [[!auto, 0, 0, 0]], 'the other, back on the slot');
  }
});

test('no head comes until someone takes the gun up', () => {
  const { m, seat } = stage();
  Object.assign(m.seats[seat].player, { x: 5, z: 5 });
  for (let k = 0; k < HZ * 3; k++) m.step();
  assert.equal(m.heads.length, 0); assert.equal(m.wave, 0);
  Object.assign(m.seats[seat].player, { x: 0, z: 0 });
  for (let k = 0; k < HZ; k++) m.step();
  assert.ok(m.held(seat), 'the gun is in hand');
  assert.equal(m.wave, 1); assert.ok(m.heads.length >= 1);
  assert.ok(Math.hypot(m.heads[0].x, m.heads[0].z) > m.half, 'it comes from outside the room');
  assert.ok(m.snapshot().heads.length >= 1 && m.snapshot().wave === 1);
});

test('a head makes for the body, a round ends it, and the next wave is one more', () => {
  const { m, seat } = stage();
  for (let k = 0; k < HZ; k++) m.step();
  const first = Math.hypot(m.heads[0].x, m.heads[0].z);
  for (let k = 0; k < HZ; k++) m.step();
  assert.ok(Math.hypot(m.heads[0].x, m.heads[0].z) < first, 'nearer');
  const wave = m.wave, owed = HEAD.first + wave;
  let killed = 0;
  for (let k = 0; k < HZ * 60 && m.wave === wave; k++) {
    // (A round put right on each head, as a good shot is.)
    for (const h of m.heads) if (!m.bullets.some((b) => b.at === h.id)) { m.bullets.push({ at: h.id, x: h.x, y: h.y, z: h.z - 0.6, vx: 0, vy: 0, vz: 32, owner: seat, born: m.tick, safeUntil: m.tick + HZ, bounces: 0, id: 5000 + k }); killed++; }
    m.step();
  }
  assert.ok(m.seats[seat].player.alive, 'kept alive by shooting');
  assert.equal(m.wave, wave + 1);
  assert.ok(killed >= owed);
  assert.ok(m.events.some((e) => e.type === 'wave'));
  // (A head shot bursts as a head: never the body's coming apart.)
  const { m: n, seat: who } = stage();
  for (let k = 0; k < HZ; k++) n.step();
  const h = n.heads[0];
  n.bullets.push({ x: h.x, y: h.y, z: h.z - 0.6, vx: 0, vy: 0, vz: 32, owner: who, born: n.tick, safeUntil: n.tick + HZ, bounces: 0, id: 9001 });
  n.step();
  assert.ok(n.events.some((e) => e.type === 'headpop') && !n.events.some((e) => e.type === 'gib'));
});

test('heads do not pass through one another: two that meet are put apart and pushed off', () => {
  const { m } = stage();
  for (let k = 0; k < HZ; k++) m.step();
  const a = m.heads[0];
  m.heads = [a, { ...a, id: 'head-x', x: a.x + 0.1, vx: a.vx - 6 }];
  m.headsOwed = 0;
  m.step();
  const [p, q] = m.heads;
  assert.ok(Math.hypot(q.x - p.x, q.y - p.y, q.z - p.z) >= HEAD.r * 2 - 0.2, 'apart');
  assert.ok(m.events.some((e) => e.type === 'headbump'));
});

test('a head that reaches a body ends it: the body comes apart, the wave is over, and it stands again a few seconds on', () => {
  const { m, seat } = stage();
  for (let k = 0; k < HZ; k++) m.step();
  let gibbed = false;
  for (let k = 0; k < HZ * 40 && m.seats[seat].player.alive; k++) { m.step(); gibbed ||= m.events.some((e) => e.type === 'gib' && e.seat === seat && e.kind === 'head'); }
  assert.equal(m.seats[seat].player.alive, false);
  assert.ok(gibbed);
  assert.deepEqual(m.deaths.at(-1), { seat, attacker: -1 });
  assert.equal(m.heads.length, 0); assert.equal(m.wave, 0);
  for (let k = 0; k < HZ * (HEAD.down + 0.5); k++) m.step();
  assert.ok(m.seats[seat].player.alive, 'stood up again');
});

// 🧱 A head is solid to the place: the roof's own boxes and the city's buildings (world.mjs cityBoxes).
const roofStage = async (place, seconds) => {
  const { roofBoxes, cityBoxes, WORLD } = await import('../world.mjs');
  const m = new Match(), seat = m.join();
  let r = 1; m.random = () => (r = (r * 16807) % 2147483647) / 2147483647;
  m.waves = true; m.setWalls(roofBoxes(WORLD)); m.setObjects(rackFor('origin'));
  Object.assign(m.seats[seat].player, { x: 0, z: 0 });
  for (let k = 0; k < HZ; k++) m.step(); // (the gun is taken up)
  const solids = [...roofBoxes(WORLD), ...cityBoxes(WORLD)];
  let inside = 0, flown = 0, bitten = false;
  for (let k = 0; k < HZ * seconds && !bitten; k++) {
    const p = m.seats[seat].player;
    if (p.alive) Object.assign(p, place, { vx: 0, vy: 0, vz: 0 });
    m.step();
    for (const h of m.heads) {
      flown++;
      for (const s of solids) if (Math.min(h.x - s.xMin, s.xMax - h.x, h.y - s.yMin, s.yMax - h.y, h.z - s.zMin, s.zMax - h.z) > 0.02) inside++;
    }
    bitten = !m.seats[seat].player.alive;
  }
  return { inside, flown, bitten };
};

test('a head comes down from the clock to a body on the roof without flying through the tower or the roof', async () => {
  const { inside, flown, bitten } = await roofStage({ x: 0, y: 1.7, z: 0 }, 60);
  assert.ok(flown > 100, 'heads flew');
  assert.equal(inside, 0, 'no head was ever inside a solid');
  assert.ok(bitten, 'and it still got there');
});

test('a body in the office under the roof is reached through the door, not through the roof or a wall', async () => {
  const { ESCAPE_DROP } = await import('../world.mjs');
  const { inside, bitten } = await roofStage({ x: 6.5, y: -ESCAPE_DROP + 1.7, z: 6.5 }, 180);
  assert.equal(inside, 0, 'no head was ever inside a solid');
  assert.ok(bitten, 'and it found the way in');
});
