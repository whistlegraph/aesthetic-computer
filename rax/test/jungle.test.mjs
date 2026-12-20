// node --test rax/test/jungle.test.mjs
import test from 'node:test';
import assert from 'node:assert/strict';
import { Match } from '../match.mjs';
import { HZ, halfOf, roofBoxes, placeFor } from '../world.mjs';
import { BOWL_COURT } from '../skate-bowl.mjs';
import { rackFor } from '../armory.mjs';
import { ENEMIES, JUNGLE_ENEMIES, bossFor } from '../enemies.mjs';
import { JUNGLE, JUNGLE_ROOM, POOL_DOOR, JUNGLE_DOOR, JUNGLE_GUNS, inDoor, jungleSpawn, jungleBoxes, jungleTrees } from '../jungle.mjs';

const EYE = 1.7;
const inside = (b, x, z, r = 0.3) => x > b.xMin - r && x < b.xMax + r && z > b.zMin - r && z < b.zMax + r;

test('the jungle is a scheme with a room, a size and solids of its own', () => {
  assert.equal(placeFor(JUNGLE_ROOM), JUNGLE_ROOM);
  assert.equal(halfOf(JUNGLE_ROOM), JUNGLE.half);
  const boxes = roofBoxes(halfOf(JUNGLE_ROOM), JUNGLE_ROOM);
  assert.ok(boxes[0].slab, 'its block is under everything');
  for (const b of jungleBoxes()) assert.ok(boxes.includes(b));
  assert.ok(jungleTrees().length >= 10);
});

test('the arch stands on the pool\'s flat court, and each arch is walked through and not arrived in', () => {
  assert.ok(Math.hypot(POOL_DOOR.x, POOL_DOOR.z) + POOL_DOOR.deep / 2 < BOWL_COURT);
  for (const d of [POOL_DOOR, JUNGLE_DOOR]) {
    assert.ok(inDoor(d, { x: d.x, y: EYE, z: d.z }));
    assert.ok(!inDoor(d, { x: d.x, y: EYE, z: d.z - d.out * 1 }), 'a metre short of it');
    assert.ok(!inDoor(d, { x: d.x + d.wide, y: EYE, z: d.z }), 'beside it');
  }
  for (let seat = 0; seat < 16; seat++) {
    const at = jungleSpawn(seat);
    assert.ok(!inDoor(JUNGLE_DOOR, { ...at, y: EYE }));
    for (const b of jungleBoxes()) assert.ok(!inside(b, at.x, at.z), `seat ${seat} arrives clear of ${b.jungle}`);
  }
  for (const g of JUNGLE_GUNS) for (const b of jungleBoxes()) assert.ok(!inside(b, g.x, g.z), 'a gun lies clear');
  // Nothing stands in the opening or on the way from it to the guns.
  for (let z = JUNGLE_DOOR.z; z <= JUNGLE_GUNS[0].z; z += 0.25) for (const b of jungleBoxes()) assert.ok(!inside(b, 0, z, 0.35), `the way in is clear at ${z}`);
});

test('a gun taken up starts the mission; its last wave and the boss cleared, it is done and no more come', () => {
  const m = new Match();
  m.half = halfOf(JUNGLE_ROOM); m.spawnAt = jungleSpawn;
  m.setWalls(roofBoxes(m.half, JUNGLE_ROOM));
  const seat = m.join();
  m.startMission(JUNGLE.mission);
  m.setObjects(rackFor(JUNGLE_ROOM));
  for (let k = 0; k < HZ * 5; k++) m.step();
  assert.equal(m.wave, 0, 'nothing comes while the guns lie there');
  assert.deepEqual(m.snapshot().mission, { name: 'jungle', waves: JUNGLE.mission.waves, done: false });
  Object.assign(m.seats[seat].player, { x: JUNGLE_GUNS[0].x, z: JUNGLE_GUNS[0].z }); // (a step puts a new body in the seat: ask for it now)
  const told = [], kinds = [], seen = new Set();
  const emit = m.emit.bind(m);
  m.emit = (type, event) => { if (type === 'wave' || type === 'boss' || type === 'mission') told.push(type); return emit(type, event); };
  for (let k = 0; k < HZ * 240 && m.missionDone === null; k++) {
    m.step();
    for (const h of m.heads) if (!seen.has(h.id)) { seen.add(h.id); kinds.push(h.kind); }
    // (A marksman: each head ended a second and a half after it comes, the boss a round a tick.)
    for (const h of [...m.heads]) if (m.tick - h.born > HZ * 1.5) {
      if (h.boss) m.hurtBoss(h, { owner: seat, x: h.x, y: h.y, z: h.z }, { x: 0, y: 0, z: 1 });
      else { m.heads = m.heads.filter((x) => x !== h); m.zombies = m.zombies.filter((x) => x !== h); }
    }
  }
  assert.ok(m.held(seat), 'the gun was taken up, with the heads flying');
  assert.deepEqual(told, ['wave', 'wave', 'wave', 'boss', 'mission']);
  assert.deepEqual(kinds, [...JUNGLE.mission.ladder.flat(), JUNGLE.mission.boss], 'the jungle\'s own, in its ladder\'s order, and its idol last');
  for (const kind of kinds) assert.ok(JUNGLE_ENEMIES[kind] && ENEMIES[kind] === JUNGLE_ENEMIES[kind]);
  assert.equal(m.wave, JUNGLE.mission.waves);
  for (let k = 0; k < HZ * (JUNGLE.mission.again - 2); k++) m.step();
  assert.equal(m.wave, JUNGLE.mission.waves, 'no fourth wave');
  assert.equal(m.heads.length, 0);
  assert.equal(m.snapshot().mission.done, true);
  // …and then it may be run again: the gun still in hand starts it.
  for (let k = 0; k < HZ * 8 && m.wave !== 1; k++) m.step();
  assert.equal(m.wave, 1, 'the first wave, again');
  assert.equal(m.snapshot().mission.done, false);
});

test('the jungle\'s enemies are records with bodies that compile, and the tower never throws them', async () => {
  const { sourceGeometry } = await import('../object-language.mjs');
  for (const rec of Object.values(JUNGLE_ENEMIES)) for (const part of rec.stages || [rec]) {
    const shape = sourceGeometry({ name: rec.name, source: part.body });
    assert.ok(shape, rec.id);
  }
  for (let wave = 1; wave <= 30; wave++) assert.notEqual(bossFor(wave), 'moss-idol');
});
