// node --test rax/test/jungle.test.mjs
import test from 'node:test';
import assert from 'node:assert/strict';
// Use the shipped Origin geometry and stones (as bowl-scheme.test.mjs does).
const context = process.env.NODE_TEST_CONTEXT;
delete process.env.NODE_TEST_CONTEXT;
const { Match } = await import('../match.mjs');
const { HZ, halfOf, roofBoxes, placeFor, STAGE, STAGE_HALF } = await import('../world.mjs');
const { rackFor } = await import('../armory.mjs');
const { ENEMIES, JUNGLE_ENEMIES, bossFor } = await import('../enemies.mjs');
const { JUNGLE, JUNGLE_ROOM, JUNGLE_DOOR, JUNGLE_HOLE, JUNGLE_GUNS, inDoor, inHole, jungleSpawn, jungleBoxes, jungleTrees } = await import('../jungle.mjs');
const { JUNGLE_STONE, DOOR_SECONDS, DOOR_TICKS, atJungleStone, inWallDoor, doorOpen, doorGap, popOut } = await import('../jungle-door.mjs');
if (context !== undefined) process.env.NODE_TEST_CONTEXT = context;

const EYE = 1.7;
const inside = (b, x, z, r = 0.3) => x > b.xMin - r && x < b.xMax + r && z > b.zMin - r && z < b.zMax + r;

test('the jungle is a room with a size and solids of its own: one trail, walled both sides', () => {
  assert.equal(placeFor(JUNGLE_ROOM), JUNGLE_ROOM);
  assert.equal(halfOf(JUNGLE_ROOM), JUNGLE.half);
  const boxes = roofBoxes(halfOf(JUNGLE_ROOM), JUNGLE_ROOM);
  assert.ok(boxes[0].slab, 'its block is under everything');
  for (const b of jungleBoxes()) assert.ok(boxes.includes(b));
  assert.ok(jungleTrees().length >= 10);
  // Up the middle of it, from the arrivals to the hole, nothing stands; off either side of it, thicket.
  for (let z = JUNGLE_DOOR.z + 1; z < JUNGLE_HOLE.z; z += 0.25) {
    for (const b of jungleBoxes()) assert.ok(!inside(b, 0, z, 0.35) || b.stair, `the trail is clear at ${z}`);
    for (const x of [-JUNGLE.trail - 1, JUNGLE.trail + 1]) assert.ok(jungleBoxes().some((b) => b.jungle === 'thicket' && inside(b, x, z, 0)));
  }
  const g = JUNGLE.mission.gates;
  assert.equal(g.length, JUNGLE.mission.waves);
  assert.ok(JUNGLE_GUNS[0].z < g[0] && g[0] < g[1] && g[1] < g[2] && g[2] < JUNGLE_HOLE.z, 'guns, then the gates in order, then the way out');
});

test('the arch home and the hole are gone through and not arrived in', () => {
  assert.ok(inDoor(JUNGLE_DOOR, { x: JUNGLE_DOOR.x, y: EYE, z: JUNGLE_DOOR.z }));
  assert.ok(!inDoor(JUNGLE_DOOR, { x: JUNGLE_DOOR.x, y: EYE, z: JUNGLE_DOOR.z + 1 }), 'a metre short of it');
  assert.ok(inHole({ x: JUNGLE_HOLE.x, z: JUNGLE_HOLE.z }) && !inHole({ x: JUNGLE_HOLE.x, z: JUNGLE_HOLE.z - 2 }));
  for (let seat = 0; seat < 16; seat++) {
    const at = jungleSpawn(seat);
    assert.ok(!inDoor(JUNGLE_DOOR, { ...at, y: EYE }));
    for (const b of jungleBoxes()) assert.ok(!inside(b, at.x, at.z), `seat ${seat} arrives clear of ${b.jungle}`);
  }
  for (const g of JUNGLE_GUNS) for (const b of jungleBoxes()) assert.ok(!inside(b, g.x, g.z), 'a gun lies clear');
});

test('a push on the stone in the bowl\'s wall parts the stones for eight seconds, and then they are shut', () => {
  const m = new Match();
  m.half = STAGE_HALF;
  m.setWalls(roofBoxes(STAGE_HALF, STAGE));
  m.setStageScheme('practice');
  const seat = m.join();
  const body = () => m.seats[seat].player;
  const stand = (at) => Object.assign(body(), { skyEntry: false, alive: true, ...at });
  assert.ok(m.slab.ship, 'the bowl');
  stand({ x: 0, z: 0, y: EYE });
  assert.equal(m.openJungleDoor(seat), false, 'not from the middle of the bowl');
  const before = popOut();
  stand({ x: before.x, z: before.z, y: before.y + EYE });
  assert.ok(atJungleStone(body()));
  assert.ok(!inWallDoor(body()), 'where a body pushes from, and comes out, is not in the doorway');
  assert.equal(m.openJungleDoor(seat), true);
  assert.equal(m.openJungleDoor(seat), false, 'already open');
  assert.equal(m.snapshot().jungleDoor, m.tick + DOOR_TICKS);
  assert.equal(DOOR_SECONDS, 8);
  assert.ok(inWallDoor({ ...body(), x: JUNGLE_STONE.x, z: JUNGLE_STONE.z, y: JUNGLE_STONE.y + EYE }), 'up against the stone is in it');
  const opened = m.tick;
  for (let k = 0; k < DOOR_TICKS - 1; k++) m.step();
  assert.ok(doorOpen(m.jungleDoor, m.tick));
  assert.ok(doorGap(m.jungleDoor, opened + HZ * 4, opened) === 1 && doorGap(m.jungleDoor, m.tick, opened) < 0.1, 'apart, then closing');
  m.step();
  assert.ok(!doorOpen(m.jungleDoor, m.tick), 'shut');
  // A body back from the jungle comes out of it, and it stands open behind them.
  assert.equal(m.popFromJungle(seat), false, 'not a body that has been here a while');
  const back = m.join();
  assert.equal(m.popFromJungle(back), true);
  const came = m.seats[back].player;
  assert.ok(Math.hypot(came.x - before.x, came.z - before.z) < 0.01 && !came.skyEntry);
  assert.ok(doorOpen(m.jungleDoor, m.tick) && !inWallDoor(came));
  assert.equal(m.popFromJungle(back), false, 'once');
});

test('a gun and a gate wake each stretch of the trail; the idol is at its end, and the mission is run once', () => {
  const m = new Match();
  m.half = halfOf(JUNGLE_ROOM); m.spawnAt = jungleSpawn;
  m.setWalls(roofBoxes(m.half, JUNGLE_ROOM));
  const seat = m.join();
  m.startMission(JUNGLE.mission);
  m.setObjects(rackFor(JUNGLE_ROOM));
  const run = (seconds) => { for (let k = 0; k < HZ * seconds; k++) step(); };
  const told = [], kinds = [], seen = new Set();
  const emit = m.emit.bind(m);
  m.emit = (type, event) => { if (type === 'wave' || type === 'boss' || type === 'mission') told.push(type); return emit(type, event); };
  const put = (z, x = 0) => Object.assign(m.seats[seat].player, { x, z }); // (a step puts a new body in the seat: ask for it each time)
  function step() {
    m.step();
    for (const h of m.heads) if (!seen.has(h.id)) { seen.add(h.id); kinds.push(h.kind); assert.ok(h.z > m.seats[seat].player.z, 'it comes from up the trail'); }
    // (A marksman: each head ended a second and a half after it comes, the boss a round a tick.)
    for (const h of [...m.heads]) if (m.tick - h.born > HZ * 1.5) {
      if (h.boss) m.hurtBoss(h, { owner: seat, x: h.x, y: h.y, z: h.z }, { x: 0, y: 0, z: 1 });
      else { m.heads = m.heads.filter((x) => x !== h); m.zombies = m.zombies.filter((x) => x !== h); }
    }
  }
  run(5);
  assert.equal(m.wave, 0, 'nothing comes while the guns lie there');
  assert.deepEqual(m.snapshot().mission, { name: 'jungle', waves: JUNGLE.mission.waves, done: false });
  put(JUNGLE_GUNS[0].z, JUNGLE_GUNS[0].x);
  run(12);
  assert.ok(m.held(seat), 'the gun was taken up');
  assert.equal(m.wave, 0, 'and still nothing, short of the first gate');
  const g = JUNGLE.mission.gates;
  for (let k = 0; k < g.length; k++) {
    put(g[k] + 0.5);
    run(40);
    assert.equal(m.wave, k + 1, `gate ${k + 1} woke its stretch, and no more than its own`);
    assert.equal(m.heads.length, 0);
  }
  assert.deepEqual(told, ['wave', 'wave', 'wave', 'boss', 'mission']);
  assert.deepEqual(kinds, [...JUNGLE.mission.ladder.flat(), JUNGLE.mission.boss], 'the jungle\'s own, in its ladder\'s order, and its idol last');
  for (const kind of kinds) assert.ok(JUNGLE_ENEMIES[kind] && ENEMIES[kind] === JUNGLE_ENEMIES[kind]);
  assert.equal(m.snapshot().mission.done, true);
  run(60);
  assert.equal(m.wave, JUNGLE.mission.waves, 'it does not start over');
  assert.equal(m.heads.length, 0);
  assert.deepEqual(told, ['wave', 'wave', 'wave', 'boss', 'mission']);
});

test('the jungle\'s enemies are records with bodies that compile, and the tower never throws them', async () => {
  const { sourceGeometry } = await import('../object-language.mjs');
  for (const rec of Object.values(JUNGLE_ENEMIES)) for (const part of rec.stages || [rec]) {
    const shape = sourceGeometry({ name: rec.name, source: part.body });
    assert.ok(shape, rec.id);
  }
  for (let wave = 1; wave <= 30; wave++) assert.notEqual(bossFor(wave), 'moss-idol');
});
