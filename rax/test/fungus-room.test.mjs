// ✏️ Fungushead's room (fungus-room.mjs): a partition north of the origin's
// neighbourhood, the world of one of Jeffrey's drawings. A body arrives by the
// south wall, takes up a gun, and the drawn cast comes at it from the north.
// The picture stone in the bowl's north bank leads to it (fungus-stone.mjs),
// and the paper door in its south wall leads home.
import test from 'node:test';
import assert from 'node:assert/strict';
// Use the shipped Origin geometry and stones (as jungle.test.mjs does).
const context = process.env.NODE_TEST_CONTEXT;
delete process.env.NODE_TEST_CONTEXT;
const { Match } = await import('../match.mjs');
const { HZ, HORIZON, spawn, move, roofBoxes, halfOf, placeFor, worldPlace } = await import('../world.mjs');
const { fromWord, key, middle, ORIGIN } = await import('../lattice.mjs');
const { clearOfOrigin, partition, inactiveRegion, sightOffset, PARTITIONS, FUNGUS_PARTITION } = await import('../partitions.mjs');
const { rackFor } = await import('../armory.mjs');
const { browserModules } = await import('../browser-modules.mjs');
const { DRAWN_ENEMIES, DRAWN_MISSION } = await import('../enemies.mjs');
const { FUNGUS_ROOM, FUNGUS_WORDS, FUNGUS, FUNGUS_GUNS, FUNGUS_ARRIVALS, FUNGUS_DOOR, CRATE, fungusSpawn, fungusBoxes, inFungusDoor, paintFungusRoom } = await import('../fungus-room.mjs');
const { DRAWING_STONE, DRAWING_PICTURE, DRAWING_INKS, atDrawingStone } = await import('../fungus-stone.mjs');
const { FLOWER_BUTTON, HEADS_BUTTON } = await import('../bank-stone.mjs');
const { JUNGLE_STONE, atJungleStone } = await import('../jungle-door.mjs');
const { OBBY_BUTTON } = await import('../obby.mjs');
const { RACK, ROCKET_BUTTON } = await import('../raxette.mjs');
const { SERVE } = await import('../bowl-soccer.mjs');
const { bowlHeight } = await import('../skate-bowl.mjs');
const { STAGE_HALF, eyeHeightOf } = await import('../world.mjs');
if (context !== undefined) process.env.NODE_TEST_CONTEXT = context;

const inside = (b, x, z, r = 0.3) => x > b.xMin - r && x < b.xMax + r && z > b.zMin - r && z < b.zMax + r;

test('the room is a partition of its own, by its numbers and its words, clear of the origin, and the page is served its module', () => {
  assert.equal(FUNGUS_ROOM, 'c0x0y0z12');
  // Far enough off that from home it is a mark on the horizon and not a deck in the sea beside the bowl, and near enough to be seen at all.
  const far = middle(FUNGUS_PARTITION.cube);
  assert.ok(far.x === 0 && far.y === 0 && far.z >= 180 && far.z < HORIZON, 'north, ' + far.z + ' m off');
  assert.ok(sightOffset(middle(ORIGIN), far, HORIZON), 'and inside the horizon');
  assert.ok(PARTITIONS.includes(FUNGUS_PARTITION));
  assert.equal(worldPlace(FUNGUS_ROOM), false);
  for (const one of [true, false]) {
    assert.equal(placeFor(key(fromWord('0,0,12')), one), FUNGUS_ROOM);
    assert.notEqual(placeFor(key(fromWord('0,0,4')), one), FUNGUS_ROOM, 'where it first stood is not it');
    for (const w of FUNGUS_WORDS) assert.equal(placeFor(w, one), FUNGUS_ROOM, w);
  }
  assert.ok(clearOfOrigin(partition(FUNGUS_ROOM).cube));
  assert.equal(inactiveRegion('fungushead'), false, 'it is open to all');
  assert.equal(FUNGUS_PARTITION.debug, undefined);
  assert.equal(halfOf(FUNGUS_ROOM), FUNGUS.half);
  for (const name of ['fungus-room', 'fungus-stone', 'fungus-stone-paint']) assert.ok(browserModules.includes(name), name);
});

test('the picture stone is in the north bank, clear of the other stones, and is pushed from the court before it', () => {
  assert.ok(DRAWING_STONE.z > 11 && DRAWING_STONE.x > 4 && DRAWING_STONE.x < 6, 'north, and aside from the radio: ' + JSON.stringify([DRAWING_STONE.x, DRAWING_STONE.z]));
  // A body stood square before the pool's panel, due north, is out of its reach.
  for (const x of [-2, -1, 0, 1, 1.5]) for (const z of [9, 10, 11]) {
    const p = { alive: true, x, z, y: 0 }; p.y = bowlHeight(x, z, STAGE_HALF) + eyeHeightOf(p);
    assert.equal(atDrawingStone(p), false, `before the panel at ${x},${z}`);
  }
  for (const other of [SERVE, FLOWER_BUTTON, HEADS_BUTTON, JUNGLE_STONE, OBBY_BUTTON, RACK, ROCKET_BUTTON])
    assert.ok(Math.hypot(other.x - DRAWING_STONE.x, other.z - DRAWING_STONE.z) > 2 * DRAWING_STONE.spacing, 'two stones apart from every other');
  const stood = (x, z) => { const p = { alive: true, x, z, y: 0 }; p.y = bowlHeight(x, z, STAGE_HALF) + eyeHeightOf(p); return p; };
  assert.equal(atDrawingStone(stood(DRAWING_STONE.x * 0.85, DRAWING_STONE.z * 0.85)), true, 'on the court before it');
  const rim = stood(STAGE_HALF * Math.sin(DRAWING_STONE.bearing), STAGE_HALF * Math.cos(DRAWING_STONE.bearing));
  assert.ok(atDrawingStone(rim), 'standing above the picture on the rim');
  assert.equal(atDrawingStone({ ...stood(DRAWING_STONE.x * .8, DRAWING_STONE.z * .8), y:4.1 }), false, 'jumping above dry ground');
  assert.equal(atDrawingStone(stood(0, 0)), false, 'not from the middle of the bowl');
  assert.equal(atDrawingStone({ ...stood(DRAWING_STONE.x * 0.85, DRAWING_STONE.z * 0.85), alive: false }), false);
  // Its picture is a square of squares, every one in an ink it knows.
  assert.equal(DRAWING_PICTURE.length, 12);
  for (const row of DRAWING_PICTURE) { assert.equal(row.length, 12); for (const ch of row) assert.ok(ch === '.' || DRAWING_INKS[ch] != null, ch); }
});

test('both mission doors stay in reach while swimming above the bank', () => {
  for (const [stone, near] of [[DRAWING_STONE, atDrawingStone], [JUNGLE_STONE, atJungleStone]]) {
    const p = { alive: true, swimming: true, x: stone.x * .8, z: stone.z * .8, y: 4.1 };
    assert.ok(p.y - eyeHeightOf(p) - bowlHeight(p.x, p.z, STAGE_HALF) > 2);
    assert.ok(near(p));
    for (const away of [{ x: 0, z: 0 }, { y: 8 }, { y: 0 }, { alive: false }, { skyEntry: true }, { frozen: true }, { seaTicks: 1 }])
      assert.equal(near({ ...p, ...away }), false, JSON.stringify(away));
  }
});

test('the paper door is in the south wall behind the arrivals: no seat is in it, and a body that walks south into it is', () => {
  for (let seat = 0; seat < 32; seat++) assert.equal(inFungusDoor({ alive: true, y: 1.7, ...fungusSpawn(seat) }), false, 'seat ' + seat);
  for (const g of FUNGUS_GUNS) assert.equal(inFungusDoor({ alive: true, y: 1.7, x: g.x, z: g.z }), false);
  const half = halfOf(FUNGUS_ROOM), fixed = roofBoxes(half, FUNGUS_ROOM);
  let p = { ...spawn(0, 1, half), ...fungusSpawn(0), x: FUNGUS_DOOR.x };
  for (let i = 0; i < 30; i++) p = move(p, { yaw: 180, pitch: 0, fwd: 0, right: 0, buttons: 0 }, [], 0, fixed, false, null, half);
  let steps = 0;
  for (; steps < 600 && !inFungusDoor(p); steps++) p = move(p, { yaw: 180, pitch: 0, fwd: 1, right: 0, buttons: 0 }, [], 0, fixed, false, null, half);
  assert.ok(inFungusDoor(p), 'walked into it: ' + JSON.stringify([p.x, p.z]));
  assert.ok(steps > 10, 'and it took a walk to get there (' + steps + ' steps)');
  // Beside the door the wall is only a wall.
  assert.equal(inFungusDoor({ ...p, x: FUNGUS_DOOR.x + FUNGUS_DOOR.wide }), false);
});

test('its solids are a block, four walls and what stands in the picture, and the way from the arrivals to the guns is clear', () => {
  const boxes = roofBoxes(halfOf(FUNGUS_ROOM), FUNGUS_ROOM);
  assert.ok(boxes[0].slab, 'its block is under everything');
  for (const b of fungusBoxes()) assert.ok(boxes.includes(b));
  const kinds = new Set(fungusBoxes().map((b) => b.fungus));
  for (const kind of ['wall', 'crate', 'pole', 'scaffold', 'dish', 'frame', 'snail', 'wedge', 'mushroom', 'lamp']) assert.ok(kinds.has(kind), kind);
  assert.equal(fungusBoxes().filter((b) => b.fungus === 'wall').length, 4);
  // Nothing stands where a body arrives, where a gun lies, or between the two.
  for (let seat = 0; seat < 16; seat++) {
    const at = fungusSpawn(seat);
    assert.ok(Math.abs(at.x) < FUNGUS.half - 1 && Math.abs(at.z) < FUNGUS.half - 1 && at.yaw === 0);
    for (const b of fungusBoxes()) assert.ok(!inside(b, at.x, at.z), `seat ${seat} is clear of the ${b.fungus}`);
  }
  for (const g of FUNGUS_GUNS) for (let z = -14.5; z <= g.z; z += 0.25)
    for (const b of fungusBoxes()) assert.ok(!inside(b, g.x, z), `the way to ${g.id} at ${z}`);
  // Everything stands inside the walls.
  for (const b of fungusBoxes()) assert.ok(b.xMin >= -FUNGUS.half && b.xMax <= FUNGUS.half && b.zMin >= -FUNGUS.half && b.zMax <= FUNGUS.half && b.yMin === 0);
  assert.deepEqual(rackFor(FUNGUS_ROOM).map((g) => g.id), FUNGUS_GUNS.map((g) => g.id));
  assert.ok(rackFor(FUNGUS_ROOM).every((g) => g.house && g.auto));
});

test('a body stands on the floor, walks north to the crate and is stopped by it, and cannot walk out through a wall', () => {
  const half = halfOf(FUNGUS_ROOM), fixed = roofBoxes(half, FUNGUS_ROOM);
  const step = (p, yaw, fwd = 0) => move(p, { yaw, pitch: 0, fwd, right: 0, buttons: 0 }, [], 0, fixed, false, null, half);
  let p = { ...spawn(0, 1, half), ...fungusSpawn(0) };
  for (let i = 0; i < 30; i++) p = step(p, 0);
  assert.ok(p.onGround && Math.abs(p.y - 1.7) < 0.01, 'stands on the floor: ' + JSON.stringify(p));
  p.x = CRATE.x;
  for (let i = 0; i < 1500; i++) p = step(p, 0, 1);
  assert.ok(p.alive && p.z > 0 && p.z < CRATE.z - CRATE.deep / 2, 'up against the crate: ' + p.z);
  p = { ...p, x: -9, z: -15 };
  for (let i = 0; i < 1500; i++) p = step(p, 180, 1);
  assert.ok(p.alive && p.onGround && p.z > -FUNGUS.half, 'the south wall holds: ' + p.z);
});

test('the room draws: a floor of tiles, the hatching, and every thing in the picture', () => {
  let boxes = 0, quads = 0, tris = 0;
  const colors = new Set();
  const note = (c) => { if (typeof c === 'number') colors.add(c); };
  paintFungusRoom({
    box: (x, y, z, w, h, d, side, dark, top) => { boxes++; note(side); note(top); assert.ok([x, y, z, w, h, d].every(Number.isFinite) && w > 0 && h > 0 && d > 0); },
    quad: (a, b, c, d, color) => { quads++; note(color); for (const v of [a, b, c, d]) assert.ok(v.every(Number.isFinite)); },
    tri: (a, b, c, color) => { tris++; note(color); for (const v of [a, b, c]) assert.ok(v.every(Number.isFinite)); },
  });
  assert.ok(quads >= 18 * 18 + 46 * 5, `${quads} flat faces: the tiles and the strokes over them`);
  assert.ok(boxes > 300 && tris >= 64, `${boxes} boxes, ${tris} triangles`);
  assert.ok(colors.size > 40, `${colors.size} colours of the picture`);
});

test('a gun taken up wakes the drawn cast, who come from the north in their ladder\'s order; Fungushead closes it over his crate', () => {
  const m = new Match();
  m.half = halfOf(FUNGUS_ROOM); m.spawnAt = fungusSpawn;
  m.setWalls(roofBoxes(m.half, FUNGUS_ROOM));
  const seat = m.join();
  m.startMission({ ...DRAWN_MISSION, ...FUNGUS_ARRIVALS }); // (as server.mjs does for this room)
  m.setObjects(rackFor(FUNGUS_ROOM));
  const told = [], kinds = [], seen = new Set();
  const emit = m.emit.bind(m);
  m.emit = (type, event) => { if (type === 'wave' || type === 'boss' || type === 'mission') told.push(type); return emit(type, event); };
  const put = (z, x = 0) => Object.assign(m.seats[seat].player, { x, z });
  function step() {
    m.step();
    for (const h of m.heads) if (!seen.has(h.id)) {
      seen.add(h.id); kinds.push(h.kind);
      assert.ok(h.z > m.seats[seat].player.z && Math.abs(h.x) <= FUNGUS_ARRIVALS.wide && h.z <= m.half - 3, 'it comes from the north, inside the walls');
    }
    // (A marksman: each one ended a second and a half after it comes, the boss a round a tick.)
    for (const h of [...m.heads]) if (m.tick - h.born > HZ * 1.5) {
      if (h.boss) m.hurtBoss(h, { owner: seat, x: h.x, y: h.y, z: h.z }, { x: 0, y: 0, z: 1 });
      else { m.heads = m.heads.filter((x) => x !== h); m.zombies = m.zombies.filter((x) => x !== h); }
    }
  }
  const run = (seconds) => { for (let k = 0; k < HZ * seconds; k++) step(); };
  run(5);
  assert.equal(m.wave, 0, 'nothing comes while the guns lie there');
  assert.deepEqual(m.snapshot().mission, { name: 'drawings', waves: 3, done: false });
  put(FUNGUS_GUNS[0].z, FUNGUS_GUNS[0].x);
  run(12);
  assert.ok(m.held(seat), 'the gun was taken up');
  for (let k = 0; k < 200 && m.missionDone === null; k++) run(1);
  assert.deepEqual(kinds, [...DRAWN_MISSION.ladder.flat(), DRAWN_MISSION.boss]);
  for (const kind of kinds) assert.ok(DRAWN_ENEMIES[kind]);
  assert.deepEqual(told, ['wave', 'wave', 'wave', 'boss', 'mission']);
  assert.equal(m.snapshot().mission.done, true);
});
