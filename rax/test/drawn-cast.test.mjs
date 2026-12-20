// node --test rax/test/drawn-cast.test.mjs
import test from 'node:test';
import assert from 'node:assert/strict';
// Use the shipped Origin geometry and stones (as jungle.test.mjs does).
const context = process.env.NODE_TEST_CONTEXT;
delete process.env.NODE_TEST_CONTEXT;
const { Match } = await import('../match.mjs');
const { HZ } = await import('../world.mjs');
const { ENEMIES, DRAWN_ENEMIES, DRAWN_MISSION, BOSSES, bossFor, waveOf } = await import('../enemies.mjs');
const { sourceGeometry, sourceFrame } = await import('../object-language.mjs');
const { profile } = await import('../profile.mjs');
const { SYMBOLS, SYMBOL_INKS } = await import('../symbols.mjs');
if (context !== undefined) process.env.NODE_TEST_CONTEXT = context;

const parts = (rec) => rec.stages || [rec];

test('each of the drawn cast is a record that names its drawing, with a body that compiles and can be seen flat', () => {
  assert.deepEqual(Object.keys(DRAWN_ENEMIES), ['skittlemouth', 'blue-muppet', 'chili-dog', 'kissy-tic', 'onion', 'fungushead']);
  for (const [id, rec] of Object.entries(DRAWN_ENEMIES)) {
    assert.equal(rec.id, id);
    assert.equal(ENEMIES[id], rec);
    assert.ok(Number.isInteger(rec.drawing) && rec.drawing > 0, `${id} names the drawing it is read from`);
    for (const part of parts(rec)) {
      const shape = sourceGeometry({ name: rec.name, source: part.body });
      for (const time of [0, 0.4, 1.3]) {
        const { vertices } = sourceFrame(shape, time);
        assert.ok(vertices.length / 18 > 20 && vertices.length / 18 <= 512, `${id} ${part.name || ''} at ${time}`);
      }
      // The crosshair's marker is the body seen from the front: most of its hundred squares hold something.
      const { pixels } = profile(sourceFrame(shape, 0).vertices, { cols: 10, rows: 10 });
      assert.ok(pixels.filter((p) => p >= 0).length >= 18, `${id} ${part.name || ''} has a marker`);
    }
  }
});

test('the body is what the drawing shows', () => {
  const boxes = (id, stage, time = 0) => {
    const rec = DRAWN_ENEMIES[id], part = rec.stages ? rec.stages[stage] : rec;
    return sourceFrame(sourceGeometry({ name: rec.name, source: part.body }), time).boxes;
  };
  const span = (list, axis) => Math.max(...list.map((b) => b[axis] + b[axis === 'x' ? 'w' : axis === 'y' ? 'h' : 'd'] / 2)) - Math.min(...list.map((b) => b[axis] - b[axis === 'x' ? 'w' : axis === 'y' ? 'h' : 'd'] / 2));
  // A grin is wide and thin, a dog long and low, the tic a box, the onion two bulbs one on the other.
  assert.ok(span(boxes('skittlemouth'), 'x') > 3 * span(boxes('skittlemouth'), 'z'));
  assert.ok(span(boxes('chili-dog'), 'x') > 1.5 * span(boxes('chili-dog'), 'y'));
  assert.ok(span(boxes('onion'), 'y') > 1.3 * span(boxes('onion'), 'x'));
  // Fungushead is smaller at each stage, as the record's radius says.
  const size = [0, 1, 2].map((s) => span(boxes('fungushead', s), 'y'));
  assert.ok(size[0] > size[1] && size[1] > size[2], String(size));
  // The lower lip chews and the dog's legs walk: the body is not the same a moment later.
  for (const id of ['skittlemouth', 'chili-dog', 'blue-muppet', 'kissy-tic'])
    assert.notDeepEqual(boxes(id, 0, 0.1), boxes(id, 0, 0.35), `${id} moves`);
});

test('each has a symbol drawn for it, in rows of one length and inks the screen knows', () => {
  for (const id of Object.keys(DRAWN_ENEMIES)) {
    const rows = SYMBOLS[id];
    assert.ok(rows?.length >= 4, id);
    assert.ok(rows.every((row) => row.length === rows[0].length), `${id} rows`);
    for (const letter of rows.join('')) assert.ok(letter === '.' || letter === '#' || letter in SYMBOL_INKS, `${id} ${letter}`);
  }
});

test('the tower never throws them; their mission does, in its ladder\'s order, and Fungushead closes it in three stages', () => {
  for (let wave = 1; wave <= 30; wave++) {
    assert.ok(waveOf(wave, wave + 1, () => 0.5).every((kind) => !(kind in DRAWN_ENEMIES)));
    assert.notEqual(bossFor(wave), 'fungushead');
  }
  assert.ok(!BOSSES.includes('fungushead'));
  for (const kind of [...DRAWN_MISSION.ladder.flat(), DRAWN_MISSION.boss]) assert.ok(DRAWN_ENEMIES[kind], kind);
  assert.equal(DRAWN_MISSION.ladder.length, DRAWN_MISSION.waves);

  const m = new Match(), seat = m.join();
  m.startMission(DRAWN_MISSION);
  m.openingWaveAt = m.tick; // (a gun taken up starts a room's count: said here directly, there being no rack in a bare room)
  const told = [], kinds = [], stages = [], seen = new Set();
  const emit = m.emit.bind(m);
  m.emit = (type, event) => {
    if (type === 'wave' || type === 'boss' || type === 'mission') told.push(type);
    if (type === 'bossstage') stages.push(event.stage);
    return emit(type, event);
  };
  // (A marksman: each one ended a second and a half after it comes, the boss a round a tick.)
  for (let k = 0; k < HZ * 240 && m.missionDone === null; k++) {
    m.step();
    for (const h of m.heads) if (!seen.has(h.id)) { seen.add(h.id); kinds.push(h.kind); }
    for (const h of [...m.heads]) if (m.tick - h.born > HZ * 1.5) {
      if (h.boss) m.hurtBoss(h, { owner: seat, x: h.x, y: h.y, z: h.z }, { x: 0, y: 0, z: 1 });
      else m.heads = m.heads.filter((x) => x !== h);
    }
  }
  assert.deepEqual(kinds, [...DRAWN_MISSION.ladder.flat(), DRAWN_MISSION.boss]);
  assert.deepEqual(told, ['wave', 'wave', 'wave', 'boss', 'mission']);
  assert.deepEqual(stages, [1, 2], 'whole, then loose, then the eye');
  assert.deepEqual(m.snapshot().mission, { name: 'drawings', waves: 3, done: true });
});
