import './enable-cliffs.mjs';
// 🤿 Dive (dive.mjs): a partition west of the origin's neighbourhood, a cliff
// over deep water. A body leaps off the ledge, lands in the water alive, swims
// to the steps and climbs back to the ledge.
import test from 'node:test';
import assert from 'node:assert/strict';
import { spawn, move, roofBoxes, halfOf, placeFor, worldPlace } from '../world.mjs';
import { fromWord, key } from '../lattice.mjs';
import { floatInPool } from '../basement.mjs';
import { clearOfOrigin, partition } from '../partitions.mjs';
import { DIVE_ROOM, DIVE_WORDS, DIVE_WATER, diveSpawn, diveBoxes, paintDive } from '../dive.mjs';

test('dive is a partition of its own, by its numbers and its words, clear of the origin', () => {
  assert.equal(DIVE_ROOM, 'c0xm4y0z0');
  assert.equal(worldPlace(DIVE_ROOM), false);
  for (const one of [true, false]) {
    assert.equal(placeFor(key(fromWord('-4,0,0')), one), DIVE_ROOM);
    for (const w of DIVE_WORDS) assert.equal(placeFor(w, one), DIVE_ROOM, w);
  }
  assert.ok(clearOfOrigin(partition('dive').cube));
  assert.ok(roofBoxes(halfOf(DIVE_ROOM), DIVE_ROOM).includes(DIVE_WATER), 'its water is among its solids');
});

test('a body leaps off the ledge, lands in the water alive, swims to the steps and climbs back up', () => {
  const half = halfOf(DIVE_ROOM), fixed = roofBoxes(half, DIVE_ROOM);
  const step = (p, yaw, fwd = 0, buttons = 0) => move(p, { yaw, pitch: 0, fwd, right: 0, buttons }, [], 0, fixed, false, null, half);
  let p = { ...spawn(0, 1, half), ...diveSpawn(0) };
  for (let i = 0; i < 20; i++) p = step(p);
  assert.ok(p.onGround && Math.abs(p.y - 1.7) < 0.01, 'stands on the ledge');
  let t = 0;
  for (; t < 600 && !p.swimming; t++) p = step(p, 0, 1, t === 25 ? 1 : 0);
  assert.ok(p.swimming && p.alive && !p.landingHit, 'in the water, unhurt: ' + JSON.stringify(p));
  for (let i = 0; i < 60; i++) p = step(p);
  assert.ok(Math.abs(p.y - DIVE_WATER.level - 0.48) < 0.1, 'afloat');
  // (The foot of the stair is under the ledge at the west end; it climbs east, back west beside it, east again, and on to the ledge.)
  const to = ([x, z], ticks = 3000) => { for (let i = 0; i < ticks && Math.hypot(x - p.x, z - p.z) > 0.15; i++) p = step(p, Math.atan2(x - p.x, z - p.z) * 180 / Math.PI, 1); };
  for (const point of [[-6, -1.5], [-6, -3.35], [7.35, -3.35], [7.35, -2.05], [-7.35, -2.05], [-7.35, -3.35], [7.35, -3.35], [7.35, -5.5]]) to(point);
  assert.ok(!p.swimming && p.onGround && Math.abs(p.y - 1.7) < 0.01 && p.z < -4, 'back on the ledge: ' + JSON.stringify(p));
});

test('the cliff draws', () => {
  // The steel (steps, rails) stands as built, box for box; the rock is sheets of textured faces.
  let boxes = 0, quads = 0, worn = 0;
  paintDive({ box: () => boxes++, quad: (a, b, c, d, color, wear) => { quads++; if (wear?.texture != null) worn++; } });
  assert.equal(boxes, diveBoxes().filter((b) => b.dive === 'step' || b.dive === 'rail').length);
  assert.ok(quads > 1000 && worn > 1000, `${quads} faces, ${worn} of rock`);
});

test('a hard water entry carries speed underwater, and a held dive cannot cross the bed', () => {
  const dt = 1 / 60, water = DIVE_WATER;
  function enter(speed) {
    let body = { y: water.level + 1.35, vy: -speed }, lowest = body.y;
    function step(buttons) {
      const next = { ...body };
      floatInPool(body, next, { buttons }, dt, water);
      body = next;
      lowest = Math.min(lowest, body.y);
    }
    for (let i = 0; i < 120; i++) step(0);
    assert.ok(Math.abs(body.y - water.level - 0.48) < 0.02);
    const trough = lowest;
    for (let i = 0; i < 600; i++) step(2);
    assert.ok(body.y > water.bottom && body.y < water.level - 4);
    for (let i = 0; i < 180; i++) step(0);
    assert.ok(Math.abs(body.y - water.level - 0.48) < 0.02);
    return trough;
  }
  assert.ok(enter(42) < enter(4) - 1);
});

test('a crouched slide stays on the cliff through takeoff, layout and a voluntary rag into the pool', () => {
  const half = halfOf(DIVE_ROOM), fixed = roofBoxes(half, DIVE_ROOM);
  let p = { ...spawn(0, 1, half), x: 1, z: -7.5 }, seq = 0;
  const step = (fwd, buttons, rag = false) => {
    p = move(p, { seq: ++seq, yaw: 0, pitch: 0, fwd, right: 0, buttons, rag }, [], seq / 60, fixed, false, null, half);
  };
  for (let i = 0; i < 12; i++) step(0, 0);
  while (p.vz < 6.55 && seq < 30) step(1, 0);
  while (p.z < -4.8 && seq < 80) {
    const before = p.z;
    step(1, 2);
    assert.ok(p.onGround && p.z > before && p.footTrick === 'slide');
  }
  step(1, 3);
  assert.ok(p.vy > 0);
  while (!(p.footTrick === 'frontflip' && p.footFrames >= 9) && seq < 130) step(1, 2);
  step(0, 0);
  assert.ok(p.flipOpen);
  step(0, 0, true);
  const partial = p.ragAmount;
  assert.ok(partial > 0 && partial < 1);
  step(0, 0);
  assert.ok(p.ragAmount > 0 && p.ragAmount < partial);
  while (!p.swimming && seq < 360) step(0, 0, true);
  assert.ok(p.rag && p.swimming && p.alive);
  assert.equal(p.ragAmount, 1);
  step(0, 0);
  assert.ok(!p.rag && p.ragAmount > 0 && p.ragAmount < 1);
  for (let i = 0; i < 120; i++) step(0, 0);
  assert.ok(!p.ragAmount);
  assert.ok(!p.rag && Math.abs(p.y - DIVE_WATER.level - .48) < .1);
});
