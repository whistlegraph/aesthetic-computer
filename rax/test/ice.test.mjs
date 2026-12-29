import test from 'node:test';
import assert from 'node:assert/strict';
import { CFG, ICE, ICE_BOWL, STAGE, STAGE_HALF, bowlFocused, iceSlab, move, placeFor, roofBoxes, spawn, surfaceHit } from '../world.mjs';
import { swellShare, voyage, waterSurface } from '../bowl-ship.mjs';
import { windowAllowed, bowlWindows } from '../bowl-windows.mjs';
import { Raxbear, catAt, MOOD } from '../raxbear.mjs';

const course = voyage(1.8e9, ICE_BOWL), ground = roofBoxes(STAGE_HALF, STAGE, ICE_BOWL);
const seeded = n => () => (n = (n * 16807) % 2147483647) / 2147483647;

test('the ice is a mode of the origin with one solid in it', () => {
  assert.equal(bowlFocused('ice'), ICE_BOWL);
  assert.equal(placeFor('ice'), STAGE);
  assert.deepEqual(ground, [iceSlab]);
  assert.ok(bowlWindows.every(w => !windowAllowed(w, ICE_BOWL)));
});

test('the ice is flat at the origin\'s own ground, and rough far off', () => {
  for (const [x, z] of [[0, 0], [14, 3], [-60, 40], [90, 90]]) assert.ok(Math.abs(waterSurface(course, x, z, 0)) < 1e-9);
  assert.equal(swellShare(course, 0, 100), 0);
  assert.equal(swellShare(course, 0, 400), 1);
  let most = 0;
  for (let x = 240; x < 500; x += 7) most = Math.max(most, Math.abs(waterSurface(course, x, 0, 0)));
  assert.ok(most > .5);
  const holiday = voyage(1.8e9, 'holiday');
  assert.ok(holiday.wash.pool && !holiday.flat && holiday.iced, 'the holiday is as it was');
});

test('a body runs level from the middle past the edge of the block', () => {
  let p = { ...spawn(0, 1, STAGE_HALF), x: 3, z: 3, y: CFG.eyeHeight, onGround: true };
  for (let seq = 1; seq < 60 * 40 && p.z < ICE.half + 12; seq++) {
    p = move(p, { seq, yaw: 0, pitch: 0, fwd: 1, right: 0, buttons: 0 }, [], 0, ground, false, null, STAGE_HALF, null, null, course);
    assert.ok(Math.abs(p.y - CFG.eyeHeight) < .02, `${p.z}: ${p.y}`);
    assert.ok(!p.swimming && !p.boat);
  }
  assert.ok(p.z >= ICE.half + 12);
});

test('a jump comes down on the ice, and a ray meets it', () => {
  let p = { ...spawn(0, 1, STAGE_HALF), x: 13, z: 0, y: CFG.eyeHeight, onGround: true }, top = 0;
  for (let seq = 1; seq < 120; seq++) {
    p = move(p, { seq, yaw: 90, pitch: 0, fwd: 1, right: 0, buttons: seq < 3 ? 1 : 0, jumpPressed: seq === 1 }, [], 0, ground, false, null, STAGE_HALF, null, null, course);
    top = Math.max(top, p.y);
  }
  assert.ok(top > CFG.eyeHeight + .5 && p.onGround && Math.abs(p.y - CFG.eyeHeight) < .02);
  const hit = surfaceHit({ x: 15, y: 2, z: 0 }, { x: 0, y: -1, z: 0 }, 9, [], 0, STAGE_HALF, null, iceSlab);
  assert.ok(Math.abs(hit.t - 2) < 1e-6);
});

test('Raxbear keeps to the ice round the middle, and goes back to her rail', () => {
  const cat = new Raxbear(seeded(7)), seen = new Set(), seats = [{ player: { alive: true, seat: 0, x: 4, y: CFG.eyeHeight, z: 4, vx: 0, vz: 0 } }];
  for (let k = 0; k < 60 * 60 * 12; k++) {
    if (k % 5000 === 4000) cat.struck({ x: 1, y: 0, z: 0 });
    if (k % 7000 === 6000) { const c = catAt(cat); cat.scare({ x: c.x + 1, y: 0, z: c.z }, 'blast'); }
    cat.step(seats, course, false, true);
    seen.add(cat.mood);
    const at = catAt(cat), r = Math.hypot(at.x, at.z);
    assert.ok(Number.isFinite(at.x + at.y + at.z + cat.yaw) && r <= 13.01 && at.y >= 0 && (at.y < .001 || cat.mood === MOOD.tumble || cat.mood === MOOD.play), `${k} ${cat.mood} ${r} ${at.y}`);
  }
  for (const mood of ['loaf', 'sit', 'prowl', 'zoom', 'play', 'tumble']) assert.ok(seen.has(MOOD[mood]), mood);
  const bowl = voyage(1.8e9, true);
  for (let k = 0; k < 60 * 60 * 4; k++) cat.step([], bowl, false, false);
  assert.ok(catAt(cat).y > 2, 'up on the walk again');
});
