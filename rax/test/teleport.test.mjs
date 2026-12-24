// 📍 Coordinates typed at the prompt move a body within its room.
import test from 'node:test';
import assert from 'node:assert/strict';
import { raxAddress } from '../../system/public/aesthetic.computer/lib/rax-address.mjs';

const runner = process.env.NODE_TEST_CONTEXT;
delete process.env.NODE_TEST_CONTEXT;
const { Match } = await import('../match.mjs');
const { CFG, STAGE, STAGE_HALF, roofBoxes } = await import('../world.mjs');
const { bowlHeight } = await import('../skate-bowl.mjs');
if (runner !== undefined) process.env.NODE_TEST_CONTEXT = runner;

function bowl() {
  const m = new Match();
  m.half = STAGE_HALF;
  m.setWalls(roofBoxes(STAGE_HALF, STAGE));
  m.setStageScheme('practice');
  const s = m.seats[m.join()];
  const at = { x: 11.7, y: CFG.eyeHeight + bowlHeight(11.7, 0, STAGE_HALF), z: 0 };
  Object.assign(s.player, at, { yaw: 41, pitch: -18, onGround: true, vx: 2, vz: 1 });
  delete s.player.skyEntry;
  delete s.entryUntil;
  return { m, s, p: s.player, at };
}

test('a body goes to the place typed, still, looking where it looked', () => {
  const { m, s, p, at } = bowl();
  s.pending = 9;
  const { point } = raxAddress(`-11.7,${(at.y + 3).toFixed(1)},0.0`);
  assert.equal(m.teleport(p.seat, point), true);
  assert.deepEqual([p.x, p.y, p.z, p.vx, p.vz, p.yaw, p.pitch], [-11.7, point.y, 0, 0, 0, 41, -18]);
  assert.equal(s.pending, 0);
});

test('the place the corner reads out, to a tenth, is a place to stand', () => {
  const { m, p, at } = bowl();
  assert.equal(m.teleport(p.seat, raxAddress([at.x, at.y, at.z].map(v => v.toFixed(1)).join(',')).point), true);
});

test('not under the floor, off the world, on no numbers, dead, or in a game', () => {
  const { m, p, at } = bowl(), up = { ...at, y: at.y + 2 };
  for (const point of [{ ...at, y: at.y - 5 }, { ...at, y: 99999 }, { ...at, x: 9000 }, { x: 1, y: NaN, z: 0 }, null])
    assert.equal(m.teleport(p.seat, point), false, JSON.stringify(point));
  assert.deepEqual([p.x, p.y, p.z], [at.x, at.y, at.z]);
  m.setStageScheme('flying-heads');
  assert.equal(m.teleport(p.seat, up), false);
  const other = bowl();
  other.p.alive = false;
  assert.equal(other.m.teleport(other.p.seat, up), false);
  assert.equal(m.teleport(7, up), false);
});
