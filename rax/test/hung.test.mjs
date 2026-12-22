import test from 'node:test';
import assert from 'node:assert/strict';
import { move, spawn, CFG, HZ } from '../world.mjs';
import { HUNG, CAP, hungFor, topOf } from '../orbits.mjs';
import { SPAN, LAP } from '../park.mjs';

const cmd = (c = {}) => ({ fwd: 0, right: 0, yaw: 0, pitch: 0, buttons: 0, ...c });
const run = (p, c, ticks, fixed, open = ['east', 'west', 'north', 'south']) => { for (let i = 0; i < ticks; i++) p = move(p, c, [], 0, fixed, false, open); return p; };
const far = (p, b) => Math.hypot(p.x - b.x, p.y - b.y, p.z - b.z);

test('each planet is small, near the tower, clear of the land, and whole inside one block', () => {
  for (const b of HUNG) {
    assert.ok(b.r <= 8 && Math.hypot(b.x, b.z) < 60, `${b.id} is a short flight off`);
    assert.ok(b.y - b.r > 12, 'clear of the land');
    assert.ok(b.x % SPAN === 0 && b.z % SPAN === 0);
    const own = hungFor({ i: b.x / SPAN, j: b.z / SPAN });
    assert.deepEqual([own[0].x, own[0].z], [0, 0], 'over the middle of its block');
  }
});

test('a room has the planets in its own metres, the lap round, and only the near ones', () => {
  const [pinch] = HUNG;
  const beside = hungFor({ i: pinch.x / SPAN + 1, j: pinch.z / SPAN }).find((b) => b.id === pinch.id);
  assert.equal(beside.x, -SPAN);
  const round = hungFor({ i: pinch.x / SPAN + 1 - LAP, j: pinch.z / SPAN }).find((b) => b.id === pinch.id);
  assert.equal(round.x, -SPAN, 'one lap round is the same place');
  assert.equal(hungFor({ i: 20, j: 20 }).length, 0);
  assert.equal(hungFor(null).length, 0);
  assert.equal(hungFor({ i: 0, j: 0 }, 19, Infinity)[0].y, pinch.y - 19, 'from a floor that high');
});

test('a player lands on a planet, walks its top, and past the edge falls to the land', () => {
  const fixed = hungFor({ i: HUNG[0].x / SPAN, j: HUNG[0].z / SPAN }), b = fixed[0];
  let p = { ...spawn(0), x: 0, y: b.y + b.r + 2.7, z: 0, vx: 0, vy: 0, vz: 0, onGround: false };
  p = run(p, cmd(), HZ, fixed);
  assert.equal(p.onGround, true);
  assert.ok(Math.abs(p.y - CFG.eyeHeight - (b.y + b.r)) < 1e-6, 'standing on its very top');
  // Out toward the edge the ground falls away under the feet, and the feet keep to it.
  for (let i = 0; i < 20; i++) {
    p = move(p, cmd({ fwd: 1, yaw: 90 }), [], 0, fixed);
    const top = topOf(b, p.x, p.z);
    if (top === null) break;
    assert.ok(p.onGround && Math.abs(p.y - CFG.eyeHeight - top) < 1e-6, `on the ground at x ${p.x.toFixed(2)}`);
  }
  assert.ok(p.x > 2, 'walked out from the middle');
  // A jump on it comes back down on it.
  let q = run({ ...p, x: 0, z: 0, y: b.y + b.r + CFG.eyeHeight, vx: 0, vz: 0, onGround: true }, cmd({ buttons: 1 }), 1, fixed);
  assert.ok(q.vy > 0 && !q.onGround);
  q = run(q, cmd(), HZ * 2, fixed);
  assert.ok(q.onGround && Math.abs(q.y - CFG.eyeHeight - (b.y + b.r)) < 1e-6);
  // Walked on past the edge: down to the land, never through the planet.
  let nearest = Infinity;
  for (let i = 0; i < HZ * 6 && p.y > CFG.eyeHeight + 0.01; i++) {
    p = move(p, cmd({ fwd: 1, yaw: 90 }), [], 0, fixed, false, ['east', 'west', 'north', 'south']);
    nearest = Math.min(nearest, far({ ...p, y: p.y - 0.8 }, b));
  }
  assert.ok(Math.abs(p.y - CFG.eyeHeight) < 0.02 && p.onGround, 'on the land under it');
  assert.ok(nearest > b.r - 0.01, 'and not through it');
  assert.equal(topOf(b, b.r * CAP + 0.1, 0), null, 'past the cap is no ground');
});
