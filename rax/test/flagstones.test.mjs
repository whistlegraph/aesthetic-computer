import test from 'node:test';
import assert from 'node:assert/strict';
import { flagstones, flagstoneGround } from '../flagstones.mjs';

test('one stone can be inked black without moving its joints or recoloring a neighbour', () => {
  const original = flagstones(4, () => 0);
  const altered = flagstones(4, () => 0, { colorAt: (i, k) => i === 0 && k === 0 ? 0 : undefined });
  let changed = 0;
  assert.equal(altered.length, original.length);
  for (const [i, triangle] of altered.entries()) {
    assert.deepEqual(triangle.slice(0, 3), original[i].slice(0, 3));
    if (triangle[3].every(ink => ink === 0)) changed++;
    else assert.deepEqual(triangle[3], original[i][3]);
    for (let j = 0; j < 3; j++) {
      const [x,z] = flagstoneGround(...triangle[4][j]);
      assert.ok(Math.hypot(x-triangle[j][0],z-triangle[j][2]) < 1e-10);
    }
  }
  assert.ok(changed > 0 && changed < altered.length);
});
