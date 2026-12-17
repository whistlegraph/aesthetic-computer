import test from 'node:test';
import assert from 'node:assert/strict';
import { flagstones, flagstoneGround } from '../flagstones.mjs';

test('stone texture bands decode into reusable corner coordinates without rounding', () => {
  const out = new Float64Array(6);
  for (let band = -1; band <= 16; band++) {
    const u = 64 * band + .17, v = -1.076;
    const a = band * Math.PI / 8, x = (u - 64 * band) * 1.7, z = v * 1.7;
    const expected = [Math.cos(a) * x + Math.sin(a) * z, -Math.sin(a) * x + Math.cos(a) * z];
    assert.equal(flagstoneGround(u, v, out, 2), out);
    assert.deepEqual([...out], [0, 0, ...expected, 0, 0]);
  }
});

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
