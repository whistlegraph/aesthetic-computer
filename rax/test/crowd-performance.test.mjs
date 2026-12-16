import assert from 'node:assert/strict';
import test from 'node:test';
import { coarseLimbs, limbRows } from '../screen-lod.mjs';
import { browserFamily, wireRow } from '../wire.mjs';
import { stallRow } from '../stalls.mjs';

test('Opera gets its own fixed label even with Chrome and Safari tokens', () => {
  const ua = 'Mozilla/5.0 Chrome/120.0 Safari/537.36 OPR/105.0';
  assert.equal(browserFamily(ua), 'opera');
  assert.equal(browserFamily('Safari/605 OPiOS/3.0'), 'opera');
  assert.equal(browserFamily('Chrome/120.0 Safari/537.36'), 'chrome');
  for (const agent of ['opera', ua]) {
    const expected = agent === ua ? undefined : 'opera';
    assert.equal(wireRow({ ms: 5000, agent }).agent, expected);
    assert.equal(stallRow({ cause: 'render', gap: 500, agent }).agent, expected);
  }
});

test('limb detail follows frame quality with a one metre return margin', () => {
  for (const level of [0, 1]) assert.equal(coarseLimbs(100, level, true), false);
  for (const [level, distance] of [[2, 14], [3, 9], [4, 6]]) {
    assert.equal(coarseLimbs(distance + .1, level), true);
    assert.equal(coarseLimbs(distance - .5, level), false);
    assert.equal(coarseLimbs(distance - .5, level, true), true);
    assert.equal(coarseLimbs(distance - 1, level, true), false);
  }
});

test('both limb meshes share caps, joint centres and the same pose buffer', () => {
  for (const start of [100, 232, 364, 496]) {
    const full = limbRows(start, 13, 10, false);
    const low = limbRows(start, 13, 10, true);
    assert.deepEqual(full.flat(), Array.from({ length: 132 }, (_, i) => start + i));
    assert.deepEqual(low, full.map(row => row.filter((_, i) => i % 2 === 0)));
    assert.equal(low.flat().length, 67);
  }
});
