import test from 'node:test';
import assert from 'node:assert/strict';
import { heartHeard, HEART_IN, HEART_FADE, HEART_FAR } from '../sfx.mjs';

const body = { x: 3, y: 1.15, z: -2 };
const ear = d => ({ x: body.x + d, y: body.y, z: body.z });

test('in the body the heart is full and in the middle of the head', () => {
  for (const d of [0, .55, HEART_IN - .01]) assert.deepEqual([heartHeard(body, ear(d)).gain, heartHeard(body, ear(d)).place], [1, null]);
});

test('out of the body it sounds from the chest, quieter with distance, and silent past the far edge', () => {
  let last = 1;
  for (const d of [HEART_IN, 2, 4, 8, 12, HEART_FADE, 20, HEART_FAR - .1]) {
    const h = heartHeard(body, ear(d));
    assert.deepEqual(h.place, body);
    assert.ok(h.gain <= last && h.gain > 0 && h.fade > 0 && h.fade <= 1, `${d} m`);
    last = h.gain;
  }
  assert.ok(Math.abs(heartHeard(body, ear(4)).gain - 2 / 4.8) < 1e-9, 'a third-person boom of 4 m');
  for (const d of [HEART_FAR, 60, 1e6]) assert.deepEqual(heartHeard(body, ear(d)), { gain: 0, fade: 0, place: null, d });
});

test('nothing but finite numbers come out', () => {
  for (const bad of [null, {}, { x: NaN, y: 0, z: 0 }, { x: Infinity, y: 0, z: 0 }, { x: 1e39, y: 0, z: 0 }]) {
    for (const h of [heartHeard(bad, ear(5)), heartHeard(body, bad)]) {
      assert.deepEqual([h.gain, h.fade, h.place], [1, 1, null]);
    }
  }
  const huge = heartHeard({ x: 3e38, y: 0, z: 0 }, { x: -3e38, y: 0, z: 0 });
  assert.ok([huge.gain, huge.fade, huge.d].every(Number.isFinite));
});
