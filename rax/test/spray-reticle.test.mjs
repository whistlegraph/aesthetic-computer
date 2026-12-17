import test from 'node:test';
import assert from 'node:assert/strict';
import { drawSprayReticle } from '../spray-particles.mjs';

function sample(tip, now = 0, reducedMotion = false, ink = 0xff3300) {
  const bars = [];
  drawSprayReticle((...bar) => bars.push(bar), 10.5, -4.5, ink,
    ink === 0 ? 0xffffff : 0x101010, tip, now, reducedMotion);
  return bars;
}

const spread = bars => Math.max(...bars.map(([x, y]) => Math.max(Math.abs(x - 10.5), Math.abs(y + 4.5))));

test('spray HUD draws a circular outline around a fixed aim pixel', () => {
  for (const [tip, radius] of [[null, 8], [{pressure: 1}, 11]]) {
    const pixels = sample(tip).map(([x, y, z, w, h, color]) => {
      assert.deepEqual([z, w, h], [0, 1, 1]);
      return [x - 10.5, y + 4.5, color];
    });
    assert.deepEqual(pixels.pop(), [0, 0, 0xffffff]);
    const points = new Set(pixels.map(([x, y]) => `${x},${y}`));
    assert.equal(points.size, pixels.length);
    assert.equal(pixels.filter(([, , ink]) => ink === 0x101010).length, 4);
    for (const [x, y] of pixels) {
      assert.ok(Math.abs(Math.hypot(x, y) - radius) <= .5);
      assert.ok(points.has(`${-y},${x}`));
    }
    for (let x = -radius; x <= radius; x++) {
      assert.ok(pixels.some(([dx, dy]) => dx === x && dy >= 0));
    }
  }
});

test('spray ring ignores world position and respects reduced motion', () => {
  const near = {x: 1, y: 0, z: 2, pressure: 1};
  const far = {x: -9, y: 5, z: 8, air: true, pressure: 1};
  assert.deepEqual(sample(near), sample(far));
  assert.deepEqual(sample(null, 125), sample(null, 375));
  assert.notDeepEqual(sample(near, 125), sample(near, 375));
  assert.deepEqual(sample(near, 125, true), sample(far, 375, true));
});

test('spray pressure opens the reticle and only active spray pulses', () => {
  const idle = sample(null);
  assert.deepEqual(sample(null, 125), idle);
  assert.deepEqual(sample({pressure: 0}, 125), idle);
  assert.ok(spread(sample({pressure: .25})) > spread(idle));
  assert.ok(spread(sample({pressure: 1})) > spread(sample({pressure: .25})));
  assert.deepEqual(sample({}), sample({pressure: 1}));
  assert.deepEqual(sample({pressure: 2}), sample({pressure: 1}));
  assert.ok(spread(sample({}, 125)) > spread(sample({}, 375)));
  assert.deepEqual(sample({}, 125, true), sample({}, 375, true));
  assert.ok(spread(sample({}, 125, true)) > spread(idle));
});

test('black paint keeps contrasting tips without a thick outline', () => {
  const bars = sample(null, 0, false, 0);
  assert.equal(bars.filter(bar => bar[5] === 0xffffff).length, 4);
  assert.equal(bars.at(-1)[5], 0);
  assert.ok(bars.every(bar => bar[3] === 1 && bar[4] === 1));
});
