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

test('spray reticle keeps one-pixel strokes and a fixed center on the HUD grid', () => {
  for (const tip of [null, {pressure: .25}, {pressure: 1}]) {
    const bars = sample(tip, 125);
    assert.equal(bars.length, 9);
    assert.deepEqual(bars.at(-1), [10.5, -4.5, 0, 1, 1, 0xffffff]);
    const pixels = new Set();
    for (const [x, y, , w, h] of bars) {
      assert.equal(Math.min(w, h), 1);
      assert.ok(Number.isInteger(x - 10.5) && Number.isInteger(y + 4.5));
      for (let i = 0; i < w; i++) for (let j = 0; j < h; j++) {
        const dx = x + i - 10.5, dy = y + j + 4.5;
        assert.ok(dx === 0 || dy === 0);
        pixels.add(`${dx},${dy}`);
      }
    }
    assert.equal(pixels.size, 21);
    for (const pixel of pixels) {
      const [dx, dy] = pixel.split(',').map(Number);
      assert.ok(pixels.has(`${-dx},${-dy}`));
    }
  }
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
  assert.ok(bars.filter(bar => bar[3] > 1 || bar[4] > 1).every(bar => bar[5] === 0));
});
