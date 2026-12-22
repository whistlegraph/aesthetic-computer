import test from 'node:test';
import assert from 'node:assert/strict';
import { bowlSunglasses } from '../sky.mjs';

test('bowl sunglasses cycle through five distinct glare-reducing lenses and back to clear', () => {
  let current = 'off';
  const inks = new Set();
  for (const name of ['rose', 'dark', 'blue', 'yellow', 'orange']) {
    const { lens } = bowlSunglasses('/shades', current);
    assert.equal(lens.name, name);
    assert.deepEqual(lens, bowlSunglasses('/sunglasses ' + name).lens);
    assert.ok(lens.opacity > 0 && lens.opacity < .5);
    assert.ok(Number.isInteger(lens.ink) && lens.ink >= 0 && lens.ink < 0xffffff);
    inks.add(lens.ink);
    current = lens.name;
  }
  assert.equal(inks.size, 5);
  assert.deepEqual(bowlSunglasses('/shades', current).lens, { name: 'off', opacity: 0 });
});

test('direct selection, clearing and invalid input preserve local control', () => {
  const blue = bowlSunglasses(' /SHADES Blue ').lens;
  assert.equal(blue.name, 'blue');
  assert.ok((blue.ink & 255) > (blue.ink >> 16));
  assert.ok(bowlSunglasses('/shades dark').lens.opacity > blue.opacity);
  assert.equal(bowlSunglasses('/shades unknown', 'blue').lens, blue);
  assert.equal(bowlSunglasses('/shades off', 'blue').lens.opacity, 0);
  assert.equal(bowlSunglasses('/shades').lens.name, 'rose');
  assert.equal(bowlSunglasses('nice sunglasses'), null);
  assert.equal(bowlSunglasses('/shadesmore'), null);
});
