import test from 'node:test';
import assert from 'node:assert/strict';
import '../bin/ask-node.mjs';
import { hairStyle as defaultHairStyle } from '../hair.mjs';

// The worker preloads the browser routes. Install them before loading the
// view here too, so the test also works directly with node --test.
const { hairStyle } = await import('../view.mjs');

test('Cheese alone gets a black spiky crown that clears the eyes', () => {
  const style = hairStyle('cheese');
  assert.ok(style);
  assert.equal(hairStyle('ChEeSe'), style);
  for (const handle of [null, undefined, 'cheese2', 'cheesecake', 'lenko', 'jeffrey', 'fifi']) {
    assert.equal(hairStyle(handle), defaultHairStyle(handle));
  }
  const { mesh, lift } = style;
  assert.ok(lift > 0);
  assert.equal(mesh.length % 18, 0);
  assert.ok(mesh.every(Number.isFinite));
  const tips = new Set();
  for (let i = 0; i < mesh.length; i += 6) {
    const [x, y, z, r, g, b] = mesh.subarray(i, i + 6);
    assert.ok(y > 1.66);
    assert.ok([r, g, b].every(channel => channel >= 0 && channel < .15));
    if (y > 1.95) tips.add([x, y, z].join(','));
  }
  assert.ok(tips.size >= 10);
});

test('Whisper has pink spikes with bright tips, clear of the eyes and handle', () => {
  const style = hairStyle('whisper');
  assert.equal(hairStyle('WhIsPeR'), style);
  assert.notEqual(style, hairStyle('cheese'));
  for (const handle of ['whisper2', 'whisperer', '@whisper', 'guest:whisper'])
    assert.equal(hairStyle(handle), null);
  const { mesh, lift } = style;
  assert.equal(mesh.length % 18, 0);
  assert.ok(mesh.every(Number.isFinite));
  const tips = new Set();
  let lightest = 0, darkest = 1;
  for (let i = 0; i < mesh.length; i += 6) {
    const [x, y, z, r, g, b] = mesh.subarray(i, i + 6);
    assert.ok(y > 1.66 && y < 2.15 + lift);
    assert.ok(r <= 1 && r > .77 && r > b && b > g + .1 && g >= 0);
    if (y > 1.95) tips.add([x, y, z].join(','));
    lightest = Math.max(lightest, g);
    darkest = Math.min(darkest, g);
  }
  assert.equal(tips.size, 11);
  assert.ok(lightest - darkest > .5);
});
