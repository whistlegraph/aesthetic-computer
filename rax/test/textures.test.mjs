import test from 'node:test';
import assert from 'node:assert/strict';
import { raxMarkTiny } from '../rax-mark.mjs';
import { joinCode, joinPatchNight } from '../hud.mjs';
import { ErrorCorrectLevel } from '../qr.mjs';
import { SHIRT, shirtCode, backPatchEdge, createTextures, keyOf, nameOf, parseName, tierOf } from '../textures.mjs';

const flush = () => new Promise((r) => setTimeout(r, 0));
function rig(over = {}) {
  const sent = [];
  let clock = 0;
  const host = { texture: (layer, p) => (sent.push({ layer, w: p.width, h: p.height }), p.width * p.height * 4) };
  const steps = new Map();
  const loaders = {
    kidlisp: async (code, { width, height }) => ({ width, height, step: () => (steps.set(code, (steps.get(code) || 0) + 1), new Uint8ClampedArray(width * height * 4)) }),
    painting: async (code, size) => ({ width: size, height: size, pixels: new Uint8ClampedArray(size * size * 4) }),
    image: async () => ({ width: 8, height: 8, pixels: new Uint8ClampedArray(256) }),
  };
  const t = createTextures({ host, loaders, now: () => clock, ...over });
  return { t, sent, steps, advance: (ms) => (clock += ms), at: () => clock };
}

test('the shirt QR keeps its modules and an opaque, palette-matched border', () => {
  const { t, sent } = rig();
  const cells = joinCode('https://rax.ac/', ErrorCorrectLevel.L);
  const key = keyOf('fn:shirtqr:225');
  t.register('shirtqr', shirtCode(cells));
  t.finish('shirtqr', backPatchEdge(cells.length, p => p[1] > 1.05 ? 0x0000ff : 0xff0000));
  t.resolve(key);
  t.tick(0);
  const { pixels, width } = t.picture(key);
  const at = (x, y) => 4 * (y * width + x);
  assert.equal(width, 225);
  for (let i = 3; i < pixels.length; i += 4) assert.equal(pixels[i], 255);
  for (let y = -2; y < cells.length + 2; y++) {
    for (let x = -2; x < cells.length + 2; x++) {
      const i = at((x + 12) * 5 + 2, (y + 12) * 5 + 2);
      const color = cells[y]?.[x] ? 0 : 255;
      for (let c = 0; c < 3; c++) assert.equal(pixels[i+c], color);
    }
  }
  for (let x = 46; x <= 50; x++) assert.ok(pixels[at(x, 70)] >= pixels[at(x - 1, 70)]);
  assert.ok(pixels[at(45, 70)] > 40 && pixels[at(45, 70)] < 120);
  assert.ok(pixels[at(0, 70) + 2] > 150);
  assert.ok(pixels[at(0, 170)] > 150);
  const rgb = (x, y) => {
    const i = at(x, y);
    return (pixels[i] << 16) | (pixels[i + 1] << 8) | pixels[i + 2];
  };
  const checkAddress = () => {
    assert.deepEqual([rgb(42, 100), rgb(182, 100), rgb(112, 177), rgb(112, 47)], joinPatchNight.sides);
    // The 225px shirt fits the corner mark in 4 by 3 pixel cells.
    const mark = raxMarkTiny({ suffix: '.ac' });
    for (const { x, y, color } of mark.pixels)
      assert.equal(rgb(69 + 4 * x, 190 + 3 * y), parseInt(color.slice(1), 16));
  };
  checkAddress();
  // Below the rear torso ring every pixel must be plain shirt fabric,
  // including the corners and bottom border of the address.
  const waist = Math.floor(width * (.5 + (SHIRT.center - .925) / SHIRT.width));
  for (let y = waist; y < width; y++)
    for (let x = 0; x < width; x++) assert.equal(rgb(x,y), 0xcc0000);
  t.tick(1);
  assert.equal(sent.length, 1);
  t.finish('shirtqr', backPatchEdge(cells.length, 0x00ff00));
  t.tick(2);
  checkAddress();
  assert.equal(sent.length, 2);
  assert.ok(pixels[at(0, 70) + 1] > 150);
  assert.ok(pixels[at(0, 70) + 2] < 2);
  // The loose tee supplies its colour per vertex. Keep its margin neutral.
  t.finish('shirtqr', backPatchEdge(cells.length));
  t.resolve(key);
  t.tick(3);
  checkAddress();
  assert.equal(rgb(0, 70), 0xffffff);
  assert.equal(rgb(112, waist), 0xffffff);
});

test('names say what makes them', () => {
  assert.deepEqual(parseName('#abc'), { kind: 'painting', ref: 'abc', still: true, size: 0 });
  assert.deepEqual(parseName('$xyz'), { kind: 'kidlisp', ref: 'xyz', still: false, size: 0 });
  assert.deepEqual(parseName('$xyz:still:64'), { kind: 'kidlisp', ref: 'xyz', still: true, size: 64 });
  assert.deepEqual(parseName('$xyz:skin'), { kind: 'kidlisp', ref: 'xyz', still: false, size: 0, skin: true });
  assert.equal(parseName('url:https://a.b/c.png').ref, 'https://a.b/c.png');
  assert.equal(keyOf('$xyz'), keyOf('$xyz'));
  assert.equal(nameOf(keyOf('#abc')), '#abc');
  assert.equal(tierOf(1).size, 256);
  assert.equal(tierOf(100).size, 16);
});

test('asked for, a painting loads and is sent once to a layer', async () => {
  const { t, sent } = rig();
  const k = keyOf('#paint');
  assert.equal(t.resolve(k), -1);
  await flush();
  t.tick(0);
  assert.equal(sent.length, 1);
  assert.ok(t.resolve(k) >= 0);
  t.tick(16); t.tick(32);
  assert.equal(sent.length, 1, 'a still picture is not sent again');
});

test('a running piece steps at its tier\'s rate; a near one is bigger and faster', async () => {
  const { t, steps, advance, at } = rig();
  const near = keyOf('$near'), far = keyOf('$far');
  t.resolve(near); t.resolve(far); t.hint(near, 1); t.hint(far, 60);
  await flush();
  for (let i = 0; i < 60; i++) { t.resolve(near); t.resolve(far); t.hint(near, 1); t.hint(far, 60); t.tick(at()); advance(1000 / 60); }
  await flush();
  for (let i = 0; i < 60; i++) { t.resolve(near); t.resolve(far); t.hint(near, 1); t.hint(far, 60); t.tick(at()); advance(1000 / 60); }
  const n = steps.get('near'), f = steps.get('far');
  assert.ok(n > 20 && n <= 31, `near stepped ${n} in a second (30 Hz)`);
  assert.ok(f >= 1 && f <= 3, `far stepped ${f} (2 Hz)`);
});

test(':still runs a moment, then holds and costs nothing', async () => {
  const { t, steps, advance, at } = rig();
  const k = keyOf('$held:still');
  t.resolve(k);
  await flush();
  for (let i = 0; i < 100; i++) { t.resolve(k); t.tick(at()); advance(16); }
  assert.equal(steps.get('held'), 30);
});

test('more textures than layers: the least lately used gives its layer up', async () => {
  const { t } = rig({ layers: 2 });
  const [a, b, c] = ['#a', '#b', '#c'].map(keyOf);
  t.resolve(a); t.resolve(b);
  await flush();
  t.tick(0);
  t.resolve(b); t.resolve(c); // a is not drawn this frame
  await flush();
  t.tick(16);
  assert.equal(t.resolve(a), -1);
  assert.ok(t.resolve(b) >= 0 && t.resolve(c) >= 0);
  assert.equal(t.stats().evictions, 1);
});

test('a failed source is reported, not thrown', async () => {
  const { t } = rig();
  t.resolve(keyOf('fn:nothing'));
  await flush();
  t.tick(0);
  assert.match(t.stats().failed[0], /nothing registered/);
});

test('a worn piece goes up over white with no holes, and its own pixels are left alone', async () => {
  const pictures = [], own = new Uint8ClampedArray([10, 20, 30, 255, 200, 100, 0, 0, 0, 0, 0, 51, 9, 9, 9, 255]);
  const t = createTextures({
    host: { texture: (_layer, p) => (pictures.push(Array.from(p.pixels)), 16) },
    loaders: { kidlisp: async () => ({ width: 2, height: 2, step: () => own }) },
    now: () => 0,
  });
  t.config.size = 2;
  const k = keyOf('$coat:skin');
  t.resolve(k);
  await flush();
  t.tick(0);
  assert.deepEqual(pictures[0], [10, 20, 30, 255, 255, 255, 255, 255, 204, 204, 204, 255, 9, 9, 9, 255]);
  assert.deepEqual(Array.from(own.subarray(4, 8)), [200, 100, 0, 0]);
});
