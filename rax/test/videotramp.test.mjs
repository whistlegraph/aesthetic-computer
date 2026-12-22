import test from 'node:test';
import assert from 'node:assert/strict';
import { readFile } from 'node:fs/promises';
import { parse } from '../../system/public/aesthetic.computer/lib/parse.mjs';
import { boot as openRax } from '../../system/public/aesthetic.computer/disks/rax.mjs';
import * as graph from '../../system/public/aesthetic.computer/lib/graph.mjs';
import { berzMap, BLUR_SCALE, BLUR_SIDE } from '../line-kernel.mjs';
import { keyOf } from '../texture-keys.mjs';
import { createVideotramp, TRAMP_SOURCES, TRAMP_SIDE, trampAddress, trampTexture } from '../videotramp.mjs';

test('the live scores match their KidLisp originals and have AC addresses', async () => {
  const { pieces } = JSON.parse(await readFile(new URL('../../kidlisp/conformance/top100.json', import.meta.url)));
  assert.deepEqual(Object.keys(TRAMP_SOURCES), ['roz', 'berz', 'bop']);
  for (const [code, source] of Object.entries(TRAMP_SOURCES)) {
    assert.equal(source, pieces.find(p => p.code === code).source);
    assert.equal(trampTexture(code), '$' + code + ':128');
    for (const separator of ['~', ':']) {
      const ac = parse('rax~tramp' + separator + code, new URL('https://aesthetic.computer/'));
      assert.equal(ac.piece, 'rax');
      openRax({ params: ac.params, jump: path => {
        assert.equal(path, 'prompt~rax tramp' + (separator === '~' ? ' ' : ':') + code + '~!autorun');
      } });
    }
    assert.equal(trampAddress('tramp:' + code), code);
  }
  assert.equal(trampAddress('tramp'), 'berz');
  for (const bad of ['trampoline', 'tramp:pie', 'tramp:bop:64', 'tramp:constructor', 'tramp:__proto__']) {
    assert.equal(trampAddress(bad), null);
  }
});

test('changing one view holds its last image while loading and never revives a stale choice', () => {
  const hints = [], resident = new Set();
  const textures = {
    hint: (...args) => hints.push(args),
    resolve: key => resident.has(key) ? 0 : -1,
  };
  const mat = createVideotramp(textures), other = createVideotramp(textures);
  const [roz, berz, bop] = ['roz', 'berz', 'bop'].map(code => keyOf(trampTexture(code)));
  assert.equal(mat.command('try /tramp $bop'), null);
  assert.equal(mat.command('/trampoline'), null);
  assert.match(mat.command(' /TRAMP   $BERZ '), /\$berz/);
  assert.equal(other.code, 'berz');
  assert.deepEqual(hints, [], 'selection alone neither loads nor steps a covered mat');
  assert.equal(mat.resolve(7), null);
  resident.add(berz);
  assert.equal(mat.resolve(4), berz);
  mat.command('/tramp roz');
  assert.equal(mat.resolve(2), berz);
  mat.command('/tramp bop');
  resident.add(roz);
  assert.equal(mat.resolve(9), berz);
  resident.add(bop);
  assert.equal(mat.resolve(1), bop);
  assert.deepEqual(hints, [[berz,7], [berz,4], [roz,2], [bop,9], [bop,1]]);
  for (const line of ['/tramp', '/tramp $foo', '/tramp constructor', '/tramp $bop:256', '/tramp bop extra']) {
    assert.match(mat.command(line), /\$roz.*\$berz.*\$bop/);
    assert.equal(mat.code, 'bop');
  }
  resident.delete(bop);
  assert.equal(mat.resolve(2), null, 'an evicted picture does not reuse a stale layer');
  assert.equal(other.resolve(1), berz);
  assert.match(mat.command('/tramp $roz'), /\$roz/);
  assert.equal(mat.resolve(1), roz);
  assert.equal(other.code, 'berz');
});

test('reduced motion replaces the flashing mat with a still and never falls back to the live picture', () => {
  const live = keyOf('$berz:128'), still = keyOf('$berz:still:128');
  const resident = new Set([live]);
  const mat = createVideotramp({hint() {}, resolve: k => resident.has(k) ? 0 : -1});
  assert.equal(mat.resolve(1), live);
  assert.equal(mat.resolve(1, true), null);
  resident.add(still);
  assert.equal(mat.resolve(1, true), still);
  assert.equal(mat.resolve(1, false), live);
});

test('$berz samples the same source pixel as spin 1 followed by zoom 1.05', () => {
  const n = TRAMP_SIDE ** 2;
  const indices = Uint32Array.from({ length: n }, (_, i) => i | 0xff000000);
  graph.setBuffer({ width: TRAMP_SIDE, height: TRAMP_SIDE, pixels: new Uint8ClampedArray(indices.buffer) });
  graph.spin(1);
  graph.zoom(1.05);
  assert.deepEqual(berzMap(), indices.map(pixel => pixel & 0xffffff));
});

test('$bop rounds both blur axes exactly like the radius-one Gaussian', () => {
  const weight = Math.exp(-4.5) / (1 + 2 * Math.exp(-4.5));
  // Each colour changes by (left + right - 2 * center) * weight.
  for (let delta = -510; delta <= 510; delta++) {
    assert.equal(Math.floor(delta * BLUR_SIDE / BLUR_SCALE + .5), Math.floor(delta * weight + .5));
  }
});
