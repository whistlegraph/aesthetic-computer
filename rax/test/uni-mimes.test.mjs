import test from 'node:test';
import assert from 'node:assert/strict';
import { mimeStar } from '../mime-sky.mjs';
import { placeOf, addressOf, nearest, SCALE, REACH } from '../../system/public/aesthetic.computer/uni/mimes.mjs';
import { rax } from '../../system/public/aesthetic.computer/uni/flight.mjs';

const star = (code, board, url) => mimeStar({ code, board, url, when: '2026-12-13', short: code.split('_')[1], replies: 0, color: { r: 10, g: 20, b: 30 } });

test('a MIME stands out from Rax along the very direction rax sees its star', () => {
  const s = star('painting_abc', 'image/png', 'https://aesthetic.computer/#abc'), p = placeOf(s);
  const off = p.at.map((v, i) => v - rax.position[i]), r = Math.hypot(...off);
  assert.ok(Math.abs(r - s.distance * SCALE) < 1e-9);
  assert.ok(r >= 30 && r <= 60, 'half a minute out at cruise');
  for (const [i, k] of ['x', 'y', 'z'].entries()) assert.ok(Math.abs(off[i] / r - s[k]) < 1e-9);
  assert.deepEqual(p.color, [10, 20, 30]);
  assert.equal(p.name, '#abc');
});

test('opening goes where the prompt would: $code, painting~#code, !code, a piece path', () => {
  assert.equal(addressOf({ url: 'https://aesthetic.computer/$c3' }), '$c3');
  assert.equal(addressOf({ url: 'https://aesthetic.computer/#mp6' }), 'painting~#mp6');
  assert.equal(addressOf({ url: 'https://aesthetic.computer/!tto' }), '!tto');
  assert.equal(addressOf({ url: 'https://aesthetic.computer/@jeffrey/loredi' }), '@jeffrey/loredi');
  assert.equal(addressOf({ url: 'https://ipfs.io/x' }), 'https://ipfs.io/x');
  assert.equal(addressOf({}), null);
});

test('the nearest MIME, and when it is in reach', () => {
  const a = placeOf(star('kidlisp_a', 'text/x-lisp', 'https://aesthetic.computer/$a')), b = placeOf(star('tape_b', 'video/mp4', 'https://aesthetic.computer/!b'));
  const near = nearest(a.at, [a, b]);
  assert.equal(near.place, a); assert.equal(near.range, 0);
  assert.ok(nearest(a.at.map((v, i) => v + (i ? 0 : REACH * 0.5)), [a, b]).range <= REACH);
  assert.equal(nearest([0, 0, 0], []), null);
});
