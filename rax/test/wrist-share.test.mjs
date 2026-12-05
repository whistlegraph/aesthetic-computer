import test from 'node:test';
import assert from 'node:assert/strict';
import { FACE_COLS, FACE_ROWS, scaleFace, encodeFace, readFace } from '../wrist-share.mjs';

for (const solid of [true, false])
  test('repeatable, bounded wrist pixels ' + (solid ? 'in runs' : 'in raw frames'), () => {
    const pixels = new Uint8ClampedArray(FACE_COLS * FACE_ROWS * 4);
    for (let i = 0; i < pixels.length; i += 4) {
      const p = i / 4;
      pixels[i] = solid ? 211 : (p * 13) % 256;
      pixels[i + 1] = solid ? 41 : (p * 17) % 256;
      pixels[i + 2] = solid ? 160 : (p * 23) % 256;
      pixels[i + 3] = 255;
    }
    const image = encodeFace({ pixels });
    assert.equal(image[0], solid ? 'r' : 'p');
    assert(image.length <= 6145);
    assert.equal(readFace(image, false), true);
    const decoded = readFace(image);
    assert.equal(encodeFace(decoded), image);
    for (let i = 0; i < pixels.length; i++) assert(Math.abs(pixels[i] - decoded.pixels[i]) <= 7);
    const small = scaleFace(decoded, 16, 9);
    assert.equal(small.pixels.length, 16 * 9 * 4);
  });
test('reject malformed or overlong wrist frames before relay', () => {
  for (const bad of [
    null,
    [],
    'pAA==',
    'rAAAA',
    'r//8=',
    'rAAAA===',
    'p' + 'A'.repeat(6150),
    'q1234',
    'r%%%',
  ])
    assert.equal(readFace(bad, false), null);
});
