import test from 'node:test';
import assert from 'node:assert/strict';
import { compareFrames } from './frame-viewer.mjs';

test('final frames use absolute RGB error and count each pixel exceeding six once', () => {
  const image = data => ({width: 3, height: 1, data: new Uint8Array(data)});
  const a = image([9, 2, 1, 255, 0, 7, 4, 255, 7, 5, 3, 255]);
  const b = image([3, 2, 1, 255, 8, 0, 40, 255, 7, 5, 3, 0]);
  const diff = image(12);
  const result = compareFrames(a, b, diff);
  assert.deepEqual(result, {changed: 2, over6: 1, pixels: 3, mae: 6.33333, max: 36});
  assert.deepEqual(compareFrames(b, a), result);
  assert.deepEqual([...diff.data], [48, 0, 0, 255, 64, 56, 255, 255, 0, 0, 0, 255]);
  assert.throws(() => compareFrames(a, {...b, width: 1, height: 3}), /dimensions/);
});
