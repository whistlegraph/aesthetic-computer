import assert from 'node:assert/strict';
import test from 'node:test';
import {
  aboveDeck,
  DECK_COUNT,
  deckIndex,
  reflectionRows,
  stoneCoordinates,
  platformUV,
} from '../platform-material.mjs';
import { wavePlatforms } from '../stage-furniture.mjs';
import { skinOf, setSkin } from '../skin.mjs';

test('stone metre coordinates remain fixed while the nine pigment islands follow the changing metalwork', () => {
  const previous = new Map();
  for (const wave of [1, 2, 3, 4, 5])
    for (const b of wavePlatforms(wave, 48)) {
      const x = b.xMin + 0.37 * (b.xMax - b.xMin),
        z = b.zMin + 0.67 * (b.zMax - b.zMin);
      const uv = platformUV(b, x, z),
        rows = new Float32Array(DECK_COUNT * 16),
        index = deckIndex(b);
      const old = previous.get(index);
      if (old) uv.forEach((v, i) => assert(Math.abs(old[i] - v) < 1e-8));
      previous.set(index, uv);
      stoneCoordinates(b, rows);
      const i = DECK_COUNT * 12 + index * 4;
      assert(Math.abs(rows[i] * uv[0] + rows[i + 1] - x) < 1e-5);
      assert(Math.abs(rows[i + 2] * uv[1] + rows[i + 3] - z) < 1e-5);
    }
  assert.equal(previous.size, 9);
});
test('each reflection homography projects the actual elevated receiver into its captured camera', () => {
  const camera = {
    eye: { x: 2, y: 11, z: -1 },
    right: [1, 0, 0],
    up: [0, 0.8, 0.6],
    forward: [0, -0.6, 0.8],
    sx: 1.4,
    sy: 1.7,
    shiftX: 0.1,
    shiftY: -0.04,
  };
  const rows = new Float32Array(DECK_COUNT * 16);
  for (const b of wavePlatforms(4, 19)) {
    reflectionRows(b, camera, rows);
    const x = 0.6 * b.xMin + 0.4 * b.xMax,
      z = 0.7 * b.zMin + 0.3 * b.zMax,
      uv = platformUV(b, x, z);
    const p = [x - camera.eye.x, b.yMax - camera.eye.y, z - camera.eye.z];
    const dot = (a) => a.reduce((s, v, k) => s + v * p[k], 0),
      depth = dot(camera.forward);
    const at = deckIndex(b) * 12,
      read = (k) => rows[at + k] * uv[0] + rows[at + k + 1] * uv[1] + rows[at + k + 2];
    assert(Math.abs(read(8) - depth) < 1e-5);
    assert(Math.abs(read(0) - (dot(camera.right) * camera.sx + depth * camera.shiftX)) < 1e-5);
    assert(Math.abs(read(4) - (dot(camera.up) * camera.sy + depth * camera.shiftY)) < 1e-5);
  }
});
test('mirrored geometry ends on the top plane, including interpolated colour and texture coordinates', () => {
  const triangle = Float32Array.of(-1, -1, 0, 1, 0, 0, 1, 1, 0, 0, 1, 0, 0, 1, 1, 0, 0, 1);
  setSkin(triangle, Float32Array.of(6, 0, 0, 1, 0, 0, 1));
  assert.equal(aboveDeck(triangle, 3, 0), null);
  assert.equal(aboveDeck(triangle, -3, 0), triangle);
  const result = aboveDeck(triangle, 0, 0);
  assert.equal(result.length, 36);
  assert.equal(skinOf(result).length, 14);
  let on = 0;
  for (let i = 0; i < result.length; i += 6) {
    assert(result[i + 1] >= 0);
    if (result[i + 1] === 0) on++;
  }
  assert(on >= 2);
  assert(skinOf(result).includes(0.5));
});

test('mixed mirror cuts preserve face order, shared edges and adjacent texture runs', () => {
  const heights = [[1,1,1], [0,2,2], [-1,0,-1], [1,-1,-1], [1,-1,1], [0,0,0], [2,2,1], [1,2,3]];
  const mesh = new Float32Array(heights.flatMap((ys,t) =>
    ys.flatMap((y,j) => [t, y, j, t / 8, j / 2, 1])));
  setSkin(mesh, new Float32Array(heights.flatMap((_,t) => [t, 0,0, 1,0, 0,1])));
  const result = aboveDeck(mesh, 0, 0), uv = skinOf(result);
  const order = [0, 1, 3, 4, 4, 6, 7];
  assert.equal(result.length, order.length * 18);
  assert.equal(uv.length, order.length * 7);
  for (const [t, original] of order.entries()) {
    assert.equal(uv[t * 7], original);
    for (const i of [0, 6, 12]) {
      assert.equal(result[t * 18 + i], original);
      assert.ok(result[t * 18 + i + 1] >= 0);
    }
  }
  assert.deepEqual([...uv.subarray(14, 21)], [3, 0,.5, 0,0, .5,0]);
  assert.deepEqual(result.slice(-36), mesh.slice(-36));
  assert.deepEqual(uv.slice(-14), skinOf(mesh).slice(-14));
});
