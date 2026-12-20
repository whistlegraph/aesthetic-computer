// 🧊 A kept model is the same model, in a buffer that is used again (paint.mjs `keep`).
import test from 'node:test';
import assert from 'node:assert/strict';
import { model, skinOf } from '../paint.mjs';

const build = (count, texture) => ({ rect, quad }) => {
  for (let i = 0; i < count; i++) rect(i, 0, 0, 1, 1, 0xff0000 + i);
  if (texture !== undefined) quad([0, 0, 0], [1, 0, 0], [1, 1, 0], [0, 1, 0], 0xffffff, { texture });
};

test('a kept model equals a fresh one and reuses its buffer', () => {
  const keep = {};
  const first = model(build(40, 3), undefined, keep);
  assert.deepEqual([...first], [...model(build(40, 3))]);
  assert.deepEqual([...skinOf(first)], [...skinOf(model(build(40, 3)))]);
  const buffer = first.buffer, skin = skinOf(first).buffer;
  const smaller = model(build(7, 3), undefined, keep);
  assert.equal(smaller.buffer, buffer);
  assert.equal(skinOf(smaller).buffer, skin);
  assert.equal(smaller.length, 7 * 36 + 36);
  assert.deepEqual([...smaller], [...model(build(7, 3))]);
  const larger = model(build(400), undefined, keep);
  assert.deepEqual([...larger], [...model(build(400))]);
  assert.equal(skinOf(larger), skinOf(model(build(400))));
});

test('a model inside a kept model keeps its own buffer', () => {
  const keep = {};
  let inner;
  const outer = model((m) => { m.rect(0, 0, 0, 1, 1, 1); inner = model(build(3)); m.rect(1, 0, 0, 1, 1, 2); }, undefined, keep);
  assert.equal(outer.length, 72);
  assert.equal(inner.length, 108);
  assert.notEqual(inner.buffer, outer.buffer);
});
