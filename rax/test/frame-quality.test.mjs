import test from 'node:test';
import assert from 'node:assert/strict';
import { FrameQuality, WORLD_SCALES, objectProxyScale, screenDetail } from '../screen-lod.mjs';

test('sustained busy 15 FPS enters level 4 and smooth frames restore full quality', () => {
  const q = new FrameQuality();
  let t = 0;
  const run = (n, gap, cost) => {
    for (let i = 0; i < n; i++) q.sample(t += gap, true, cost, 0);
  };
  run(69, 67, 52);
  assert.equal(q.level, 3);
  q.sample(t += 1000, false, 0, 0);
  run(18, 67, 52);
  assert.equal(q.level, 3);
  run(17, 67, 52);
  assert.equal(WORLD_SCALES[q.level], .5);
  run(200, 67, 52);
  assert.equal(q.level, 4);
  run(2400, 16, 4);
  assert.equal(q.level, 0);
});

test('cheap capped frames and isolated hitches do not force a lower tier', () => {
  const q = new FrameQuality();
  let t = 0;
  for (let i = 0; i < 180; i++) q.sample(t += 67, true, 3, 5);
  q.sample(t += 190, true, 90, 50);
  assert.equal(q.level, 0);
  for (let i = 0; i < 400; i++) q.sample(t += 33, true, 13, 17);
  assert.equal(q.level, 3);
});

test('only level 4 reduces distant models and screens, preserving close detail', () => {
  assert.equal(objectProxyScale(36, 3), 0);
  assert.equal(objectProxyScale(56, 3), .5);
  assert.equal(objectProxyScale(64, 3), 1);
  assert.equal(objectProxyScale(20, 4), 0);
  assert.equal(objectProxyScale(28, 4), .5);
  assert.equal(objectProxyScale(36, 4), 1);
  assert.deepEqual(screenDetail(3, { level: 4 }), screenDetail(3));
  assert.ok(screenDetail(16, { level: 4 }).hz < screenDetail(16).hz);
  assert.equal(screenDetail(16, { seen: false, level: 4 }).hz, 0);
});

test('unresolved GPU samples reduce detail only during sustained missed frames', () => {
  const q = new FrameQuality();
  let t = 0;
  function run(n, gap, pending) {
    for (let i = 0; i < n; i++) q.sample(t += gap, true, 3, 0, pending);
  }
  run(180, 16, 2);
  run(200, 33, 1);
  run(1, 55, 2);
  run(50, 33, 0);
  assert.equal(q.level, 0);
  run(200, 55, 2);
  assert.equal(q.level, 4);
  run(700, 16, 2);
  assert.equal(q.level, 4, 'timely callbacks alone cannot restore detail while the GPU is still behind');
  run(2400, 16, 0);
  assert.equal(q.level, 0);
});
