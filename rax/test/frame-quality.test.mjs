import test from 'node:test';
import assert from 'node:assert/strict';
import { FrameQuality, WORLD_SCALES, pictureScale, objectProxyScale, screenDetail } from '../screen-lod.mjs';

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

test('a sustained 60 Hz miss can shed the second view without changing the picture scale', () => {
  const q = new FrameQuality();
  let t = 0;
  const run = (n, gap, work) => {
    for (let i=0; i<n; i++) q.sample(t+=gap, true, work, 0);
  };
  run(125, 22, 12);
  assert.equal(q.level, 2);
  assert.equal(q.singleView, false);
  run(40, 22, 12);
  assert.equal(q.level, 3);
  assert.equal(q.singleView, true);
  assert.equal(q.picture, 0);
  run(640, 16, 4);
  assert.equal(q.level, 2);
  assert.equal(q.singleView, true);
  run(640, 16, 4);
  assert.equal(q.singleView, false);
  run(1, 125, 80);
  run(100, 16, 4);
  assert.equal(q.singleView, false);
});

test('a 120 Hz display falling to 60 Hz keeps both views', () => {
  const q = new FrameQuality();
  q.quick = true;
  let t = 0;
  for (let i=0; i<600; i++) q.sample(t+=i%2 ? 8 : 16, true, 9, 0);
  assert.equal(q.level, 3);
  assert.equal(q.singleView, false);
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

test('a main thread that runs long sheds work and keeps the picture its pixels', () => {
  const q = new FrameQuality();
  let t = 0;
  // Thirty a second with 13 ms of our own drawing in each, and the card on time.
  for (let i = 0; i < 400; i++) q.sample(t += 33, true, 13, i % 6 ? 0 : 17);
  assert.equal(q.level, 3);
  assert.equal(q.picture, 0);
  assert.equal(pictureScale(q.picture), 1);
  // A slower one still hears the card's reports late (they wait for the
  // thread), and now and then stalls outright: neither is the card's.
  for (let i = 0; i < 600; i++) q.sample(t += i % 97 ? 27 : 220, true, 22, i % 6 ? 0 : i % 97 < 6 ? 240 : 40 + i % 25);
  assert.equal(q.picture, 0);
});

test('a card that is behind gives up the fine wide picture first, then the scales', () => {
  const q = new FrameQuality();
  let t = 0;
  const run = (n, gap, work, gpu, pending = 0) => { for (let i = 0; i < n; i++) q.sample(t += gap, true, work, i % 6 ? 0 : gpu, pending); };
  // On time by the callbacks, a third of a second behind on the card: one report is enough.
  run(13, 16, 3, 340);
  assert.equal(q.picture, 1, 'two reports that late, one after the other');
  assert.equal(pictureScale(q.picture), 1, 'the first step is the picture as it always was');
  assert.equal(q.level, 0);
  // Still behind, and now late as well: the scales, one a window.
  run(140, 33, 3, 60, 2);
  assert.ok(q.picture >= 3 && q.picture <= 4, `picture ${q.picture}`);
  assert.ok(pictureScale(q.picture) < 1);
  run(4000, 16, 3, 17);
  assert.equal(q.picture, 0);
  assert.equal(q.level, 0);
});

test('late frames that are not our own work count for the card', () => {
  const q = new FrameQuality();
  let t = 0;
  for (let i = 0; i < 200; i++) q.sample(t += 33, true, i % 4 ? 3 : 10, 0);
  assert.ok(q.level > 0);
  assert.ok(q.picture > 0);
});

test('a finer picture that does not last is waited for longer each time', () => {
  const q = new FrameQuality();
  let t = 0;
  const good = (n) => { for (let i = 0; i < n; i++) q.sample(t += 16, true, 3, i % 6 ? 0 : 17); };
  const stuck = () => { q.sample(t += 16, true, 3, 400); q.sample(t += 16, true, 3, 400); };
  good(30); stuck();
  assert.equal(q.picture, 1);
  const rise = () => { const from = t; while (q.picture > 0 && t - from < 200000) good(6); return t - from; };
  const first = rise();
  good(30); stuck();
  const second = rise();
  good(30); stuck();
  const third = rise();
  assert.ok(first < 11000, `first ${first}`);
  assert.ok(second > first * 1.8, `second ${second}`);
  assert.ok(third > second * 1.8, `third ${third}`);
  // Held for a minute and a half, the wait is the short one again.
  good(6000);
  good(30); stuck();
  assert.ok(rise() < 11000);
});

test('the picture comes back while the main thread is still busy, if the card keeps up', () => {
  const q = new FrameQuality();
  let t = 0;
  const run = (n, gap, work, gpu, pending = 0) => { for (let i = 0; i < n; i++) q.sample(t += gap, true, work, i % 6 ? 0 : gpu, pending); };
  // The card behind for a while: the picture goes down some steps.
  run(200, 33, 3, 60, 2);
  const low = q.picture;
  assert.ok(low >= 3, `picture ${low}`);
  // Then 25 ms frames of our own drawing, the card idle: not a good second by the old count, and the picture's all the same.
  run(4000, 25, 15, 18);
  assert.ok(q.level >= 3);
  assert.equal(q.picture, 0);
});

test('a card that falls behind a finer picture gives one step back, soon, and no more', () => {
  const q = new FrameQuality();
  let t = 0;
  const frame = (gpu) => q.sample(t += 16.7, true, 5, gpu, 0);
  // What neo did at the finest grain when the picture came back to full: on time, then a growing queue.
  q.picture = 1;
  for (let i = 0; i < 300; i++) frame(i % 6 ? 0 : 17);
  let at = null;
  [47, 70, 88, 91, 101, 115].forEach((ms) => { for (let i = 0; i < 6; i++) { frame(i ? 0 : ms); if (q.picture === 2) at ??= t; } });
  assert.equal(q.picture, 2);
  const lateFor = at - 300 * 16.7;
  assert.ok(lateFor < 500, `${lateFor} ms`);
  // The queue from the larger picture drains over the next second: not a reason for a second step.
  [138, 119, 113, 79, 73, 71, 48, 38, 28, 36, 16, 18, 20, 17].forEach((ms) => { for (let i = 0; i < 6; i++) frame(i ? 0 : ms); });
  for (let i = 0; i < 200; i++) frame(i % 6 ? 0 : 17);
  assert.equal(q.picture, 2);
});
