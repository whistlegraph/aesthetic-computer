// 💤 A pause asked for before the loop starts holds until `resume` (lib/loop.mjs).
import test from 'node:test';
import assert from 'node:assert/strict';

let asked = 0;
globalThis.window = globalThis;
globalThis.document = { hidden: false, addEventListener() {} };
globalThis.requestAnimationFrame = () => ++asked;
const Loop = await import('../public/aesthetic.computer/lib/loop.mjs');

test('a pause before start holds until resume', () => {
  let frames = 0;
  Loop.pause();
  Loop.start(() => {}, () => frames++);
  assert.equal(asked, 0, 'no frame is asked for');
  Loop.mainLoop(performance.now() + 100);
  assert.equal(frames, 0, 'and a stray tick draws nothing');
  Loop.resume();
  assert.equal(asked, 1, 'resume wakes it');
  Loop.mainLoop(performance.now() + 100);
  assert.equal(frames, 1);
});

test('visible rendering follows each refresh without changing the 120 Hz simulation', () => {
  for (const hz of [60, 90, 120, 144, 165, 240]) {
    let frames = 0, steps = 0;
    Loop.start(() => {}, (draw, updates) => { if (draw) frames++; steps += updates; });
    Loop.frameRate();
    Loop.resume();
    const start = performance.now();
    for (let tick = 1; tick <= hz * 2; tick++) Loop.mainLoop(start + tick * 1000 / hz);
    assert.equal(frames, hz * 2, String(hz));
    assert.ok(Math.abs(steps - 240) <= 1);
  }
});

test('an explicit render limit still works and resets to VSync without catch-up', () => {
  let frames = 0;
  Loop.start(() => {}, draw => { if (draw) frames++; });
  Loop.frameRate(60);
  Loop.resume();
  const start = performance.now();
  for (let tick = 1; tick <= 288; tick++) Loop.mainLoop(start + tick * 1000 / 144);
  assert.ok(Math.abs(frames - 120) <= 1);
  Loop.mainLoop(start + 4000);
  frames = 0;
  for (let tick = 1; tick <= 144; tick++) Loop.mainLoop(start + 4000 + tick * 1000 / 144);
  assert.ok(Math.abs(frames - 60) <= 1);
  Loop.frameRate();
  frames = 0;
  for (let tick = 1; tick <= 240; tick++) Loop.mainLoop(start + 5000 + tick * 1000 / 240);
  assert.equal(frames, 240);
});
