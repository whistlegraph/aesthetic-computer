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
