// 🥁 Under the AC prompt the desktop loop takes its frames from the host's
// clock (immersive.mjs `clock`); alone it asks the display itself.
import test from 'node:test';
import assert from 'node:assert/strict';

let asked = 0;
globalThis.window = { requestAnimationFrame: () => ++asked, cancelAnimationFrame() {} };
Object.defineProperty(globalThis, 'navigator', { value: {}, configurable: true });
const { immersive } = await import('../immersive.mjs');
const hooks = { getYaw: () => 0, transition() {}, release() {} };

test('alone, the loop asks the display for each frame', () => {
  asked = 0;
  immersive({ ...hooks, frame() {} });
  assert.equal(asked, 1);
});

test('with a clock it joins as rax, asks it for each frame and never the display', () => {
  asked = 0;
  let asks = 0, call = null, joined = null, drawn = [];
  const clock = { join(name, f, how) { joined = { name, how }; call = f; return { ask: () => asks++, drop() {} }; } };
  immersive({ ...hooks, clock, frame: (now) => drawn.push(now) });
  assert.equal(joined.name, 'rax');
  assert.equal(joined.how.guest, window, 'the clock tells the time by this window');
  assert.equal(asks, 1);
  call(16); call(32);
  assert.deepEqual(drawn, [16, 32]);
  assert.equal(asks, 3, 'each frame asks for the next');
  assert.equal(asked, 0);
});
