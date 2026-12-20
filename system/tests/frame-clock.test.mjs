// 🥁 One frame clock for a page (lib/frame-clock.mjs): one frame asked of
// the browser however many members want it, a fixed order, held and capped
// members, and a guest told the time by its own window.
import test from 'node:test';
import assert from 'node:assert/strict';
import { frameClock } from '../public/aesthetic.computer/lib/frame-clock.mjs';

// A window whose display frames are run by hand.
function fakeWindow(timeOrigin = 1000) {
  let queue = [], asked = 0, errors = [];
  return {
    performance: { timeOrigin, now: () => 0 },
    requestAnimationFrame(f) { queue.push(f); return ++asked; },
    reportError: (e) => errors.push(e),
    get asked() { return asked; },
    errors,
    frame(now) { const run = queue; queue = []; run.forEach((f) => f(now)); },
  };
}

test('nobody asks, no frame is asked of the browser', () => {
  const win = fakeWindow(), clock = frameClock(win);
  clock.join('ac', () => {});
  assert.equal(win.asked, 0);
});

test('two members share one frame, in the fixed order whoever joined first', () => {
  const win = fakeWindow(), clock = frameClock(win), calls = [];
  const other = clock.join('other', () => calls.push('other'));
  const rax = clock.join('rax', () => calls.push('rax'));
  const ac = clock.join('ac', () => calls.push('ac'));
  rax.ask(); other.ask(); ac.ask(); ac.ask();
  assert.equal(win.asked, 1);
  win.frame(16);
  assert.deepEqual(calls, ['ac', 'rax', 'other']);
  assert.equal(win.asked, 1, 'an ask is for one frame');
  win.frame(32);
  assert.equal(calls.length, 3);
});

test('a member that asks from inside its call gets the next frame', () => {
  const win = fakeWindow(), clock = frameClock(win);
  let n = 0;
  const seat = clock.join('ac', () => { n += 1; seat.ask(); });
  seat.ask();
  win.frame(16); win.frame(32); win.frame(48);
  assert.equal(n, 3);
  assert.equal(win.asked, 4);
  assert.equal(clock.report().members[0].frames, 3);
});

test('a dropped ask is not called', () => {
  const win = fakeWindow(), clock = frameClock(win);
  let n = 0;
  const seat = clock.join('rax', () => n++);
  seat.ask(); seat.drop();
  win.frame(16);
  assert.equal(n, 0);
  assert.equal(win.asked, 1, 'and no further frame is asked');
});

test('a held member stays still and costs no frames, then picks up where it asked', () => {
  const win = fakeWindow(), clock = frameClock(win);
  let n = 0;
  clock.hold('rax'); // Before the guest has even joined.
  const seat = clock.join('rax', () => { n += 1; seat.ask(); });
  seat.ask();
  assert.equal(win.asked, 0, 'held alone: nothing asked of the browser');
  const ac = clock.join('ac', () => {});
  ac.ask();
  win.frame(16);
  assert.equal(n, 0);
  assert.equal(win.asked, 1, 'the held ask does not keep the chain going');
  clock.hold('rax', false);
  assert.equal(win.asked, 2);
  win.frame(32);
  assert.equal(n, 1);
});

test('a hold outlives a guest that reloads', () => {
  const win = fakeWindow(), clock = frameClock(win);
  let n = 0;
  clock.hold('rax');
  clock.join('rax', () => n++).leave();
  clock.join('rax', () => n++).ask();
  assert.equal(win.asked, 0);
  assert.equal(n, 0);
});

test('a cap skips display frames and carries the fraction', () => {
  const win = fakeWindow(), clock = frameClock(win);
  let n = 0;
  const seat = clock.join('rax', () => { n += 1; seat.ask(); });
  clock.cap('rax', 30);
  seat.ask();
  for (let i = 1; i <= 120; i += 1) win.frame(i * 1000 / 60); // two seconds at 60 Hz
  assert.ok(n >= 59 && n <= 61, `about 60 calls, got ${n}`);
  clock.cap('rax', 0);
  n = 0;
  for (let i = 121; i <= 180; i += 1) win.frame(i * 1000 / 60);
  assert.equal(n, 60);
});

test('one member throwing is reported and the rest still draw', () => {
  const win = fakeWindow(), clock = frameClock(win);
  let n = 0;
  const bad = clock.join('ac', () => { bad.ask(); throw new Error('boom'); });
  const good = clock.join('rax', () => { n += 1; good.ask(); });
  bad.ask(); good.ask();
  win.frame(16); win.frame(32);
  assert.equal(n, 2);
  assert.equal(win.errors.length, 2);
});

test('a guest hears the time on its own clock and leaves with its page', () => {
  const win = fakeWindow(1000), clock = frameClock(win);
  const listeners = {};
  const guest = { performance: { timeOrigin: 1400 }, addEventListener: (kind, f) => (listeners[kind] = f) };
  let heard = null, n = 0;
  const seat = clock.join('rax', (now) => { heard = now; n += 1; }, { guest });
  seat.ask();
  win.frame(500); // 1500 on the wall: 100 ms into the guest's life.
  assert.equal(heard, 100);
  seat.ask();
  listeners.pagehide();
  win.frame(516);
  assert.equal(n, 1);
  assert.equal(clock.report().members.length, 0);
});
