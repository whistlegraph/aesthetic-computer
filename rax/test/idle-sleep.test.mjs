import test from 'node:test';
import assert from 'node:assert/strict';
import { idleSleep, livePaperPacer, APP_PAPER_FPS, BACKGROUND_PAPER_FPS } from '../idle-sleep.mjs';

test('the visible app follows every refresh, hidden and browser backgrounds keep six', () => {
  for (const [cap,expected] of [[APP_PAPER_FPS,Infinity],[BACKGROUND_PAPER_FPS,6]]) {
    for (const hz of [30, 60, 90, 120, 144, 165, 240]) {
      const due = livePaperPacer();
      let count = 0;
      for (let tick = 0; tick < hz * 10; tick++) if (due(tick * 1000 / hz, cap)) count++;
      assert.equal(count, Math.min(hz,expected)*10, hz + ' Hz');
    }
  }
});

test('a window resumes on the very next display frame after a background interval', () => {
  const due = livePaperPacer();
  assert.ok(due(1000, BACKGROUND_PAPER_FPS));
  assert.ok(!due(1010, BACKGROUND_PAPER_FPS));
  for (let t = 1015; t < 1040; t += 5) assert.ok(due(t, APP_PAPER_FPS));
  assert.ok(due(1040, BACKGROUND_PAPER_FPS));
  assert.ok(!due(1045, BACKGROUND_PAPER_FPS));
});

test('the background view skips missed draws after a pause', () => {
  const due = livePaperPacer();
  assert.ok(due(15, BACKGROUND_PAPER_FPS));
  assert.ok(due(6000, BACKGROUND_PAPER_FPS));
  assert.ok(!due(6010, BACKGROUND_PAPER_FPS));
  assert.ok(due(6167, BACKGROUND_PAPER_FPS));
});

const still = { parked: true, busy: false };

test('the room under a still prompt sleeps after the quiet time, not before', () => {
  const sleep = idleSleep({ quiet: 4000 });
  assert.equal(sleep.asleep(0, still), false);
  assert.equal(sleep.asleep(3999, still), false);
  assert.equal(sleep.asleep(4000, still), true);
  assert.equal(sleep.slept, true);
});

test('a wake brings it back and the quiet time starts over', () => {
  const sleep = idleSleep({ quiet: 4000 });
  sleep.asleep(0, still);
  assert.equal(sleep.asleep(5000, still), true);
  sleep.wake(5100);
  assert.equal(sleep.slept, false);
  assert.equal(sleep.asleep(5200, still), false);
  assert.equal(sleep.asleep(9099, still), false);
  assert.equal(sleep.asleep(9100, still), true);
});

test('an open or moving paper never sleeps, and the count starts once it is home', () => {
  const sleep = idleSleep({ quiet: 4000 });
  sleep.asleep(0, still);
  assert.equal(sleep.asleep(60000, { parked: false, busy: false }), false);
  assert.equal(sleep.asleep(60100, still), false);
  assert.equal(sleep.asleep(64000, still), true);
});

test('a room still being built is drawn until it is whole', () => {
  const sleep = idleSleep({ quiet: 4000 });
  sleep.asleep(0, still);
  assert.equal(sleep.asleep(9000, { parked: true, busy: true }), false);
  assert.equal(sleep.asleep(12999, still), false);
  assert.equal(sleep.asleep(13000, still), true);
});
