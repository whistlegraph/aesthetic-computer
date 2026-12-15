import test from 'node:test';
import assert from 'node:assert/strict';
import { idleSleep, livePaperPacer, PaperMotion, PAPER_FPS, BACKGROUND_PAPER_FPS } from '../idle-sleep.mjs';

test('under Prompt, 15 foreground and 6 background draws per second regardless of refresh rate', () => {
  for (const [limit, expected] of [[PAPER_FPS, 15], [BACKGROUND_PAPER_FPS, 6]]) {
    for (const hz of [30, 60, 90, 120, 144, 165, 240]) {
      const due = livePaperPacer();
      let count = 0;
      for (let tick = 0; tick < hz * 10; tick++) if (due(tick * 1000 / hz, limit)) count++;
      assert.equal(count, 10 * expected, `${limit} fps on ${hz} Hz`);
    }
  }
});

test('the live view skips missed draws and updates immediately on a focus change', () => {
  const due = livePaperPacer();
  assert.ok(due(15, PAPER_FPS));
  assert.ok(due(6000, PAPER_FPS));
  assert.ok(!due(6010, PAPER_FPS));
  assert.ok(due(6040, BACKGROUND_PAPER_FPS));
  assert.ok(!due(6200, BACKGROUND_PAPER_FPS));
  assert.ok(due(6207, BACKGROUND_PAPER_FPS));
  assert.ok(due(6210, PAPER_FPS));
});

const pose = x => ({
  eye: { x, y: 0, z: 0 }, right: [1,0,0], up: [0,1,0], forward: [0,0,1],
  sx: 2, sy: 3, stretch: .75, shiftX: .1, shiftY: -.2,
});

test('the paper reprojects near and far points into the previous view', () => {
  const motion = new PaperMotion();
  const sample = (p, time) => motion.sample(p, time, 'room', 960, 540);
  assert.equal(sample(pose(0), 0), 0);
  assert.equal(sample(pose(.1), 1000 / PAPER_FPS), 1);
  const m = motion.rows;
  const priorX = z => m[0]*.1 + m[1]*-.2 + m[2] + m[3]/z;
  assert.ok(Math.abs(priorX(1) - .25) < 1e-6);
  assert.ok(Math.abs(priorX(2) - .175) < 1e-6);
  assert.ok(Math.abs(motion.phase(100) - .5) < 1e-6);
  assert.equal(motion.phase(500), 0);
});

test('a moving camera advances between world draws up to display refresh', () => {
  for (const hz of [60, 90, 120, 144, 165, 240]) {
    const due = livePaperPacer(), motion = new PaperMotion();
    let last = 0;
    for (let tick = 0; tick < 2 * hz; tick++) {
      const now = tick * 1000 / hz;
      if (due(now, PAPER_FPS)) motion.sample(pose(now / 1000), now, 'room', 960, 540);
      else if (motion.interval) {
        const weight = motion.phase(now);
        assert.ok(weight < last && weight >= 0, hz + ' Hz');
      }
      last = motion.phase(now);
    }
  }
});

test('skip extra submissions for still views and reset motion on cuts and pauses', () => {
  const motion = new PaperMotion();
  const sample = (x, time, room = 'a', w = 960) => motion.sample(pose(x), time, room, w, 540);
  assert.equal(sample(0, 0), 0);
  assert.equal(sample(0, 67), 0);
  assert.ok(sample(.1, 134) > 0);
  assert.equal(sample(.2, 201, 'b'), 0);
  assert.equal(sample(.3, 268, 'b', 800), 0);
  assert.equal(sample(50, 335, 'b', 800), 0);
  assert.equal(sample(51, 1000, 'b', 800), 0);
  assert.equal(motion.sample(null), 0);
  assert.equal(sample(52, 1067, 'b', 800), 0);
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
