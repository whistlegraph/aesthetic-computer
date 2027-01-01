import test from 'node:test';
import assert from 'node:assert/strict';
import { summarize } from './metrics.mjs';

test('a long gap can present a draw, and a regular callback can miss one', () => {
  const result = summarize([
    { at: 100, draws: 64, work: 7 }, { at: 125, draws: 65, work: 9 },
    { at: 151, draws: 66, work: 8 }, { at: 201, draws: 67, work: 5 },
    { at: 218, draws: 67, work: 47 },
  ]);
  assert.deepEqual(result, { ms: 118, frames: 4, draws: 3, fps: 25.42,
    late: 2, stalls: 1, skipped: 1, p95: 50, worst: 50, work95: 9 });
});

test('percentiles use the nearest rank, frequency comes from submissions', () => {
  const frames = Array.from({ length: 61 }, (_, i) =>
    ({ at: i * 1000 / 60, draws: Math.floor(i / 2), work: i === 1 ? 20 : 6 }));
  assert.deepEqual(summarize(frames), { ms: 1000, frames: 60, draws: 30, fps: 30,
    late: 0, stalls: 0, skipped: 30, p95: 16.67, worst: 16.67, work95: 6 });
  assert.throws(() => summarize([]), /interval/);
  assert.throws(() => summarize(frames.reverse()), /reset/);
});
