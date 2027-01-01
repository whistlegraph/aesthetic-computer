import { STALL_MS, SLOW_MS } from '../../../rax/stalls.mjs';

// A delayed callback and a callback with no submission are different failures.
// Keep the thresholds used by Rax and include the stalls in the late count.
export function summarize(frames) {
  if (frames.length < 2) throw Error('No frame interval');
  const first = frames[0], last = frames[frames.length - 1];
  const ms = last.at - first.at;
  const gaps = [], work = [];
  let draws = 0, skipped = 0, late = 0, stalls = 0;
  for (let i = 1; i < frames.length; i++) {
    const current = frames[i], prior = frames[i - 1];
    const gap = current.at - prior.at;
    if (gap <= 0 || current.draws < prior.draws) throw Error('Frame counter reset');
    gaps.push(gap);
    work.push(prior.work);
    draws += current.draws - prior.draws;
    if (current.draws === prior.draws) skipped++;
    if (gap > SLOW_MS) late++;
    if (gap >= STALL_MS) stalls++;
  }
  const percentile = values => values.sort((a, b) => a - b)[Math.ceil(values.length * .95) - 1];
  const round = n => Math.round(n * 100) / 100;
  return {
    ms: round(ms), frames: gaps.length, draws, fps: round(1000 * draws / ms),
    late, stalls, skipped, p95: round(percentile(gaps)), worst: round(gaps.at(-1)),
    work95: round(percentile(work)),
  };
}
