// Only active for a requested measurement. Keep the display callback clock
// separate from Rax's scene submissions, especially under the prompt.
import { STALL_MS } from './stalls.mjs';

const round = value => Math.round(value * 10) / 10;
const conditions = ['scene', 'revision', 'bootRevision', 'focused', 'renderer', 'width', 'height', 'dpr', 'resting'];
const scenes = ['rax', 'prompt', 'prompt-over-rax'];

function mismatch(state, target) {
  if (state.hidden) return 'The tab is hidden.';
  if (state.away) return 'Rax is behind another piece.';
  if (!scenes.includes(state.scene) || !state.renderer || !Number.isSafeInteger(state.draws)) return 'The renderer is not ready.';
  if (target.revision && !state.revision?.toLowerCase().startsWith(target.revision.toLowerCase())) return 'The loaded revision does not match.';
  if (target.scene && state.scene !== target.scene) return 'The visible scene does not match.';
  if (target.focused !== undefined && state.focused !== target.focused) return 'Window focus does not match.';
}

function snapshot(state) {
  return Object.fromEntries(conditions.map(key => [key, state[key] ?? null]));
}

export function sampleFrames(read, target, {
  signal, frame = cb => requestAnimationFrame(cb), cancel = id => cancelAnimationFrame(id),
  now = () => performance.now(),
} = {}) {
  const { sampleMs, waitMs = 0, scene, revision, focused } = target;
  if (!Number.isInteger(sampleMs) || sampleMs < 1000 || sampleMs > 10000 ||
      !Number.isInteger(waitMs) || waitMs < 0 || waitMs > 30000 ||
      (scene !== undefined && !scenes.includes(scene)) ||
      (revision !== undefined && (typeof revision !== 'string' || !/^[a-f0-9]{7,40}$/i.test(revision))) ||
      (focused !== undefined && typeof focused !== 'boolean')) {
    return { ok: false, error: 'Invalid frame sample request.' };
  }
  return new Promise(resolve => {
    let request, timer, start, previous, baseline, observed;
    const until = now() + waitMs;
    const gaps = [];
    const finish = result => {
      clearTimeout(timer);
      if (request !== undefined) cancel(request);
      signal?.removeEventListener('abort', abort);
      resolve({ mode: 'cadence', ...result });
    };
    const fail = error => finish({ ok: false, error, observed: observed && snapshot(observed) });
    const abort = () => fail('Frame sample cancelled.');
    if (signal?.aborted) return abort();
    signal?.addEventListener('abort', abort, { once: true });

    function tick(at) {
      request = undefined;
      try {
        observed = read();
        const reason = mismatch(observed, target);
        if (!baseline) {
          if (reason) {
            if (now() >= until) return fail(reason);
          } else {
            baseline = observed;
            previous = start = at;
            clearTimeout(timer);
            timer = setTimeout(() => fail('No complete frame window.'), sampleMs + 1000);
          }
        } else {
          if (reason) return fail(reason);
          const change = conditions.find(key => observed[key] !== baseline[key]);
          if (change || observed.draws < baseline.draws) return fail(`Sample changed during measurement (${change || 'draw counter'}).`);
          if (at > previous) gaps.push(at - previous);
          previous = at;
          const ms = at - start;
          if (ms >= sampleMs) {
            const draws = observed.draws - baseline.draws;
            gaps.sort((a, b) => a - b);
            return finish({
              ok: true, ...snapshot(observed), ms: round(ms), frames: gaps.length, draws,
              displayFps: round(gaps.length * 1000 / ms), drawFps: round(draws * 1000 / ms),
              p95Ms: round(gaps[Math.ceil(gaps.length * 0.95) - 1]),
              stalls: gaps.filter(gap => gap >= STALL_MS).length, stallMs: STALL_MS,
            });
          }
        }
        request = frame(tick);
      } catch { fail('Could not read frame counters.'); }
    }
    try {
      observed = read();
      const reason = mismatch(observed, target);
      if (reason && !waitMs) return fail(reason);
      // Hidden tabs can stop delivering callbacks altogether.
      timer = setTimeout(() => fail(mismatch(observed, target) || 'No frame callback.'), reason ? waitMs : waitMs + 1000);
      request = frame(tick);
    } catch { fail('Could not read frame counters.'); }
  });
}
