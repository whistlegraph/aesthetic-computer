import assert from 'node:assert/strict';
import test from 'node:test';
import { sampleFrames } from '../frame-sample.mjs';

function clock(target = {}) {
  const state = {
    scene: 'prompt-over-rax', revision: 'abc123456', bootRevision: '1234567', focused: true,
    width: 800, height: 500, dpr: 2, renderer: 'webgpu', draws: 500, resting: false,
  };
  let next, at = 0;
  const controller = new AbortController();
  const result = sampleFrames(() => Object.freeze({ ...state }), { sampleMs: 1000, ...target }, {
    frame: cb => { next = cb; return 42; },
    cancel: id => { assert.equal(id, 42); next = undefined; },
    signal: controller.signal, now: () => at,
  });
  function tick(ms, draws = 0) {
    const cb = next;
    next = undefined;
    state.draws += draws;
    cb(at += ms);
  }
  return { tick, state, controller, result, pending: () => !!next };
}

test('steady prompt sample counts browser callbacks separately from room draws', async () => {
  const { tick, result, pending } = clock({ scene: 'prompt-over-rax', revision: 'ABC1234', focused: true });
  tick(10);
  for (let i = 0; i < 100; i++) tick(10, i % 4 === 0 ? 1 : 0);
  assert.deepEqual(await result, {
    ok: true, mode: 'cadence', scene: 'prompt-over-rax', revision: 'abc123456', bootRevision: '1234567',
    focused: true, renderer: 'webgpu', width: 800, height: 500, dpr: 2, resting: false,
    ms: 1000, frames: 100, draws: 25, displayFps: 100, drawFps: 25, p95Ms: 10, stalls: 0, stallMs: 50,
  });
  assert.equal(pending(), false);
});

test('one targeted wait discards old frames and counts stalls and parked scenes', async () => {
  const { state, tick, result } = clock({ scene: 'prompt', revision: 'abc2222', waitMs: 2000 });
  tick(100, 25);
  state.scene = 'prompt';
  tick(200, 25);
  state.revision = 'abc2222';
  tick(100);
  for (let i = 0; i < 20; i++) tick(50);
  const seen = await result;
  assert.equal(seen.ms, 1000);
  assert.equal(seen.drawFps, 0);
  assert.equal(seen.displayFps, 20);
  assert.equal(seen.stalls, 20);
  assert.equal(seen.p95Ms, 50);
});

test('reject stale or moving targets instead of returning mixed readings', async () => {
  const stale = clock({ revision: 'fffffff', waitMs: 1000 });
  stale.tick(1001);
  assert.match((await stale.result).error, /revision/);
  assert.equal((await stale.result).observed.revision, 'abc123456');
  for (const [key, value] of Object.entries({ scene: 'prompt', revision: '1234567', focused: false, dpr: 1, hidden: true, draws: 1 })) {
    const { tick, result, state, pending } = clock();
    tick(10);
    state[key] = value;
    tick(200);
    assert.equal((await result).ok, false, key);
    assert.equal(pending(), false);
  }
});

test('aborted and failed samples release callbacks without touching the page', async () => {
  const { tick, controller, pending, result } = clock();
  tick(10);
  controller.abort();
  assert.equal(pending(), false);
  assert.match((await result).error, /cancelled/);
  const failed = await sampleFrames(() => { throw Error('no renderer'); }, { sampleMs: 1000 });
  assert.equal(failed.ok, false);
  for (const target of [{sampleMs: 10001}, {sampleMs: 1000, waitMs: 30001}, {sampleMs: 1000, revision: ''}]) {
    assert.match((await sampleFrames(() => {}, target)).error, /Invalid/);
  }
});

test('a hidden frame that never fires cannot retain the request', async () => {
  let cancelled = false;
  const result = await sampleFrames(() => ({ hidden: true }), { sampleMs: 1000, waitMs: 5 },
    { frame: () => 0, cancel: () => { cancelled = true; } });
  assert.match(result.error, /hidden/);
  assert.equal(cancelled, true);
});
