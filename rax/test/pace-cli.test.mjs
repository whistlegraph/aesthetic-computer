import test from 'node:test';
import assert from 'node:assert/strict';
import { summarizePace } from '../pace-cli.mjs';
import { RENDER_SECTIONS } from '../stalls.mjs';

function row(session, watched, slow, fps, draws, ms) {
  return {session, watchedMs: watched * 1000, below60Ms: slow * 1000, fps, qualityLevel: 0, backend: 'webgpu', draws,
    renderMs: ms, sectionMs: Object.fromEntries(RENDER_SECTIONS.map(k => [k, ms / 10])), triangles: 10000};
}

test('pace separates connections and resets, weights render cost by fresh draws and omits identifiers', () => {
  const report = summarizePace({framePace: [
    row('private-a', 90, 40, 48, 100, 16), row('private-b', 5, 0, 60, 300, 5),
    row('private-a', 95, 44, 52, 300, 12), row('private-b', 10, 1, 59, 270, 8),
    row('private-a', 5, 2, 60), {...row('private-a', 10, 5, 30), backend: 'canvas2d'},
    {...row('private-a', 15, 8, 30), backend: 'private-string'},
  ], stalls: [{cause: 'render', gap: 89, session: 'private-a'}, {cause: 'private-string', gap: 100},
    {cause: 'socket:private-name', backend:'webgl2', gap: 84}, {cause:'gpu', backend:'webgpu', gap:72}]});
  const {webgpu, canvas2d, unknown} = report.renderers;
  assert.equal(webgpu.watchedMs, 10000);
  assert.equal(webgpu.below60Ms, 5000);
  assert.equal(webgpu.medianFps, 59);
  assert.equal(webgpu.low.renderMs, 13);
  assert.equal(webgpu.low.sectionMs.world, 1.3);
  assert.equal(webgpu.low.triangles, 10000);
  assert.equal(webgpu.near.samples, 1);
  assert.equal(webgpu.near.renderMs, 8);
  assert.equal(webgpu.steady.renderMs, 5);
  assert.equal(canvas2d.watchedMs, 0);
  assert.equal(unknown.samples, 1);
  assert.deepEqual(report.stallsByRenderer, {unknown:{render:1}, webgl2:{socket:1}, webgpu:{gpu:1}});
  assert.doesNotMatch(JSON.stringify(report), /private/);
});

test('old samples have no invented costs or triangles', () => {
  const {webgpu} = summarizePace({framePace: [
    null, row('', 1, 1, 45), {...row('', 6, 1, 60, 200, 5), triangles: undefined},
  ]}).renderers;
  assert.equal(webgpu.watchedMs, 0);
  assert.deepEqual(webgpu.low, {samples: 1, draws: 0});
  assert.equal(webgpu.steady.triangles, undefined);
  assert.equal(webgpu.steady.renderMs, 5);
});

test('interval peaks stay separate from draw-weighted averages, with gaps on old clients', () => {
  const {webgpu} = summarizePace({framePace: [
    {...row('a', 5, 0, 60, 20, 3), gpuMaxMs: 33, presentMaxMs: 6},
    {...row('a', 10, 0, 60, 300, 6), gpuMaxMs: 7, presentMaxMs: 8},
    {...row('a', 15, 0, 60, 100, 9), presentMaxMs: 4},
  ]}).renderers;
  assert.deepEqual(webgpu.steady.gpuMaxMs, {samples: 2, median: 20, max: 33});
  assert.deepEqual(webgpu.steady.presentMaxMs, {samples: 3, median: 6, max: 8});
  assert.equal(webgpu.low.gpuMaxMs, undefined);
});

test('dropped refreshes are summed by cause with their usual period, and section peaks stay beside the means', () => {
  const peaks = world => ({workMaxMs: world + 2, renderMaxMs: world + 1, sectionMaxMs: Object.fromEntries(RENDER_SECTIONS.map(k => [k, k === 'world' ? world : 0.5]))});
  const {webgpu, webgl2} = summarizePace({framePace: [
    {...row('a', 5, 0, 60, 300, 4), ...peaks(12), slow: {frames: 5, render: 4, step: 0, socket: 0, starved: 1, workMs: 14, renderMs: 12, messageMs: 0, waitMs: 1, everyMs: 1040}},
    {...row('a', 10, 3, 59, 296, 4), ...peaks(14), slow: {frames: 3, render: 0, step: 0, socket: 1, starved: 2, workMs: 6, renderMs: 4, messageMs: 8, waitMs: 9, everyMs: 1000, handle: 'private'}},
    {...row('a', 15, 3, 60, 300, 4), ...peaks(3)},
    {...row('b', 5, 0, 60, 300, 4), backend: 'webgl2'},
  ]}).renderers;
  assert.deepEqual(webgpu.late, {samples: 2, frames: 8, render: 4, step: 0, socket: 1, starved: 3,
    workMs: 11, renderMs: 9, messageMs: 3, waitMs: 4, everyMs: 1020});
  assert.equal(webgpu.steady.sectionMaxMs.world, 7.5);
  assert.deepEqual(webgpu.steady.renderMaxMs, {samples: 2, median: 8.5, max: 13});
  assert.equal(webgpu.near.sectionMaxMs.world, 14);
  assert.equal(webgl2.late, undefined);
  assert.equal(webgl2.steady.sectionMaxMs, undefined);
  assert.doesNotMatch(JSON.stringify(webgpu), /private/);
});
