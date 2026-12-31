import test from 'node:test';
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { execFileSync } from 'node:child_process';
import { mkdtemp, readFile, rm } from 'node:fs/promises';
import { join } from 'node:path';
import { tmpdir } from 'node:os';
import { fileURLToPath } from 'node:url';
import { WebSocket } from 'ws';
import { createWalks, readWalks } from '../walks.mjs';
import { createRaxServer } from '../server.mjs';
import { PROTOCOL } from '../world.mjs';

test('checkpoints replace earlier totals, isolate visits and omit raw telemetry', async t => {
  const directory = await mkdtemp(join(tmpdir(), 'rax-summary-'));
  t.after(() => rm(directory, { recursive: true, force: true }));
  let now = Date.UTC(2026, 11, 14);
  const log = createWalks({ directory, now: () => now });
  const a = {}, b = {};
  const lines = async () => (await readFile(join(directory, '2026-12-14.jsonl'), 'utf8')).split('\n');
  log.performance('origin', a, 'frame', { fps: 30, qualityLevel: 2, draws: 10, renderMs: 20, session: 'secret' });
  log.performance('origin', b, 'wire', { ms: 5000, agent: 'secret' });
  now += 31000;
  log.performance('origin', a, 'frame', { fps: 60, qualityLevel: 0, draws: 30, renderMs: 4 });
  await log.flush();
  const rows = await lines();
  assert.ok(!rows.join('').includes('secret'));
  const [first, second] = readWalks(rows);
  assert.deepEqual(first.performance, { fpsSamples: 2, meanSampledFps: 45, minSampledFps: 30,
    minRenderScale: .72, lastRenderScale: 1, draws: 40, meanRenderMs: 8 });
  assert.deepEqual(second.performance, { networkSamples: 1, networkMs: 5000 });
  log.performance('origin', b, 'wire', { ms: 5000, rtt: 35 });
  await log.close();
  assert.deepEqual(readWalks(await lines())[1].performance, { networkSamples: 2,
    networkMs: 10000, rttSamples: 1, meanRttMs: 35, maxRttMs: 35 });
});

test('spectator performance survives server shutdown and a fresh CLI process', async t => {
  const stateDir = await mkdtemp(join(tmpdir(), 'rax-visit-'));
  t.after(() => rm(stateDir, { recursive: true, force: true }));
  const app = createRaxServer({ stateDir, guests: false, listHandles: async () => [] });
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  const ws = new WebSocket(`ws://127.0.0.1:${app.server.address().port}/play?room=origin&watch=1&protocol=${PROTOCOL}`);
  try {
    await once(ws, 'open');
    const send = data => ws.send(JSON.stringify(data));
    send({ type: 'frame-pace', fps: 42, watchedMs: 5000, below60Ms: 2000, qualityLevel: 1 });
    send({ type: 'wire-pace', ms: 5000, rtt: 83, lateMax: 130 });
    send({ type: 'stall', cause: 'render', gap: 120 });
    ws.close();
    await once(ws, 'close');
  } finally {
    ws.terminate();
    await app.close();
  }
  const read = (...args) => JSON.parse(execFileSync(process.execPath,
    [fileURLToPath(new URL('../walks-cli.mjs', import.meta.url)), '--json', ...args],
    { env: { ...process.env, RAX_STATE_DIR: stateDir } }));
  const [visit] = read().visits;
  assert.equal(visit.seated, false);
  assert.equal(visit.stillIn, false);
  assert.deepEqual(visit.performance, { fpsSamples: 1, meanSampledFps: 42, minSampledFps: 42,
    minRenderScale: .85, lastRenderScale: .85, networkSamples: 1, networkMs: 5000,
    rttSamples: 1, meanRttMs: 83, maxRttMs: 83, maxSnapshotDelayMs: 130,
    stallReports: 1, maxStallGapMs: 120 });
  assert.deepEqual(read('--visit', visit.visit).performance, visit.performance);
});
