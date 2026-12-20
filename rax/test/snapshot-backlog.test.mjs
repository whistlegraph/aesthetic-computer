import test from 'node:test';
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { WebSocket } from 'ws';
import { createRaxServer } from '../server.mjs';
import { PROTOCOL } from '../world.mjs';
import { snapshotHeld, wireRow, wireSummary } from '../wire.mjs';

const wait = (ms) => new Promise((resolve) => setTimeout(resolve, ms));

test('a snapshot waits out a backed-up socket only past what a late clock queues by itself', () => {
  assert.equal(snapshotHeld(0, 1400), false);
  assert.equal(snapshotHeld(32768, 1400), false); // (eleven catch-up ticks of a small room are well under this)
  assert.equal(snapshotHeld(33607, 1400), true);
  assert.equal(snapshotHeld(190000, 1400), true); // (what stood queued to three pages at once on 2026-12-20)
  assert.equal(snapshotHeld(60000, 4000), false); // (a full room's snapshot is larger: the same 24 ticks of it)
  assert.equal(snapshotHeld(96001, 4000), true);
});

test('the wire summary counts the snapshots the server held back', () => {
  const row = (at, srvHeld) => wireRow({ ms: 5000, frames: 300, ws: 300, late50: 10, late95: 20, lateMax: 30, srvHeld }, { at, session: 'aaaaaa' });
  assert.equal(row(1000, 140).srvHeld, 140); // (the row keeps the number)
  const [page] = wireSummary([row(1000, 0), row(6000, 140), row(11000, 3)]);
  assert.equal(page.srvHeld, 143);
});

test('a page behind a backed-up socket is kept, sent nothing stale, and given the newest tick when it clears', async (t) => {
  const app = createRaxServer({ origins: ['rax.ac'], listHandles: async () => [] });
  t.after(() => app.close());
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  const ws = new WebSocket(`ws://127.0.0.1:${app.server.address().port}/play?room=lobby&protocol=${PROTOCOL}&watch=1`, { origin: 'https://rax.ac' });
  t.after(() => ws.terminate());
  const ticks = [];
  let closed = null;
  ws.on('close', (code, reason) => { closed = `${code} ${reason}`; });
  ws.on('message', (raw) => {
    const text = String(raw);
    if (!text.includes('"type":"snapshot"')) return;
    const data = JSON.parse(text);
    if (data.type === 'snapshot') ticks.push(data.tick);
  });
  await once(ws, 'open');
  for (let i = 0; i < 100 && ticks.length < 20; i++) await wait(20);
  assert.ok(ticks.length >= 20, 'snapshots arrive every tick');
  const room = [...app.rooms.values()].find((r) => r.clients.size);
  const [serverSide] = room.clients.keys();
  // The pipe backs up: 190 KB stand queued, as they did for three pages at once.
  Object.defineProperty(serverSide, 'bufferedAmount', { configurable: true, get: () => 190000 });
  await wait(100); // (what was already on its way lands)
  const before = ticks.length, lastBefore = ticks.at(-1);
  await wait(700);
  assert.ok(ticks.length - before <= 1, `no stale ticks pile up behind the queue (${ticks.length - before} came)`);
  assert.equal(closed, null, 'the page is not put out for the server\'s own backlog');
  assert.ok(serverSide.snapshotsHeld >= 30, `the held ticks are counted (${serverSide.snapshotsHeld})`);
  // It clears: the very next snapshot is the room as it is now.
  delete serverSide.bufferedAmount;
  for (let i = 0; i < 50 && ticks.at(-1) === lastBefore; i++) await wait(10);
  const first = ticks.find((tick) => tick > lastBefore + 1);
  assert.ok(first - lastBefore >= 30, `the first tick after is the newest, not the next in line (${lastBefore} → ${first})`);
  const after = ticks.length;
  await wait(300);
  assert.ok(ticks.length - after >= 12, 'and every tick follows again');
});
