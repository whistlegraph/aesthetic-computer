import test from 'node:test';
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { WebSocket } from 'ws';
import { createRaxServer } from '../server.mjs';
import { PROTOCOL } from '../world.mjs';
import { snapshotHeld, wireRow, wireSummary } from '../wire.mjs';
import { paintLine } from '../bowl-paint-store.mjs';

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

test('each wire row carries the server\'s own ping, and the summary says what the page\'s frames add to it', async (t) => {
  // The summary: a page that reads 200 ms where the server measures 80 ms is 120 ms slow by its own frames.
  const row = (at, rtt, srvRtt) => wireRow({ ms: 5000, frames: 150, ws: 300, late50: 10, late95: 20, lateMax: 30, rtt, srvRtt }, { at, session: 'bbbbbb' });
  const [page] = wireSummary([row(1000, 190, 82), row(6000, 200, 80), row(11000, 210, 78)]);
  assert.equal(page.srvRtt, 80);
  assert.equal(page.rttOwn, 120);
  assert.equal(wireSummary([wireRow({ ms: 5000, frames: 300, ws: 300, rtt: 60 }, { at: 1, session: 'cccccc' })])[0].rttOwn, undefined); // (no sample yet: nothing claimed)
  // The server: a page's report comes back with the round trip the server itself measured on that socket.
  const app = createRaxServer({ origins: ['rax.ac'], listHandles: async () => [] });
  t.after(() => app.close());
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  const port = app.server.address().port;
  const ws = new WebSocket(`ws://127.0.0.1:${port}/play?room=lobby&protocol=${PROTOCOL}&watch=1`, { origin: 'https://rax.ac' });
  t.after(() => ws.terminate());
  await once(ws, 'open');
  await wait(300); // (the server pings on connection; the socket answers by itself)
  ws.send(JSON.stringify({ type: 'wire-pace', ms: 5000, frames: 300, ws: 300, late50: 5, late95: 9, lateMax: 12, rtt: 40 }));
  let mine;
  for (let i = 0; i < 40 && !mine; i++) {
    await wait(50);
    const data = await (await fetch(`http://127.0.0.1:${port}/wire?minutes=1`)).json();
    mine = data.rows.find((r) => r.rtt === 40 && r.frames === 300);
  }
  assert.ok(mine, 'the row is kept');
  assert.ok(Number.isFinite(mine.srvRtt) && mine.srvRtt < 100, `the server's own ping is on it (${mine.srvRtt})`);
});

test('the painting\'s compression jobs run one at a time, in order, and a failed one does not stop the line', async () => {
  let running = 0, most = 0;
  const order = [];
  const job = (name, ms, fail) => () => new Promise((resolve, reject) => {
    most = Math.max(most, ++running);
    setTimeout(() => { running--; order.push(name); fail ? reject(Error(name)) : resolve(name); }, ms);
  });
  const results = await Promise.allSettled([paintLine(job('a', 30)), paintLine(job('b', 5, true)), paintLine(job('c', 1)), paintLine(job('d', 10))]);
  assert.equal(most, 1, 'never two at once');
  assert.deepEqual(order, ['a', 'b', 'c', 'd']);
  assert.deepEqual(results.map((r) => r.status), ['fulfilled', 'rejected', 'fulfilled', 'fulfilled']);
  assert.equal(results[3].value, 'd');
});
