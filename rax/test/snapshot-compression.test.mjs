import test from 'node:test';
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { setTimeout as delay } from 'node:timers/promises';
import { WebSocket } from 'ws';
import { createRaxServer } from '../server.mjs';
import { PROTOCOL, STAGE } from '../world.mjs';

test('compressed and plain players receive identical ordered stage snapshots', async t => {
  const app = createRaxServer({ guests: true, listHandles: async () => [] });
  const clients = [];
  t.after(async () => {
    for (const { ws } of clients) ws.terminate();
    await app.close();
  });
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  const url = `ws://127.0.0.1:${app.server.address().port}/play?protocol=${PROTOCOL}&room=${STAGE}`;
  for (const perMessageDeflate of [false, true]) {
    const ws = new WebSocket(url, { perMessageDeflate });
    const client = { ws, snapshots: new Map() };
    clients.push(client);
    ws.once('upgrade', res => { client.socket = res.socket; });
    ws.on('message', raw => {
      const data = JSON.parse(raw);
      if (data.type === 'snapshot') client.snapshots.set(data.tick, raw.toString());
    });
    await once(ws, 'open');
    assert.equal(ws.extensions, perMessageDeflate ? 'permessage-deflate' : '');
  }
  await delay(300);
  for (const c of clients) {
    c.snapshots.clear();
    c.start = c.socket.bytesRead;
  }
  await delay(1500);
  const [plain, compressed] = clients;
  const common = [...plain.snapshots.keys()].filter(k => compressed.snapshots.has(k));
  assert.ok(common.length >= 30);
  for (const tick of common) assert.equal(compressed.snapshots.get(tick), plain.snapshots.get(tick));
  assert.equal(common.at(-1) - common[0] + 1, common.length);
  const [before, after] = clients.map(c => c.socket.bytesRead - c.start);
  t.diagnostic(`${common.length} shared ticks, ${before} plain bytes, ${after} compressed bytes`);
  assert.ok(after < before * 0.75);
});
