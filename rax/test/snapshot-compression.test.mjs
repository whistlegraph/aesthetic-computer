import test from 'node:test';
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { setTimeout as delay } from 'node:timers/promises';
import { WebSocket } from 'ws';
import { createRaxServer } from '../server.mjs';
import { PROTOCOL, STAGE } from '../world.mjs';

test('moving players share exact ordered snapshots with plain, independent and streaming deflate', async t => {
  const app = createRaxServer({ guests: true, oneRoom: true, listHandles: async () => [] });
  const clients = [];
  t.after(async () => {
    for (const { ws } of clients) ws.terminate();
    await app.close();
  });
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  const url = `ws://127.0.0.1:${app.server.address().port}/play?protocol=${PROTOCOL}&room=${STAGE}`;
  for (const perMessageDeflate of [false, { serverNoContextTakeover: true }, true]) {
    const ws = new WebSocket(url, { perMessageDeflate });
    const client = { ws, snapshots: new Map(), seq: 0 };
    clients.push(client);
    ws.once('upgrade', res => {
      client.socket = res.socket;
      client.extension = res.headers['sec-websocket-extensions'];
    });
    ws.on('message', raw => {
      const data = JSON.parse(raw);
      if (data.type === 'welcome' || data.type === 'role') client.seat = data.seat;
      if (data.type === 'snapshot') {
        client.snapshots.set(data.tick, raw.toString());
        if (client.seat >= 0) ws.send(JSON.stringify({ type: 'input', commands: [{
          seq: ++client.seq, fwd: Math.sin(data.tick / 40), right: Math.cos(data.tick / 40),
          yaw: (data.tick + client.seat * 60) % 360, pitch: 0, buttons: 0,
        }] }));
      }
    });
    await once(ws, 'open');
    assert.equal(ws.extensions, perMessageDeflate ? 'permessage-deflate' : '');
  }
  const [plain, independent, streaming] = clients;
  assert.match(independent.extension, /server_no_context_takeover/);
  assert.doesNotMatch(streaming.extension, /server_no_context_takeover/);
  for (const c of [independent, streaming]) assert.match(c.extension, /client_no_context_takeover/);
  // A private reply over the normal threshold must bypass the dictionary.
  // On this loopback socket its entire JSON payload should appear verbatim.
  const chunks = [], record = chunk => chunks.push(chunk);
  streaming.socket.on('data', record);
  const room = app.rooms.get(STAGE);
  const privateReply = { type: 'remember-tv', grant: 'test-only-'.repeat(80) };
  room.send([...room.clients.keys()].at(-1), privateReply);
  const small = { type:'ball', tick:1, padding:'s'.repeat(1000) };
  const large = { type:'ball', tick:2, padding:'L'.repeat(10000) };
  const got = [];
  streaming.ws.on('message', raw => {
    const d = JSON.parse(raw);
    if (d.type === 'ball' && d.padding) got.push(d);
  });
  for (const d of [small, large]) room.send([...room.clients.keys()].at(-1), d);
  await delay(300);
  streaming.socket.off('data', record);
  assert.ok(Buffer.concat(chunks).includes(JSON.stringify(privateReply)));
  assert.deepEqual(got, [small, large]);
  assert.ok(Buffer.concat(chunks).includes(JSON.stringify(small)));
  assert.ok(!Buffer.concat(chunks).includes(JSON.stringify(large)));
  assert.ok([...streaming.snapshots.values()].some(s => Buffer.byteLength(s) < 8192 && Buffer.concat(chunks).includes(s)));
  // Force a large public state to check compression and movement together.
  const snapshot = room.match.snapshot.bind(room.match);
  room.match.snapshot = () => ({ ...snapshot(), padding: 'x'.repeat(10000) });
  for (const c of clients) {
    c.snapshots.clear();
    c.start = c.socket.bytesRead;
  }
  await delay(1500);
  const common = [...plain.snapshots.keys()].filter(k => clients.every(c => c.snapshots.has(k)));
  assert.ok(common.length >= 30);
  for (const tick of common) {
    assert.equal(independent.snapshots.get(tick), plain.snapshots.get(tick));
    assert.equal(streaming.snapshots.get(tick), plain.snapshots.get(tick));
  }
  assert.equal(common.at(-1) - common[0] + 1, common.length);
  const last = JSON.parse(plain.snapshots.get(common.at(-1)));
  for (const c of clients) assert.ok(last.acks[c.seat] >= 20, 'movement was acknowledged');
  const [raw, before, after] = clients.map(c => c.socket.bytesRead - c.start);
  t.diagnostic(`${common.length} shared ticks, ${raw} plain bytes, ${before} independent, ${after} streaming`);
  assert.ok(before < raw * 0.75);
  assert.ok(after < before * 0.75);
});
