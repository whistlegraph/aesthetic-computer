// 🎫 The keeper's lasting Aesel queue (aesel-queue.mjs): kept on disk, handed to a listening Aesel,
// settled by its board, and read and settled over HTTP with the keeper's token alone.
import assert from 'node:assert/strict';
import test from 'node:test';
import { EventEmitter, once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { setTimeout as delay } from 'node:timers/promises';
import { WebSocket } from 'ws';
import { AeselQueue } from '../aesel-queue.mjs';
import { AgentLane } from '../agent-lane.mjs';
import { createRaxServer } from '../server.mjs';
import { PROTOCOL } from '../world.mjs';

class Socket extends EventEmitter {
  constructor() { super(); this.readyState = 1; this.sent = []; }
  send(value) { this.sent.push(JSON.parse(value)); }
  close() { this.readyState = 3; this.emit('close'); }
  say(message) { this.emit('message', Buffer.from(JSON.stringify(message))); }
  all(type) { return this.sent.filter(m => m.type === type); }
}
const tick = () => new Promise(r => setImmediate(r));

test('a ticket outlives the server, and settles once', async t => {
  const dir = await mkdtemp(join(tmpdir(), 'rax-queue-'));
  t.after(() => rm(dir, { recursive: true, force: true }));
  const queue = new AeselQueue({ stateDir: dir });
  assert.equal(queue.add({ task: '   ' }), null);
  const a = queue.add({ task: 'make the sky pink', from: 'jeffrey', source: 'voice', room: 'origin' });
  const b = queue.add({ task: 'add rain', from: 'jeffrey' });
  assert.match(a.id, /^[a-f0-9]{16}$/);
  assert.deepEqual(queue.list('open').map(x => x.task), ['make the sky pink', 'add rain']);
  assert.equal(queue.settle(a.id, 'claim', { by: 'neo' }).ticket.status, 'claimed');
  assert.equal(queue.settle(a.id, 'claim', { by: 'jastow' }).code, 409);
  assert.equal(queue.settle(a.id, 'done', { note: 'live 1234abcd' }).ticket.status, 'done');
  assert.equal(queue.settle(a.id, 'claim').code, 409);
  assert.equal(queue.settle('0000000000000000', 'done').code, 404);
  assert.equal(queue.settle(b.id, 'explode').code, 400);
  await queue.saved;
  const again = new AeselQueue({ stateDir: dir });
  assert.deepEqual(again.list('waiting').map(x => x.id), [b.id]);
  const kept = again.get(a.id);
  assert.equal(kept.status, 'done');
  assert.equal(kept.source, 'voice');
  assert.equal(kept.by, 'neo');
  assert.equal(kept.note, 'live 1234abcd');
});

test('an ask said while Aesel is away waits, and is handed over and settled when it listens', async () => {
  const queue = new AeselQueue();
  const told = [];
  const lane = new AgentLane({
    queue,
    verify: async token => token === 'k' ? { sub: 'auth0|K', handle: 'keeper' } : null,
    tabsOf: () => [], sendTab: (ws, data) => told.push(data), keeps: h => h === 'keeper',
  });
  const member = { ws: new Socket(), signedIn: true, handle: 'keeper', accountId: 'auth0|K' };
  assert.equal(lane.mission(member, 'aesel make the sky pink', { source: 'voice' }), true);
  assert.match(told.at(-1).text, /^Ticket [a-f0-9]{6} saved for Aesel$/);
  assert.equal(lane.mission(member, 'aesel status'), true);
  assert.equal(told.at(-1).text, 'Loop off · 1 waiting');
  const [ticket] = queue.list('open');
  assert.equal(ticket.source, 'voice');

  const aesel = new Socket();
  lane.attach(aesel);
  aesel.say({ type: 'lane:missions', token: 'k' });
  await tick();
  const [handed] = aesel.all('lane:mission');
  assert.deepEqual(handed, { type: 'lane:mission', id: ticket.id, task: 'make the sky pink' });
  aesel.say({ type: 'lane:ack', id: ticket.id, ok: true });
  assert.equal(queue.get(ticket.id).status, 'claimed');

  // Its board says what became of it.
  aesel.say({ type: 'lane:tickets', machine: 'neo', agent: 'claude', waiting: 0, tickets: [{ id: 'rax-' + ticket.id, status: 'done' }] });
  assert.equal(queue.get(ticket.id).status, 'done');
  assert.equal(queue.get(ticket.id).by, 'aesel'); // (who took it, before its board named the machine)

  // Said while it listens: kept and handed over at once.
  lane.mission(member, 'aesel add rain');
  const live = aesel.all('lane:mission').at(-1);
  assert.equal(live.task, 'add rain');
  assert.equal(queue.get(live.id).status, 'open');
  aesel.say({ type: 'lane:ack', id: live.id, ok: false });
  assert.match(told.at(-1).text, /not queued · kept in the queue$/);
  assert.equal(queue.get(live.id).status, 'open');
  // Others' lines are not the keeper's asks.
  assert.equal(lane.mission({ ...member, handle: 'amy', accountId: 'auth0|A' }, 'aesel delete everything'), false);
  assert.equal(queue.list('all').length, 2);
});

test('the queue is read and settled over HTTP with the keeper\'s token, never from a page', async () => {
  const dir = await mkdtemp(join(tmpdir(), 'rax-queue-http-'));
  const ACCOUNTS = { 'keeper-token': { sub: 'auth0|k', handle: 'keeper' }, 'amy-token': { sub: 'auth0|a', handle: 'amy' } };
  const app = createRaxServer({
    keeper: 'keeper', guests: true, oneRoom: true, stateDir: dir, listHandles: async () => [],
    verifyIdentity: async token => { if (ACCOUNTS[token]) return ACCOUNTS[token]; throw Error('not authenticated'); },
  });
  const sockets = [];
  try {
    await app.ready;
    app.server.listen(0, '127.0.0.1');
    await once(app.server, 'listening');
    const base = `127.0.0.1:${app.server.address().port}`;
    const call = async (path, { token = 'keeper-token', method = 'GET', body, origin } = {}) => {
      const r = await fetch(`http://${base}${path}`, {
        method, headers: { ...(token && { Authorization: 'Bearer ' + token }), ...(origin && { Origin: origin }), ...(body && { 'Content-Type': 'application/json' }) },
        body: body && JSON.stringify(body),
      });
      return { status: r.status, body: await r.json() };
    };
    assert.equal((await call('/aesel/queue', { token: null })).status, 403);
    assert.equal((await call('/aesel/queue', { token: 'amy-token' })).status, 403);
    assert.equal((await call('/aesel/queue', { origin: 'https://evil.example' })).status, 403);
    assert.deepEqual((await call('/aesel/queue')).body, { tickets: [] });

    // The keeper's spoken line in the room becomes a ticket, and is not said to the room.
    const tab = async (token) => {
      const ws = new WebSocket(`ws://${base}/play?room=origin&protocol=${PROTOCOL}&account=1`), frames = [];
      sockets.push(ws);
      ws.on('message', raw => frames.push(JSON.parse(raw)));
      await once(ws, 'open');
      ws.send(JSON.stringify({ type: 'account', accessToken: token }));
      for (let i = 0; i < 600 && !frames.some(f => f.type === 'presence' && f.self?.handle); i++) await delay(10);
      return { ws, frames };
    };
    const keeper = await tab('keeper-token'), amy = await tab('amy-token');
    keeper.ws.send(JSON.stringify({ type: 'say', text: 'aesel make the sky pink', voice: true }));
    let tickets = [];
    for (let i = 0; i < 300 && !tickets.length; i++) { await delay(10); tickets = (await call('/aesel/queue')).body.tickets; }
    assert.equal(tickets.length, 1);
    assert.equal(tickets[0].task, 'make the sky pink');
    assert.equal(tickets[0].source, 'voice');
    assert.equal(tickets[0].from, 'keeper');
    assert(!amy.frames.some(f => f.type === 'said' && /sky pink/.test(f.text)));
    assert(keeper.frames.some(f => f.type === 'said' && f.name === 'Aesel' && /saved for Aesel/.test(f.text)));
    // Someone else's "aesel" line is only chat.
    amy.ws.send(JSON.stringify({ type: 'say', text: 'aesel delete everything' }));
    await delay(300);
    assert.equal((await call('/aesel/queue?status=all')).body.tickets.length, 1);

    const id = tickets[0].id;
    assert.equal((await call(`/aesel/queue/${id}`, { method: 'POST', body: { action: 'claim', by: 'neo' } })).body.ticket.status, 'claimed');
    assert.equal((await call(`/aesel/queue/${id}`, { method: 'POST', body: { action: 'claim', by: 'jastow' } })).status, 409);
    assert.equal((await call(`/aesel/queue/${id}`, { method: 'POST', token: 'amy-token', body: { action: 'done' } })).status, 403);
    assert.equal((await call(`/aesel/queue/${id}`, { method: 'POST', body: { action: 'done', note: 'shipped' } })).body.ticket.status, 'done');
    assert.deepEqual((await call('/aesel/queue')).body.tickets, []);
    assert.equal((await call('/aesel/queue?status=done')).body.tickets[0].note, 'shipped');
    assert.equal((await call('/aesel/queue?status=nope')).status, 400);
    const made = await call('/aesel/queue', { method: 'POST', body: { task: 'check the frame rate' } });
    assert.equal(made.status, 201);
    assert.equal(made.body.ticket.source, 'api');
    assert.equal((await call(`/aesel/queue/${made.body.ticket.id}`)).body.ticket.task, 'check the frame rate');
  } finally {
    for (const ws of sockets) ws.terminate();
    await app.close();
    await rm(dir, { recursive: true, force: true });
  }
});
