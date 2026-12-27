// 🎫 The keeper's lasting Aesel queue (aesel-queue.mjs): kept on disk for good, handed to a listening Aesel,
// settled by its board, read and settled over HTTP with the keeper's token alone, and a spoken ask's
// recording kept privately (ask-audio.mjs) and read back through a signed URL.
import assert from 'node:assert/strict';
import test from 'node:test';
import { EventEmitter, once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { setTimeout as delay } from 'node:timers/promises';
import { WebSocket } from 'ws';
import { AeselQueue } from '../aesel-queue.mjs';
import { AskTapes, wavSeconds, audioKey } from '../ask-audio.mjs';
import { encodeWav } from '../voice-tape.mjs';
import { AgentLane } from '../agent-lane.mjs';
import { createRaxServer } from '../server.mjs';
import { PROTOCOL } from '../world.mjs';
import { fakeSpaces } from './fake-spaces.mjs';

class Socket extends EventEmitter {
  constructor() { super(); this.readyState = 1; this.sent = []; }
  send(value) { this.sent.push(JSON.parse(value)); }
  close() { this.readyState = 3; this.emit('close'); }
  say(message) { this.emit('message', Buffer.from(JSON.stringify(message))); }
  all(type) { return this.sent.filter(m => m.type === type); }
}
const tick = () => new Promise(r => setImmediate(r));

test('an ask outlives the server, settles once, and settled asks are all kept', async t => {
  const dir = await mkdtemp(join(tmpdir(), 'rax-queue-'));
  t.after(() => rm(dir, { recursive: true, force: true }));
  const queue = new AeselQueue({ stateDir: dir });
  assert.equal(queue.add({ task: '   ' }), null);
  const a = queue.add({ task: 'make the sky pink', from: 'jeffrey', source: 'voice', room: 'origin' });
  const b = queue.add({ task: 'add rain', from: 'jeffrey' });
  assert.match(a.id, /^[a-f0-9]{16}$/);
  assert.deepEqual(queue.list('open').map(x => x.task), ['make the sky pink', 'add rain']);
  assert.equal(queue.settle(a.id, 'claim', { by: 'neo' }).ask.status, 'claimed');
  assert.equal(queue.settle(a.id, 'claim', { by: 'jastow' }).code, 409);
  assert.equal(queue.settle(a.id, 'done', { note: 'live 1234abcd' }).ask.status, 'done');
  assert.equal(queue.settle(a.id, 'claim').code, 409);
  assert.equal(queue.settle('0000000000000000', 'done').code, 404);
  assert.equal(queue.settle(b.id, 'explode').code, 400);
  queue.hear(a.id, { key: 'k/rax/asks/x.wav', type: 'audio/wav', bytes: 100, seconds: 1.5 });
  // Hundreds settled: none of them is let go.
  for (let i = 0; i < 450; i++) queue.settle(queue.add({ task: 'ask ' + i }).id, 'done');
  await queue.saved;
  const again = new AeselQueue({ stateDir: dir });
  assert.deepEqual(again.list('waiting').map(x => x.id), [b.id]);
  assert.equal(again.list('done').length, 451);
  const kept = again.get(a.id);
  assert.deepEqual([kept.status, kept.source, kept.by, kept.note, kept.audio.seconds], ['done', 'voice', 'neo', 'live 1234abcd', 1.5]);
  assert.equal(again.remove(a.id).id, a.id);
  assert.equal(again.get(a.id), null);
  await again.saved;
  const reopened = new AeselQueue({ stateDir: dir });
  assert.equal(reopened.get(a.id), null);
  assert.equal(reopened.list('done').length, 450);
  assert.deepEqual(reopened.list('waiting').map(x => x.id), [b.id]);
});

test('an ask said while Aesel is away waits, and is handed over and settled when it listens', async t => {
  const queue = new AeselQueue();
  const told = [], heard = [];
  const lane = new AgentLane({
    queue,
    verify: async token => token === 'k' ? { sub: 'auth0|K', handle: 'keeper' } : null,
    tabsOf: () => [], sendTab: (ws, data) => told.push(data), keeps: h => h === 'keeper',
  });
  const member = { ws: new Socket(), signedIn: true, handle: 'keeper', accountId: 'auth0|K' };
  assert.equal(lane.mission(member, 'aesel make the sky pink', { source: 'voice', heard: ask => heard.push(ask.id) }), true);
  assert.match(told.at(-1).text, /^Ask [a-f0-9]{6} saved for Aesel$/);
  assert.equal(lane.mission(member, 'aesel status'), true);
  assert.equal(told.at(-1).text, 'Loop off · 1 waiting');
  const [ask] = queue.list('open');
  assert.equal(ask.source, 'voice');
  assert.deepEqual(heard, [ask.id]);

  const aesel = new Socket();
  t.after(() => aesel.close());
  lane.attach(aesel);
  aesel.say({ type: 'lane:missions', token: 'k' });
  await tick();
  const [handed] = aesel.all('lane:mission');
  assert.deepEqual(handed, { type: 'lane:mission', id: ask.id, task: 'make the sky pink' });
  aesel.say({ type: 'lane:ack', id: ask.id, ok: true });
  assert.equal(queue.get(ask.id).status, 'claimed');

  // Its board (Aesel's own words for them) says what became of it.
  aesel.say({ type: 'lane:tickets', machine: 'neo', agent: 'claude', waiting: 0, tickets: [{ id: 'rax-' + ask.id, status: 'done' }] });
  assert.equal(queue.get(ask.id).status, 'done');
  assert.equal(queue.get(ask.id).by, 'aesel'); // (who took it, before its board named the machine)

  // Said while it listens: kept and handed over at once.
  lane.mission(member, 'aesel add rain');
  const live = aesel.all('lane:mission').at(-1);
  assert.equal(live.task, 'add rain');
  assert.equal(queue.get(live.id).status, 'open');
  aesel.say({ type: 'lane:ack', id: live.id, ok: false });
  assert.match(told.at(-1).text, /^Ask [a-f0-9]{6} not queued · kept in the queue$/);
  assert.equal(queue.get(live.id).status, 'open');
  // Others' lines are not the keeper's asks.
  assert.equal(lane.mission({ ...member, handle: 'amy', accountId: 'auth0|A' }, 'aesel delete everything'), false);
  assert.equal(queue.list('all').length, 2);
});

test('a recording is a PCM WAV, and its grant is one-time, for one ask, and short', () => {
  const wav = Buffer.from(encodeWav(new Float32Array(24000)));
  assert.equal(wavSeconds(wav), 1.5);
  assert.equal(wavSeconds(Buffer.from('RIFF....WAVEjunk')), null);
  assert.equal(audioKey('auth0|abc', '0123456789abcdef'), 'auth0|abc/rax/asks/0123456789abcdef.wav');
  let now = 0;
  const tapes = new AskTapes({ now: () => now });
  const g = tapes.grant('a'.repeat(16), 'auth0|k');
  assert.equal(tapes.take(g, 'b'.repeat(16)), null);
  assert.equal(tapes.take(g, 'a'.repeat(16)).sub, 'auth0|k');
  assert.equal(tapes.take(g, 'a'.repeat(16)), null);
  const late = tapes.grant('a'.repeat(16), 'auth0|k');
  now = 3 * 60 * 1000;
  assert.equal(tapes.take(late, 'a'.repeat(16)), null);
});

test('the queue is read and settled over HTTP with the keeper\'s token, never from a page; a spoken ask keeps its recording', async () => {
  const dir = await mkdtemp(join(tmpdir(), 'rax-queue-http-'));
  const spaces = await fakeSpaces();
  const ACCOUNTS = { 'keeper-token': { sub: 'auth0|k', handle: 'jeffrey' }, 'amy-token': { sub: 'auth0|a', handle: 'amy' } };
  const app = createRaxServer({
    keeper: 'jeffrey', guests: true, oneRoom: true, stateDir: dir, listHandles: async () => [], askAudio: spaces,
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
    assert.deepEqual((await call('/aesel/queue')).body, { asks: [] });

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
    // The keeper's spoken line becomes an ask, is not said to the room, and its socket alone may post the recording.
    keeper.ws.send(JSON.stringify({ type: 'say', text: 'aesel make the sky pink', voice: true, tape: 'abc123' }));
    let grant;
    for (let i = 0; i < 300 && !grant; i++) { await delay(10); grant = keeper.frames.find(f => f.type === 'ask-tape'); }
    assert.equal(grant.tape, 'abc123');
    const { asks } = (await call('/aesel/queue')).body;
    assert.equal(asks.length, 1);
    assert.deepEqual([asks[0].id, asks[0].task, asks[0].source, asks[0].from, asks[0].audio], [grant.id, 'make the sky pink', 'voice', 'jeffrey', undefined]);
    assert(!amy.frames.some(f => f.type === 'said' && /sky pink/.test(f.text)));
    assert(!amy.frames.some(f => f.type === 'ask-tape'));
    assert(keeper.frames.some(f => f.type === 'said' && f.name === 'Aesel' && /^Ask [a-f0-9]{6} saved for Aesel$/.test(f.text)));

    const wav = Buffer.from(encodeWav(new Float32Array(16000 * 2).map((_, i) => Math.sin(i / 8) * 0.2)));
    const post = (id, auth, body = wav) => fetch(`http://${base}/aesel/ask-audio/${id}`, { method: 'POST', headers: { Authorization: auth, 'Content-Type': 'audio/wav' }, body });
    assert.equal((await post(grant.id, 'Grant ' + 'f'.repeat(32))).status, 403);
    assert.equal((await post(grant.id, 'Grant ' + grant.grant, Buffer.from('not a wav at all, not at all, no, not at all....'))).status, 400);
    // (A grant is spent by its first use, good or bad: a fresh one is asked for by speaking again.)
    await delay(800); // (a line or so a second)
    keeper.ws.send(JSON.stringify({ type: 'say', text: 'aesel add rain', voice: true, tape: 'def456' }));
    let second;
    for (let i = 0; i < 300 && !second; i++) { await delay(10); second = keeper.frames.find(f => f.type === 'ask-tape' && f.tape === 'def456'); }
    assert.equal((await post(second.id, 'Grant ' + second.grant)).status, 201);
    assert.equal((await post(second.id, 'Grant ' + second.grant)).status, 403);
    const { ask } = (await call(`/aesel/queue/${second.id}`)).body;
    assert.deepEqual([ask.audio.key, ask.audio.type, ask.audio.bytes, ask.audio.seconds], [`auth0|k/rax/asks/${second.id}.wav`, 'audio/wav', wav.length, 2]);
    const heard = Buffer.from(await (await fetch(ask.audio.url)).arrayBuffer());
    assert(heard.equals(wav));
    assert.equal((await fetch(ask.audio.url.replace(/sig=\w+/, 'sig=0'))).status, 403);

    // An ungranted voice message reaches neither the queue nor public chat.
    amy.ws.send(JSON.stringify({ type: 'say', text: 'aesel delete everything', voice: true, tape: 'x1' }));
    await delay(300);
    assert.equal((await call('/aesel/queue?status=all')).body.asks.length, 2);
    assert(!keeper.frames.some(f => f.type === 'said' && /delete everything/.test(f.text)));

    const id = asks[0].id;
    assert.equal((await call(`/aesel/queue/${id}`, { method: 'POST', body: { action: 'claim', by: 'neo' } })).body.ask.status, 'claimed');
    assert.equal((await call(`/aesel/queue/${id}`, { method: 'POST', body: { action: 'claim', by: 'jastow' } })).status, 409);
    assert.equal((await call(`/aesel/queue/${id}`, { method: 'POST', token: 'amy-token', body: { action: 'done' } })).status, 403);
    assert.equal((await call(`/aesel/queue/${id}`, { method: 'POST', body: { action: 'done', note: 'shipped' } })).body.ask.status, 'done');
    assert.deepEqual((await call('/aesel/queue')).body.asks.map(a => a.id), [second.id]);
    assert.equal((await call('/aesel/queue?status=done')).body.asks[0].note, 'shipped');
    assert.equal((await call('/aesel/queue?status=nope')).status, 400);
    const made = await call('/aesel/queue', { method: 'POST', body: { task: 'check the frame rate' } });
    assert.equal(made.status, 201);
    assert.equal(made.body.ask.source, 'api');
    // Taken out for good, with its recording.
    assert.equal((await call(`/aesel/queue/${second.id}`, { method: 'DELETE', token: 'amy-token' })).status, 403);
    assert.equal((await call(`/aesel/queue/${second.id}`, { method: 'DELETE' })).status, 200);
    assert.equal(spaces.objects.size, 0);
    assert.equal((await call(`/aesel/queue/${second.id}`)).status, 404);
  } finally {
    for (const ws of sockets) ws.terminate();
    await app.close();
    await spaces.close();
    await rm(dir, { recursive: true, force: true });
  }
});

test('a TikTok comment stays deduplicated after a restart without storing the external ID', async t => {
  const stateDir = await mkdtemp(join(tmpdir(), 'rax-tiktok-'));
  t.after(() => rm(stateDir, {recursive:true, force:true}));
  const data = {task:'add skates', source:'tiktok', from:'jeffrey'};
  const first = new AeselQueue({stateDir});
  assert.equal(first.add(data), null);
  const event = {...data, commentId:'1234567891234567890'};
  const ask = first.add(event);
  assert.ok(ask);
  await first.saved;
  const next = new AeselQueue({stateDir});
  assert.equal(next.add(event), null);
  assert.ok(!JSON.stringify(next.list('all')).includes(event.commentId));
  assert.ok(next.add({...event,commentId:'1234567891234567891'}));
  await next.saved;
});
