import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtempSync, writeFileSync, rmSync } from 'node:fs';
import { join } from 'node:path';
import { tmpdir } from 'node:os';
import test from 'node:test';
import { setTimeout as delay } from 'node:timers/promises';
import WebSocket from 'ws';
import { createRaxServer } from '../server.mjs';
import { PROTOCOL } from '../world.mjs';

async function waitFor(check) {
  for (let i = 0; i < 500; i++) {
    const result = check();
    if (result) return result;
    await delay(10);
  }
  assert.fail('Timed out waiting for ' + check);
}

test('a room hears its players and guests once each, in the voice the server selects', async t => {
  const env=process.env;
  process.env={...env,ELEVENLABS_API_KEY:'test-key'};
  const stateDir=mkdtempSync(join(tmpdir(),'rax-voice-'));
  t.after(()=>rmSync(stateDir,{recursive:true}));
  writeFileSync(join(stateDir,'voices.env'),'ALEXF_ACCOUNT_ID=test:alexf\nALEXF_ELEVENLABS_VOICE_ID=test-personal\n');
  t.after(()=>{process.env=env;});
  const requests = [], clients = [], gate = Promise.withResolvers();
  const remote = 'https://art.aesthetic.computer/tts-cache/jeffrey/test.mp3';
  const app = createRaxServer({
    prefix: '/rax', guests: true, stateDir, listHandles: async () => [], resolveHandleColors: async () => null,
    verifyIdentity: async handle => ({ handle, sub: 'test:' + handle }),
    sayFetch: async (url, { body }) => {
      const request = JSON.parse(body);
      requests.push(request);
      if (requests.length === 1) await gate.promise; // the first render is the slowest
      const chars = [...(request.from ?? request.text)];
      const alignment = { characters: chars, character_start_times_seconds: chars.map((_, i) => i * .1),
        character_end_times_seconds: chars.map((_, i) => (i + 1) * .1) };
      if (url.endsWith('/test-personal/with-timestamps'))
        return Response.json({audio_base64:Buffer.from('personal').toString('base64'),alignment});
      return { ok: true, json: async () => request.provider === 'jeffrey' ? { url: remote, alignment }
        : { audio: Buffer.from(request.voice).toString('base64'), alignment } };
    },
  });
  t.after(async () => {
    gate.resolve();
    for (const c of clients) c.ws.terminate();
    await app.close();
  });
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  const host = '127.0.0.1:' + app.server.address().port;
  async function enter(handle, room = 'studio') {
    const ws = new WebSocket('ws://' + host + '/rax/play?' + new URLSearchParams({
      protocol: PROTOCOL, room, ...(handle && { account: '1' }),
    }));
    const peer = { ws, said: [], voiced: [], send: m => ws.send(JSON.stringify(m)) };
    clients.push(peer);
    ws.on('message', raw => {
      const msg = JSON.parse(raw);
      if (msg.type === 'said' || msg.type === 'voiced') peer[msg.type].push(msg);
      if (msg.type === 'welcome' || msg.type === 'role') peer.seat = msg.seat;
    });
    await once(ws, 'open');
    if (handle) peer.send({ type: 'account', accessToken: handle });
    await waitFor(() => peer.seat >= 0);
    return peer;
  }
  const keeper = await enter('jeffrey'), nova = await enter('nova'), guest = await enter();
  const other = await enter(null, 'elsewhere');
  const say = { type: 'say', text: '  hello\n there   ', handle: 'jeffrey', voice: 'jeffrey', voiceId: 'fake', seat: keeper.seat };
  nova.send(say);
  nova.send(say); // rate limited
  keeper.send(say);
  guest.send({ ...say, handle:'alexf', verifiedAccountId:'test:alexf', text: 'hello fuck there' });
  await waitFor(() => guest.said.length === 3 && requests.length === 3);
  assert.equal(guest.voiced.length, 0, 'speech synthesis never holds back text');
  assert.equal(requests.filter(r => r.provider === 'jeffrey').length, 1);
  assert.equal(requests.filter(r => r.provider === 'eleven').length, 2);
  assert.equal(requests.find(r => r.from === 'hello ____ there').provider, 'eleven');
  const fromNova = guest.said.find(m => m.seat === nova.seat);
  assert.equal(fromNova.handle, 'nova');
  assert.match(fromNova.voiceId, /^[a-f0-9-]{36}$/);
  assert.equal(new Set(guest.said.map(m => m.lineId)).size, 3);
  const late = await enter();
  gate.resolve();
  await waitFor(() => [keeper, nova, guest].every(p => p.voiced.length === 3));
  assert.deepEqual(guest.voiced, keeper.voiced);
  assert.deepEqual(nova.voiced, keeper.voiced);
  assert.deepEqual(keeper.voiced.map(m => m.lineId), keeper.said.map(m => m.lineId));
  for (const line of keeper.said) {
    const voiced = keeper.voiced.find(m => m.lineId === line.lineId);
    assert.equal(voiced.seat, line.seat);
    assert.equal(voiced.text, line.text);
    assert.equal(voiced.words.map(w => w.w).join(' '), line.text);
    if (line.handle === 'jeffrey') assert.equal(voiced.audio, remote);
    else {
      assert.match(voiced.audio, /^vox\/[a-f0-9-]{36}$/);
      const res = await fetch('http://' + host + '/rax/' + voiced.audio);
      assert.equal(res.headers.get('content-type'), 'audio/mpeg');
      assert.match(res.headers.get('cache-control'), /no-store/);
      assert.equal(await res.text(), requests.find(r => r.provider === 'eleven' && r.from === line.text).voice);
    }
  }
  assert.equal((await fetch('http://' + host + '/rax/vox/unknown.mp3')).status, 404);
  assert.deepEqual(other.said, []);
  assert.deepEqual(other.voiced, []);
  assert.deepEqual(late.said, []);
  assert.deepEqual(late.voiced, []);
  assert.equal(requests.length, 3);

  const full = 'a'.repeat(279) + 'z';
  late.send({ type:'say', text:full + 'overflow' });
  await waitFor(() => late.voiced.length);
  for (const p of [late,keeper,nova,guest]) {
    await waitFor(() => p.voiced.at(-1)?.text === full);
    assert.equal(p.said.at(-1).text,full);
  }
  assert.equal(requests.at(-1).from,full);
  assert.deepEqual(other.said, []);

  const older = await enter('ph4g07', 'elsewhere');
  older.send({ type: 'say', text: 'hey www.pH4g07.com and f.a.g.g.0.t' });
  await waitFor(() => other.voiced.length);
  const masked = 'hey www.__________ and ___________';
  assert.equal(other.said[0].handle, '______');
  assert.equal(other.said[0].text, masked);
  assert.equal(other.voiced[0].text, masked);
  assert.equal(requests.at(-1).from, masked);

  const alex=await enter('alexf','elsewhere');
  alex.send(say); // A forged handle on the packet cannot override the account.
  await waitFor(()=>alex.voiced.length);
  assert.equal(requests.at(-1).text,'hello there');
  assert.equal(alex.said[0].handle,'alexf');
  assert.equal(await (await fetch('http://'+host+'/rax/'+alex.voiced[0].audio)).text(),'personal');
  assert.doesNotMatch(JSON.stringify([alex.said,alex.voiced]),/test-personal|test:alexf|test-key/);
});

test('a missing or throwing filter drops the line before chat and voice, then chat recovers', async t => {
  let loads = 0;
  const requests = [], said = [], peers = [];
  const app = createRaxServer({
    guests: true, listHandles: async () => [],
    loadChatFilter: async () => {
      if (++loads === 1) throw Error('filter unavailable');
      if (loads === 2) return () => { throw Error('filter failed'); };
      return (await import('../../shared/filter.mjs')).filterPlainText;
    },
    sayFetch: async (_, { body }) => { requests.push(JSON.parse(body).from); return { ok: false }; },
  });
  t.after(async () => {
    for (const ws of peers) ws.terminate();
    await app.close();
  });
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  for (const text of ['first', 'second', 'back again']) {
    const ws = new WebSocket('ws://127.0.0.1:' + app.server.address().port + '/play?protocol=' + PROTOCOL);
    peers.push(ws);
    ws.on('message', raw => {
      const msg = JSON.parse(raw);
      if (msg.type === 'welcome') ws.send(JSON.stringify({ type: 'say', text }));
      if (msg.type === 'said' && ws === peers[0]) said.push(msg.text);
    });
    await waitFor(() => loads === peers.length);
  }
  await waitFor(() => said.includes('back again'));
  assert.deepEqual(said, ['back again']);
  assert.deepEqual(requests, ['back again']);
});
