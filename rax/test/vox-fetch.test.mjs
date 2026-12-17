import assert from 'node:assert/strict';
import { once } from 'node:events';
import { setTimeout as delay } from 'node:timers/promises';
import test from 'node:test';
import WebSocket from 'ws';
import { createRaxServer } from '../server.mjs';
import { PROTOCOL } from '../world.mjs';
import { voiceURL, voiceAhead, decodeVoice } from '../vox-fetch.mjs';

const id = '62a3c76a-084b-4f24-a29d-c9114bfcd844';
const url = 'https://art.aesthetic.computer/tts-cache/jeffrey/test.mp3';
const bytes = Buffer.from('synthetic test bytes');
const context = { decodeAudioData: async b => {
  assert.deepEqual(Buffer.from(b), bytes);
  return 'decoded';
} };

test('a room can download the timed audio while the speaker is waiting, without another synthesis', async t => {
  const app = createRaxServer({
    prefix: '/rax', listHandles: async () => [], resolveHandleColors: async () => null,
    verifyIdentity: async token => ({ handle:token === 'speaker-token' ? 'jeffrey' : 'listener' }),
  });
  const sockets = [];
  t.after(async () => { for (const ws of sockets) ws.terminate(); await app.close(); });
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  const base = 'http://127.0.0.1:' + app.server.address().port;
  let started = 0, release;
  let synthesis = new Promise(resolve => { release = resolve; });
  const originalFetch = globalThis.fetch;
  t.mock.method(globalThis, 'fetch', async (address, init) => {
    if (new URL(address).origin === base) return originalFetch(address, init);
    if (init?.method !== 'POST') throw Error('unexpected download');
    started++;
    assert.deepEqual(JSON.parse(init.body), {from:started === 1 ? 'hello' : 'goodbye', provider:'jeffrey', withTimestamps:true, speed:.92, style:.08, stability:.75});
    return synthesis;
  });
  async function wait(check) {
    for (let i = 0; i < 300; i++) {
      if (check()) return check();
      await delay(10);
    }
    assert.fail('timeout ' + check);
  }
  async function open(token) {
    const ws = new WebSocket(base.replace('http:', 'ws:') + '/rax/play?account=1&room=speech&protocol=' + PROTOCOL);
    const messages = [];
    ws.on('message', raw => messages.push(JSON.parse(raw)));
    sockets.push(ws);
    await once(ws, 'open');
    await wait(() => messages.some(m => m.type === 'welcome'));
    ws.send(JSON.stringify({type:'identity'}));
    ws.send(JSON.stringify({type:'account', accessToken:token}));
    await wait(() => messages.some(m => m.type === 'role' && m.seat >= 0));
    return { ws, messages };
  }
  const module = await fetch(base + '/rax/vox-fetch.mjs');
  assert.ok(module.ok);
  assert.match(await module.text(), /export function voiceAhead/);
  const speaker = await open('speaker-token'), listener = await open('listener-token');
  speaker.ws.send(JSON.stringify({type:'say', text:'hello'}));
  const line = await wait(() => listener.messages.find(m => m.type === 'said' && m.text === 'hello'));
  assert.ok(line.voiceId);
  const requests = [];
  app.server.on('request', req => requests.push(req.url));
  const ahead = voiceAhead(listener.ws.url, line.voiceId, base);
  const other = fetch(base + '/rax/vox/' + line.voiceId);
  await wait(() => requests.filter(path => path === '/rax/vox/' + line.voiceId).length === 2);
  assert.equal(listener.messages.some(m => m.type === 'voiced'), false);
  const reply = () => Response.json({
    url, audio:bytes.toString('base64'), alignment:{
      characters:[...'hello'], character_start_times_seconds:[0,.1,.2,.3,.4],
      character_end_times_seconds:[.1,.2,.3,.4,.5],
    },
  });
  release(reply());
  const voice = await wait(() => listener.messages.find(m => m.type === 'voiced'));
  assert.equal(voice.voiceId, line.voiceId);
  assert.equal(voice.audio, url);
  assert.equal(voice.words[0].w, 'hello');
  assert.equal(voice.bytes, undefined);
  assert.equal(await decodeVoice(context, voice.audio, ahead), 'decoded');
  const response = await other;
  assert.equal(response.headers.get('content-type'), 'audio/mpeg');
  assert.match(response.headers.get('cache-control'), /no-store/);
  assert.deepEqual(Buffer.from(await response.arrayBuffer()), bytes);
  assert.equal((await fetch(base + '/rax/vox/missing')).status, 404);
  assert.equal(started, 1);
  // A repeat can use the decoded clip without another transfer.
  await delay(750);
  speaker.ws.send(JSON.stringify({type:'say', text:'hello'}));
  const repeat = await wait(() => listener.messages.filter(m => m.type === 'voiced')[1]);
  assert.equal(repeat.voiceId, undefined);
  assert.equal(repeat.audio, url);
  assert.equal(started, 1);
  const {voiceService} = await (await fetch(base + '/rax/stalls')).json();
  assert.deepEqual(voiceService, {requests:1, failures:0, totalMs:voiceService.maxMs, maxMs:voiceService.maxMs});
  assert.ok(voiceService.maxMs > 0);
  // A speaker who left while saying it no longer owns that seat.
  await delay(750);
  synthesis = new Promise(resolve => { release = resolve; });
  speaker.ws.send(JSON.stringify({type:'say', text:'goodbye'}));
  const last = await wait(() => listener.messages.find(m => m.type === 'said' && m.text === 'goodbye'));
  const missing = fetch(base + '/rax/vox/' + last.voiceId);
  speaker.ws.close();
  await once(speaker.ws, 'close');
  await wait(() => !app.rooms.get('speech').members[voice.seat]);
  release(reply());
  assert.equal((await missing).status, 404);
  assert.equal(listener.messages.some(m => m.type === 'voiced' && m.text === 'goodbye'), false);
});

test('a missed room transfer and a replay both use the original CDN link', async t => {
  const base = 'https://room.test', socket = 'wss://room.test/play';
  let requests = 0;
  t.mock.method(globalThis, 'fetch', async address => {
    requests++;
    if (String(address) === url) return new Response(bytes);
    assert.equal(String(address), base + '/vox/' + id);
    return new Response(null, {status:404});
  });
  assert.equal(voiceAhead(socket, '../elsewhere', base), null);
  assert.equal(voiceAhead(socket, id, 'https://another.test'), null);
  assert.equal(requests, 0);
  assert.equal(await decodeVoice(context, url, voiceAhead(socket, id, base)), 'decoded');
  assert.equal(await decodeVoice(context, url), 'decoded');
  assert.equal(requests, 3);
});

test('a stalled room download falls back to the original MP3', async t => {
  const base = 'https://room.test', socket = 'wss://room.test/play';
  let aborted = false;
  t.mock.method(globalThis, 'fetch', async (address, init) => {
    if (String(address) === url) return new Response(bytes);
    return new Promise((_, reject) => init.signal.addEventListener('abort', () => {
      aborted = true;
      reject(new Error('aborted'));
    }));
  });
  assert.equal(await decodeVoice(context, url, voiceAhead(socket, id, base)), 'decoded');
  assert.equal(aborted, true);
});

test('room audio resolves only known clip paths relative to the movement socket', () => {
  const socket = 'wss://room.test/rax/play?room=studio';
  assert.equal(voiceURL(url, socket), url);
  assert.equal(voiceURL('vox/' + id, socket), 'https://room.test/rax/vox/' + id);
  for (const bad of ['../vox/' + id, 'vox/' + id + '?token=1', '//evil.test', 'https://example.com/file', undefined])
    assert.equal(voiceURL(bad, socket), null);
});
