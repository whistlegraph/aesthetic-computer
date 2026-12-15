import assert from 'node:assert/strict';
import test from 'node:test';
import { once } from 'node:events';
import { tmpdir } from 'node:os';
import { mkdtemp, rm } from 'node:fs/promises';
import { join } from 'node:path';
import { setTimeout as delay } from 'node:timers/promises';
import WebSocket from 'ws';
import { MicMeter, openFF1Mic } from '../mic-meter.mjs';
import { createRaxServer } from '../server.mjs';
import { PROTOCOL } from '../world.mjs';

test('physical capture requires this socket’s verified Jeffrey account', async () => {
  const dir=await mkdtemp(join(tmpdir(),'rax-mic-'));
  const app=createRaxServer({guests:true,oneRoom:true,stateDir:dir,listHandles:async()=>[],
    verifyIdentity:async token=>({handle:token,sub:'test:'+token})});
  const clients=[];
  try {
    await app.ready; app.server.listen(0,'127.0.0.1'); await once(app.server,'listening');
    const base='127.0.0.1:'+app.server.address().port;
    const check=async grant=>(await fetch('http://'+base+'/microphone-access',{headers:{Authorization:'Bearer '+grant}})).status;
    async function connect(handle) {
      const ws=new WebSocket('ws://'+base+'/play?room=origin&protocol='+PROTOCOL); clients.push(ws);
      const frames=[];
      ws.on('message',raw=>{frames.push(JSON.parse(raw));});
      await once(ws,'open');
      if(handle) ws.send(JSON.stringify({type:'account',accessToken:handle}));
      const until=Date.now()+6500;
      while(Date.now()<until) {
        const p=frames.find(f=>f.type==='presence' && f.self && (handle?f.self.handle===handle:!f.self.handle));
        if(p) return {ws,p,frames};
        await delay(12);
      }
      assert.fail('No presence for '+(handle||'guest'));
    }
    const guest=await connect(null), other=await connect('tester'), allowed=await connect('jeffrey');
    assert.equal(guest.p.self.micGrant,undefined); assert.equal(other.p.self.micGrant,undefined);
    const grant=allowed.p.self.micGrant;
    assert.equal(await check('not-a-grant'),403); assert.equal(await check(grant),204);
    assert(!JSON.stringify(allowed.p.members).includes(grant));
    assert(!JSON.stringify(guest.frames).includes(grant));
    allowed.ws.close(); await once(allowed.ws,'close');
    assert.equal(await check(grant),403);
  } finally {
    for(const ws of clients) ws.terminate();
    await app.close(); await rm(dir,{recursive:true,force:true});
  }
});

test('closing while permission is pending stops a late stream and restores playback', async t => {
  const meter = new MicMeter(), audioSession = { type: 'playback' };
  let give, requested = 0, ended = 0;
  const mediaDevices = { getUserMedia() { requested++; return new Promise(r => { give = r; }); } };
  t.mock.method(globalThis, 'navigator', () => ({ mediaDevices, audioSession }), { getter: true });
  const original = globalThis.AudioContext;
  globalThis.AudioContext = class { state = 'running'; async close() {} };
  try {
    assert.equal(requested, 0);
    const opening = meter.open(assert.fail, assert.fail);
    assert.equal(requested, 1);
    assert.equal(audioSession.type, 'play-and-record');
    meter.close();
    give({ getTracks: () => [{ stop: () => ended++ }] });
    await opening;
    assert.equal(ended, 1);
    assert.equal(meter.session, null);
    assert.equal(audioSession.type, 'playback');
  } finally { if (original) globalThis.AudioContext = original; else delete globalThis.AudioContext; }
});

test('one source meters real samples, ignores stale callbacks and stops on track loss', async t => {
  const track = new EventTarget(), meter = new MicMeter();
  let ended = 0, frames = 0;
  track.stop = () => ended++;
  const getTracks = () => [track];
  const mediaDevices = { getUserMedia: async () => ({ getTracks, getAudioTracks:getTracks }) };
  t.mock.method(globalThis, 'navigator', () => ({ mediaDevices }), { getter: true });
  const node = { connect: () => node, disconnect() {} }, original = globalThis.AudioContext;
  globalThis.AudioContext = class {
    state = 'running'; sampleRate = 48000;
    createMediaStreamSource() { return node; }
    createScriptProcessor() { return node; }
    async close() {}
  };
  try {
    assert.equal(meter.level, null);
    const source = await meter.open(() => frames++, () => meter.close());
    assert.equal(source.track, track);
    const play = value => node.onaudioprocess({ inputBuffer:{ getChannelData:() => new Float32Array(1920).fill(value) } });
    play(0); assert.equal(meter.level, 0);
    play(.5); assert.equal(meter.level, 8);
    play(0); assert.equal(meter.level, 0);
    track.dispatchEvent(new Event('ended'));
    play(.5); assert.equal(meter.level, null);
    assert.equal(frames, 3);
    assert.equal(ended, 1);
  } finally { if (original) globalThis.AudioContext = original; else delete globalThis.AudioContext; }
});

test('FF1 sends a session grant only in its Authorization header and stops its stream on revoke',async t=>{
  let request,buffer; const levels=[], words=[];
  t.mock.method(globalThis,'fetch',async (url,options)=>{
    request={url,options};return new Response(new ReadableStream({start(controller){buffer=controller;}}));
  });
  const stream=openFF1Mic('unit-grant',l=>levels.push(l),cue=>words.push(cue.text));
  await delay(0);
  assert.equal(new URL(request.url).search,'');
  assert.equal(request.options.headers.Authorization,'Bearer unit-grant');
  buffer.enqueue(new TextEncoder().encode('data: 4\n\nevent: caption\ndata: {"text":"hello"}\n\n'));
  await delay(0); assert.deepEqual(levels,[4]); assert.deepEqual(words,['hello']);
  stream.close(); assert(request.options.signal.aborted);
  buffer.enqueue(new TextEncoder().encode('data: 8\n\n')); await delay(0); assert.deepEqual(levels,[4]); buffer.close();
});
