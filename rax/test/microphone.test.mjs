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

test('meter and native speech deny by default, revocation stops late device grants',async t=>{
  const meter=new MicMeter(), captions=[];
  let requested=0, ended=0, give;
  t.mock.method(globalThis,'navigator',()=>({mediaDevices:{getUserMedia:()=>{requested++;return new Promise(r=>{give=r;});}}}),{getter:true});
  const original=globalThis.window;
  globalThis.window={webkit:{messageHandlers:{acCaptions:{postMessage:m=>captions.push(m.on)}}}};
  try {
    meter.setVisible(true); await meter.start(); meter.talk(true);
    assert.equal(requested,0); assert.deepEqual(captions,[]);
    meter.setEnabled(true); meter.talk(true);
    assert.equal(requested,1);
    meter.setEnabled(false); meter.talk(true);
    give({getTracks:()=>[{stop:()=>ended++}]}); await delay(0);
    assert.deepEqual(captions,[true,false]); assert.equal(ended,1); assert.equal(meter.session,null);
  } finally { if(original) globalThis.window=original; else delete globalThis.window; }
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
