// Real Rax page, room verification and account changes, with a synthetic audio input.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp,rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
const dir=await mkdtemp(join(tmpdir(),'rax-mic-browser-'));
const app=createRaxServer({guests:true,oneRoom:true,stateDir:dir,listHandles:async()=>[],verifyIdentity:async token=>({handle:token,sub:'unit:'+token})});
let browser;
try {
  await app.ready; app.server.listen(0,'127.0.0.1');await once(app.server,'listening');
  browser=await chromium.launch({channel:'chrome',args:['--autoplay-policy=no-user-gesture-required']});
  for (const scenario of ['guest','tester','signout','revoke','disconnect']) {
    const handle = ['guest','tester'].includes(scenario) ? scenario : 'jeffrey';
    const page=await browser.newPage({viewport:{width:360,height:240}});
    await page.addInitScript(()=>{
      Object.defineProperty(navigator,'platform',{value:'MacIntel'});
      window.recordings=[]; window.talk=[];
      Object.defineProperty(navigator.mediaDevices,'getUserMedia',{value:async()=>{
        const ctx=new AudioContext(), stream=ctx.createMediaStreamDestination().stream;
        window.recordings.push(stream.getAudioTracks()[0]); return stream;
      }});
      window.webkit={messageHandlers:{acCaptions:{postMessage:m=>window.talk.push(m.on)}}};
      const Socket=window.WebSocket;
      window.WebSocket=class extends Socket { constructor(url,...args) {super(url,...args);if(new URL(url).pathname.endsWith('/play')) window.worldSocket=this;} };
    });
    await page.route('**/health',route=>route.fulfill({json:{}}));
    await page.goto('http://127.0.0.1:'+app.server.address().port+'/?debug');
    await page.waitForFunction(()=>window.rax?.state().connected && window.worldSocket?.readyState===1);
    assert.equal(await page.evaluate(()=>window.recordings.length),0);
    if(handle!=='guest') {
      await page.evaluate(token=>window.worldSocket.send(JSON.stringify({type:'account',accessToken:token})),handle);
      await page.waitForFunction(token=>window.rax.state().you.handle?.replace(/^@/,'')===token,handle);
    }
    await page.keyboard.down('KeyM');
    if(handle==='jeffrey') {
      await page.waitForFunction(()=>window.recordings.length===1 && window.talk.includes(true));
      await page.keyboard.up('KeyM');
      await page.evaluate(()=>window.rax.say('/voice on'));
      await page.waitForFunction(()=>window.rax.state().voice && window.talk.at(-1)===true);
      if (scenario==='signout') {
        await page.evaluate(()=>window.dispatchEvent(new StorageEvent('storage',{key:'session-aesthetic',oldValue:'previous account',newValue:null})));
      } else if (scenario==='revoke') {
        const member = [...app.rooms.values()].flatMap(r=>[...r.sessions.values()]).find(m=>m.micGrant);
        member.micAccount = null; // the handle stays on screen, the grant is withdrawn
        member.room.broadcast();
      } else {
        await page.evaluate(()=>window.worldSocket.close(4003,'test disconnect'));
      }
      await page.waitForFunction(()=>window.recordings.every(t=>t.readyState==='ended') && window.talk.at(-1)===false
        && !window.raxMicrophoneGrant() && !window.rax.state().voice, null, {timeout:5000});
      if (scenario==='revoke') {
        assert.equal(await page.evaluate(()=>window.rax.state().you.handle), 'jeffrey');
        await page.evaluate(()=>window.rax.say('/voice on'));
        assert.equal(await page.evaluate(()=>!!window.rax.state().voice), false);
        assert.equal(await page.evaluate(()=>window.recordings.every(t=>t.readyState==='ended')), true);
      }
    } else {
      await page.evaluate(()=>window.rax.say('/voice cloud'));
      assert.equal(await page.evaluate(()=>localStorage.getItem('rax:voice')),null);
      assert.deepEqual(await page.evaluate(()=>[window.recordings.length,window.talk.length,window.raxMicrophoneGrant()]),[0,0,null]);
    }
    await page.keyboard.up('KeyM'); await page.close();
  }
  console.log('Only verified Jeffrey opened the mic. Sign-out, grant revocation with the same handle, and disconnect stopped both capture and speech.');
} finally {await browser?.close();await app.close();await rm(dir,{recursive:true,force:true});}
