// node rax/test/facecam-browser.mjs
// Exercise the actual Rax client, camera lifecycle and bitmap transfers.
// Use a canvas for the camera and a local worker for deterministic expressions.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { phoneInput } from './phone-input.mjs';
import WebSocket from 'ws';
import { createRaxServer } from '../server.mjs';
import { originQuery } from '../spectator-state.mjs';
import { validPose } from '../facecam-live.mjs';

const stateDir = await mkdtemp(join(tmpdir(),'rax-facecam-test-'));
const app = createRaxServer({stateDir, guests:true, oneRoom:true, listHandles:async()=>[],
  resolveHandleColors:async()=>null, verifyIdentity:async handle=>({handle,sub:'test:'+handle})});
const errors = [], downloads = [], looks = [];
let browser, watcher;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const origin = 'http://127.0.0.1:' + app.server.address().port;
  const channel = process.env.RAX_CHROME_CHANNEL;
  const gpu = channel && process.platform === 'linux' ? ['--enable-gpu','--use-angle=gl'] : ['--disable-webgl'];
  browser = await chromium.launch({channel, args:[...gpu,'--host-resolver-rules=MAP * ~NOTFOUND, EXCLUDE 127.0.0.1']});
  async function visit(phone, path) {
    const page = await browser.newPage(phone ? {viewport:{width:390,height:844},isMobile:true,...phoneInput}
      : {viewport:{width:960,height:600}});
    page.on('pageerror',e=>errors.push(e.message));
    page.on('request',req=>{
      if (/mediapipe|face_landmarker|pose_landmarker|vision_wasm/.test(req.url())) downloads.push(req.url());
    });
    await page.route('**/api/handle-colors*', route=>{
      const handle = new URL(route.request().url()).searchParams.get('handle');
      looks.push(handle);
      return route.fulfill({json:{colors:Array(handle.length+1).fill({r:48,g:128,b:255})}});
    });
    await page.route('**/facecam-worker.mjs*', r=>r.fulfill({contentType:'text/javascript',body:`
      import('./facecam-pose.mjs').then(({previewPose})=>{
        onmessage = ({data:{image,at}})=>{
          if (!(image instanceof ImageBitmap) || image.width !== 160) throw Error('missing frame');
          image.close();
          setTimeout(()=>postMessage({pose:previewPose(at)}),60);
        };
        postMessage({ready:true});
      });`}));
    await page.addInitScript(()=>{
      if (window !== top) return;
      window.acTOKEN = 'walker';
      window.RTCPeerConnection = undefined;
      const log = window.camTest = {requests:[],tracks:[],workers:0,frames:0,busy:0,queued:0,leaks:0,poses:[]};
      const send = WebSocket.prototype.send;
      WebSocket.prototype.send = function(data) {
        if (typeof data === 'string' && data.startsWith('{"type":"facecam-pose"')) log.poses.push(JSON.parse(data));
        else if (typeof data === 'string' && /facecam|gazeX|pucker|faceLandmarks|bodyRoll|shrug/i.test(data)) log.leaks++;
        return send.call(this,data);
      };
      window.Worker = class extends Worker {
        constructor(url,options) {
          super(url,options);
          if (!String(url).includes('facecam-worker')) return;
          log.workers++;
          this.addEventListener('message',({data})=>{
            if (data.pose) { log.frames++; log.busy--; }
          });
          const post = this.postMessage.bind(this);
          this.postMessage = (...args)=>{
            if (log.busy++) log.queued++;
            post(...args);
          };
          this.terminate = ()=>{ log.workers--; log.busy = 0; super.terminate(); };
        }
      };
      navigator.mediaDevices.getUserMedia = async options=>{
        log.requests.push(options);
        if (log.deny) throw new DOMException('blocked','NotAllowedError');
        if (log.defer) await new Promise(resolve=>{log.grant = resolve;});
        const canvas = document.createElement('canvas');
        canvas.width = 160;
        const ctx = canvas.getContext('2d');
        const stream = canvas.captureStream(30), track = stream.getVideoTracks()[0];
        log.tracks.push(track);
        const draw = ()=>{
          if (track.readyState === 'ended') return;
          ctx.fillRect(0,0,160,120);
          requestAnimationFrame(draw);
        };
        draw();
        return stream;
      };
    });
    await page.goto(origin+path+'?debug');
    await page.waitForFunction(()=>window.raxDebug?.().player && raxDebug().seat>=0 && !raxDebug().orbitMix);
    await page.evaluate(()=>document.getElementById('game').setAttribute('data-inspect-hud',''));
    return page;
  }
  async function checkSlot(page) {
    await page.waitForFunction(()=>document.getElementById('game').raxStats?.hudRegions?.some(r=>r.id==='facecam'));
    const {grid,hudRegions} = await page.evaluate(()=>{
      const {grid,hudRegions} = document.getElementById('game').raxStats;
      return {grid,hudRegions};
    });
    const b = hudRegions.find(r=>r.id==='facecam');
    assert.ok(b.x+b.w >= grid.width/2 && b.x+b.w <= grid.width && b.y >= grid.height*.45);
    assert.equal(b.y+b.h,grid.height);
    const button = await page.locator('#facecam-switch').boundingBox();
    const canvas = await page.locator('#game').boundingBox();
    assert.equal(Math.round(button.y+button.height),Math.round(canvas.y+canvas.height));
    for (const r of hudRegions.filter(r=>/^(portrait|profile-|handle|touch-|controls)/.test(r.id)))
      assert.ok(r.x+r.w<=b.x || b.x+b.w<=r.x || r.y+r.h<=b.y || b.y+b.h<=r.y, r.id);
  }
  async function checkStopped(page) {
    await page.waitForFunction(()=>camTest.tracks.every(t=>t.readyState==='ended') && !camTest.workers);
    assert.deepEqual(await page.evaluate(()=>[camTest.leaks,camTest.queued]),[0,0]);
    assert.ok(await page.evaluate(()=>camTest.requests.every(r=>r.audio===false && r.video.facingMode==='user')));
  }

  const page = await visit(false,'/~facecam:jeffrey');
  const button = page.locator('#facecam-switch');
  const command = async text=>{
    await page.keyboard.press('t');
    await page.keyboard.type(text);
    await page.keyboard.press('Enter');
  };
  await button.waitFor();
  await checkSlot(page);
  assert.ok(looks.includes('jeffrey'));
  assert.equal(await button.getAttribute('aria-label'),'Start facecam');
  assert.equal(await button.getAttribute('aria-keyshortcuts'),'K');
  const address = page.url();
  await page.keyboard.press('Escape');
  await page.keyboard.press('Shift+k');
  await page.keyboard.press('t');
  await page.keyboard.press('k');
  assert.equal(await page.evaluate(()=>JSON.parse(sessionStorage.getItem('rax-say-draft'))?.text),'k');
  await page.keyboard.press('Backspace');
  await page.keyboard.press('Escape');
  await page.evaluate(()=>document.dispatchEvent(new KeyboardEvent('keydown',{code:'KeyK',key:'k'})));
  assert.equal(page.url(),address);
  assert.ok(await page.evaluate(()=>raxDebug().sheetOpen && document.querySelector('iframe[name=rax-prompt]')?.inert));
  await button.evaluate(b=>b.click());
  await page.evaluate(()=>window.rax.say('/facecam on'));
  assert.deepEqual(await page.evaluate(()=>[camTest.requests.length,camTest.workers,camTest.leaks]),[0,0,0]);
  await page.evaluate(()=>{camTest.deny=true;});
  await button.click();
  await page.waitForFunction(()=>document.getElementById('facecam-status').textContent.includes('denied'));
  await checkStopped(page);
  await page.evaluate(()=>{camTest.deny=false; camTest.defer=true;});
  await button.click();
  await page.waitForFunction(()=>camTest.grant && document.getElementById('facecam-switch').ariaLabel==='Stop facecam');
  await button.click();
  await page.evaluate(()=>{camTest.defer=false; camTest.grant();});
  await page.waitForFunction(()=>camTest.tracks.length===1);
  await checkStopped(page);
  await page.keyboard.down('k');
  await page.keyboard.down('k');
  await page.keyboard.up('k');
  await page.waitForFunction(()=>camTest.frames>=2);
  // Some browsers consume Escape and only tell Rax that the mouse came
  // free. Neither path should put an empty local Prompt over the game.
  const entries = await page.evaluate(()=>history.length);
  await page.mouse.click(480,300);
  await page.waitForFunction(()=>document.pointerLockElement===document.getElementById('game'));
  await page.evaluate(()=>document.exitPointerLock());
  await page.waitForFunction(()=>!document.pointerLockElement);
  await page.waitForTimeout(180); // Include the delayed pointer-unlock check.
  assert.equal(page.url(),address);
  await page.keyboard.press('Escape');
  assert.equal(page.url(),address);
  assert.equal(await page.evaluate(()=>history.length),entries);
  assert.equal(await page.evaluate(()=>document.activeElement.id),'game');
  assert.ok(await page.evaluate(()=>raxDebug().sheetOpen && camTest.workers===1 && camTest.requests.length===3));
  await page.keyboard.press('k');
  await checkStopped(page);
  await command('/facecam on');
  await page.waitForFunction(()=>camTest.frames>=3 && camTest.workers===1);
  await checkSlot(page);
  await command('/facecam off');
  await checkStopped(page);
  await command('/facecam');
  await page.waitForFunction(()=>camTest.workers===1);
  await page.evaluate(()=>camTest.tracks.at(-1).dispatchEvent(new Event('ended')));
  await checkStopped(page);
  await command('/facecam');
  await page.waitForFunction(()=>camTest.workers===1);
  await page.evaluate(()=>window.dispatchEvent(new StorageEvent('storage',{key:'session-aesthetic',oldValue:'old'})));
  await checkStopped(page);
  await command('/facecam');
  await page.waitForFunction(()=>camTest.workers===1);
  await page.evaluate(()=>{
    Object.defineProperty(document,'hidden',{configurable:true,value:true});
    document.dispatchEvent(new Event('visibilitychange'));
    delete document.hidden;
    document.dispatchEvent(new Event('visibilitychange'));
  });
  await checkStopped(page);
  assert.ok(await button.isHidden());
  // Keep ordinary K, previews and remote commands private. An explicit
  // local command can share an existing capture without reopening it.
  assert.deepEqual(await page.evaluate(()=>camTest.poses),[]);
  const received = [];
  watcher = new WebSocket(origin.replace('http:','ws:')+'/play?'+originQuery+'&puppets=1');
  watcher.on('message',raw=>{
    const data = JSON.parse(raw);
    if (data.type === 'facecam-pose') received.push(data);
  });
  await once(watcher,'open');
  await page.evaluate(()=>window.rax.say('/facecam live'));
  await page.keyboard.press('k');
  await page.waitForFunction(()=>camTest.workers===1);
  const requests = await page.evaluate(()=>camTest.requests.length);
  await command('/facecam live');
  await page.waitForFunction(()=>camTest.poses.length>=3);
  assert.equal(await page.evaluate(()=>camTest.requests.length),requests);
  await command('/facecam on');
  await page.waitForFunction(()=>camTest.poses.at(-1)?.pose===null);
  const stopped = await page.evaluate(()=>camTest.poses.length);
  await page.waitForTimeout(400);
  assert.equal(await page.evaluate(()=>camTest.poses.length),stopped);
  assert.equal(await page.evaluate(()=>camTest.workers),1);
  assert.ok(received.length>=2);
  assert.ok(received.slice(0,-1).every(m=>m.handle==='walker' && validPose(m.pose)));
  assert.equal(received.at(-1).pose,null);
  await command('/facecam live');
  await page.waitForFunction(n=>camTest.poses.length>n,stopped);
  await page.keyboard.press('k');
  await checkStopped(page);
  await page.waitForFunction(()=>camTest.poses.at(-1)?.pose===null);
  assert.ok(await page.evaluate(()=>camTest.poses.every(p=>Object.keys(p).join(',')==='type,in,pose')));
  await page.keyboard.press('k');
  await page.waitForFunction(()=>camTest.workers===1);
  await page.waitForTimeout(450);
  assert.equal(await page.evaluate(()=>camTest.poses.at(-1).pose),null);
  await page.keyboard.press('k');
  await checkStopped(page);
  const beforeLive = await page.evaluate(()=>camTest.poses.length);
  await command('/facecam live');
  await page.waitForFunction(n=>camTest.poses.length>n,beforeLive);
  await page.evaluate(()=>camTest.tracks.at(-1).dispatchEvent(new Event('ended')));
  await checkStopped(page);
  await page.waitForFunction(()=>camTest.poses.at(-1)?.pose===null);

  // Only a local choice persists. A borrowed appearance isn't the account.
  const choice = 'rax:facecam:public:walker';
  const oldRequests = await page.evaluate(()=>camTest.requests.length);
  await page.evaluate(()=>window.rax.say('/facecam public'));
  assert.equal(await page.evaluate(key=>localStorage.getItem(key),choice),null);
  await command('/facecam public');
  assert.deepEqual(await page.evaluate(key=>[localStorage.getItem(key),
    localStorage.getItem('rax:facecam:public:jeffrey'),camTest.requests.length],choice),['1',null,oldRequests]);
  await command('/facecam preview');
  await page.waitForFunction(()=>document.getElementById('facecam-switch').ariaLabel==='Start live puppet');
  await page.goto(origin+'/?debug');
  await page.waitForFunction(()=>window.raxDebug?.().player && raxDebug().seat>=0 && !raxDebug().orbitMix);
  assert.equal(await page.evaluate(()=>camTest.requests.length),0);
  const beforeK = received.length;
  await page.keyboard.press('k');
  await page.waitForFunction(()=>camTest.poses.length>=3);
  await page.keyboard.press('k');
  await checkStopped(page);
  assert.equal(await page.evaluate(()=>camTest.poses.at(-1)?.pose),null);
  await page.keyboard.press('k');
  await page.waitForFunction(()=>camTest.poses.at(-1)?.pose);
  await command('/facecam private');
  await page.waitForFunction(()=>camTest.poses.at(-1)?.pose===null);
  const privateCount = await page.evaluate(()=>camTest.poses.length);
  await page.waitForTimeout(350);
  assert.deepEqual(await page.evaluate(key=>[localStorage.getItem(key),camTest.workers,camTest.poses.length],choice),
    [null,1,privateCount]);
  assert.ok(received.slice(beforeK).some(m=>m.handle==='walker' && validPose(m.pose)));
  assert.equal(received.at(-1).pose,null);
  await page.keyboard.press('k');
  await checkStopped(page);
  await page.keyboard.press('k');
  await page.waitForFunction(()=>camTest.workers===1);
  await page.waitForTimeout(350);
  assert.equal(await page.evaluate(()=>camTest.poses.length),privateCount);
  await command('/facecam public');
  await page.waitForFunction(()=>camTest.poses.length>0 && camTest.poses.at(-1).pose);
  // A same-origin sibling can revoke sharing without another keypress.
  await page.evaluate(key=>{
    const frame = document.createElement('iframe');
    frame.hidden = true;
    document.body.append(frame);
    frame.contentWindow.localStorage.removeItem(key);
    frame.remove();
  },choice);
  await checkStopped(page);
  assert.equal(await page.evaluate(()=>camTest.poses.at(-1)?.pose),null);
  await page.close();

  const phone = await visit(true,'/');
  assert.ok(await phone.locator('#facecam-switch').isHidden());
  async function tapCap(name) {
    await phone.waitForFunction(name=>raxDebug().touchButtons.some(b=>b.name===name),name);
    const b = await phone.evaluate(name=>raxDebug().touchButtons.find(b=>b.name===name),name);
    await phone.touchscreen.tap(b.x+b.w/2,b.y+b.h/2);
  }
  await tapCap('talk');
  await phone.waitForFunction(()=>document.activeElement?.tagName==='INPUT');
  await phone.keyboard.type('/facecam preview');
  await tapCap('send');
  await checkSlot(phone);
  assert.equal(await phone.evaluate(()=>camTest.requests.length),0);
  await phone.locator('#facecam-switch').tap();
  await phone.waitForFunction(()=>camTest.frames>=3);
  await checkSlot(phone);
  await phone.setViewportSize({width:320,height:568});
  await phone.waitForFunction(()=>document.getElementById('game').raxStats.grid.width===160);
  await checkSlot(phone);
  await phone.setViewportSize({width:844,height:390});
  await phone.waitForFunction(()=>document.getElementById('game').raxStats.grid.width>350);
  await checkSlot(phone);
  await phone.locator('#facecam-switch').tap();
  await checkStopped(phone);
  assert.deepEqual(downloads,[]);
  assert.deepEqual(errors,[]);
  console.log('Private preview, consent, public K, spectator sharing, cancellation, cleanup and touch layout passed.');
} finally {
  watcher?.terminate();
  await browser?.close();
  await app.close();
  await rm(stateDir,{recursive:true,force:true});
}
