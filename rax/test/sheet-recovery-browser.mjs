import assert from 'node:assert/strict';
import { once } from 'node:events';
import { readFile } from 'node:fs/promises';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { STAGE, SKY_ENTRY_PITCH } from '../world.mjs';
const app = createRaxServer({ guests: true, prefix: '/rax' });
await app.ready; app.server.listen(0, '127.0.0.1'); await once(app.server, 'listening');
const base = `http://127.0.0.1:${app.server.address().port}`;
const browser = await chromium.launch({ args:['--enable-unsafe-webgpu'], headless: true });
async function expectScreen(member, view) {
  const stop = AbortSignal.timeout(5000);
  while ((member.acView ?? null) !== view) {
    stop.throwIfAborted();
    await new Promise(resolve => setTimeout(resolve, 25));
  }
  assert.ok(member.seat >= 0 && member.room.sessions.get(member.ws) === member, 'same live player');
}
try {
  const errors = [];
  const entries=[], peeks=[];
  async function newGuest() {
    const page = await browser.newPage({ viewport: { width: 465, height: 390 } });
    page.on('websocket',ws=>{
      const url=new URL(ws.url());
      if(url.pathname.endsWith('/play') && url.searchParams.get('entry')==='sky') entries.push(url.pathname);
    });
    page.on('pageerror', e => { errors.push(e.message); console.error(e.message); });
    await page.route('**/rax/rax-corner.mjs', async route=>route.fulfill({contentType:'text/javascript',
      body:await readFile(new URL('../../system/public/aesthetic.computer/lib/rax-corner.mjs',import.meta.url),'utf8')}));
    const clock = await readFile(new URL('../../system/public/aesthetic.computer/lib/frame-clock.mjs', import.meta.url), 'utf8');
    await page.route('**/frame-clock.mjs', route => route.fulfill({ contentType: 'text/javascript', body: clock }));
    const sheet = await readFile(new URL('../../system/public/aesthetic.computer/lib/rax-sheet.mjs', import.meta.url), 'utf8');
    await page.route('**/sheet.mjs', route => route.fulfill({ contentType: 'text/javascript', body: sheet.replace('embed=prompt','embed=prompt&debug') }));
    return page;
  }
  let page = await newGuest();
  // The same raw FF1 pad is visible to the prompt and its same-origin Rax frame.
  await page.addInitScript(() => {
    if (window === top) window.ff1Pad = {
      id: '8BitDo Ultimate 2 Wireless (Vendor: 2dc8 Product: 6012)', index: 0, connected: true, mapping: '',
      axes: [0, 0, 0, 0, -1, -1, 0, 0],
      buttons: Array.from({ length: 24 }, () => ({ pressed: false, value: 0 })),
    };
    Object.defineProperty(navigator, 'getGamepads', { value: () => { if (window===top) window.pollCount=(window.pollCount||0)+1; return [top.ff1Pad]; } });
  });
  const start = pressed => page.evaluate(pressed => {
    window.pollCount=0;
    top.ff1Pad.buttons[11] = { pressed, value: Number(pressed) };
  }, pressed);
  page.on('request', req=>{
    if(new URL(req.url()).pathname.endsWith('/room')) peeks.push(req.url());
  });
  // Hold both ways the first live picture can reach the prompt. A WebGPU
  // preview can otherwise uncover the world before the first room message.
  await page.addInitScript(() => {
    if (window === top) {
      let preview;
      const hold = event => {
        if (event.data?.type !== 'rax:sheet:wires') return;
        event.stopImmediatePropagation();
        preview = event;
      };
      addEventListener('message', hold);
      window.releasePreview = () => {
        removeEventListener('message', hold);
        if (preview) dispatchEvent(preview);
      };
      return;
    }
    if (!location.search.includes('embed=prompt')) return;
    window.WebSocket = class extends WebSocket {
      constructor(...args) {
        super(...args);
        if (!new URL(this.url).pathname.endsWith('/play') || top.releaseRoom) return;
        const held = [];
        const hold = event => { event.stopImmediatePropagation(); held.push(event); };
        this.addEventListener('message', hold);
        top.releaseRoom = () => {
          top.releasePreview();
          this.removeEventListener('message', hold);
          for (const event of held) this.dispatchEvent(event);
        };
      }
    };
  });
  await page.route('**/host', route => route.fulfill({ contentType: 'text/html', body: `<!doctype html>
    <div id="aesthetic-computer">prompt</div><script type="module">
    import {raxSheet} from '/rax/sheet.mjs';
    window.acFrameGrid={left:0,top:0,pixel:3,width:155,height:130};
    import {frameClock} from '/frame-clock.mjs';
    window.acFrameClock=frameClock();
    window.sheet=raxSheet;window.pauses=0;window.resumes=0;window.paints=0;
    window.acPAUSE=()=>{window.__acLoopPaused=true;window.pauses++};
    window.acRESUME=()=>{window.__acLoopPaused=false;window.resumes++};
    window.acMeterPaint=()=>window.paints++;
    addEventListener('popstate', e=>window.acRaxSheet.popstate(e));
    window.guestMessages=[];
    addEventListener('message', e=>{if(e.data?.type==='rax:sheet:hello')window.guestMessages.push(e.data)});
    // Track capturing listeners installed on the long-lived prompt by its guest.
    const wake = ['pointermove', 'pointerdown', 'wheel', 'touchstart'].map(type => [type, new Set()]);
    window.wakeCounts = () => wake.map(([,listeners]) => listeners.size);
    for (const method of ['addEventListener', 'removeEventListener']) {
      const original = window[method];
      window[method] = function(type, listener, options) {
        if ((options === true || options?.capture) && !(listener instanceof Function)) {
          const listeners = wake.find(([name]) => name === type)?.[1];
          listeners?.[method === 'addEventListener' ? 'add' : 'delete'](listener);
        }
        return original.apply(this, arguments);
      };
    }
    raxSheet({action:'warm'});
    </script>` }));
  await page.goto(base + '/host');
  await page.waitForFunction(() => window.guestMessages?.length === 1);
  await page.waitForFunction(() => wakeCounts().every(n => n === 1));
  const raxCap = () => window.acFrameClock.report().members.find(m => m.name === 'rax')?.fps;
  await page.waitForFunction(() => window.acFrameClock.report().members.some(m => m.name === 'rax'));
  assert.equal(await page.evaluate(raxCap), 0, 'the visible prompt follows every display frame');
  await page.evaluate(() => window.acFrameClock.cap('rax', 90));
  await start(true);
  await page.waitForFunction(()=>window.pollCount>=2 && document.hasFocus());
  await start(false);
  await page.waitForFunction(() => window.releaseRoom && window.acRaxSheet.up);
  await page.waitForTimeout(550);
  assert.equal(await page.evaluate(() => acRaxSheet.cornerWeight),1,'stay folded without a live picture');
  assert.deepEqual(peeks,[],'no static room preview before Origin');
  const frame = page.frames().find(f => f.url().includes('embed=prompt'));
  await frame.evaluate(() => { window.raxCamLog = []; top.releaseRoom(); });
  await frame.waitForFunction(() => {
    const d = window.raxDebug();
    return d.tick != null && d.orbitMix > 0 && d.orbitMix < 1;
  });
  assert.equal(await frame.evaluate(() => window.raxDebug().room), STAGE);
  await page.waitForFunction(() => document.querySelector('iframe').style.zIndex === '1000');
  const heights = await frame.evaluate(() => {
    const y = window.raxCamLog.map(row=>row[5]).filter(Number.isFinite);
    delete window.raxCamLog;
    return y;
  });
  console.log('Hosted camera heights', heights.map(Math.round));
  assert.ok(heights.every((y,i) => !i || y - heights[i-1] < 5), 'no jump from ground to sky at handoff');
  assert.ok(heights[0] - heights.at(-1) > 10, 'camera descends with the paper');
  console.log('Opened');
  const connected = () => frame.waitForFunction(() => document.querySelector('canvas')?.raxStats?.connection?.samples >= 1);
  await connected();
  assert.equal(entries.length,1,'one fresh drop as the host uncovers the game');
  console.log('Connected');
  const before = await page.evaluate(() => paints);
  const clients = app.rooms.get(STAGE).clients;
  const oldSockets = new Set(clients.keys());
  for (const ws of oldSockets) ws.terminate();
  // Releases that reconnect in place still need coverage of a guest reload.
  const reconnectTimeout = AbortSignal.timeout(15000);
  while (!Array.from(app.rooms.get(STAGE)?.clients.keys() || []).some(ws => !oldSockets.has(ws))) {
    reconnectTimeout.throwIfAborted();
    await new Promise(resolve => setTimeout(resolve, 50));
  }
  if (await page.evaluate(() => guestMessages.length === 1)) await frame.evaluate(() => location.reload());
  await page.waitForFunction(() => guestMessages.length >= 2, {}, { timeout: 15000 });
  await connected();
  await frame.waitForFunction(() => document.querySelector('canvas')?.raxStats?.bare === false);
  assert.equal(await frame.evaluate(() => document.querySelector('canvas').raxStats.bare), false, 'reloaded guest restores its HUD');
  assert.ok(await page.evaluate(n => paints > n + 10, before), 'native meter follows the new document');
  assert.deepEqual(await page.evaluate(() => wakeCounts()), [1,1,1,1], 'only the live guest listens on the prompt');
  assert.equal(await page.evaluate(() => document.querySelector('iframe').style.zIndex), '1000');
  await start(true);
  await page.waitForFunction(() => !window.acRaxSheet.up && !window.__acLoopPaused && document.getElementById('aesthetic-computer').style.opacity === '0.76');
  await start(false);
  await page.waitForTimeout(120);
  assert.equal(await page.evaluate(() => window.acRaxSheet.up), false, 'the return release stays on the prompt');
  assert.equal(await page.evaluate(() => resumes), 1, 'prompt resumes once');
  // Re-enter after returning home; previous meter callbacks must not multiply.
  await page.evaluate(() => sheet({ action: 'show' }));
  await page.waitForFunction(() => document.querySelector('iframe').style.zIndex === '1000');
  await connected();
  assert.equal(await page.evaluate(() => pauses), 2);
  assert.equal(entries.length,2,'return from Prompt preserves the existing body after a page reload');
  await frame.waitForFunction(()=>window.rax.state().connected);
  const live = [...app.rooms.get(STAGE).clients.keys()];
  const chart=()=>document.querySelector('#game').raxStats.hudRegions?.find(r=>r.id==='debug-chart');
  await frame.evaluate(()=>document.dispatchEvent(new KeyboardEvent('keydown',{code:'Backquote',key:'`',bubbles:true})));
  await frame.waitForFunction(chart);
  const playChart=await frame.evaluate(chart);
  await frame.evaluate(()=>document.dispatchEvent(new KeyboardEvent('keydown',{code:'Escape',key:'Escape',bubbles:true})));
  await page.waitForFunction(()=>!window.acRaxSheet.up && !window.__acLoopPaused);
  assert.equal(await page.evaluate(()=>document.querySelector('iframe').style.clipPath),'');
  await frame.waitForFunction(()=>document.querySelector('canvas').raxStats.bare);
  await page.waitForFunction(()=>window.acRaxSheet.profiling && document.getElementById('aesthetic-computer').style.clipPath);
  assert.equal(await page.evaluate(raxCap), 90, 'reloading the guest and returning to the prompt preserve an explicit cap');
  const paperChart=await frame.evaluate(chart);
  assert.deepEqual([paperChart.x,paperChart.y],[playChart.x,playChart.y]);
  await page.evaluate(()=>acRaxSheet.toggleProfiler());
  await page.waitForFunction(()=>!document.getElementById('aesthetic-computer').style.clipPath);
  assert.equal(await frame.evaluate(chart),undefined);
  assert.ok(live.length && live.every(ws=>app.rooms.get(STAGE).clients.has(ws)),'no socket closed on Escape');
  const hosted = [...app.rooms.get(STAGE).sessions.values()].find(m=>m.seat>=0);
  await expectScreen(hosted, 'prompt');
  await page.evaluate(()=>acRaxSheet.offstage(true));
  await expectScreen(hosted, 'piece');
  assert.equal(await page.locator('iframe[title="rax"]').isVisible(), false);
  await page.evaluate(()=>acRaxSheet.offstage(false));
  await expectScreen(hosted, 'prompt');
  await page.evaluate(()=>sheet({action:'show'}));
  await expectScreen(hosted, null);
  // The standalone case needs a fresh sky drop. Reusing the hosted
  // guest can restore its saved camera when the server recognizes it.
  await page.close();
  page = await newGuest();
  await page.route(/\/prompt:noglaze(\?[^/]*)?$/,route=>route.fulfill({contentType:'text/html',body:`<!doctype html>
    <input><script type="module">
    import {raxSheet} from '/rax/sheet.mjs';
    window.sheet=raxSheet;
    window.acFrameGrid={left:0,top:0,pixel:2,width:233,height:195};
    raxSheet({action:'warm'});
    </script>`}));
  console.log('Hosted passed');
  await page.addInitScript(()=>{
    window.entrySamples=[];
    requestAnimationFrame(function sample(){
      const d=window.raxDebug?.();
      if(d?.player && d.origin && window.entrySamples.length<120) {
        const {x,y,z}=d.player,eye=d.origin;
        window.entrySamples.push({y,eye:eye.y,offset:Math.hypot(x-eye.x,z-eye.z),orbit:d.orbitMix,third:d.third,pitch:d.pitch});
      }
      if(window.entrySamples.length<120) requestAnimationFrame(sample);
    });
  });
  await page.goto(base+'/rax/?debug');
  await page.waitForFunction(()=>window.rax?.state()?.connected && window.raxDebug?.()?.orbitMix===0);
  await page.waitForFunction(()=>window.entrySamples?.length && window.entrySamples.at(-1).y<2);
  const frames=await page.evaluate(()=>window.entrySamples);
  console.log('First and last entry frames',frames[0],frames.at(-1));
  assert.ok(frames[0].y>10 && frames[0].eye>10,'start in the sky');
  assert.equal(frames[0].pitch,SKY_ENTRY_PITCH);
  assert.ok(frames.every(f=>f.third && !f.orbit && Math.hypot(f.offset,f.eye-f.y)>1),
    'the kite follows the body from the first frame of the drop');
  await page.waitForFunction(()=>raxDebug().pitch > -20 && raxDebug().third && raxDebug().deviceProgress===1);
  const drops=entries.length;
  await page.mouse.click(220,180);
  await page.waitForFunction(()=>window.raxDebug().locked && window.raxDebug().audible);
  await page.keyboard.press('Escape');
  await page.waitForFunction(()=>window.raxDebug().blueprint);
  const prompt=page.frameLocator('iframe[title="Prompt"]');
  await prompt.locator('input').fill('ink');
  const direct = [...app.rooms.get(STAGE).sessions.values()].find(m=>m.seat>=0);
  await expectScreen(direct, 'prompt');
  await prompt.locator('input').evaluate(el=>el.ownerDocument.defaultView.acRaxSheet.offstage(true));
  await expectScreen(direct, 'piece');
  await prompt.locator('input').evaluate(el=>el.ownerDocument.defaultView.acRaxSheet.offstage(false));
  await expectScreen(direct, 'prompt');
  await prompt.locator('input').evaluate(el=>el.ownerDocument.defaultView.acRaxSheet.toggleProfiler());
  await page.waitForFunction(chart);
  assert.equal(await page.evaluate(()=>document.querySelector('#game').raxStats.grid.height),195);
  await page.waitForTimeout(650);
  assert.equal(await page.evaluate(()=>window.raxDebug().audible && window.rax.state().connected),true);
  // A nearby Bell Garden can also have its sandbox open beside Prompt.
  const cartridges = await page.locator('iframe[sandbox="allow-scripts"][srcdoc][title="Bell garden"]').count();
  assert.equal(page.frames().length, 2 + cartridges, 'no recursive world');
  await prompt.locator('input').evaluate(el=>el.ownerDocument.defaultView.sheet({action:'show'}));
  await page.waitForFunction(()=>window.raxDebug().sheetOpen && !window.raxDebug().blueprint);
  await expectScreen(direct, null);
  assert.equal(await page.locator('iframe[title="Prompt"]').evaluate(f=>f.contentWindow.innerWidth),465,'paused Prompt keeps its viewport');
  assert.equal(entries.length,drops,'a live Prompt return does not spawn again');
  assert.deepEqual(errors, []);
  console.log('Sheet recovery passed: relay disconnect, guest reload, HUD, native meter, prompt resume and re-entry.');
} finally { await browser.close(); await app.close(); }
