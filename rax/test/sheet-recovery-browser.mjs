import assert from 'node:assert/strict';
import { once } from 'node:events';
import { readFile } from 'node:fs/promises';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { STAGE } from '../world.mjs';
const app = createRaxServer({ guests: true, prefix: '/rax' });
await app.ready; app.server.listen(0, '127.0.0.1'); await once(app.server, 'listening');
const base = `http://127.0.0.1:${app.server.address().port}`;
const browser = await chromium.launch({ args:['--enable-unsafe-webgpu'], headless: true });
try {
  const page = await browser.newPage({ viewport: { width: 465, height: 390 } });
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
  const errors = [];
  page.on('pageerror', e => { errors.push(e.message); console.error(e.message); });
  await page.route('**/rax/rax-corner.mjs', async route=>route.fulfill({contentType:'text/javascript',
    body:await readFile(new URL('../../system/public/aesthetic.computer/lib/rax-corner.mjs',import.meta.url),'utf8')}));
  const sheet = await readFile(new URL('../../system/public/aesthetic.computer/lib/rax-sheet.mjs', import.meta.url), 'utf8');
  await page.route('**/sheet.mjs', route => route.fulfill({ contentType: 'text/javascript', body: sheet }));
  await page.route('**/host', route => route.fulfill({ contentType: 'text/html', body: `<!doctype html>
    <div id="aesthetic-computer">prompt</div><script type="module">
    import {raxSheet} from '/rax/sheet.mjs';
    window.acFrameGrid={left:0,top:0,pixel:3,width:155,height:130};
    window.sheet=raxSheet;window.pauses=0;window.resumes=0;window.paints=0;
    window.acPAUSE=()=>{window.__acLoopPaused=true;window.pauses++};
    window.acRESUME=()=>{window.__acLoopPaused=false;window.resumes++};
    window.acMeterPaint=()=>window.paints++;
    addEventListener('popstate', e=>window.acRaxSheet.popstate(e));
    window.guestMessages=[];
    addEventListener('message', e=>{if(e.data?.type==='rax:sheet:hello')window.guestMessages.push(e.data)});
    raxSheet({action:'warm'});
    </script>` }));
  await page.goto(base + '/host');
  await page.waitForFunction(() => window.guestMessages?.length === 1);
  await start(true);
  await page.waitForFunction(()=>window.pollCount>=2 && document.hasFocus());
  await start(false);
  await page.waitForFunction(() => document.querySelector('iframe').style.zIndex === '1000');
  console.log('Opened');
  const frame = page.frames().find(f => f.url().includes('embed=prompt'));
  const connected = () => frame.waitForFunction(() => document.querySelector('canvas')?.raxStats?.connection?.samples >= 1);
  await connected();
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
  await frame.waitForFunction(()=>window.rax.state().connected);
  const live = [...app.rooms.get(STAGE).clients.keys()];
  await frame.evaluate(()=>document.dispatchEvent(new KeyboardEvent('keydown',{code:'Escape',key:'Escape',bubbles:true})));
  await page.waitForFunction(()=>!window.acRaxSheet.up && !window.__acLoopPaused);
  assert.equal(await page.evaluate(()=>document.querySelector('iframe').style.clipPath),'');
  await frame.waitForFunction(()=>document.querySelector('canvas').raxStats.bare);
  assert.ok(live.length && live.every(ws=>app.rooms.get(STAGE).clients.has(ws)),'no socket closed on Escape');
  await page.route('**/prompt',route=>route.fulfill({contentType:'text/html',body:`<!doctype html>
    <input><script type="module">
    import {raxSheet} from '/rax/sheet.mjs';
    window.sheet=raxSheet;
    raxSheet({action:'warm'});
    </script>`}));
  console.log('Hosted passed');
  await page.goto(base+'/rax/?debug');
  await page.waitForFunction(()=>window.rax?.state()?.connected && window.raxDebug?.()?.orbitMix===0);
  await page.mouse.click(220,180);
  await page.waitForFunction(()=>window.raxDebug().locked && window.raxDebug().audible);
  await page.keyboard.press('Escape');
  await page.waitForFunction(()=>window.raxDebug().blueprint);
  const prompt=page.frameLocator('iframe[title="Prompt"]');
  await prompt.locator('input').fill('ink');
  await page.waitForTimeout(650);
  assert.equal(await page.evaluate(()=>window.raxDebug().audible && window.rax.state().connected),true);
  assert.equal(page.frames().length,2,'no recursive world');
  await prompt.locator('input').evaluate(el=>el.ownerDocument.defaultView.sheet({action:'show'}));
  await page.waitForFunction(()=>window.raxDebug().sheetOpen && !window.raxDebug().blueprint);
  assert.deepEqual(errors, []);
  console.log('Sheet recovery passed: relay disconnect, guest reload, HUD, native meter, prompt resume and re-entry.');
} finally { await browser.close(); await app.close(); }
