// node rax/test/roz-wallpaper-browser.mjs
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { mkdtemp, rm } from 'node:fs/promises';
import { join } from 'node:path';
import { tmpdir } from 'node:os';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';

const dir = await mkdtemp(join(tmpdir(),'rax-roz-'));
const app = createRaxServer({stateDir:dir, listHandles:async()=>[]});
let browser;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const origin = 'http://127.0.0.1:' + app.server.address().port;
  browser = await chromium.launch(existsSync('/Applications/Google Chrome.app') ? {channel:'chrome'} : {});
  const page = await browser.newPage();
  await page.route(origin+'/',route=>route.fulfill({contentType:'text/html',body:'<title>Instrument wallpaper</title>'}));
  await page.route('**/kidlisp-source?*', route => route.abort());
  await page.route('**/api/store-kidlisp?*', route => route.abort());
  await page.goto(origin);
  const storeRequests = [];
  page.on('request', req=>{ if (req.url().includes('kidlisp-source') || req.url().includes('store-kidlisp')) storeRequests.push(req.url()); });
  await page.evaluate(async()=>{
    const {paintRozWallpaper} = await import('/roz-wallpaper.mjs');
    window.instrument = {width:64,height:48,pixels:new Uint8ClampedArray(64*48*4)};
    window.drawRoz = paintRozWallpaper;
    paintRozWallpaper(window.instrument,0);
  });
  await page.waitForFunction(()=>{
    window.drawRoz(window.instrument,performance.now());
    const pix = window.instrument.pixels;
    return new Set(pix.filter((_,i)=>i%4===0)).size >= 3;
  },null,{timeout:8000});
  const activity = await page.evaluate(()=>{
    const screen = window.instrument, seen = new Set();
    let peak = 0;
    for (let step=0;step<20;step++) {
      window.drawRoz(screen,performance.now()+step*170);
      let hash = 0;
      for (let i=0;i<screen.pixels.length;i++) if (i%4!==3) {
        hash = (Math.imul(31,hash)+screen.pixels[i]) >>> 0;
        peak = Math.max(peak,screen.pixels[i]);
      }
      seen.add(hash);
    }
    return {frames:seen.size, peak};
  });
  assert(activity.frames>=3 && activity.peak<64, JSON.stringify(activity));
  assert.deepEqual(storeRequests,[]);
  console.log('Real KidLisp generated '+activity.frames+' distinct muted wallpaper frames with the store offline.');
} finally {
  await browser?.close();
  await app.close();
  await rm(dir,{recursive:true,force:true});
}
