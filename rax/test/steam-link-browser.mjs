// Local unsigned guest views. Never open the real Steam store from a test.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { chromium } from 'playwright';
import { phoneInput } from './phone-input.mjs';
import { createRaxServer } from '../server.mjs';

const app = createRaxServer({guests:false,oneRoom:true,listHandles:async()=>[],steamListed:async()=>false});
let browser;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const origin = 'http://127.0.0.1:'+app.server.address().port;
  for (const [mode,width,height] of [['web',1024,640],['touch',390,844],['launcher',960,540]]) {
    browser = await chromium.launch({channel:process.env.RAX_CHROME_CHANNEL || (existsSync('/Applications/Google Chrome.app')?'chrome':undefined),
      args:[process.env.RAX_CANVAS ? '--disable-webgl' : '--enable-unsafe-webgpu','--host-resolver-rules=MAP * ~NOTFOUND, EXCLUDE 127.0.0.1']});
    const page = await browser.newPage({viewport:{width,height},...(mode==='touch' && phoneInput),isMobile:mode==='touch'});
    if (process.env.RAX_CANVAS) await page.addInitScript(() => Object.defineProperty(navigator,'gpu',{value:undefined}));
    const ctx = page.context();
    const errors = [];
    page.on('pageerror',e=>errors.push(e.message));
    page.setDefaultTimeout(13000);
    if (mode==='launcher') await page.addInitScript(()=>Object.assign(window,{raxSteam:true,raxConsole:true}));
    await ctx.route('https://rax.ac/steam',route=>route.fulfill({status:200,body:'raX Steam',contentType:'text/plain'}));
    await page.goto(origin+'/?debug&grain=0');
    await page.waitForFunction(()=>window.raxDebug?.().watchOnly && raxDebug().guestCodeReady);
    const link = page.locator('#steam-link');
    assert.ok(await page.locator('#steam-switch').isHidden());
    if (mode==='launcher') {
      await page.evaluate(()=>raxStatsPanel(true));
      await page.waitForFunction(()=>document.querySelector('#game').raxStats.hudRegions?.some(r=>r.id==='pair'));
      assert.ok(await link.isHidden());
      await page.keyboard.press('x');
      assert.ok(await page.locator('#steam-switch').isHidden());
      assert.match(await page.locator('#game').getAttribute('aria-label'), /log in/);
    } else {
      await link.waitFor();
      assert.equal(await link.getAttribute('href'),'https://rax.ac/steam');
      const box = await link.boundingBox();
      assert.ok(box.x>=0 && box.y>=0 && box.x+box.width<=width && box.y+box.height<=height);
      assert.ok(box.width>=44 && box.height>=44 && box.width===box.height,'a square tap target for the logo');
      assert.ok(box.x>width*.8 && box.y>height*.8);
      if (mode==='touch') {
        const eye = await page.evaluate(()=>raxDebug().touchButtons.find(b=>b.name==='hop'));
        assert.ok(eye && eye.y + eye.h < box.y,'the camera button clears the Steam link');
      }
      const capture = process.env.RAX_TITLE_CAPTURE;
      if (capture) await page.screenshot({path:capture+mode+'-link.png'});
      const popup = ctx.waitForEvent('page',{timeout:6000});
      if (mode === 'touch') await link.tap();
      else { await link.focus(); await page.keyboard.press('Enter'); }
      const target = await popup;
      await target.waitForLoadState();
      assert.equal(target.url(),'https://rax.ac/steam');
      assert.equal(await target.evaluate(()=>window.opener),null);
      assert.equal(await page.evaluate(()=>raxDebug().watchOnly),true);
      assert.ok(await link.isVisible());
      assert.equal(ctx.pages().length,2);
      await page.bringToFront();
      await page.keyboard.press('Escape');
      await link.waitFor({state:'hidden'});
    }
    assert.deepEqual(errors,[]);
    console.log('Steam title passed',mode);
    await browser.close();
    browser = null;
  }
} finally { await browser?.close(); await app.close(); }
