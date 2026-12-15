import { scrollCamera } from './camera-wheel.mjs';
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';

const dir = await mkdtemp(join(tmpdir(), 'rax-punch-'));
process.env.RAX_BOWL_WRIST = 'attached';
const app = createRaxServer({oneRoom:false, guests:true, stateDir:dir, listHandles:async () => []});
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  browser = await chromium.launch(existsSync('/Applications/Google Chrome.app') ? {channel:'chrome'} : {});
  const page = await browser.newPage({viewport:{width:800,height:600}});
  await page.addInitScript(() => {
    localStorage.setItem('rax-stats', '1');
    const pad = {connected:true, mapping:'standard', index:0, id:'Xbox Controller', axes:[0,0,0,0],
      buttons:Array.from({length:17}, () => ({value:0,pressed:false}))};
    window.padButton = (i, value) => { pad.buttons[i] = {value,pressed:value > .5}; };
    Object.defineProperty(navigator, 'getGamepads', {value:() => [pad]});
  });
  const errors = [];
  page.on('pageerror', e => errors.push(e.message));
  await page.goto('http://127.0.0.1:' + app.server.address().port + '/?room=studio&debug');
  await page.waitForFunction(() => window.raxDebug?.().alive);
  await page.evaluate(() => {
    window.drawn = [];
    function frame() {
      for (const h of document.querySelector('canvas')?.raxStats?.punchHands || []) if (h.spot) drawn.push({...h,zoom:raxDebug().fov});
      requestAnimationFrame(frame);
    }
    frame();
  });
  const match = app.rooms.get('studio').match;
  const squeeze = async (index, value) => page.evaluate(([i,v]) => padButton(i,v), [index,value]);
  for (const [index, side, firstPerson] of [[7,1,false]]) { // (RT only: LT no longer punches, 2026-12-06)
    if (!firstPerson) {
      await scrollCamera(page);
      await page.waitForFunction(() => raxDebug().third);
    }
    await squeeze(index, .45);
    await page.waitForTimeout(180);
    assert.equal(match.events.filter(e=>e.type==='punch' && e.hand===(side<0?'left':'right')).length,0);
    assert.ok((await page.evaluate(() => raxDebug().fov)) < 1.01);
    await squeeze(index, .95);
    await page.waitForFunction(([side,firstPerson]) => drawn.some(h => h.side===side && h.firstPerson===firstPerson &&
      Math.abs(h.spot.x)<1 && Math.abs(h.spot.y)<1), [side,firstPerson], {timeout:6500});
    await page.waitForTimeout(390);
    assert.equal(match.events.filter(e=>e.type==='punch' && e.hand===(side<0?'left':'right')).length,1);
    await squeeze(index, 0);
    await page.waitForTimeout(90);
  }
  assert.deepEqual(errors, []);
  console.log('RT punched once in third person and the hand appeared inside the viewport.');
} finally {
  await browser?.close();
  await app.close();
  await rm(dir, {recursive:true,force:true});
}
