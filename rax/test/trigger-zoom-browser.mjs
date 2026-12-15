import { scrollCamera } from './camera-wheel.mjs';
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';

const dir = await mkdtemp(join(tmpdir(), 'rax-trigger-zoom-'));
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
  const match = app.rooms.get('studio').match;
  const squeeze = async (index, value) => page.evaluate(([i,v]) => padButton(i,v), [index,value]);
  const scan = () => document.querySelector('#game').raxStats?.scanning;
  await squeeze(6, .5);
  await page.waitForFunction(() => raxDebug().fov > 1.65 && raxDebug().fov < 1.8);
  assert.equal(await page.evaluate(scan), false);
  await squeeze(6, 1);
  await page.waitForFunction(() => raxDebug().fov > 2.45);
  await squeeze(1, 1);
  await page.waitForFunction(() => raxDebug().fov < 1.01);
  await squeeze(1, 0);
  await squeeze(6, 0);
  await scrollCamera(page);
  await page.waitForFunction(() => raxDebug().third);
  await squeeze(6, 1);
  await page.waitForFunction(() => raxDebug().fov > 2.45 && document.querySelector('#game').raxStats?.scanning);
  assert.equal((await page.evaluate(() => raxDebug())).third, true);
  await squeeze(6, 0);
  await page.waitForFunction(() => raxDebug().fov < 1.01 && !document.querySelector('#game').raxStats.scanning);
  assert.equal(match.events.filter(e => e.type === 'punch').length, 0);
  await squeeze(7, 1);
  for (let i = 0; i < 100 && !match.events.some(e => e.type === 'punch'); i++)
    await new Promise(resolve => setTimeout(resolve, 50));
  assert.ok(match.events.some(e => e.type === 'punch' && e.hand === 'right'));
  assert.deepEqual(errors, []);
  console.log('Empty-hand trigger zoom, B cancel, third-person drone scan, release, and RT punch passed.');
} finally {
  await browser?.close();
  await app.close();
  await rm(dir, {recursive:true,force:true});
}
