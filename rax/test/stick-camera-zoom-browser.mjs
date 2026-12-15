import { scrollCamera } from './camera-wheel.mjs';
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { STAGE } from '../world.mjs';

const dir = await mkdtemp(join(tmpdir(), 'rax-stick-zoom-'));
process.env.RAX_BOWL_WRIST = 'attached';
const app = createRaxServer({guests:true, stateDir:dir, listHandles:async () => []});
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  browser = await chromium.launch(existsSync('/Applications/Google Chrome.app') ? {channel:'chrome'} : {});
  const page = await browser.newPage({viewport:{width:740,height:540}});
  const errors = [];
  page.on('pageerror', e => errors.push(e.message));
  page.setDefaultTimeout(9000);
  await page.addInitScript(() => {
    localStorage.setItem('rax-boom', '2');
    const pad = window.testPad = {connected:true, mapping:'standard', index:0, id:'Xbox Controller', axes:[0,0,0,0],
      buttons:Array.from({length:17}, () => ({value:0,pressed:false}))};
    Object.defineProperty(navigator, 'getGamepads', {value:() => [pad]});
  });
  await page.goto('http://127.0.0.1:' + app.server.address().port + '/?debug');
  await page.waitForFunction(() => window.raxDebug?.().alive);
  const set = async (held, y, walk = 0) => page.evaluate(([held,y,walk]) => {
    testPad.buttons[10] = {value:Number(held), pressed:held};
    testPad.axes[3] = y;
    testPad.axes[1] = walk;
  }, [held,y,walk]);
  const data = () => page.evaluate(() => raxDebug());
  if (!(await data()).third) await scrollCamera(page);
  await set(true,-1);
  await page.waitForFunction(() => !raxDebug().third);
  await page.waitForTimeout(520);
  assert.equal((await data()).fov,1,'empty hands stop at the eye');
  // The same held stick continues into ADS once its player actually owns a gun.
  const match = app.rooms.get(STAGE).match, seat = (await data()).seat;
  const gun = [...match.items.values()].find(it=>it.kind==='shoot');
  gun.holder=seat;
  await page.waitForFunction(() => raxDebug().fov > 2.25);
  await set(false,0,-.45);
  await page.waitForTimeout(160);
  assert.equal((await data()).sprinting,false,'releasing a drag does not latch sprint');
  assert.ok((await data()).fov>2.25,'the chosen zoom stays after release');
  await set(true,1);
  await page.waitForFunction(() => !raxDebug().third && raxDebug().fov < 1.30);
  await page.waitForFunction(() => raxDebug().third && raxDebug().boomLength > .95);
  await set(false,0);
  await page.waitForTimeout(140);
  const stayed = (await data()).boomLength;
  assert.ok(stayed < 1.9, 'release does not step the boom out to the next tap distance');
  await set(true,0);
  await page.waitForTimeout(100);
  await set(false,0);
  await page.waitForFunction(() => raxDebug().boomLength === 2);
  await page.keyboard.press('Tab');
  await page.waitForFunction(() => raxDebug().wristOpen);
  await set(true,-1);
  await page.waitForTimeout(750);
  assert.equal((await data()).boomLength, 2);
  assert.equal((await data()).third, true);
  await set(false,0);
  await page.keyboard.press('Escape');
  await page.waitForFunction(() => !raxDebug().wristOpen);
  await scrollCamera(page, false);
  await page.waitForFunction(() => !raxDebug().third);
  await set(true,0,-.45);
  await page.waitForTimeout(120);
  await set(false,0,-.45);
  await page.waitForFunction(() => raxDebug().sprinting);
  assert.deepEqual(errors, []);
  console.log('L3 + right stick crossed the eye in both directions, held gun ADS, stopped at 1× unarmed, preserved tap sprint/distance and left the wrist camera alone.');
} finally {
  await browser?.close();
  await app.close();
  await rm(dir,{recursive:true,force:true});
}
