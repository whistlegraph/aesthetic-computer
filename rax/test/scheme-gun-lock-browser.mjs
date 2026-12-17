import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { STAGE, CFG } from '../world.mjs';

const stateDir = await mkdtemp(join(tmpdir(), 'rax-lock-'));
const app = createRaxServer({stateDir, guests:true, listHandles:async () => []});
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  browser = await chromium.launch({channel:'chrome'});
  const page = await browser.newPage({viewport:{width:560,height:360}});
  page.setDefaultTimeout(15000);
  await page.addInitScript(() => {
    const get = KeyboardEvent.prototype.getModifierState;
    KeyboardEvent.prototype.getModifierState = function(key) {
      return key === 'CapsLock' ? !!window.testCaps : get.call(this,key);
    };
  });
  await page.goto('http://127.0.0.1:' + app.server.address().port + '/?debug');
  await page.waitForFunction(() => window.raxDebug?.().player);
  const seat = await page.evaluate(() => raxDebug().seat);
  const match = app.rooms.get(STAGE).match;
  match.setStageScheme('flying-heads');
  match.openingWaveAt = match.tick + 60000;
  const gun = [...match.items.values()].find(it => it.stageSlot === seat && !it.awayUntil);
  const rider = match.seats[seat].player;
  Object.assign(rider,{x:gun.x, z:gun.z, y:gun.shelf+CFG.eyeHeight,vx:0,vy:0,vz:0});
  gun.cool[seat] = match.tick + 60000;
  rider.life++;
  // Keep the lid open until the active client has observed it across snapshots.
  const step = match.stepItems.bind(match);
  let presenting = true;
  match.stepItems = function() {
    if (presenting) gun.rackAt = this.tick - 1;
    step();
  };
  await page.waitForFunction(() => raxDebug().stageScheme === 'flying-heads');
  await page.evaluate(() => { window.testCaps = true; });
  await page.keyboard.press('CapsLock');
  await page.waitForFunction(() => raxDebug().keyboardLockEnabled);
  assert.notEqual(await page.evaluate(() => raxDebug().lock),gun.id);
  presenting = false;
  await page.waitForFunction(id => raxDebug().lock === id, gun.id);
  assert.equal(gun.rackAt,null);
  // Keep the two targets stationary while the browser steps through the HUD.
  match.stepHeads = () => {};
  const head = {...match.skyArrival(), x:gun.x, y:rider.y+.4, z:gun.z+6,
    speed:0, pace:0, born:match.tick-120, yaw:180, kind:'head'};
  match.heads.push(head);
  await page.waitForFunction(id => raxDebug().lock === id,'head:'+head.id);
  const second = {...head, id:match.skyArrival().id, x:head.x+2};
  match.heads.push(second);
  await page.evaluate(() => window.raxStatsPanel(true));
  await page.waitForFunction(() => document.querySelector('#game').raxStats.hudRegions?.some(r => r.id === 'target-navigation'));
  await page.keyboard.press(']');
  await page.waitForFunction(id => raxDebug().lock === id,'head:'+second.id);
  await page.keyboard.press('[');
  await page.waitForFunction(id => raxDebug().lock === id,'head:'+head.id);
  gun.holder = seat;
  gun.ammo = 0;
  await page.waitForFunction(id => raxDebug().holding === id,gun.id);
  match.useItem(match.seats[seat],{use:true,lock:'head:'+head.id});
  await page.waitForFunction(() => !raxDebug().keyboardLockEnabled && !raxDebug().lock);
  await page.keyboard.press('w');
  assert.equal(await page.evaluate(() => raxDebug().keyboardLockEnabled),false);
  assert.equal(await page.evaluate(() => raxDebug().lock),null);
  console.log('The elevator presents its gun before lock-on. A live enemy takes priority even with empty hands. Throwing cancels tracking while Caps Lock remains held.');
} finally {
  await browser?.close();
  await app.close();
  await rm(stateDir,{recursive:true,force:true});
}
