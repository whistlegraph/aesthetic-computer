// node rax/test/nade-browser.mjs
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { setTimeout as delay } from 'node:timers/promises';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { nadesFor } from '../armory.mjs';
import { STAGE } from '../world.mjs';

const dir = await mkdtemp(join(tmpdir(), 'rax-table-input-'));
const app = createRaxServer({ guests:true, oneRoom:true, stateDir:dir, listHandles:async () => [] });
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  browser = await chromium.launch({ ...(existsSync('/Applications/Google Chrome.app') ? {channel:'chrome'} : {}), args:['--enable-unsafe-webgpu'] });
  const page = await browser.newPage({ viewport:{width:720,height:450}, reducedMotion:'reduce' });
  const errors = [];
  page.on('pageerror', e => errors.push(e.message));
  await page.addInitScript(() => {
    const buttons = Array.from({length:17}, () => ({pressed:false,value:0}));
    const pad = {id:'test-pad', mapping:'standard', index:0, connected:true, axes:[0,0,0,0], buttons};
    Object.defineProperty(navigator, 'getGamepads', {value:() => [pad]});
    window.trigger = pressed => Object.assign(buttons[7], {pressed,value:Number(pressed)});
  });
  await page.goto('http://127.0.0.1:' + app.server.address().port + '/?debug=1');
  await page.waitForFunction(() => window.rax?.state().connected && window.raxDebug().seat >= 0);
  const seat = await page.evaluate(() => window.raxDebug().seat);
  const match = app.rooms.get(STAGE).match;
  for (const nade of nadesFor(STAGE)) {
    const body = match.seats[seat].player;
    Object.assign(body, { x:nade.x, z:nade.z+1.55, vx:0, vz:0 });
    await page.waitForFunction(({id,x,z}) => {
      window.raxLook({yaw:180,pitch:-24});
      const d = window.raxDebug();
      return Math.abs(d.player.x-x) < .12 && Math.abs(d.player.z-z-1.55) < .12 && d.focus === id;
    }, nade, {timeout:5000});
    await page.evaluate(() => window.trigger(true));
    await page.waitForFunction(id => window.raxDebug().holding === id, nade.id, {timeout:2500});
    await delay(120);
    assert.equal(match.items.get(nade.id).holder, seat);
    await page.evaluate(() => { window.trigger(false); window.raxLook({yaw:0,pitch:7}); });
    await delay(160);
    await page.evaluate(() => window.trigger(true));
    await page.waitForFunction(() => raxDebug().nadeDrawing);
    await delay(350);
    const preview = await page.evaluate(() => document.querySelector('#game').raxStats.nadeTrajectory);
    assert(preview?.dots > 2 && preview.pull > .2, 'the world view draws the charged arc');
    assert.equal(match.items.get(nade.id).holder, seat, 'winding up keeps the prop in hand');
    assert.equal(match.seats[seat].drawNade?.id, nade.id);
    await page.evaluate(() => window.trigger(false));
    const end = Date.now()+2800;
    while (Date.now() < end && !match.nadeEffects.some(fx=>fx.effect === nade.effect)) await delay(20);
    assert(match.nadeEffects.some(fx=>fx.effect === nade.effect), nade.effect + ' burst');
    await page.evaluate(() => window.trigger(false));
    await delay(180);
  }
  assert.deepEqual(errors, []);
  console.log('Aiming and pressing RT takes each labeled pickup. The next squeeze pulls back and shows the arc, release throws it; each shared effect renders without a page error.');
} finally {
  await browser?.close();
  await app.close();
  await rm(dir, {recursive:true,force:true});
}
