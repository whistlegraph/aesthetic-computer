import assert from 'node:assert/strict';
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';

const dir = await mkdtemp(join(tmpdir(), 'rax-target-hints-'));
const app = createRaxServer({ oneRoom: false, guests: true, stateDir: dir, listHandles: async () => [] });
let browser;
try {
  await app.ready;
  const { owner, token } = await app.store.identity();
  const id = 'coded-cube', room = 'studio';
  await app.store.commit({ room, objectId: id, owner, baseVersion: -1, x: 0, z: -6 },
    { name: 'coded cube', boxes: [{ x: 0, y: 1, z: 0, w: 1, h: 2, d: 1, color: 0x2299ff }] });
  await app.store.setCode(room, id, app.store.get(room, id).version, 'testcube');
  await app.store.commit({room, objectId:'other-cube', owner:'fixture', baseVersion:-1, x:2.5, z:-5},
    {name:'second cube', boxes:[{x:0,y:1,z:0,w:1,h:2,d:1,color:0x33dd88}]});
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  browser = await chromium.launch(existsSync('/Applications/Google Chrome.app') ? { channel: 'chrome' } : {});
  const page = await browser.newPage({ viewport: { width: 800, height: 600 } });
  await page.addInitScript(token => localStorage.setItem('rax-owner',token), token);
  await page.addInitScript(() => {
    localStorage.setItem('rax-stats', '1');
    const pad = { connected: true, mapping: 'standard', index: 0, id: 'Xbox Controller',
      axes: [0,0,0,0], buttons: Array.from({ length: 17 }, () => ({ value: 0, pressed: false })) };
    window.testPad = pad;
    Object.defineProperty(navigator, 'getGamepads', { value: () => [pad] });
  });
  const errors = [];
  page.setDefaultTimeout(10000);
  page.on('pageerror', e => errors.push(e.message));
  await page.goto('http://127.0.0.1:' + app.server.address().port + '/?room=studio&debug');
  await page.waitForFunction(() => window.raxDebug?.().player);
  const body = app.rooms.get(room).match.seats.find(Boolean).player;
  Object.assign(body, { x: 0, y: 1.7, z: -3.5, yaw: 180, pitch: 0 });
  body.life++;
  await page.waitForFunction(() => Math.abs(raxDebug().player.z + 3.5) < .2);
  await page.evaluate(() => { testPad.axes[2] = .2; });
  await page.waitForTimeout(150);
  await page.evaluate(() => { testPad.axes[2] = 0; raxLook({ yaw: 180, pitch: 0 }); });
  await page.waitForFunction(id => window.raxDebug?.().focus === id, id);
  await page.evaluate(async () => {
    testPad.buttons[5] = { value: 1, pressed: true };
    await new Promise(resolve => requestAnimationFrame(() => requestAnimationFrame(resolve)));
    testPad.buttons[5] = { value: 0, pressed: false };
  });
  assert.equal(await page.evaluate(()=>raxDebug().lock),null);
  await page.evaluate(()=>raxStatsPanel(true));
  for (const viewport of [{ width: 800, height: 600 }, { width: 480, height: 640 }]) {
    await page.setViewportSize(viewport);
    await page.waitForFunction(() => {
      const regions = document.querySelector('#game').raxStats?.hudRegions || [];
      return ['target-hint', 'debug-chart'].every(id => regions.some(r => r.id === id));
    }, null, { timeout: 22000 });
    assert.equal(await page.evaluate(()=>raxDebug().focus),id);
    const regions = await page.evaluate(() => document.querySelector('#game').raxStats.hudRegions);
    assert.ok(!regions.some(r=>r.id === 'target-navigation'));
    for (const id of ['target-hint']) {
      const hint = regions.find(r => r.id === id);
      for (const r of regions.filter(r => r.id !== id))
        assert(hint.x + hint.w <= r.x || r.x + r.w <= hint.x || hint.y + hint.h <= r.y || r.y + r.h <= hint.y,
          id + ' overlaps ' + r.id + ' at ' + viewport.width);
    }
  }
  async function tapPad(button) {
    await page.evaluate(async button => {
      testPad.buttons[button] = { value:1, pressed:true };
      await new Promise(requestAnimationFrame);
      testPad.buttons[button] = { value:0, pressed:false };
      await new Promise(requestAnimationFrame);
    }, button);
  }
  await tapPad(15);
  await tapPad(14);
  assert.equal(await page.evaluate(()=>raxDebug().lock),null);
  // Right can open History when there is no combat target.
  if (await page.evaluate(()=>raxDebug().wristOpen)) await tapPad(1);
  await page.waitForFunction(id=>!raxDebug().wristOpen && raxDebug().focus===id, id);
  // Holding B with RB removes only the build under the reticle.
  await page.evaluate(async () => {
    testPad.buttons[5] = {value:1, pressed:true};
    await new Promise(resolve => requestAnimationFrame(() => requestAnimationFrame(resolve)));
    testPad.buttons[1] = {value:1, pressed:true};
  });
  await page.waitForFunction(id => raxDebug().focus !== id, id);
  assert.ok(!app.store.get(room,id));
  assert.ok(app.store.get(room,'other-cube'));
  assert.deepEqual(errors, []);
  console.log('A focused build keeps its hint without combat navigation.');
} finally {
  await browser?.close();
  await app.close();
  await rm(dir, { recursive: true, force: true });
}
