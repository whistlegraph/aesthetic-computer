import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { STAGE } from '../world.mjs';

const stateDir = await mkdtemp(join(tmpdir(), 'rax-wrist-'));
const app = createRaxServer({ stateDir, guests: true, listHandles: async () => [] });
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  browser = await chromium.launch({ channel: 'chrome', headless: true });
  for (const flags of ['', '&console=ff1']) {
    const page = await browser.newPage({ viewport: { width: 800, height: 450 } });
    page.setDefaultTimeout(8000);
    await page.addInitScript(() => localStorage.setItem('rax-stats', '1'));
    const errors = [];
    page.on('pageerror', e => errors.push(e.message));
    await page.goto('http://127.0.0.1:' + app.server.address().port + '/?debug' + flags);
    const shows = face => page.waitForFunction(face => {
      const hud = document.querySelector('#game')?.raxStats, g = hud?.wornWrist?.glass;
      return hud?.wornWrist?.face === face && g && g.x >= 0 && g.y >= 0 &&
        g.x + g.w <= hud.grid.width && g.y + g.h <= hud.grid.height && g.w > 5 && g.h > 3;
    }, face, { timeout: 7000 }).catch(async e => {
      const state = await page.evaluate(() => { const view = document.querySelector('#game')?.raxStats;
        return {grid: view?.grid, wrist: view?.wornWrist, pitch: window.raxDebug?.().pitch, tab: window.raxDebug?.().wristTab}; });
      throw Error(face + ' failed ' + flags + ' ' + JSON.stringify(state), { cause: e });
    });
    await page.waitForFunction(() => window.raxDebug?.().alive);
    await shows('radio');
    await page.waitForTimeout(450);
    const placement = await page.evaluate(() => {
      const hud = document.querySelector('#game').raxStats;
      return {glass: hud.wornWrist.glass, grid: hud.grid, profile: hud.hudRegions.filter(r => ['handle', 'portrait'].includes(r.id))};
    });
    assert(placement.profile.length);
    assert(placement.glass.y > placement.grid.height / 2, 'resting watch clears the crosshair');
    assert(placement.glass.w > placement.grid.width * .12);
    assert(placement.glass.x + placement.glass.w / 2 < placement.grid.width * .36);
    for (const r of placement.profile) assert(placement.glass.y + placement.glass.h < r.y, 'watch sits above the identity HUD ' + JSON.stringify(placement));
    if (process.env.RAX_RADIO_WRIST_CAPTURE && !flags) await page.screenshot({path: process.env.RAX_RADIO_WRIST_CAPTURE});
    const faceStamp = () => page.evaluate(() => document.querySelector('#game').raxStats.wornWrist?.updated);
    const beforeClock = await faceStamp();
    await page.clock.setFixedTime(new Date(Date.now() + 60000));
    await page.waitForFunction(before => document.querySelector('#game').raxStats.wornWrist?.updated > before, beforeClock);
    for (const pitch of [-76, 76, 0]) {
      await page.evaluate(pitch => raxLook({ yaw: 0, pitch }), pitch);
      await page.waitForFunction(pitch => Math.abs(raxDebug().pitch - pitch) < 1, pitch);
      await page.waitForTimeout(300);
      await shows('radio');
    }
    const standing = await page.evaluate(()=>raxDebug().player);
    await page.keyboard.down('w');
    await page.waitForFunction(p=>Math.hypot(raxDebug().player.x-p.x,raxDebug().player.z-p.z)>.45,standing);
    await shows('radio');
    await page.keyboard.up('w');
    const match=app.rooms.get(STAGE).match;
    match.setStageScheme('flying-heads');
    match.openingWaveAt=match.tick+3600;
    const seat=await page.evaluate(()=>raxDebug().seat), body=match.seats[seat].player;
    match.heads.push({...match.skyArrival(),x:body.x,y:body.y+1,z:body.z+8});
    await page.waitForFunction(()=>{
      const watch=document.querySelector('#game').raxStats?.wornWrist;
      return watch?.face==='radio' && watch.warnings!==0;
    });
    if(process.env.RAX_WRIST_WARNING_CAPTURE && !flags) await page.screenshot({path:process.env.RAX_WRIST_WARNING_CAPTURE});
    match.heads=[];match.zombies=match.zombies.filter(z=>!z.head);
    await page.waitForFunction(()=>document.querySelector('#game').raxStats?.wornWrist?.warnings===0);
    match.resetWaves();
    await page.keyboard.press('$');
    await page.waitForFunction(() => window.raxDebug?.().wristTab === 'history' && raxDebug().wristOpen);
    await page.keyboard.press('Escape');
    await shows('history');
    const updated = await faceStamp();
    await page.waitForTimeout(300);
    assert.equal(await faceStamp(), updated,
      'idle watch reuses the selected tab mesh');
    if (process.env.RAX_WRIST_CAPTURE && !flags) await page.screenshot({path: process.env.RAX_WRIST_CAPTURE});
    assert.deepEqual(errors, []);
    await page.close();
  }
  console.log('First-person wrist stayed in frame looking up and down, kept its home face while moving, showed and cleared directional enemy warnings, then retained its chosen tab on desktop and FF1.');
} finally {
  await browser?.close(); await app.close();
  await rm(stateDir, { recursive: true, force: true });
}
