import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { STAGE } from '../world.mjs';

const stateDir = await mkdtemp(join(tmpdir(), 'rax-wrist-'));
process.env.RAX_BOWL_WRIST='attached';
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
    await page.goto('http://127.0.0.1:' + app.server.address().port + '/?debug&room=' + encodeURIComponent(STAGE) + flags);
    await page.waitForFunction(() => window.raxDebug?.().alive && document.querySelector('#game')?.raxStats);
    const closed=()=>page.waitForFunction(()=>!raxDebug().wristOpen && !raxDebug().wristBounds &&
      !document.querySelector('#game').raxStats.hudRegions.some(r=>r.id==='worn-wrist'));
    await closed();
    for (const pitch of [-65,65,0]) {
      await page.evaluate(pitch=>raxLook({yaw:0,pitch}),pitch);
      await closed();
    }
    await page.keyboard.down('w');await page.waitForTimeout(240);await page.keyboard.up('w');await closed();
    await page.keyboard.press('Tab');
    await page.waitForFunction(()=>raxDebug().wristOpen && raxDebug().wristBounds && raxDebug().wristTab==='xyz');
    const bounds = await page.evaluate(() => raxDebug().wristBounds);
    const touch = await page.context().newCDPSession(page);
    await touch.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: bounds.x + bounds.w*.81, y: bounds.y + bounds.h*.85 }] });
    await touch.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] });
    await touch.detach();
    await page.waitForFunction(() => raxDebug().wristTab === 'radio');
    await page.keyboard.press('Tab'); await closed();
    await page.keyboard.press('Tab');
    await page.waitForFunction(() => raxDebug().wristOpen && raxDebug().wristTab === 'radio');
    const match=app.rooms.get(STAGE).match;
    match.setStageScheme('flying-heads');match.openingWaveAt=match.tick+3600;
    const seat=await page.evaluate(()=>raxDebug().seat),body=match.seats[seat].player;
    match.heads.push({...match.skyArrival(),x:body.x,y:body.y+1,z:body.z+8});
    await page.waitForFunction(()=>document.querySelector('#game').raxStats.wristWarnings!==0);
    if(process.env.RAX_WRIST_WARNING_CAPTURE && !flags) await page.screenshot({path:process.env.RAX_WRIST_WARNING_CAPTURE});
    match.heads=[];match.zombies=match.zombies.filter(z=>!z.head);
    await page.waitForFunction(()=>document.querySelector('#game').raxStats.wristWarnings===0);
    match.resetWaves();
    // Let the client show the wrist again after the stage transition.
    await page.waitForFunction(()=>raxDebug().stageScheme==='practice' && raxDebug().wristOpen && raxDebug().wristBounds);
    await page.keyboard.press('Tab');await closed();
    await page.keyboard.press('$');
    await page.waitForFunction(()=>raxDebug().wristTab==='history' && raxDebug().wristOpen && raxDebug().wristBounds);
    await page.keyboard.press('Tab');await closed();
    assert.deepEqual(errors, []);
    await page.close();
  }
  console.log('First-person watch stows at rest and while moving. Tab and $ raise real pages, threats light the radio, and Tab lowers the wrist on desktop and FF1.');
} finally {
  await browser?.close(); await app.close();
  await rm(stateDir, { recursive: true, force: true });
}
