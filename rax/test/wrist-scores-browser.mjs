import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';

const stateDir = await mkdtemp(join(tmpdir(), 'rax-wrist-'));
process.env.RAX_BOWL_WRIST='attached';
const app = createRaxServer({ stateDir, guests: true, listHandles: async () => [] });
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  browser = await chromium.launch({ channel: 'chrome', headless: true });
  const page = await browser.newPage({ viewport: { width: 800, height: 450 } });
  page.setDefaultTimeout(12000);
  await page.addInitScript(() => localStorage.setItem('rax-stats', '1'));
  await page.goto('http://127.0.0.1:' + app.server.address().port + '/?debug');
  await page.waitForFunction(() => window.raxDebug?.().alive && document.querySelector('#game')?.raxStats?.hudRegions);
  // A ledger update must not grow the readings next to the heartbeat.
  const profileStats = () => page.evaluate(() =>
    document.querySelector('#game').raxStats.hudRegions.find(r => r.id === 'profile-stats')?.w ?? 0);
  const entered = await page.evaluate(() => raxDebug().tick);
  await page.waitForFunction(t => raxDebug().tick > t + 42, entered);
  const widthBefore = await profileStats();
  const room = [...app.rooms.values()].find(room => room.clients.size);
  const [socket] = room.clients.keys();
  socket.send(JSON.stringify({ type: 'deaths', deaths: 987654 }));
  await page.waitForTimeout(200);
  assert.equal(await profileStats(), widthBefore);
  await page.keyboard.press('Tab');
  await page.waitForFunction(() => raxDebug().wristOpen && raxDebug().wristBounds);
  const finger = await page.context().newCDPSession(page);
  const tap = async (u, v) => {
    const r = await page.evaluate(() => raxDebug().wristBounds);
    await finger.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: r.x + u * r.w, y: r.y + v * r.h }] });
    await finger.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] });
  };
  await tap(.18, .85);
  await page.waitForFunction(() => raxDebug().wristTab === 'clock');
  const scores = await page.waitForFunction(() => raxDebug().wristButtons.find(b => b.id === 'scores'));
  const b = await scores.jsonValue();
  await tap((2+b.x0+b.x1)/4, (2-b.y0-b.y1)/4);
  await page.waitForFunction(() => raxDebug().wristTab === 'scores');
  await finger.detach();
  console.log('Ledger update leaves the heartbeat HUD unchanged and Scores opens from the wrist clock.');
} finally {
  await browser?.close(); await app.close();
  await rm(stateDir, { recursive: true, force: true });
}
