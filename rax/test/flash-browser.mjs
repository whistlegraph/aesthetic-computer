// node rax/test/flash-browser.mjs
import { STAGE_RADIO } from '../stage-furniture.mjs';
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { STAGE } from '../world.mjs';

const dir = await mkdtemp(join(tmpdir(), 'rax-flash-'));
const app = createRaxServer({
  stateDir: dir,
  guests: false,
  listHandles: async () => [],
});
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  browser = await chromium.launch(
    existsSync('/Applications/Google Chrome.app') ? { channel: 'chrome' } : {},
  );
  const page = await browser.newPage({ viewport: { width: 720, height: 480 } });
  const errors = [];
  page.on('pageerror', (e) => errors.push(e.message));
  await page.goto('http://127.0.0.1:' + app.server.address().port + '/?debug');
  await page.waitForFunction(
    () => window.raxDebug?.().tick > 5 && raxDebug().seat === -1,
  );
  const match = app.rooms.get(STAGE).match,
    item = match.items.get('house-nade-flash');
  async function burst(camera, at, screenshot) {
    await page.evaluate((p) => {
      window.raxLook(p);
      window.flashReadings = [];
      window.cancelAnimationFrame(window.flashProbe);
      function sample() {
        const stats = document.querySelector('#game')?.raxStats;
        if (stats) window.flashReadings.push(stats.flashWash);
        window.flashProbe = requestAnimationFrame(sample);
      }
      sample();
    }, camera);
    await page.waitForFunction((p) => {
      const pos = raxDebug().origin;
      return pos && Math.hypot(pos.x - p.x, pos.y - p.y, pos.z - p.z) < 0.25;
    }, camera);
    Object.assign(item, { x: at.x, y: at.y - 0.2, z: at.z });
    match.detonate(item);
    if (screenshot) {
      await page.waitForFunction(() =>
        window.flashReadings.some((f) => f > 0.25),
      );
      await page.screenshot({ path: screenshot });
    }
    await page.waitForTimeout(1500);
    return page.evaluate(() => window.flashReadings.filter((v) => v > 0));
  }
  const camera = { x: 3, y: 2, z: -2, yaw: 0, pitch: 0 };
  const near = await burst(
    camera,
    { x: 3, y: 2, z: 1 },
    process.env.RAX_FLASH_PREVIEW,
  );
  assert(near.length > 2 && near[0] > 0.3, JSON.stringify(near));
  assert(
    near.every((v, i) => !i || v <= near[i - 1]),
    'decay never brightens again',
  );
  const far = await burst(camera, { x: 3, y: 2, z: 11 });
  assert(far[0] > 0.02 && far[0] < near[0] / 2);
  // The radio cabinet sits across this sightline.
  const covered = await burst(
    { x: 5.8, y: STAGE_RADIO.faceY, z: 1.5, yaw: 90, pitch: 0 },
    { x: 9.8, y: STAGE_RADIO.faceY, z: 1.5 },
  );
  assert.deepEqual(covered, []);
  await page.emulateMedia({ reducedMotion: 'reduce' });
  assert.deepEqual(await burst(camera, { x: 3, y: 2, z: 1 }), []);
  assert.deepEqual(errors, []);
  console.log(
    'Shared stage detonations produce one fading pulse, weaker at distance, none through the radio or with reduced motion.',
  );
} finally {
  await browser?.close();
  await app.close();
  await rm(dir, { recursive: true, force: true });
}
