import assert from 'node:assert/strict';
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { STAGE } from '../world.mjs';
import { createRaxServer } from '../server.mjs';

const stateDir = await mkdtemp(join(tmpdir(), 'rax-cursor-'));
const app = createRaxServer({ guests: true, stateDir, listHandles: async () => [] });
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  browser = await chromium.launch({ channel: existsSync('/Applications/Google Chrome.app') ? 'chrome' : undefined, args: ['--enable-unsafe-webgpu'] });
  const page = await browser.newPage({ viewport: { width: 760, height: 480 } });
  page.setDefaultTimeout(30000);
  await page.route('**/health', route => route.fulfill({ json: {} }));
  const errors = [];
  page.on('pageerror', error => errors.push(error.message));
  await page.goto('http://127.0.0.1:' + app.server.address().port + '/?debug');
  await page.waitForFunction(() => window.raxDebug?.().player);
  const cursor = page.locator('img[src="./precise.svg"]');
  async function stationaryPointer(x, y) {
    await page.mouse.move(x, y);
    await cursor.waitFor({ state: 'visible' });
    const at = await cursor.boundingBox();
    const before = await page.evaluate(() => raxDebug().player);
    await page.keyboard.down('d');
    try {
      await page.waitForFunction(before => Math.hypot(raxDebug().player.x - before.x, raxDebug().player.z - before.z) > .05, before);
      assert.deepEqual(await cursor.boundingBox(), at, 'key movement keeps the SVG visible and stationary');
    } finally {
      await page.keyboard.up('d');
    }
    assert.deepEqual(await cursor.boundingBox(), at, 'the SVG stays put after key release');
  }
  await stationaryPointer(195, 142);
  await page.keyboard.press('Escape');
  await page.waitForFunction(() => raxDebug().freeCursor && !raxDebug().locked);
  await stationaryPointer(140, 160);
  const seat = await page.evaluate(() => raxDebug().seat);
  const gun = app.rooms.get(STAGE).match.items.get('house-railgun-stage');
  gun.holder = seat;
  await page.waitForFunction(() => raxDebug().sight);
  const sight = await page.evaluate(() => raxDebug().sight);
  const x = sight.x + 6, y = sight.y + 3;
  await page.mouse.move(x, y);
  await page.mouse.down();
  try {
    await page.mouse.move(x + 60, y + 35, { steps: 5 });
    await page.waitForFunction(({x,y}) => {
      const at = raxDebug().sight;
      return at && Math.abs(at.x - x) < 1 && Math.abs(at.y - y) < 1;
    }, { x: sight.x + 60, y: sight.y + 35 });
    const image = await cursor.boundingBox();
    assert.equal(image.x + image.width / 2, x + 60);
    assert.equal(image.y + image.height / 2, y + 35);
    assert.deepEqual(await page.evaluate(() =>
      [document.documentElement, document.body, document.querySelector('#game')].map(el => getComputedStyle(el).cursor)
    ), ['none', 'none', 'none'], 'only the page pointer follows a captured drag');
  } finally {
    await page.mouse.up();
  }
  assert.equal(await page.evaluate(() => raxDebug().freeCursor), true);
  assert.deepEqual(errors, []);
  console.log('One SVG follows the mouse through a sight drag and stays visible during stationary WASD.');
} finally {
  await browser?.close();
  await app.close();
  await rm(stateDir, { recursive: true, force: true });
}
