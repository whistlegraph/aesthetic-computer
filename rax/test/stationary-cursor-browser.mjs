import assert from 'node:assert/strict';
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';

const stateDir = await mkdtemp(join(tmpdir(), 'rax-cursor-'));
const app = createRaxServer({ stateDir, guests: true, listHandles: async () => ['tester'],
  verifyIdentity: async token => ({handle:token,sub:'account:'+token}) });
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  browser = await chromium.launch({ channel: existsSync('/usr/bin/google-chrome') || existsSync('/Applications/Google Chrome.app') ? 'chrome' : undefined, args: ['--enable-unsafe-webgpu'] });
  const page = await browser.newPage({ viewport: { width: 760, height: 480 } });
  page.setDefaultTimeout(30000);
  // Chrome exposes Blueberry's physical gamepad to the test after user activation.
  // This fixture exercises mouse and keyboard exclusively, including a stationary pointer.
  await page.addInitScript(() => {
    window.acTOKEN = 'tester';
    Object.defineProperty(navigator, 'getGamepads', { value: () => [] });
    // Exercise the ordinary desktop landing that used to skip test browsers.
    Object.defineProperty(navigator, 'webdriver', { value: false });
  });
  await page.route('**/health', route => route.fulfill({ json: {} }));
  const errors = [];
  page.on('pageerror', error => errors.push(error.message));
  await page.goto('http://127.0.0.1:' + app.server.address().port + '/?debug');
  async function desktopEntry() {
    await page.waitForFunction(() => window.raxDebug?.().player && raxDebug().orbitMix === 0);
    assert.deepEqual(await page.evaluate(() => {
      const { controlMode, freeCursor, sight, locked } = raxDebug();
      return { controlMode, freeCursor, sight, locked };
    }), { controlMode: 'keys', freeCursor: false, sight: null, locked: false });
  }
  await desktopEntry();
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
  await page.reload();
  await desktopEntry();
  // A browser may decline the first request. Retry on one click, with no
  // draggable handle and no need to keep the mouse button down to turn.
  await page.evaluate(() => {
    const canvas = document.querySelector('#game');
    window.lookRequests = 0;
    canvas.requestPointerLock = () => {
      window.lookRequests++;
      delete canvas.requestPointerLock;
      return Promise.reject(new DOMException('Capture declined', 'NotAllowedError'));
    };
  });
  await page.mouse.click(380, 240);
  assert.equal(await page.evaluate(() => window.lookRequests), 1);
  await desktopEntry();
  await page.mouse.click(380, 240);
  await page.waitForFunction(() => raxDebug().locked);
  await cursor.waitFor({state:'hidden'});
  await page.waitForTimeout(150);
  const yaw = await page.evaluate(() => raxDebug().yaw);
  await page.mouse.move(420, 240, {steps: 3});
  await page.waitForFunction(before => raxDebug().yaw !== before, yaw);
  assert.deepEqual(errors, []);
  console.log('Desktop entry and reload keep WASD, the stationary pointer and single-click mouse-look.');
} finally {
  await browser?.close();
  await app.close();
  await rm(stateDir, { recursive: true, force: true });
}
