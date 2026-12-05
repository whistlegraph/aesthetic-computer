import assert from 'node:assert/strict';
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { PNG } from 'pngjs';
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
  // Chrome exposes Blueberry's physical gamepad to the test after user activation.
  // This fixture exercises mouse and keyboard exclusively, including a stationary pointer.
  await page.addInitScript(() => Object.defineProperty(navigator, 'getGamepads', { value: () => [] }));
  await page.route('**/health', route => route.fulfill({ json: {} }));
  const errors = [];
  page.on('pageerror', error => errors.push(error.message));
  await page.goto('http://127.0.0.1:' + app.server.address().port + '/?debug');
  await page.waitForFunction(() => window.rax?.state().you?.seated && window.raxDebug?.().player);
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
  const handle = await page.evaluate(() => raxDebug().sight);
  assert.deepEqual(handle, { x: 380, y: 240 }, 'empty hands have a centered mouse-look control');
  const clip = { x: handle.x - 32, y: handle.y - 32, width: 64, height: 64 };
  const pixels = PNG.sync.read(await page.screenshot({ clip })).data;
  const corners = new Set();
  for (let i = 0; i < pixels.length; i += 4) {
    if (pixels[i] === 0x92 && pixels[i+1] === 0xe8 && pixels[i+2] === 0xd2) {
      corners.add(((i / 4) % clip.width < 32 ? 'l' : 'r') + (i / 4 < 32 * clip.width ? 't' : 'b'));
    }
  }
  assert.equal(corners.size, 4, 'the four mint brackets are visible before hovering');
  // Headless Chrome on macOS cannot capture the native pointer. Record the request and
  // exercise the retry path a browser takes when it declines capture.
  await page.evaluate(() => {
    const canvas = document.querySelector('#game');
    window.lookRequests = 0;
    canvas.requestPointerLock = () => {
      window.lookRequests++;
      return Promise.reject(new DOMException('Capture declined', 'NotAllowedError'));
    };
  });
  await page.mouse.dblclick(handle.x, handle.y, { delay: 25 });
  assert.equal(await page.evaluate(() => window.lookRequests), 1, 'unarmed double-click requests mouse-look');
  assert.equal(await page.evaluate(() => raxDebug().freeCursor), true, 'a declined capture keeps the handle available');
  const seat = await page.evaluate(() => raxDebug().seat);
  const gun = app.rooms.get(STAGE).match.items.get('house-railgun-stage');
  gun.holder = seat;
  await page.waitForFunction(id => raxDebug().holding === id && raxDebug().sight, gun.id);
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
  console.log('Unarmed brackets request mouse-look. The SVG tracks armed drags and stays visible during WASD.');
} finally {
  await browser?.close();
  await app.close();
  await rm(stateDir, { recursive: true, force: true });
}
