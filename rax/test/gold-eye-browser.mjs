// The gold eye has a free pointer even if the sheet asked to lock it on entry.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { STAGE } from '../world.mjs';

const stateDir = await mkdtemp(join(tmpdir(), 'rax-gold-eye-'));
const app = createRaxServer({ stateDir, guests: false, oneRoom: true, listHandles: async () => [] });
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  browser = await chromium.launch({ args: ['--disable-webgl'] });
  const page = await browser.newPage({ viewport: { width: 760, height: 480 } });
  const errors = [];
  page.on('pageerror', e => errors.push(e.message));
  const looks = [];
  page.on('websocket', socket => socket.on('framesent', ({payload}) => {
    if (typeof payload === 'string' && payload.includes('"type":"look"')) looks.push(payload);
  }));
  await page.addInitScript(() => {
    Object.defineProperty(navigator, 'getGamepads', { value: () => [] });
    // Let snapshots through before the roster, as on a slow sign-in.
    window.WebSocket = class extends WebSocket {
      constructor(...args) {
        super(...args);
        if (!new URL(this.url).pathname.endsWith('/play')) return;
        const hold = e => {
          if (typeof e.data !== 'string' || !e.data.includes('"type":"presence"')) return;
          e.stopImmediatePropagation();
          window.releaseRoster = () => {
            this.removeEventListener('message',hold);
            this.dispatchEvent(e);
          };
        };
        this.addEventListener('message',hold);
      }
    };
  });
  await page.goto('http://127.0.0.1:' + app.server.address().port + '/?debug&gl&room=' + STAGE);
  const game = page.locator('#game'), pointer = page.locator('img[src="./precise.svg"]');
  await page.waitForFunction(() => window.releaseRoster && window.raxDebug?.().tick != null);
  await page.keyboard.down('w');
  await page.waitForTimeout(450);
  await page.keyboard.up('w');
  assert.ok(await page.evaluate(() => raxDebug().watchOnly), 'gold eye before the first roster');
  assert.deepEqual(looks, [], 'no piloted drone while joining');
  await page.evaluate(() => window.releaseRoster());
  await page.waitForFunction(() => window.raxDebug?.().watchOnly);
  await pointer.waitFor({ state: 'visible' });
  assert.match(await game.getAttribute('aria-label'), /gold eye.*press V/);
  assert.deepEqual(await pointer.boundingBox(), { x: 368, y: 228, width: 24, height: 24 });
  assert.ok(await pointer.evaluate(p => p.naturalWidth > 0));
  assert.ok(await game.evaluate(async canvas => {
    await canvas.requestPointerLock();
    return document.pointerLockElement === canvas;
  }), 'the browser granted pointer lock');
  await page.waitForFunction(() => !document.pointerLockElement);
  await page.waitForTimeout(180); // Let the client's delayed Escape check run.
  await page.mouse.move(198, 133);
  await page.waitForFunction(() => document.querySelector('img[src="./precise.svg"]').getBoundingClientRect().x === 186);
  assert.deepEqual(await pointer.boundingBox(), { x: 186, y: 121, width: 24, height: 24 });
  await page.mouse.down();
  await page.mouse.move(252, 173);
  await page.mouse.up();
  assert.equal(await page.evaluate(() => raxDebug().guestMode), 'orbit', 'a drag is not a click');
  await page.mouse.click(198, 133);
  await page.waitForFunction(() => raxDebug().guestMode === 'overview' && !raxDebug().locked);
  await page.keyboard.press('v');
  await page.waitForFunction(() => raxDebug().guestMode === 'orbit');
  await page.evaluate(() => raxStatsPanel(true));
  await page.waitForFunction(() => document.querySelector('#game').raxStats.hudRegions?.some(r => r.id === 'guest-view'));
  await page.evaluate(() => raxStatsPanel(false));
  await page.waitForFunction(() => !document.querySelector('#game').raxStats.hudRegions);
  if (process.env.RAX_EYE_CAPTURE) await page.screenshot({ path: process.env.RAX_EYE_CAPTURE + '-mouse.png' });
  await page.route('**/prompt*', route => route.fulfill({ contentType: 'text/html', body: '<body>Prompt</body>' }));
  await page.keyboard.press('Escape');
  await page.waitForFunction(() => history.state?.raxPrompt);
  await pointer.waitFor({ state: 'hidden' });
  assert.deepEqual(looks, [], 'no piloted drone while spectating');
  assert.deepEqual(errors, []);
  console.log('Gold eye keeps the free SVG pointer, click and V change views, Escape returns to Prompt.');
} finally {
  await browser?.close();
  await app.close();
  await rm(stateDir, { recursive: true, force: true });
}
