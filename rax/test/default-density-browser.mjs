// Compare the actual AC canvas and Rax HUD on two independent origins.
import assert from 'node:assert/strict';
import { spawn } from 'node:child_process';
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { fileURLToPath } from 'node:url';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';

const file = path => fileURLToPath(new URL(path, import.meta.url));
const ac = spawn(process.execPath, [
  file('../../tests/browser/ac-static-server.mjs'), file('../../system/public/aesthetic.computer'), '0',
], { stdio: ['ignore', 'pipe', 'inherit'] });
const rax = createRaxServer({ guests: true, listHandles: async () => [] });
let browser;
try {
  const [line] = await once(ac.stdout, 'data');
  const prompt = String(line).match(/http:\/\/localhost:\d+/)[0];
  await rax.ready;
  rax.server.listen(0, '127.0.0.1');
  await once(rax.server, 'listening');
  const game = 'http://127.0.0.1:' + rax.server.address().port;
  browser = await chromium.launch({
    ...(existsSync('/Applications/Google Chrome.app') ? { channel: 'chrome' } : {}),
    args: process.env.RAX_GPU ? ['--enable-unsafe-swiftshader'] : ['--disable-webgl'],
  });
  const viewport = { width: 432, height: 288 };
  for (const [name, userAgent, hasTouch, deviceScaleFactor, density, platform] of [
    ['desktop', undefined, false, 2, 2],
    ['touch PC', 'Mozilla/5.0 (Windows NT 10.0; Win64; x64)', true, 1.5, 2],
    ['Android with mouse', 'Mozilla/5.0 (Linux; Android 14)', false, 2, 2],
    ['iPad', 'Mozilla/5.0 (Macintosh; Intel Mac OS X)', true, 2, 2],
    ['iPhone', 'Mozilla/5.0 (iPhone; CPU iPhone OS 18_0)', true, 3, 2],
    ['iPad app', 'Aesthetic', true, 2, 2],
    ['Mac app', 'AestheticMac', false, 2, 1.5],
    ['Windows Electron', undefined, false, 1, 2, 'win32'],
    ['Linux Electron', undefined, false, 1, 2, 'linux'],
  ]) {
    const page = await browser.newPage({
      viewport: process.env.RAX_GPU && name === 'desktop' ? { width: 1440, height: 900 } : viewport,
      screen: name === 'iPad app' ? { width: 1024, height: 768 } : undefined,
      userAgent, hasTouch, deviceScaleFactor, serviceWorkers: 'block',
    });
    page.setDefaultTimeout(15000);
    const errors = [];
    page.on('pageerror', e => errors.push(e.message));
    await page.addInitScript(([touch, platform]) => {
      if (self !== top) return;
      if (platform) window.acElectron = { platform, isElectron: true };
      if (touch) Object.defineProperty(navigator, 'maxTouchPoints', { value: 5 });
      Object.defineProperty(navigator, 'gpu', { value: undefined });
      localStorage.setItem('ac-density', '4'); // left by an earlier visit
    }, [hasTouch, platform]);
    await page.route('**/rax/?embed=prompt*', route => route.fulfill({ contentType: 'text/html', body: '' }));
    await page.goto(prompt + '/', { waitUntil: 'domcontentloaded' });
    await page.waitForFunction(() => window.acDensity && window._firstRenderReceived);
    assert.equal(await page.evaluate(() => acDensity()), density, name);
    const grid = await page.locator('canvas[data-ac-visit-canvas]').evaluate(c => ({ width: c.width, height: c.height }));
    await page.goto(game + '/?debug', { waitUntil: 'domcontentloaded' });
    const result = await page.waitForFunction(() => document.querySelector('#game')?.raxStats?.grid);
    assert.deepEqual(await result.jsonValue(), grid, name);
    assert.deepEqual(errors, [], name);
    console.log(name, density, grid);
    await page.close();
  }
} finally {
  ac.kill();
  await browser?.close();
  await rax.close();
}
