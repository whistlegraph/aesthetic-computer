// node rax/test/prompt-reload-browser.mjs
// 🔁 rax at the root of its own name (rax.ac): a reload while the prompt is
// laid over the game comes back the same way, not to a 404 (2026-12-14).
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';

const app = createRaxServer({ guests: true });
await app.ready;
app.server.listen(0, '127.0.0.1');
await once(app.server, 'listening');
const base = 'http://127.0.0.1:' + app.server.address().port;
const browser = await chromium.launch({ channel: process.env.RAX_CHROME_CHANNEL || undefined, args: ['--disable-webgl'] });
try {
  const page = await browser.newPage({ viewport: { width: 480, height: 300 } });
  page.setDefaultTimeout(20000);
  const errors = [];
  page.on('pageerror', error => { errors.push(error.message); console.error(error.message); });
  await page.addInitScript(() => { if (window === top) Object.defineProperty(navigator, 'gpu', { value: undefined }); });
  // The prompt's own page (aesthetic.computer/prompt in production) inside the frame; the game's address at the top.
  await page.route(/\/prompt:noglaze(\?[^/]*)?$/, route => route.request().frame() === page.mainFrame() ? route.continue() : route.fulfill({ contentType: 'text/html', body: `
    <script>
      const say = (action, value) => parent.postMessage({ type: 'rax:prompt', action, value }, location.origin);
      window.back = () => say('show', null);
      say('ready', { pixel: 1, left: 0, top: 0, width: 480, height: 300, density: Number(new URLSearchParams(location.search).get('density')) || 1 });
    </script>` }));
  const up = () => page.waitForFunction(() => document.querySelector('iframe[name=rax-prompt]')?.style.visibility === 'visible' && !window.raxDebug?.().sheetOpen);
  const down = () => page.waitForFunction(() => document.querySelector('iframe[name=rax-prompt]')?.style.visibility === 'hidden' && window.raxDebug?.().sheetOpen);
  await page.goto(base + '/?debug&smooth=0');
  await page.waitForFunction(() => window.raxDebug?.().alive);
  await page.keyboard.press('Escape');
  await up();
  assert.equal(new URL(page.url()).pathname, '/prompt');

  const reloaded = await page.reload();
  assert.equal(reloaded.status(), 200, 'rax.ac/prompt is the game with its prompt up');
  await up();
  assert.equal(new URL(page.url()).pathname, '/prompt');
  const prompt = await (await page.waitForSelector('iframe[name=rax-prompt]')).contentFrame();
  await prompt.waitForFunction(() => typeof window.back === 'function');
  await prompt.evaluate(() => back());
  await down();
  assert.equal(new URL(page.url()).pathname + new URL(page.url()).search, '/?debug&smooth=0', 'leaving the prompt goes to the game\'s own address');

  // Back and Forward still move between the two.
  await page.keyboard.press('Escape');
  await up();
  // The browser can report the game's intentional unlock just before Back.
  // A denied recapture must not turn that old event into a second Escape.
  await page.evaluate(() => {
    document.getElementById('game').requestPointerLock = async () => {};
    Object.defineProperty(document, 'pointerLockElement', { configurable: true, get: () => null });
    document.dispatchEvent(new Event('pointerlockchange'));
    history.back();
  });
  await down();
  await page.waitForTimeout(160); // Past the 100 ms pointer unlock check.
  assert.equal(new URL(page.url()).pathname, '/');
  await page.goForward();
  await up();
  assert.deepEqual(errors, []);
  console.log('Reload with the prompt up over the game passed');
} finally { await browser.close(); await app.close(); }
