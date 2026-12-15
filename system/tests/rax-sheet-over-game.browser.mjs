// node system/tests/rax-sheet-over-game.browser.mjs
// The prompt over a game on its own page (rax.ac; lib/rax-sheet.mjs `overGame`):
// a pad's START gives the screen back to the game, signed in or not, and the
// prompt is drawn at the game's density and says its own changes back up
// (2026-12-14).
import assert from 'node:assert/strict';
import { readFile } from 'node:fs/promises';
import { chromium } from 'playwright';

const base = 'http://localhost:4041';
const browser = await chromium.launch({ channel: process.env.PLAYWRIGHT_CHANNEL || 'chrome' });
try {
  const page = await browser.newPage({ viewport: { width: 960, height: 540 } });
  const errors = [];
  page.on('pageerror', error => errors.push(error.message));
  await page.route(base + '/**', async route => {
    const path = new URL(route.request().url()).pathname;
    if (path.startsWith('/lib/')) {
      return route.fulfill({ contentType: 'text/javascript', body: await readFile(new URL('../public/aesthetic.computer' + path, import.meta.url)) });
    }
    if (path === '/prompt') return route.fulfill({ contentType: 'text/html', body: `<script type="module">
      // What bios gives the sheet: a pad, a density, a frame grid.
      const pad = { connected: true, id: 'standard', mapping: 'standard', index: 0, axes: [0, 0, 0, 0], buttons: Array.from({ length: 17 }, () => ({ pressed: false, value: 0 })) };
      window.pad = pad;
      Object.defineProperty(navigator, 'getGamepads', { value: () => [pad] });
      document.hasFocus = () => true;
      let density = Number(new URLSearchParams(location.search).get('density')) || 1;
      window.taken = [];
      window.acDensity = () => density;
      window.acSetDensity = (value) => { window.taken.push(value); density = value; return density; };
      window.acFrameGrid = { pixel: density, left: 0, top: 0, width: 320, height: 180 };
      const { raxSheet } = await import('/lib/rax-sheet.mjs');
      raxSheet({ action: 'warm' });
    </script>` });
    return route.fulfill({ contentType: 'text/html', body: `<body style="margin:0"><script>
      window.heard = [];
      addEventListener('message', e => { if (e.data?.type === 'rax:prompt') heard.push({ action: e.data.action, value: e.data.value }); });
      const frame = document.createElement('iframe');
      frame.name = 'rax-prompt';
      frame.dataset.raxWindow = 'prompt-overlay';
      frame.src = '/prompt?density=3';
      frame.style.cssText = 'position:fixed;inset:0;width:100%;height:100%;border:0';
      document.body.append(frame);
      window.paper = (open, density) => frame.contentWindow.postMessage({ type: 'rax:paper', open, chart: true, density }, location.origin);
    </script></body>` });
  });
  await page.goto(base + '/');
  const prompt = page.frame({ name: 'rax-prompt' });
  await page.waitForFunction(() => heard.some(m => m.action === 'ready'));
  const ready = await page.evaluate(() => heard.find(m => m.action === 'ready').value);
  assert.equal(ready.density, 3, 'the prompt says the density its grid was laid at');

  const shows = () => page.evaluate(() => heard.filter(m => m.action === 'show').length);
  const start = async (on) => { await prompt.evaluate(on => { pad.buttons[9] = { pressed: on, value: on ? 1 : 0 }; }, on); await page.waitForTimeout(150); };

  // Hidden under the game: START is the game's.
  await page.evaluate(() => paper(false, 3));
  await start(true); await start(false);
  assert.equal(await shows(), 0, 'a hidden prompt leaves START to the game');

  // The hold that lifted the prompt is let go over it: no bounce back.
  await start(true);
  await page.evaluate(() => paper(true, 3));
  await page.waitForTimeout(150);
  await start(false);
  assert.equal(await shows(), 0, 'the START that left the game does not return to it');

  // Up over the game: a press of START hands the screen back.
  await start(true); await start(false);
  assert.equal(await shows(), 1, 'START over the game returns to it');

  // View with START is Slab's.
  await prompt.evaluate(() => { pad.buttons[8] = { pressed: true, value: 1 }; });
  await start(true); await start(false);
  await prompt.evaluate(() => { pad.buttons[8] = { pressed: false, value: 0 }; });
  assert.equal(await shows(), 1, 'View+START is not a return');

  // Density: the game's goes down with every word; the prompt's own change goes up.
  assert.deepEqual(await prompt.evaluate(() => taken), [], 'already at the game\'s density: nothing to take');
  await page.evaluate(() => paper(true, 4));
  await prompt.waitForFunction(() => acDensity() === 4);
  await prompt.evaluate(() => window.acRaxSheet.densityChanged(2));
  await prompt.evaluate(() => window.acRaxSheet.densityChanged(null));
  await page.waitForTimeout(100);
  assert.deepEqual(await page.evaluate(() => heard.filter(m => m.action === 'density').map(m => m.value)), [2, null]);
  // A screen that cannot take it exactly tells the game what it took.
  await prompt.evaluate(() => { const set = window.acSetDensity; window.acSetDensity = (value) => set(Math.round(value * 2) / 2); });
  await page.evaluate(() => paper(true, 2.4));
  await page.waitForTimeout(100);
  assert.deepEqual(await page.evaluate(() => heard.filter(m => m.action === 'density').map(m => m.value)), [2, null, 2.5], 'what this screen could take is said back');
  assert.deepEqual(errors, []);
  console.log('START over the game and one density: passed');
} finally { await browser.close(); }
