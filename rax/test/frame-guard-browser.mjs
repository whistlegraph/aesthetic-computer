// 🩹 The frame guard, in a browser: with the debugging layer on the room draws
// its hitboxes and no frame throws; and a frame made to throw is answered by
// the bar and a reload offer, which goes when the frames come back.
//   node rax/test/frame-guard-browser.mjs [out-dir]
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { mkdtemp, mkdir, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { setTimeout as delay } from 'node:timers/promises';
import assert from 'node:assert/strict';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { STAGE } from '../world.mjs';

const out = process.argv[2];
if (out) await mkdir(out, { recursive: true });
const dir = await mkdtemp(join(tmpdir(), 'rax-guard-'));
const app = createRaxServer({ guests: true, stateDir: dir, listHandles: async () => ['jeffrey'],
  verifyIdentity: async (token) => ({ handle: token, sub: `account:${token}` }) });
await app.ready;
app.server.listen(0, '127.0.0.1');
await once(app.server, 'listening');
const browser = await chromium.launch({ ...(existsSync('/Applications/Google Chrome.app') ? { channel: 'chrome' } : {}), headless: true, args: ['--enable-unsafe-webgpu'] });
try {
  const errors = [];
  const page = await (await browser.newContext({ viewport: { width: 960, height: 600 } })).newPage();
  page.on('pageerror', (e) => errors.push(e.message));
  page.on('console', (m) => { if (m.type() === 'error') errors.push(m.text().slice(0, 400)); });
  await page.addInitScript(() => {
    window.acTOKEN = 'jeffrey';
    try {
      if (!sessionStorage.getItem('set')) {
        localStorage.setItem('ac:fps-hud', '1');
        // An expired Rax diagnostic session must not switch off AC's meter.
        localStorage.setItem('rax:debug-until', String(Date.now() - 60000));
        sessionStorage.setItem('set', '1');
      }
    } catch {}
  });
  await page.goto(`http://127.0.0.1:${app.server.address().port}/?debug&console=1`);
  const state = () => page.evaluate(() => window.rax?.state());
  for (const end = Date.now() + 20000; Date.now() < end; await delay(100)) { const s = await state(); if (s?.connected && s.you.seated && s.you.x !== null) break; }
  assert.ok((await state())?.you.seated, 'seated in the room');
  await page.mouse.click(480, 300);
  await delay(2500);
  if (out) await page.screenshot({ path: join(out, 'hitboxes.png') });
  assert.deepEqual(errors.filter((e) => /rax frame|is not a function/.test(e)), [], 'the debugging layer draws without a thrown frame');
  assert.equal(await page.evaluate(() => localStorage.getItem('ac:fps-hud')), '1', 'and it was left on');

  // Start the real arrival sequence. The stage now assigns its guns by
  // seat, so this rendering check shouldn't depend on a specific pickup.
  const match = app.rooms.get(STAGE).match;
  match.setStageScheme('flying-heads');
  match.openingWaveAt = match.tick + 15;
  for (const end = Date.now() + 10000; Date.now() < end && match.heads.length < 2;) await delay(50);
  assert.equal(match.heads.length, 2, 'the first two enemies spawned');
  await page.waitForFunction(tick => window.raxDebug().tick >= tick, match.heads[1].born + 25);
  assert.deepEqual(errors.filter(e => e.includes('rax frame')), [], 'enemy arrivals drew through countdown zero');

  // A frame made to throw: the canvas's context is asked for by nothing here, so break a thing every step reads.
  await page.evaluate(() => { window.raxWas = Math.hypot; Math.hypot = () => { throw new Error('made to fail'); }; });
  await page.waitForSelector('[role=alertdialog]', { timeout: 15000 });
  const text = await page.textContent('[role=alertdialog]');
  assert.match(text, /stopped drawing: made to fail/);
  assert.equal(await page.evaluate(() => localStorage.getItem('ac:fps-hud')), '0', 'the optional layer was put down, and stays down for the next page');
  if (out) await page.screenshot({ path: join(out, 'stopped.png') });
  await page.evaluate(() => { Math.hypot = window.raxWas; });
  await page.waitForSelector('[role=alertdialog]', { state: 'detached', timeout: 5000 });
  const reports = await (await fetch(`http://127.0.0.1:${app.server.address().port}/stalls`)).json();
  assert.ok(reports.frameErrors.some(r => r.kind === 'Error'), 'persistent failure reached the Rax server');
  await page.evaluate(() => { Math.hypot = () => { throw new Error('second failure'); }; });
  await page.waitForSelector('[role=alertdialog] canvas', { timeout: 15000 });
  await page.waitForFunction(() => performance.getEntriesByType('navigation')[0]?.type === 'reload', null, {timeout: 15000});
  await page.waitForFunction(() => window.rax?.state()?.connected && document.querySelector('#game')?.raxStats?.backend);
  console.log('Console recovered automatically and delivered its frame error report.');
} catch (error) {
  console.error(error); process.exitCode = 1;
} finally {
  await browser.close();
  app.server.close(); app.close?.();
  await rm(dir, { recursive: true, force: true, maxRetries: 5, retryDelay: 200 }).catch(() => {});
}
process.exit(process.exitCode || 0);
