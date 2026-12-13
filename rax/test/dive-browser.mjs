import './enable-cliffs.mjs';
// 🤿 A look at the dive (dive.mjs) in a browser: arrive on the ledge, look over the edge, run off it, and pictures of the fall and the water.
// node test/dive-browser.mjs <out-dir>
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { mkdtemp, mkdir, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { setTimeout as delay } from 'node:timers/promises';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';

const out = process.argv[2];
if (!out) { console.error('dive-browser.mjs <out-dir>'); process.exit(1); }
await mkdir(out, { recursive: true });
const dir = await mkdtemp(join(tmpdir(), 'rax-dive-'));
const app = createRaxServer({ guests: true, stateDir: dir, listHandles: async () => ['jeffrey'],
  verifyIdentity: async (token) => ({ handle: token, sub: `account:${token}` }) });
await app.ready;
app.server.listen(0, '127.0.0.1');
await once(app.server, 'listening');
const browser = await chromium.launch({ ...(existsSync('/Applications/Google Chrome.app') ? { channel: 'chrome' } : {}), headless: true, args: ['--enable-unsafe-webgpu', '--mute-audio'] });
try {
  const errors = [];
  const page = await (await browser.newContext({ viewport: { width: 960, height: 600 } })).newPage();
  page.on('pageerror', (e) => errors.push(e.message));
  page.on('console', (m) => { if (m.type() === 'error') errors.push(m.text().slice(0, 600)); });
  await page.addInitScript(() => { window.acTOKEN = 'jeffrey'; });
  await page.goto(`http://127.0.0.1:${app.server.address().port}/~dive?debug`);
  const state = () => page.evaluate(() => window.rax?.state());
  for (const end = Date.now() + 20000; Date.now() < end; await delay(100)) { const s = await state(); if (s?.connected && s.you.seated && s.you.x !== null) break; }
  await page.mouse.click(480, 300);
  const shot = (name) => page.screenshot({ path: join(out, `${name}.png`) });
  await delay(1500); await shot('01-arrived');
  await page.evaluate(() => window.rax.look({ yaw: 0, pitch: -40 })); await delay(800); await shot('02-over-the-edge');
  await page.evaluate(() => window.rax.look({ yaw: 0, pitch: -10 }));
  void page.evaluate(() => window.rax.move({ fwd: 1, seconds: 1.2 })).catch(() => {});
  await delay(700); await page.keyboard.press('Space');
  for (let n = 3; n <= 8; n++) { await delay(350); await shot(`0${n}-leap`); }
  await delay(1500); await page.evaluate(() => window.rax.look({ yaw: 180, pitch: 25 })); await delay(800); await shot('09-up-at-the-cliff');
  console.log(JSON.stringify({ errors: [...new Set(errors)].slice(0, 8), room: (await state())?.room, you: (await state())?.you }, null, 1));
} finally {
  await browser.close();
  await app.close();
  await rm(dir, { recursive: true, force: true }).catch(() => {});
}
