// 👀 A look at a drone's training line, in pictures: a local rax, one signed-in
// screen that steps back to a drone, opens Train (T), and starts a drill.
//   node rax/test/look-training-browser.mjs <out-dir> [name]
// LOOK_SIZE=640x360 the viewport, LOOK_DPR=2 the screen's own pixels to a CSS
// pixel, LOOK_QUERY='&console=ff1' more of the address, LOOK_DENSITY=3 a saved density.
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { mkdtemp, mkdir, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { setTimeout as delay } from 'node:timers/promises';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { STAGE } from '../world.mjs';

const out = process.argv[2], name = process.argv[3] || 'training';
if (!out) { console.error('look-training-browser.mjs <out-dir> [name]'); process.exit(1); }
await mkdir(out, { recursive: true });
const dir = await mkdtemp(join(tmpdir(), 'rax-look-training-'));
const app = createRaxServer({ guests: true, stateDir: dir, listHandles: async () => ['jeffrey'],
  verifyIdentity: async (token) => ({ handle: token, sub: `account:${token}` }) });
await app.ready;
app.server.listen(0, '127.0.0.1');
await once(app.server, 'listening');
const [width, height] = (process.env.LOOK_SIZE || '960x600').split('x').map(Number);
const browser = await chromium.launch({ ...(existsSync('/Applications/Google Chrome.app') ? { channel: 'chrome' } : {}), headless: true, args: ['--enable-unsafe-webgpu', '--mute-audio'] });
try {
  const errors = [];
  const page = await (await browser.newContext({ viewport: { width, height }, deviceScaleFactor: Number(process.env.LOOK_DPR || 1) })).newPage();
  page.on('pageerror', (e) => errors.push(e.message));
  page.on('console', (m) => { if (m.type() === 'error') errors.push(m.text().slice(0, 400)); });
  await page.addInitScript((density) => { window.acTOKEN = 'jeffrey'; if (density) (new URLSearchParams(location.search).get('console') === 'ff1' ? localStorage : sessionStorage).setItem('ac-density', density); }, process.env.LOOK_DENSITY || '');
  await page.goto(`http://127.0.0.1:${app.server.address().port}/?room=${STAGE}&debug${process.env.LOOK_QUERY || ''}`);
  const state = () => page.evaluate(() => window.rax?.state());
  for (const end = Date.now() + 20000; Date.now() < end; await delay(100)) { const s = await state(); if (s?.connected && s.you.seated && s.you.x !== null) break; }
  await page.mouse.click(width / 2, height / 2); // (the first click: sound and the mouse)
  const shot = (step) => page.screenshot({ path: join(out, `${name}-${step}.png`) });
  await delay(800);
  await page.keyboard.press('KeyQ'); // (back to a drone)
  await page.waitForFunction(() => window.raxDebug?.().seat === -1, null, { timeout: 8000 }).catch(() => errors.push('never a drone'));
  await delay(1200); await shot('1-drone');
  await page.keyboard.press('KeyT');
  await delay(600); await shot('2-menu');
  await page.keyboard.press('Enter'); // (Start)
  await delay(1500); await shot('3-started');
  await delay(3500); await shot('4-settled');
  console.log(JSON.stringify({ errors: [...new Set(errors)].slice(0, 8), seat: await page.evaluate(() => window.raxDebug?.().seat),
    canvas: await page.evaluate(() => { const c = document.querySelector('canvas'); return [c.width, c.height, c.clientWidth, c.clientHeight]; }) }));
} finally {
  await browser.close();
  await app.close();
  await rm(dir, { recursive: true, force: true }).catch(() => {});
}
