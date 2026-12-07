// 👀 A look at the device (device.mjs), in pictures: a local rax, one signed-in
// body standing in the open. Through its own eye looking down at its forearm;
// V, and a burst of pictures as the wrist's screen lifts off and the camera
// goes out with it; V again, and the landing; then the wrist raised from
// behind the body (the device docks, the arm comes up).
//   node rax/test/look-device-browser.mjs <out-dir>
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { mkdtemp, mkdir, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { setTimeout as delay } from 'node:timers/promises';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';

const out = process.argv[2];
if (!out) { console.error('look-device-browser.mjs <out-dir>'); process.exit(1); }
await mkdir(out, { recursive: true });
const dir = await mkdtemp(join(tmpdir(), 'rax-look-'));
const app = createRaxServer({ guests: true, stateDir: dir, listHandles: async () => ['jeffrey'],
  verifyIdentity: async (token) => ({ handle: token, sub: `account:${token}` }) });
await app.ready;
app.server.listen(0, '127.0.0.1');
await once(app.server, 'listening');
const browser = await chromium.launch({ ...(existsSync('/Applications/Google Chrome.app') ? { channel: 'chrome' } : {}), headless: true, args: ['--enable-unsafe-webgpu', '--mute-audio'] });
try {
  const errors = [];
  const page = await (await browser.newContext({ viewport: { width: 960, height: 600 }, deviceScaleFactor: 1 })).newPage();
  page.on('pageerror', (e) => errors.push(e.message));
  page.on('response', (r) => { if (r.status() >= 400) errors.push(`${r.status()} ${new URL(r.url()).pathname}`); });
  page.on('console', (m) => { if (m.type() === 'error') errors.push('error: ' + m.text().slice(0, 600)); });
  await page.addInitScript(() => { window.acTOKEN = 'jeffrey'; });
  await page.goto(`http://127.0.0.1:${app.server.address().port}/?debug${process.env.LOOK_DEVICE ? `&device=${process.env.LOOK_DEVICE}` : ''}`);
  const state = () => page.evaluate(() => window.rax?.state());
  for (const end = Date.now() + 20000; Date.now() < end; await delay(100)) { const s = await state(); if (s?.connected && s.you.seated && s.you.x !== null) break; }
  await page.mouse.click(480, 300);
  const shot = (name) => page.screenshot({ path: join(out, `${name}.png`) });
  // (`burst`: pictures as fast as they come for `ms`, each named by how long after the key it was taken.)
  const slow = process.env.LOOK_DEVICE ? 11 / Number(process.env.LOOK_DEVICE) : 1; // (LOOK_DEVICE=1: the flight eleven times slower, ?device=1, since a picture takes a third of a second here)
  const burst = async (name, ms = 800 * slow) => { for (const from = Date.now(); Date.now() - from < ms;) { const at = Date.now() - from; await shot(`${name}-${String(at).padStart(4, '0')}ms`); } };
  await page.evaluate(() => window.rax.walkTo({ x: 0, z: 0 }, { within: 0.4, seconds: 10 })).catch(() => {});
  await page.evaluate(([y, p]) => window.rax.look({ yaw: y, pitch: p }), [Number(process.env.LOOK_YAW || 200), Number(process.env.LOOK_PITCH || -25)]);
  await delay(900); await shot('0-as-it-stands');
  // (A walk goes behind the body by itself the first time: V until the picture is the body's own eye is not knowable from here, so both ways round are taken, twice.)
  for (const round of ['1', '2', '3']) {
    await page.keyboard.press('KeyV');
    await burst(`${round}-v`);
    await delay(500); await shot(`${round}-v-settled`);
  }
  await page.keyboard.press('Tab');
  await burst('5-wrist-up', 900 * slow);
  await delay(600); await shot('5-wrist-up-settled');
  await page.keyboard.press('Escape');
  await burst('6-wrist-down', 900 * slow);
  await delay(600); await shot('6-wrist-down-settled');
  console.log(JSON.stringify({ errors: [...new Set(errors)].slice(0, 8), you: (await state())?.you }, null, 1));
} finally {
  await browser.close();
  await app.close();
  await rm(dir, { recursive: true, force: true }).catch(() => {});
}
