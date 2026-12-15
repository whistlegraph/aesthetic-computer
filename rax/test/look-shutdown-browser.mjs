// 👀 A look at the shutdown, in pictures: a local rax, one signed-in body set
// looking somewhere of its own, then the server is closed under it. A picture
// before, then at 0.3, 1, 3 and 6 seconds gone; the server comes back on the
// same port and there is a picture once the body is seated again.
//   node rax/test/look-shutdown-browser.mjs <out-dir>     (LOOK_THIRD=1: from behind the body; LOOK_QUERY='debug&gl': the WebGL 2 card; LOOK_REDUCED=1: motion reduced)
import { scrollCamera } from './camera-wheel.mjs';
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { mkdtemp, mkdir, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { setTimeout as delay } from 'node:timers/promises';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';

const out = process.argv[2];
if (!out) { console.error('look-shutdown-browser.mjs <out-dir>'); process.exit(1); }
await mkdir(out, { recursive: true });
const dir = await mkdtemp(join(tmpdir(), 'rax-look-'));
const serve = async (port = 0) => {
process.env.RAX_BOWL_WRIST = 'attached';
  const app = createRaxServer({ guests: true, stateDir: dir, listHandles: async () => ['jeffrey'],
    verifyIdentity: async (token) => ({ handle: token, sub: `account:${token}` }) });
  await app.ready;
  app.server.listen(port, '127.0.0.1');
  await once(app.server, 'listening');
  return app;
};
let app = await serve();
const port = app.server.address().port;
const browser = await chromium.launch({ ...(existsSync('/Applications/Google Chrome.app') ? { channel: 'chrome' } : {}), headless: true, args: ['--enable-unsafe-webgpu', '--mute-audio'] });
try {
  const errors = [];
  const page = await (await browser.newContext({ viewport: { width: 960, height: 600 }, ...(process.env.LOOK_REDUCED ? { reducedMotion: 'reduce' } : {}) })).newPage();
  page.on('pageerror', (e) => errors.push(e.message));
  page.on('console', (m) => { if (process.env.LOOK_LOG) console.error(m.type(), m.text().slice(0, 400)); if (m.type() === 'error' && !/ERR_CONNECTION_REFUSED|WebSocket connection|Failed to load resource|Failed to fetch/.test(m.text())) errors.push(m.text().slice(0, 600)); });
  await page.addInitScript(() => { window.acTOKEN = 'jeffrey'; });
  await page.goto(`http://127.0.0.1:${port}/?${process.env.LOOK_QUERY || 'debug'}`);
  const state = () => page.evaluate(() => window.rax?.state());
  const seated = async (ms) => { for (const end = Date.now() + ms; Date.now() < end; await delay(100)) { const s = await state(); if (s?.connected && s.you.seated && s.you.x !== null) return true; } return false; };
  const pose = async () => { const y = (await state())?.you; return y && { x: y.x, y: y.y, z: y.z, yaw: y.yaw, pitch: y.pitch, seated: y.seated }; };
  await seated(20000);
  await page.mouse.click(480, 300); // (the first click: sound and the mouse)
  const shot = async (name) => { await page.screenshot({ path: join(out, `${name}.png`) }); };
  const [x, z] = (process.env.LOOK_AT || '2.5,-2').split(',').map(Number);
  await page.evaluate(([x, z]) => window.rax.walkTo({ x, z }, { within: 0.3, seconds: 10 }), [x, z]).catch(() => {});
  await page.evaluate(([y, p]) => window.rax.look({ yaw: y, pitch: p }), [Number(process.env.LOOK_YAW || 130), Number(process.env.LOOK_PITCH || 12)]);
  if (process.env.LOOK_THIRD) await scrollCamera(page);
  await delay(1500);
  await shot('00-before');
  const poses = { before: await pose() };
  await app.close();
  const gone = Date.now();
  for (const [name, at] of [['01-gone-0.3s', 300], ['02-gone-1s', 1000], ['03-gone-3s', 3000], ['04-gone-6s', 6000]]) {
    await delay(Math.max(0, gone + at - Date.now()));
    await shot(name);
    poses[name] = await pose();
  }
  app = await serve(port);
  // (the way back in: a picture every 150 ms until the body is seated again)
  for (let n = 0; n < 40 && !(await seated(1)); n++) { await shot(`05-return-${String(n).padStart(2, '0')}`); await delay(150); }
  poses.reseated = await seated(30000);
  await delay(300); await shot('05-back');
  poses.back = await pose();
  await delay(2500); await shot('06-back-settled');
  poses.settled = await pose();
  console.log(JSON.stringify({ engine: await page.evaluate(() => document.querySelector('canvas')?.dataset.engine), errors: [...new Set(errors)].slice(0, 8), poses }, null, 1));
} finally {
  await browser.close();
  await app.close().catch(() => {});
  await rm(dir, { recursive: true, force: true }).catch(() => {});
}
