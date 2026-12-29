// 🐻 A look at Raxbear in a real page: the empty ice, and her in each pose from close by, for whoever changes her body
// (raxbear-body.mjs) and cannot see a screen.   node rax/test/bear-look.mjs <out-dir>      CHROME=path picks the browser.
import { once } from 'node:events';
import { mkdtemp, mkdir, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import puppeteer from 'puppeteer-core';
import { createRaxServer } from '../server.mjs';
import { STAGE } from '../world.mjs';
import { MOOD, POSE } from '../raxbear.mjs';

const out = process.argv[2];
if (!out) { console.error('bear-look.mjs <out-dir>'); process.exit(1); }
await mkdir(out, { recursive: true });
const dir = await mkdtemp(join(tmpdir(), 'bear-'));
const app = createRaxServer({ stateDir: dir, guests: true, keeper: 'host', listHandles: async () => [],
  verifyIdentity: async token => ({ handle: token, sub: 'test:' + token }), resolveHandleColors: async () => null });
const wait = ms => new Promise(r => setTimeout(r, ms));
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  const base = 'http://127.0.0.1:' + app.server.address().port;
  await fetch(base + '/raxbowl/mode', { method: 'POST', body: JSON.stringify({ mode: 'ice' }), headers: { authorization: 'Bearer host', 'content-type': 'application/json' } });
  browser = await puppeteer.launch({ headless: 'new', executablePath: process.env.CHROME || '/Applications/Google Chrome.app/Contents/MacOS/Google Chrome',
    args: ['--enable-unsafe-webgpu', '--ignore-gpu-blocklist', ...(process.platform === 'darwin' ? ['--use-angle=metal'] : []), '--mute-audio'] });
  const page = await browser.newPage(), errors = [];
  const [wide, tall] = (process.env.LOOK_SIZE || "1120x630").split("x").map(Number);
  await page.setViewport({ width: wide, height: tall });
  page.on('pageerror', e => errors.push(e.message));
  page.on('console', m => { if (m.type() === 'error' || /validation error|parsing WGSL|shader.*failed|KidLisp/i.test(m.text())) errors.push(m.text().slice(0, 400)); });
  await page.evaluateOnNewDocument(() => { window.acTOKEN = 'rose'; window.RTCPeerConnection = undefined; });
  await page.goto(base + '/~ice?debug&sun=.42');
  await page.waitForFunction(() => window.raxDebug?.().seat >= 0 && raxDebug().player && raxDebug().bowlMode === 'ice', { timeout: 40000 });
  const m = app.rooms.get(STAGE).match, seat = await page.evaluate(() => raxDebug().seat);
  await wait(2500);
  // She is held where she is put: her mind is stopped for the look.
  const cat = m.cat;
  cat.step = () => {};
  const pose = (mood, p, more = {}) => Object.assign(cat, { ice: true, a: 0, r: 8, h: 0, arc: 0, yaw: Math.PI / 2, mood, pose: p, speed: 0, patience: 1, ...more });
  // The body `far` metres from her, round her by `round` degrees (0: in front of her nose), looking at her.
  const stand = async (round, far, pitch = -8) => {
    if (!m.seats[seat]) { console.log('seat gone', JSON.stringify(errors).slice(0, 1500), await page.evaluate(() => JSON.stringify({ c: rax.state?.()?.connected, d: raxDebug().seat })).catch(e => 'page: ' + e.message)); throw Error('seat gone'); }
    const a = cat.yaw + round * Math.PI / 180, p = m.seats[seat].player;
    delete p.skyEntry; delete m.seats[seat].entryUntil;
    Object.assign(p, { x: Math.sin(a) * far, z: 8 + Math.cos(a) * far, y: 1.7, vx: 0, vy: 0, vz: 0, onGround: true, health: 100 });
    await page.evaluate((yaw, pitch) => rax.look({ yaw, pitch }), (a * 180 / Math.PI + 180) % 360, pitch);
  };
  const snap = async name => { await wait(900); await page.screenshot({ path: join(out, name + '.png') }); };
  console.log('backend', await page.evaluate(() => document.querySelector('#game').raxStats?.backend ?? raxDebug().backend ?? null));
  pose(MOOD.sit, POSE.stand); await stand(90, 4.2); await snap('1-stand-side');
  await stand(35, 4); await snap('2-stand-front');
  await stand(0, 3.2, -4); await snap('3-face');
  pose(MOOD.prowl, POSE.stand, { speed: 1.3 }); await stand(90, 4.2); await snap('4-walk');
  pose(MOOD.zoom, POSE.stand, { speed: 9 }); await stand(60, 4.6); await snap('5-run');
  pose(MOOD.sit, POSE.sit); await stand(30, 4); await snap('6-sit');
  pose(MOOD.loaf, POSE.loaf); await stand(40, 4, -14); await snap('7-lying');
  pose(MOOD.swat, POSE.stand); await stand(30, 4); await snap('8-swat');
  pose(MOOD.tumble, POSE.limp, { arc: 1.6, speed: 5 }); await stand(90, 5); await snap('9-thrown');
  console.log('errors', JSON.stringify(errors.filter(e => !/404/.test(e))));
} finally {
  await browser?.close();
  await new Promise(r => app.server.close(r));
  await rm(dir, { recursive: true, force: true });
}
process.exit(0);
