// 🎆 Two real pages at the bowl's rail, one by day and one by night: a rocket
// in its holder, its fuse lit with the use key, the climb, the burst, and a
// battery's volley. RAX_CAPTURE=dir keeps the pictures.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdir, mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import puppeteer from 'puppeteer';
import { createRaxServer } from '../server.mjs';
import { STAGE, HZ } from '../world.mjs';
import { WALK } from '../bowl-walk.mjs';
import { FIREWORK, SITES, fuseEnd, fireworkSeason, shellsOf } from '../fireworks.mjs';

const dir = await mkdtemp(join(tmpdir(), 'fireworks-')), out = process.env.RAX_CAPTURE;
const app = createRaxServer({ stateDir: dir, guests: true, keeper: 'host', listHandles: async () => [],
  verifyIdentity: async token => ({ handle: token, sub: 'test:' + token }), resolveHandleColors: async () => null });
const wait = ms => new Promise(r => setTimeout(r, ms));
let browser;
try {
  if (out) await mkdir(out, { recursive: true });
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  const base = 'http://127.0.0.1:' + app.server.address().port;
  browser = await puppeteer.launch({ headless: 'new', executablePath: process.env.CHROME || '/Applications/Google Chrome.app/Contents/MacOS/Google Chrome',
    args: ['--enable-unsafe-webgpu', '--ignore-gpu-blocklist', '--use-angle=metal', '--mute-audio', '--disable-background-timer-throttling', '--disable-renderer-backgrounding', '--disable-backgrounding-occluded-windows'] });
  const errors = [];
  const enter = async (name, sun) => {
    const context = await browser.createBrowserContext(), page = await context.newPage();
    await page.setViewport({ width: 1120, height: 630 });
    page.on('pageerror', e => { errors.push(e.message); console.error(e.stack); });
    page.on('console', m => { if (/validation error|parsing WGSL|shader.*failed/i.test(m.text())) errors.push(m.text().slice(0, 400)); });
    await page.emulateMediaFeatures([{ name: 'prefers-reduced-motion', value: 'no-preference' }]);
    await page.evaluateOnNewDocument(n => { window.acTOKEN = n; window.RTCPeerConnection = undefined; }, name);
    await page.goto(base + '/?debug&sun=' + sun);
    await page.waitForFunction(() => window.raxDebug?.().seat >= 0 && raxDebug().player, { timeout: 40000 });
    return page;
  };
  const day = await enter('rose', .42), night = await enter('ice', .97);
  const m = app.rooms.get(STAGE).match;
  // (Out of season the room's clock is put on New Year's Eve.)
  if (!fireworkSeason(Date.now())) { const shift = Date.UTC(2026, 11, 31, 20) - Date.now(); m.now = () => Date.now() + shift; }
  const [sd, sn] = [await day.evaluate(() => raxDebug().seat), await night.evaluate(() => raxDebug().seat)];
  const put = (seat, x, z, y = WALK.y + 1.7) => { const p = m.seats[seat].player; delete p.skyEntry; delete m.seats[seat].entryUntil; Object.assign(p, { x, z, y, vx: 0, vy: 0, vz: 0, onGround: true }); };
  // A step in from site `n`'s fuse, looking at it.
  const beside = (seat, n, back = 1) => { const s = SITES[n], f = fuseEnd(s); put(seat, f.x - s.out[0] * back, f.z - s.out[1] * back); return s.yaw * 180 / Math.PI; };
  const look = (page, yaw, pitch) => page.evaluate((y, p) => rax.look({ yaw: y, pitch: p }), yaw, pitch);
  const snap = async (page, name) => { if (out) await page.screenshot({ path: join(out, name + '.png') }); };
  const lit = n => m.snapshot().fireworks.find(r => r[0] === n)?.[1];
  // Turn the look of whoever is at (x, z) on the deck to a point in the sky.
  const toward = (page, x, z, at) => look(page, Math.atan2(at[0] - x, at[2] - z) * 180 / Math.PI, Math.atan2(at[1] - WALK.y - 1.7, Math.hypot(at[0] - x, at[2] - z)) * 180 / Math.PI);
  const light = async (page, n) => { for (let k = 0; k < 5 && lit(n) === undefined; k++) { await page.keyboard.press('KeyF', { delay: 60 }); await wait(400); } };

  await day.bringToFront();
  await day.keyboard.press('KeyF'); // (the first press wakes the page: sound and the keys)
  await wait(2500);
  let yaw = beside(sd, 3);
  await look(day, yaw, -8);
  await wait(600);
  await snap(day, '01-rocket');
  assert.equal(lit(3), undefined);
  await light(day, 3);
  assert.ok(lit(3) > 0, 'the use key lit the fuse');
  await snap(day, '02-fuse');
  const shell = shellsOf(SITES[3], lit(3))[0];
  const since = () => (m.tick - lit(3)) / HZ;
  put(sd, 4, 14.6); await toward(day, 4, 14.6, shell.at);
  await wait((FIREWORK.fuse + shell.rise * .6 - since()) * 1000); await snap(day, '03-climb');
  await wait((FIREWORK.fuse + shell.rise + .35 - since()) * 1000); await snap(day, '04-burst');
  await wait(900); await snap(day, '05-burst-late');

  // The battery, by day from across the court and by night from beside it.
  yaw = beside(sd, 10);
  await look(day, yaw, -14);
  await wait(700);
  await snap(day, '06-battery');
  await light(day, 10);
  assert.ok(lit(10) > 0, 'and the battery');
  put(sd, -14.7, 0); await toward(day, -14.7, 0, shellsOf(SITES[10], lit(10))[4].at);
  await wait((FIREWORK.fuse + 3.4) * 1000); await snap(day, '07-volley');
  await wait(1800); await snap(day, '08-finale');
  console.log('frame', JSON.stringify(await day.evaluate(async () => { let n = 0, t0 = performance.now(), worst = 0, last = t0;
    while (performance.now() - t0 < 2000) { await new Promise(requestAnimationFrame); const t = performance.now(); worst = Math.max(worst, t - last); last = t; n++; }
    return { fps: Math.round(n / 2), worst: Math.round(worst), backend: document.querySelector('#game').raxStats?.backend }; })));

  await night.bringToFront();
  await night.keyboard.press('KeyF');
  await wait(2500);
  yaw = beside(sn, 7);
  await look(night, yaw, -8);
  await wait(900);
  await snap(night, '09-night-rocket');
  await light(night, 7);
  await wait(900);
  assert.ok(lit(7) > 0);
  await snap(night, '10-night-fuse');
  // Every other fuse at once, seen from the middle of the court.
  for (const s of SITES) if (lit(s.id) === undefined) m.fireworks.lit.set(s.id, m.tick);
  put(sn, -14.7, 0); await look(night, 90, 48);
  await wait((FIREWORK.fuse + 2.6) * 1000); await snap(night, '11-night-sky');
  await wait(1700); await snap(night, '12-night-sky-late');
  await wait(1500); await snap(night, '13-night-finale');
  assert.deepEqual(errors, []);
  console.log('A lit fuse, a rocket, a battery and a night sky passed');
} finally {
  await browser?.close();
  await app.close();
  await rm(dir, { recursive: true, force: true });
}
