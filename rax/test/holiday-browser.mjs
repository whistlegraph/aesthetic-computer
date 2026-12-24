// 🎄 Two real pages in the holiday bowl: the look by day and by night, a
// thrown ball that lands on the other body, its score on both, and the end.
// RAX_CAPTURE=dir keeps the pictures. Runs in puppeteer (Chrome on the card).
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdir, mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import puppeteer from 'puppeteer';
import { createRaxServer } from '../server.mjs';
import { STAGE } from '../world.mjs';

const dir = await mkdtemp(join(tmpdir(), 'holiday-')), out = process.env.RAX_CAPTURE;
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
  const set = async body => { const r = await fetch(base + '/raxbowl/mode', { method: 'POST', body: JSON.stringify(body), headers: { authorization: 'Bearer host', 'content-type': 'application/json' } }); assert.equal(r.status, 200); };
  await set({ mode: 'holiday', hours: 1 });
  browser = await puppeteer.launch({ headless: 'new', executablePath: process.env.CHROME || '/Applications/Google Chrome.app/Contents/MacOS/Google Chrome',
    args: ['--enable-unsafe-webgpu', '--ignore-gpu-blocklist', '--use-angle=metal', '--disable-background-timer-throttling', '--disable-renderer-backgrounding', '--disable-backgrounding-occluded-windows'] });
  const errors = [];
  const enter = async (name, sun) => {
    const context = await browser.createBrowserContext(), page = await context.newPage();
    await page.setViewport({ width: 1120, height: 630 });
    page.on('pageerror', e => { errors.push(e.message); console.error(e.stack); });
    page.on('console', m => { if (/validation error|parsing WGSL|shader.*failed/i.test(m.text())) errors.push(m.text().slice(0, 400)); });
    // (The Mac this runs on may ask for less motion, and then the ribbons hang still.)
    await page.emulateMediaFeatures([{ name: 'prefers-reduced-motion', value: process.env.RAX_STILL === '1' ? 'reduce' : 'no-preference' }]);
    await page.evaluateOnNewDocument(n => { window.acTOKEN = n; window.RTCPeerConnection = undefined; }, name);
    await page.goto(base + '/~holiday?debug&sun=' + sun);
    await page.waitForFunction(() => window.raxDebug?.().seat >= 0 && raxDebug().player && raxDebug().bowlMode === 'holiday', { timeout: 40000 });
    return page;
  };
  const a = await enter('rose', .42), b = await enter('ice', .97);
  const m = app.rooms.get(STAGE).match;
  const [sa, sb] = [await a.evaluate(() => raxDebug().seat), await b.evaluate(() => raxDebug().seat)];
  const put = (seat, x, z) => { const p = m.seats[seat].player; delete p.skyEntry; delete m.seats[seat].entryUntil; Object.assign(p, { x, z, y: 1.7, vx: 0, vy: 0, vz: 0, onGround: true }); };
  await a.bringToFront();
  await a.keyboard.press('KeyF');
  await wait(2500);
  put(sa, 0, -5); put(sb, 0, 2);
  delete m.seats[sa].snowball;
  const look = (yaw, pitch) => a.evaluate((y, p) => rax.look({ yaw: y, pitch: p }), yaw, pitch);
  const snap = async name => { if (out) await a.screenshot({ path: join(out, name + '.png') }); };
  await look(0, 0); await wait(900);
  await snap('court');
  // Make a ball, hold it, draw it back and let go, until one lands.
  for (let n = 0; n < 5 && !(m.seats[sa].snow > 0); n++) {
    put(sb, 0, 2);
    await a.keyboard.press('KeyF', { delay: 60 });
    await wait(380); if (!n) await snap('pack');
    await wait(900); if (!n) await snap('hold');
    await a.keyboard.down('KeyF');
    await wait(750); if (!n) await snap('pull');
    put(sb, 0, 2);
    await a.keyboard.up('KeyF');
    await wait(180); if (!n) await snap('throw');
    await wait(500);
  }
  await snap('hit');
  assert.ok(m.seats[sa].snow > 0, 'the ball landed');
  assert.ok((await a.evaluate(() => rax.describe())).includes('snowball fight'));
  // A ribbon: caught, run round on, let go.
  put(sa, 0, -2.6); put(sb, 5, 5); await look(90, 0); await wait(300);
  await snap('ribbons');
  await a.keyboard.press('Space', { delay: 60 });
  await a.keyboard.down('KeyW'); await wait(2600);
  assert.ok(m.seats[sa].player.ribbon, 'on a ribbon');
  await snap('swing');
  await b.bringToFront(); await b.evaluate(() => rax.look({ yaw: 225, pitch: 12 })); await wait(500);
  if (out) await b.screenshot({ path: join(out, 'swing-night.png') });
  await a.bringToFront(); await a.keyboard.up('KeyW');
  const held = m.seats[sa].player.ribbon;
  await a.keyboard.press('Space', { delay: 60 }); await wait(700);
  console.log('ribbon', JSON.stringify(held), 'then', JSON.stringify(m.seats[sa].player.ribbon), m.seats[sa].player.y);
  assert.equal(m.seats[sa].player.ribbon, undefined, 'let go');
  put(sa, 0, -9.5); await look(0, 18); await wait(700); await snap('loose'); await wait(900); await snap('loose2');
  // The pole, to the top and onto the hands.
  put(sa, 0, -.8); await look(0, 0); await wait(200);
  await a.keyboard.press('Space', { delay: 60 }); await a.keyboard.down('KeyW');
  await wait(3500); await snap('kick-up');
  for (let n = 0; n < 30 && m.seats[sa].player.pole?.top !== 38; n++) await wait(100);
  await wait(200); assert.equal(m.seats[sa].player.pole?.top, 38);
  await snap('handstand');
  await a.keyboard.up('KeyW');
  await a.keyboard.press('Space', { delay: 60 }); await wait(420); await snap('flip'); await wait(1800);
  put(sb, 5, 5); put(sa, 0, -9); await look(20, 14); await wait(700); await snap('rim');
  await a.keyboard.down('KeyW'); await look(35, 2); await wait(500); await snap('run'); await a.keyboard.up('KeyW');
  console.log('frame', JSON.stringify(await a.evaluate(async () => { let n = 0, t0 = performance.now(), worst = 0, last = t0;
    while (performance.now() - t0 < 3000) { await new Promise(requestAnimationFrame); const t = performance.now(); worst = Math.max(worst, t - last); last = t; n++; }
    return { fps: Math.round(n / 3), worst: Math.round(worst), backend: document.querySelector('#game').raxStats?.backend, tris: document.querySelector('#game').raxStats?.triangles }; })));
  // The same bowl at night, on the other page.
  put(sb, 0, -9); put(sa, 2.5, -4); await b.bringToFront(); await b.evaluate(() => rax.look({ yaw: 15, pitch: 6 })); await wait(1500);
  if (out) await b.screenshot({ path: join(out, 'night.png') });
  await a.bringToFront();
  await set({ mode: 'open' });
  await a.waitForFunction(() => raxDebug().bowlMode !== 'holiday');
  await wait(900); await snap('after');
  assert.deepEqual(errors, []);
  console.log('Lights, snow, a thrown hit and the end of the holiday passed');
} finally {
  await browser?.close();
  await app.close();
  await rm(dir, { recursive: true, force: true });
}
