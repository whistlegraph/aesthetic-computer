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
  const look = (yaw, pitch) => a.evaluate((y, p) => rax.look({ yaw: y, pitch: p }), yaw, pitch);
  const snap = async name => { if (out) await a.screenshot({ path: join(out, name + '.png') }); };
  await look(0, 0); await wait(900);
  await snap('court');
  // Hold the throw until it lands.
  await a.keyboard.down('KeyF');
  await wait(420); await snap('throw');
  for (let i = 0; i < 40 && !(m.seats[sa].snow > 0); i++) { put(sb, 0, 2); await wait(100); }
  await wait(120); await snap('hit');
  await a.keyboard.up('KeyF');
  assert.ok(m.seats[sa].snow > 0, 'the ball landed');
  assert.ok((await a.evaluate(() => rax.describe())).includes('snowball fight'));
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
