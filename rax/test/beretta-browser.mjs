// 🔫 The Beretta in a real page: off the top of the maypole, in the hand, fired, loaded, and Raxcat shot with it.
// RAX_CAPTURE=dir keeps the pictures, RAX_GL=1 draws with WebGL.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdir, mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { STAGE, HZ } from '../world.mjs';
import { BERETTA } from '../beretta.mjs';
import { catAt } from '../raxcat.mjs';

const dir = await mkdtemp(join(tmpdir(), 'beretta-')), out = process.env.RAX_CAPTURE;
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
  const mode = m => fetch(base + '/raxbowl/mode', { method: 'POST', body: JSON.stringify({ mode: m }), headers: { authorization: 'Bearer host', 'content-type': 'application/json' } });
  browser = await chromium.launch({ channel: 'chrome', args: ['--enable-unsafe-webgpu', '--ignore-gpu-blocklist', '--use-angle=metal', '--mute-audio', '--disable-background-timer-throttling', '--disable-renderer-backgrounding'] });
  const errors = [], page = await (await browser.newContext({ viewport: { width: 1120, height: 630 } })).newPage();
  page.on('pageerror', e => errors.push(e.message));
  page.on('console', m => { if (/validation error|parsing WGSL|shader.*failed/i.test(m.text())) errors.push(m.text().slice(0, 300)); });
  await page.addInitScript(() => { window.acTOKEN = 'rose'; window.RTCPeerConnection = undefined; });
  await page.goto(base + '/~ice?debug&sun=.42' + (process.env.RAX_GL ? '&gl' : ''));
  await page.waitForFunction(() => window.raxDebug?.().seat >= 0 && raxDebug().player, null, { timeout: 20000 });
  assert.ok((await mode('ice')).ok); // (switched while somebody is there: the gun has to arrive with it)
  await page.waitForFunction(() => raxDebug().bowlMode === 'ice', null, { timeout: 8000 });
  const m = app.rooms.get(STAGE).match, seat = await page.evaluate(() => raxDebug().seat), p = () => m.seats[seat].player, gun = () => m.items.get(BERETTA.id);
  const put = (x, y, z, more) => { delete p().skyEntry; delete m.seats[seat].entryUntil; Object.assign(p(), { x, z, y: 1.7 + y, vx: 0, vy: 0, vz: 0, health: 100, onGround: y === 0, ...more }); };
  const until = async (ok, ms, what) => { for (let t = 0; t < ms && !ok(); t += 10) await wait(10); assert.ok(ok(), what); };
  const snap = async (name, clip) => { if (out) await page.screenshot({ path: join(out, name + '.png'), ...(clip && { clip }) }); };
  const look = (yaw, pitch) => page.evaluate(a => rax.look(a), { yaw, pitch });
  await wait(2500);
  assert.ok(gun() && Math.abs(gun().y - BERETTA.shelf) < .05, 'it lies on the maypole');
  put(0, 18.21, 0, { onGround: false, pole: { spin: 0, turn: 0, top: 38, facing: 1 } });
  await wait(120); await snap('1-top');
  await until(() => gun().holder === seat, 4000, 'taken from the handstand');
  await wait(700); await snap('2-handstand');
  delete p().pole; put(6, 0, 6); await look(20, 2); await wait(1200);
  await snap('3-third');
  await page.mouse.move(900, 200); for (let k = 0; k < 12; k++) await page.mouse.wheel(0, -240); await wait(900);
  await snap('4-first');
  const at = m.tick; await page.keyboard.down('KeyF'); await until(() => gun().ammo < 6, 2000, 'fired'); await page.keyboard.up('KeyF');
  await wait(30); await snap('5-shot'); await wait(260); await snap('6-smoke');
  while (gun().ammo) { const n = gun().ammo; await page.keyboard.press('KeyF', { delay: 40 }); await until(() => gun().ammo < n, 2000, 'round ' + n); await wait(BERETTA.interval * 1000); }
  assert.ok(gun().reloadUntil > m.tick, 'loading'); await wait(200); await snap('7-load'); await wait(330); await snap('7b-load'); await wait(300); await snap('8-load'); await wait(420); await snap('8b-load');
  await until(() => gun().ammo === 6, 3000, 'loaded');
  // A round caught slowly crossing the eye, to be looked at.
  if (out) {
    const o = p();
    m.bullets.push({ id: 99991, by: seat, seat, x: o.x - 1, y: o.y, z: o.z + 1, vx: 2.4, vy: 0, vz: .3, bounces: 0, slug: true, trail: [], life: 5, ttl: 5, born: m.tick });
    await wait(420); await snap('8c-round');
    await page.keyboard.down('KeyZ'); await wait(900); await snap('8d-sights'); await page.keyboard.up('KeyZ'); await wait(500);
    console.log(await page.evaluate(() => [...document.querySelectorAll('img')].map(i => i.src + ' ' + i.naturalWidth + ' ' + i.className + ' ' + i.id).join('|') + ' cursor:' + getComputedStyle(document.querySelector('canvas')).cursor.slice(0, 80)));
  }
  // Raxcat, close by.
  const c = catAt(m.cat); put(c.x + 1.7, 0, c.z + 1.7);
  const aim = () => { const q = catAt(m.cat), o = p(); return { yaw: Math.atan2(q.x - o.x, q.z - o.z) * 180 / Math.PI, pitch: Math.atan2(q.y + .2 - o.y, Math.hypot(q.x - o.x, q.z - o.z)) * 180 / Math.PI }; };
  await wait(500);
  for (let n = 0; n < 6 && m.cat; n++) { const a = aim(); await look(a.yaw, a.pitch); await wait(150); if (!n) await snap('9-cat'); if (!m.cat) break; await page.keyboard.press('KeyF', { delay: 40 }); await wait(230); }
  assert.equal(m.cat, null, 'Raxcat is shot'); await snap('10-gib'); await wait(450); await snap('11-gib'); await wait(900); await snap('12-gib');
  await until(() => m.cat, (BERETTA.back + 2) * 1000, 'and is found again'); await wait(300);
  assert.ok(p().alive);
  assert.deepEqual(errors, []);
  console.log('Beretta passed');
} finally {
  await browser?.close();
  await app.close();
  await rm(dir, { recursive: true, force: true });
}
