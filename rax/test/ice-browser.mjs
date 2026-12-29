// 🧊 The empty ice in a real page: Raxbear on it and nothing else (no mast,
// no ribbons), a walk past where the bowl's lip was, and the bowl back again.
// RAX_CAPTURE=dir keeps the pictures. Runs in puppeteer (Chrome on the card).
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdir, mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import puppeteer from 'puppeteer';
import { createRaxServer } from '../server.mjs';
import { STAGE } from '../world.mjs';
import { homeWindow } from '../bowl-windows.mjs';

const dir = await mkdtemp(join(tmpdir(), 'ice-')), out = process.env.RAX_CAPTURE;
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
  const set = async body => { const r = await fetch(base + '/raxbowl/mode', { method: 'POST', body: JSON.stringify(body), headers: { authorization: 'Bearer host', 'content-type': 'application/json' } }); assert.equal(r.status, 200, await r.text()); };
  await set({ mode: 'ice' });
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
    await page.goto(base + '/~ice?debug&sun=' + sun);
    await page.waitForFunction(() => window.raxDebug?.().seat >= 0 && raxDebug().player && raxDebug().bowlMode === 'ice', { timeout: 40000 });
    return page;
  };
  const a = await enter('rose', .42), b = await enter('fern', .97);
  const m = app.rooms.get(STAGE).match;
  const [sa, sb] = [await a.evaluate(() => raxDebug().seat), await b.evaluate(() => raxDebug().seat)];
  const body = seat => m.seats[seat].player;
  const put = (seat, x, z) => { const p = body(seat); delete p.skyEntry; delete m.seats[seat].entryUntil; Object.assign(p, { x, z, y: 1.7, vx: 0, vy: 0, vz: 0, onGround: true }); };
  const look = (page, yaw, pitch) => page.evaluate((y, p) => rax.look({ yaw: y, pitch: p }), yaw, pitch);
  const snap = async (name, page = a) => { if (out) await page.screenshot({ path: join(out, name + '.png') }); };
  assert.equal(m.focusedBowl, 'ice');
  assert.equal(m.walls.filter(w => !w.ball).length, 1, 'the ice is the one solid');
  await a.bringToFront(); await wait(2500);
  put(sa, 0, -11); put(sb, 3, -4); await look(a, 0, 8); await wait(1200); await snap('middle');
  await look(a, 180, 0); await wait(600); await snap('out');
  assert.ok(!/window/.test(await a.evaluate(() => rax.describe())), 'no doorways are told of');
  // Straight over where the bank, the walkway and the rail were.
  await a.keyboard.down('KeyW'); await wait(3500); await a.keyboard.up('KeyW'); await wait(500);
  console.log('walked to', body(sa).x.toFixed(2), body(sa).y.toFixed(2), body(sa).z.toFixed(2));
  assert.ok(body(sa).z < -20 && Math.abs(body(sa).y - 1.7) < .05 && body(sa).onGround, 'flat all the way');
  await look(a, 0, 0); await wait(500); await snap('back');
  put(sa, 0, -89); await wait(300); await look(a, 180, 0);
  await a.keyboard.down('KeyW'); await wait(2500); await a.keyboard.up('KeyW'); await wait(700);
  console.log('past the block', body(sa).y.toFixed(2), body(sa).z.toFixed(2)); await snap('edge');
  assert.ok(body(sa).z < -91 && Math.abs(body(sa).y - 1.7) < .3, 'and on past the block');
  const cat = m.cat; put(sa, Math.sin(cat.a) * cat.r, Math.cos(cat.a) * cat.r - 2.2); await look(a, 0, -28); await wait(700); await snap('cat');
  // No mast and no ribbons: a jump in the middle is only a jump.
  put(sa, 0, -2.6); await look(a, 90, 0); await wait(300);
  await a.keyboard.press('Space', { delay: 60 }); await a.keyboard.down('KeyW'); await wait(2200);
  assert.ok(!m.ribbons && !body(sa).ribbon && !body(sa).pole, 'nothing to catch'); await snap('run');
  await b.bringToFront(); put(sb, 0, -12); await look(b, 0, 10); await wait(900); await snap('night', b); await a.bringToFront();
  await a.keyboard.up('KeyW');
  console.log('frame', JSON.stringify(await a.evaluate(async () => { let n = 0, t0 = performance.now(); while (performance.now() - t0 < 3000) { await new Promise(requestAnimationFrame); n++; }
    return { fps: Math.round(n / 3), tris: document.querySelector('#game').raxStats?.triangles }; })));
  // Out of Foundry by its window: there is no stone here, so it is to the middle of the ice.
  await b.bringToFront(); await b.goto(base + '/~foundry?debug&sun=.42');
  await b.waitForFunction(() => window.rax?.state()?.you?.seated && !raxDebug().bowlMode, { timeout: 40000 });
  const [key, field] = [...app.rooms].find(([k, r]) => k !== STAGE && r.match.survival && r.clients.size);
  const home = homeWindow(key).home, fs = [...field.clients.values()][0], fp = field.match.seats[fs].player;
  await wait(4000);
  for (let n = 0; n < 6 && field.clients.size; n++) {
    Object.assign(fp, { x: home.x, z: home.z + 1.4, y: 1.7, vx: 0, vy: 0, vz: 0, onGround: true }); delete fp.skyEntry;
    await b.evaluate(() => rax.look({ yaw: 180, pitch: 0 })); await wait(700); if (!n) await snap('window', b);
    await b.keyboard.press('KeyF', { delay: 60 }); await wait(900);
  }
  await b.waitForFunction(() => raxDebug().bowlMode === 'ice', { timeout: 15000 }); await wait(1500); await snap('home', b);
  const back = m.seats.find(s => s && s.player.seat !== sa)?.player;
  console.log('back at', back?.x, back?.y, back?.z);
  assert.ok(back && Math.hypot(back.x, back.z) < 9 && Math.abs(back.y - 1.7) < .1);
  await a.bringToFront();
  await set({ mode: 'open' });
  await a.waitForFunction(() => raxDebug().bowlMode !== 'ice'); await wait(1200); await snap('after');
  assert.ok(m.walls.some(w => w.walk === 'rail'), 'the bowl is back');
  assert.deepEqual(errors, []);
  console.log('The empty ice passed');
} finally {
  await browser?.close();
  await app.close();
  await rm(dir, { recursive: true, force: true });
}
