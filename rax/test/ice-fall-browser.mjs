// 🧊 Long falls on to the empty ice in a real page: one that hurts, one that
// bursts the body on the block, and one past its edge. RAX_CAPTURE=dir keeps the pictures.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdir, mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { STAGE } from '../world.mjs';

const dir = await mkdtemp(join(tmpdir(), 'icefall-')), out = process.env.RAX_CAPTURE;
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
  const set = await fetch(base + '/raxbowl/mode', { method: 'POST', body: JSON.stringify({ mode: 'ice' }), headers: { authorization: 'Bearer host', 'content-type': 'application/json' } });
  assert.ok(set.ok);
  browser = await chromium.launch({ channel: 'chrome', args: ['--enable-unsafe-webgpu', '--ignore-gpu-blocklist', '--use-angle=metal', '--mute-audio', '--disable-background-timer-throttling', '--disable-renderer-backgrounding'] });
  const errors = [], pages = [];
  for (const name of ['rose', 'fern']) {
    const page = await (await browser.newContext({ viewport: { width: 1120, height: 630 } })).newPage();
    page.on('pageerror', e => errors.push(e.message));
    page.on('console', m => { if (/validation error|parsing WGSL|shader.*failed/i.test(m.text())) errors.push(m.text().slice(0, 300)); });
    await page.addInitScript(n => { window.acTOKEN = n; window.RTCPeerConnection = undefined; }, name);
    await page.goto(base + '/~ice?debug&sun=.42' + (process.env.RAX_GL ? '&gl' : ''));
    await page.waitForFunction(() => window.raxDebug?.().seat >= 0 && raxDebug().player && raxDebug().bowlMode === 'ice', null, { timeout: 20000 }).catch(async e => { console.error(errors, await page.evaluate(() => { const d = window.raxDebug?.(); return d && { seat: d.seat, mode: d.bowlMode, player: !!d.player }; }), page.url()); throw e; });
    pages.push(page);
  }
  const m = app.rooms.get(STAGE).match, [a, b] = pages;
  const [sa, sb] = await Promise.all(pages.map(p => p.evaluate(() => raxDebug().seat)));
  const put = (seat, x, y, z, still) => { const p = m.seats[seat].player; delete p.skyEntry; delete m.seats[seat].entryUntil; Object.assign(p, { x, z, y: 1.7 + y, vx: 0, vy: 0, vz: 0, health: 100, onGround: !!still }); };
  const until = async (ok, ms) => { for (let t = 0; t < ms && !ok(); t += 20) await wait(20); assert.ok(ok()); };
  const snap = async name => { if (out) await b.screenshot({ path: join(out, name + '.png') }); };
  const body = () => m.seats[sa].player;
  await wait(4000);
  put(sa, 20, 26, 0); await until(() => body().onGround, 6000);
  console.log('26 m, health', body().health); assert.ok(body().alive && body().health > 0 && body().health < 100);
  for (const [name, x] of [['block', 20], ['past', 115]]) {
    await until(() => body().alive && !body().skyEntry, 15000);
    put(sb, x, 0, -9, true); await b.evaluate(() => rax.look({ yaw: 0, pitch: -6 })); await b.bringToFront(); await wait(1200);
    const deaths = m.seats[sa].deaths || 0;
    put(sa, x, 70, 0);
    await until(() => !body().alive, 8000);
    console.log(name, 'gibbed', body().gibbed, 'deaths', m.seats[sa].deaths - deaths);
    assert.ok(body().gibbed && m.seats[sa].deaths === deaths + 1);
    await wait(250); await snap(name + '-burst'); await wait(2200); await snap(name + '-after');
  }
  await until(() => body().alive, 20000); await wait(1500);
  await until(() => body().alive && body().onGround, 8000); // stands again
  assert.ok(await a.evaluate(() => raxDebug().player.y) < 3);
  assert.deepEqual(errors, []);
  console.log('Ice falls passed');
} finally {
  await browser?.close();
  await app.close();
  await rm(dir, { recursive: true, force: true });
}
