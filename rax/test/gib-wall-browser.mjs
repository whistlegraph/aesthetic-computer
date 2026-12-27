// 📽️ A death played again on the Gib Room's wall, wet: a shot body and a long fall, both on the ice.
// RAX_CAPTURE=dir keeps the pictures, RAX_GL draws it on the older card.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdir, mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { GIB_ROOM } from '../partitions.mjs';
import { STAGE } from '../world.mjs';

const dir = await mkdtemp(join(tmpdir(), 'gibwall-')), out = process.env.RAX_CAPTURE;
const wait = ms => new Promise(r => setTimeout(r, ms));
const until = async (ok, ms, what) => { for (let t = 0; t < ms && !ok(); t += 10) await wait(10); assert.ok(ok(), what); };
const app = createRaxServer({ stateDir: dir, guests: true, keeper: 'host', listHandles: async () => [],
  verifyIdentity: async token => ({ handle: token, sub: 'test:' + token }), resolveHandleColors: async () => null });
let browser;
try {
  if (out) await mkdir(out, { recursive: true });
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  const base = 'http://127.0.0.1:' + app.server.address().port, errors = [];
  browser = await chromium.launch({ channel: 'chrome', args: ['--enable-unsafe-webgpu', '--ignore-gpu-blocklist', '--mute-audio',
    ...(process.platform === 'darwin' ? ['--use-angle=metal'] : []), '--disable-background-timer-throttling', '--disable-renderer-backgrounding'] });
  for (const way of process.env.RAX_WAY ? [process.env.RAX_WAY] : ['shot', 'ice']) {
    const set = await fetch(base + '/raxbowl/mode', { method: 'POST', body: JSON.stringify({ mode: 'ice' }), headers: { authorization: 'Bearer host', 'content-type': 'application/json' } });
    assert.ok(set.ok, 'mode ' + way);
    const page = await (await browser.newContext({ viewport: { width: 1280, height: 720 } })).newPage();
    page.on('pageerror', e => errors.push(e.message));
    page.on('console', m => { if (/validation error|parsing WGSL|shader.*failed/i.test(m.text())) errors.push(m.text().slice(0, 300)); });
    await page.addInitScript(n => { window.acTOKEN = n; window.RTCPeerConnection = undefined; }, way);
    await page.goto(base + '/?debug&sun=.42' + (process.env.RAX_GL ? '&gl' : ''));
    await page.waitForFunction(() => window.raxDebug?.().seat >= 0 && raxDebug().player, null, { timeout: 25000 });
    await wait(4000);
    const room = app.rooms.get(STAGE), m = room.match, seat = await page.evaluate(() => raxDebug().seat);
    const member = [...room.sessions.values()].find(s => s.seat === seat), body = () => m.seats[seat].player;
    const p = body(); delete p.skyEntry; delete m.seats[seat].entryUntil;
    if (way === 'ice') {
      Object.assign(p, { x: 20, z: 0, y: 71.7, vx: 0, vy: 0, vz: 0, health: 100, onGround: false });
      await until(() => !body().alive, 9000, 'the fall bursts');
    } else {
      Object.assign(p, { x: 20, z: 0, y: 1.7, vx: 0, vy: 0, vz: 0, health: 100, onGround: true });
      await until(() => body().onGround, 6000, 'stands'); await wait(1500);
      const q = body(); m.damage(seat, 100, -1); q.gibbed = true;
      m.emit('gib', { seat, attacker: -1, kind: 'shot', zone: 'torso', at: { x: q.x, y: q.y - .8, z: q.z }, hit: { x: q.x, y: q.y - .6, z: q.z - .1 }, dir: { x: -.6, y: 0, z: .8 } });
    }
    await wait(150);
    if (out) await page.screenshot({ path: join(out, way + '-live.png') });
    console.log(way, 'midlife', JSON.stringify(body().midlife));
    await page.mouse.click(640, 360);
    await page.evaluate(() => raxLook({ yaw: 0, pitch: 0 }));
    await page.keyboard.down('w'); // through the ring, as a player goes
    const inShop = () => [...app.rooms.get(GIB_ROOM)?.sessions.values() || []].some(s => s.handle === way);
    await until(() => inShop() || body()?.midlife?.phase === 'hall', 8000, 'reaches the hall');
    await page.keyboard.up('w');
    await wait(400); if (!inShop()) member.crossShop();
    await until(inShop, 6000, 'in the shop');
    const shop = app.rooms.get(GIB_ROOM), me = [...shop.sessions.values()].find(s => s.handle === way);
    await wait(1500);
    Object.assign(shop.match.seats[me.seat].player, { x: 0, z: 0, vx: 0, vz: 0 });
    await page.evaluate(() => raxLook({ yaw: 0, pitch: 6 }));
    await wait(700);
    if (out) await page.screenshot({ path: join(out, way + '-room.png') });
    await page.evaluate(() => document.querySelector('#gib-replay').click()); // the whole window
    await wait(100);
    for (let k = 0; k < 16; k++) { if (out) await page.screenshot({ path: join(out, `${way}-wall-${String(k).padStart(2, '0')}.png`) }); await wait(250); }
    const frames = await page.evaluate(() => new Promise(done => { const T = []; let last = performance.now(); const go = now => { T.push(now - last); last = now; T.length < 240 ? requestAnimationFrame(go) : done(T.slice(2).sort((x, y) => x - y)); }; requestAnimationFrame(go); }));
    console.log(way, 'frame ms: median', frames[frames.length >> 1].toFixed(1), '95th', frames[Math.floor(frames.length * .95)].toFixed(1));
    await page.context().close();
  }
  assert.deepEqual(errors, []);
  console.log('Gib wall passed');
} finally {
  await browser?.close();
  await app.close();
  await rm(dir, { recursive: true, force: true });
}
