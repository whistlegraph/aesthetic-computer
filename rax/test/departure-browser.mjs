// Observe a real socket closing from a second player's camera.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { join } from 'node:path';
import { tmpdir } from 'node:os';
import { chromium } from 'playwright';
import WebSocket from 'ws';
import { createRaxServer } from '../server.mjs';
import { STAGE, CFG, PROTOCOL } from '../world.mjs';

const stateDir = await mkdtemp(join(tmpdir(), 'rax-exit-'));
const app = createRaxServer({ stateDir, guests: true, oneRoom: true, listHandles: async () => [],
  verifyIdentity: async token => ({ handle: token, sub: 'account:' + token }) });
let browser, visitor;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  const host = '127.0.0.1:' + app.server.address().port;
  browser = await chromium.launch({ channel: process.env.RAX_CHROME_CHANNEL || undefined,
    args: ['--enable-unsafe-swiftshader', '--autoplay-policy=no-user-gesture-required'] });
  const errors = [];
  const page = await browser.newPage({ viewport: { width: 720, height: 480 }, reducedMotion: process.env.STILL ? 'reduce' : 'no-preference' });
  await page.addInitScript(() => { window.acTOKEN = 'tester'; localStorage.setItem('ac:fps-hud','1'); });
  page.on('pageerror', e => { errors.push(e.message); console.error(e.stack); });
  await page.goto('http://' + host + '/?debug&gl=1');
  await page.waitForFunction(() => window.raxDebug?.().seat >= 0 && raxDebug().player?.x != null);
  const seat = await page.evaluate(() => raxDebug().seat);
  visitor = new WebSocket('ws://' + host + '/play?room=' + STAGE + '&protocol=' + PROTOCOL + '&account=1');
  await once(visitor, 'open');
  const joined = new Promise((resolve, reject) => {
    const timeout = setTimeout(() => reject(Error('No visitor seat')), 15000);
    visitor.on('message', raw => {
      const frame = JSON.parse(raw);
      if (frame.type === 'presence' && frame.self?.handle === 'nova' && frame.self.seat >= 0) {
        clearTimeout(timeout);
        resolve(frame.self.seat);
      }
    });
  });
  visitor.send(JSON.stringify({ type: 'account', accessToken: 'nova' }));
  const other = await joined;
  const { match } = app.rooms.get(STAGE);
  match.now = () => 0;
  for (const [i, z] of [[seat, -5], [other, 0]]) Object.assign(match.seats[i].player,
    { x: -5, y: CFG.eyeHeight, z, yaw: 0, vx: 0, vy: 0, vz: 0, onGround: true, skyEntry: false });
  await page.evaluate(() => setInterval(() => raxLook({yaw: 0, pitch: 4}), 16));
  await page.waitForFunction(() => Math.abs(raxDebug().player.z + 5) < .3);
  await page.waitForFunction(() => document.querySelector('#game').raxStats?.debugTextPlates?.some(r => r.id === 'player-name'));
  const shot = async name => {
    if (process.env.DEPARTURE_DIR) await page.screenshot({ path: join(process.env.DEPARTURE_DIR, name + '.png') });
  };
  await shot('before');
  visitor.close(1000, 'left');
  await page.waitForFunction(() => document.querySelector('#rax-departure')?.textContent === '@nova left Rax', null, {timeout: 15000});
  const hasName = () => document.querySelector('#game').raxStats?.debugTextPlates?.some(r => r.id === 'departure-name');
  await page.waitForFunction(hasName, null, {timeout: 2500});
  await shot('launch');
  await page.waitForTimeout(300);
  await shot('trail');
  assert.equal(await page.evaluate(() => document.querySelector('#game').raxStats.debugTextPlates.some(r => r.id === 'player-name')), false);
  await page.waitForTimeout(700);
  await shot('embers');
  await page.waitForTimeout(1600);
  assert.equal(await page.evaluate(hasName), false);
  await shot('message');
  await page.waitForFunction(() => document.querySelector('#rax-departure').textContent === '', null, {timeout: 8000});
  assert.deepEqual(errors, []);
  console.log('Saw @nova leave and the name disappear.');
} finally {
  visitor?.terminate();
  await browser?.close();
  await app.close();
  await rm(stateDir, { recursive: true, force: true });
}
