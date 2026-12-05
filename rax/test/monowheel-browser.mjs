// node rax/test/monowheel-browser.mjs
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { STAGE } from '../world.mjs';

const stateDir = await mkdtemp(join(tmpdir(), 'rax-wheel-'));
const app = createRaxServer({ stateDir, guests: true, listHandles: async () => [] });
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  browser = await chromium.launch({
    channel: existsSync('/Applications/Google Chrome.app') ? 'chrome' : undefined,
  });
  const page = await browser.newPage({ viewport: { width: 900, height: 560 } });
  const errors = [];
  page.on('pageerror', (e) => errors.push(e.message));
  await page.addInitScript(() => {
    const buttons = Array.from({ length: 17 }, () => ({ value: 0, pressed: false }));
    window.testPad = {
      id: 'Xbox Controller',
      index: 0,
      connected: true,
      mapping: 'standard',
      axes: [0, 0, 0, 0],
      buttons,
    };
    Object.defineProperty(navigator, 'getGamepads', { value: () => [testPad] });
    const Base = window.WebSocket;
    window.WebSocket = class extends Base {
      constructor(...args) {
        super(...args);
        this.addEventListener('message', (ev) => {
          const data = JSON.parse(ev.data);
          if (data.type === 'snapshot') window.testSnapshot = data;
        });
      }
    };
  });
  await page.goto('http://127.0.0.1:' + app.server.address().port + '/?debug');
  await page.waitForFunction(
    () => window.raxDebug?.().player && window.testSnapshot?.bikes?.some((b) => b[0] === 'monowheel-1')
  );
  const match = app.rooms.get(STAGE).match,
    seat = await page.evaluate(() => raxDebug().seat);
  const board = match.bikes.find((b) => b.id === 'monowheel-1'),
    body = match.seats[seat].player;
  Object.assign(body, { x: board.x, z: board.z - 1, y: 1.7, yaw: 0, pitch: 0 });
  body.life++;
  await page.waitForFunction((x) => Math.abs(raxDebug().player.x - x) < 0.1, board.x);
  async function tap(index) {
    await page.evaluate(async (i) => {
      testPad.buttons[i] = { pressed: true, value: 1 };
      await new Promise((done) => requestAnimationFrame(() => requestAnimationFrame(done)));
      testPad.buttons[i] = { pressed: false, value: 0 };
    }, index);
  }
  await tap(14);
  await page.waitForFunction((id) => {
    const seat = raxDebug().seat,
      b = testSnapshot.bikes.find((b) => b[0] === id);
    return raxDebug().third && testSnapshot.players[seat].monowheel && b[5] === seat;
  }, board.id);
  await page.evaluate(() => {
    testPad.axes[1] = -0.85;
    testPad.axes[0] = 0.55;
  });
  await page.waitForFunction(() => {
    const p = testSnapshot.players[raxDebug().seat];
    return p.monowheel.speed > 3 && Math.abs(p.monowheel.lean) > 0.18 && Math.hypot(p.vx, p.vz) > 3;
  });
  assert(match.seats[seat].player.yaw > 260);
  await tap(0);
  await page.waitForFunction(() => {
    const p = testSnapshot.players[raxDebug().seat];
    return p.monowheel && !p.onGround && p.vy > 1;
  });
  await page.evaluate(() => {
    testPad.axes = [0, 0, 0, 0];
  });
  if (process.env.RAX_WHEEL_CAPTURE) await page.screenshot({ path: process.env.RAX_WHEEL_CAPTURE });
  await tap(14);
  await page.waitForFunction(
    (id) =>
      !testSnapshot.players[raxDebug().seat].bike && testSnapshot.bikes.find((b) => b[0] === id)[5] === -1,
    board.id
  );
  assert.deepEqual(errors, []);
  console.log('Pad mounts the shared monowheel in third person, carves, jumps and dismounts.');
} finally {
  await browser?.close();
  await app.close();
  await rm(stateDir, { recursive: true, force: true });
}
