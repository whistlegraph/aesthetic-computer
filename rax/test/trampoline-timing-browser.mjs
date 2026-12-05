// Sample the real pad in Chromium at a contact phase observed on the room socket.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { TRAMPOLINE as bed } from '../trampoline.mjs';
import { STAGE, CFG } from '../world.mjs';
const dir = await mkdtemp(join(tmpdir(), 'rax-bounce-'));
const app = createRaxServer({ guests: true, stateDir: dir, listHandles: async () => [] });
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  browser = await chromium.launch({ channel: 'chrome', args: ['--enable-unsafe-webgpu'] });
  const page = await browser.newPage({ viewport: { width: 700, height: 430 } }),
    errors = [];
  page.setDefaultTimeout(7500);
  page.on('pageerror', (e) => errors.push(e.message));
  await page.addInitScript(() => {
    localStorage.setItem('rax-stats', '1');
    const pad = {
      connected: true,
      id: 'Xbox Controller',
      index: 0,
      mapping: 'standard',
      axes: [0, 0, 0, 0],
      buttons: Array.from({ length: 17 }, () => ({ pressed: false, value: 0 })),
    };
    const press = (v) => {
      pad.buttons[0] = { pressed: v, value: Number(v) };
      pad.timestamp = performance.now();
    };
    window.press = press;
    Object.defineProperty(navigator, 'getGamepads', { value: () => [pad] });
    const WS = window.WebSocket;
    window.WebSocket = class extends WS {
      constructor(...a) {
        super(...a);
        this.addEventListener('message', ({ data }) => {
          const packet = JSON.parse(data),
            p = packet.type === 'snapshot' && packet.players[window.raxDebug?.().seat];
          if (!p) return;
          window.beat = p.trampolineBeat;

        });
      }
    };
  });
  await page.goto('http://127.0.0.1:' + app.server.address().port + '/?debug');
  await page.waitForFunction(() => window.raxDebug?.().player);
  const seat = await page.evaluate(() => raxDebug().seat),
    p = app.rooms.get(STAGE).match.seats[seat].player;
  Object.assign(p, {
    x: bed.x,
    y: bed.height + CFG.eyeHeight,
    z: bed.z,
    onGround: true,
    vx: 0,
    vy: 0,
    vz: 0,
  });
  p.life++;
  await page.waitForFunction(
    () =>
      window.beat?.phase === 'ready' &&
      document.querySelector('#game').raxStats?.hudRegions?.some((b) => b.id === 'trampoline-timing')
  );
  await page.keyboard.down('Space');
  await page.waitForFunction(() => window.beat?.streak === 1 && beat.phase === 'rise');
  const start = await page.evaluate(() => beat.launch);
  await page.waitForFunction(() => window.beat?.streak === 2 && beat.phase === 'rise');
  const next = await page.evaluate(() => beat.launch);
  await page.keyboard.up('Space');
  assert(next > start);
  await page.waitForFunction(() => window.beat?.result === 'miss' && beat.phase === 'rise');
  assert((await page.evaluate(() => beat.launch)) < next);
  assert.deepEqual(errors, []);
  console.log('Holding Space builds successive rebounds. Letting go gives a passive bounce.');
} finally {
  await browser?.close();
  await app.close();
  await rm(dir, { recursive: true, force: true });
}
