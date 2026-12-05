// node rax/test/trampoline-pad-browser.mjs
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { TRAMPOLINE as mat } from '../trampoline.mjs';
import { STAGE } from '../world.mjs';

const app = createRaxServer({ guests: true, listHandles: async () => [] });
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  browser = await chromium.launch({
    channel: existsSync('/Applications/Google Chrome.app') ? 'chrome' : undefined,
  });
  const page = await browser.newPage({ viewport: { width: 730, height: 480 } });
  const errors = [];
  page.on('pageerror', (e) => errors.push(e.message));
  await page.addInitScript(() => {
    const pad = {
      id: 'Xbox Controller',
      index: 0,
      connected: true,
      mapping: 'standard',
      axes: [0, 0, 0, 0],
      buttons: Array.from({ length: 17 }, () => ({ pressed: false, value: 0 })),
    };
    window.press = (index, pressed) => {
      pad.buttons[index] = { pressed, value: Number(pressed) };
    };
    Object.defineProperty(navigator, 'getGamepads', { value: () => [pad] });
    window.rx = [];
    const WS = window.WebSocket;
    window.WebSocket = class extends WS {
      constructor(...args) {
        super(...args);
        this.addEventListener('message', (ev) => {
          const data = JSON.parse(ev.data);
          if (data.type === 'snapshot') {
            window.rx.push(data);
            if (window.rx.length > 120) window.rx.shift();
          }
        });
      }
    };
  });
  await page.goto('http://127.0.0.1:' + app.server.address().port + '/?debug');
  await page.waitForFunction(() => window.raxDebug?.().player && rx.at(-1)?.trampoline);
  const seat = await page.evaluate(() => raxDebug().seat);
  const p = app.rooms.get(STAGE).match.seats[seat].player;
  Object.assign(p, {
    x: mat.x,
    z: mat.z,
    y: mat.height + 1.7,
    onGround: true,
    vx: 0,
    vy: 0,
    vz: 0,
    life: p.life + 1,
  });
  await page.waitForFunction(() => !!rx.at(-1).players[raxDebug().seat]?.trampoline);
  await page.evaluate(() => press(1, true));
  await page.waitForFunction(() => rx.at(-1).players[raxDebug().seat]?.trampoline?.charge >= 0.999);
  await page.evaluate(() => press(0, true));
  await page.waitForFunction(() => rx.at(-1).players[raxDebug().seat].vy > 18);
  await page.evaluate(() => press(0, false));
  await page.waitForFunction(() =>
    rx.some((row) => row.players[raxDebug().seat]?.footAward?.name === 'triple backflip'),
  );
  const wearingWings = await page.evaluate(() =>
    rx.some((row) => row.players[raxDebug().seat]?.wings !== undefined),
  );
  assert.equal(wearingWings, false, 'a full trampoline flight uses no wings');
  await page.evaluate(() => press(1, false));
  assert.deepEqual(errors, []);
  console.log(
    'Xbox B charges the shared bed, A launches it, and an uninterrupted B tuck lands a triple backflip.',
  );
} finally {
  await browser?.close();
  await app.close();
}
