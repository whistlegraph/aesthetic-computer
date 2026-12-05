// node rax/test/trampoline-pad-browser.mjs
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { TRAMPOLINE as mat, Trampoline } from '../trampoline.mjs';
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
  // Begin a fresh series, from a settled bed and without the crouch assist.
  const match = app.rooms.get(STAGE).match;
  const rider = match.seats[seat].player;
  match.trampoline = new Trampoline();
  delete rider.trampoline;
  delete rider.trampolineBeat;
  Object.assign(rider, {
    x: mat.x,
    z: mat.z,
    y: mat.height + 1.7,
    crouchT: 0,
    onGround: true,
    vx: 0,
    vy: 0,
    vz: 0,
    life: rider.life + 1,
  });
  await page.waitForFunction(
    (life) =>
      rx.at(-1).players[raxDebug().seat]?.life === life &&
      rx.at(-1).players[raxDebug().seat]?.trampolineBeat?.phase === 'ready',
    rider.life,
  );
  async function tapA() {
    await page.evaluate(async () => {
      press(0, true);
      await new Promise((resolve) => requestAnimationFrame(() => requestAnimationFrame(resolve)));
      press(0, false);
    });
  }
  await tapA();
  await page.waitForFunction(() => rx.at(-1).players[raxDebug().seat]?.trampolineBeat?.phase === 'rise');
  const launches = [];
  for (let count = 1; count <= 2; count++) {
    await page.waitForFunction(() => rx.at(-1).players[raxDebug().seat]?.trampolineBeat?.phase === 'push');
    await tapA();
    await page.waitForFunction(
      (n) => {
        const beat = rx.at(-1).players[raxDebug().seat]?.trampolineBeat;
        return beat?.phase === 'rise' && beat.result === 'good' && beat.streak === n;
      },
      count,
      { timeout: 4500 },
    );
    launches.push(await page.evaluate(() => rx.at(-1).players[raxDebug().seat].trampolineBeat.launch));
  }
  assert.ok(launches[1] > launches[0] + 2);
  assert.deepEqual(errors, []);
  console.log(
    'Xbox B charges the shared bed, A launches it, and an uninterrupted B tuck lands a triple, and two timed A taps build the rebound.',
  );
} finally {
  await browser?.close();
  await app.close();
}
