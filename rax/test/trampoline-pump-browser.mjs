// node rax/test/trampoline-pump-browser.mjs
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
  for (const width of [640, 480]) {
    const page = await browser.newPage({ viewport: { width, height: 400 } });
    const errors = [];
    page.on('pageerror', (e) => errors.push(e.message));
    await page.addInitScript(() => {
      localStorage.setItem('rax-stats', '1');
      const pad = {
        id: 'Xbox Controller',
        index: 0,
        connected: true,
        mapping: 'standard',
        axes: [0, 0, 0, 0],
        buttons: Array.from({ length: 17 }, () => ({ pressed: false, value: 0 })),
      };
      window.steer = back => { pad.axes[1] = back; };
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
    const match = app.rooms.get(STAGE).match;
    const p = match.seats[seat].player;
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
    assert(!match.seats[seat].player.sitting && !match.seats[seat].player.wings);
    await page.evaluate(async () => {
      press(1, false);
      await new Promise((r) => setTimeout(r, 100));
      press(1, true); steer(.55);
    });
    await page.waitForFunction(() => rx.at(-1).players[raxDebug().seat]?.footTrick === 'backflip');
    await page.evaluate(() => steer(-.55));
    await page.waitForFunction(() => rx.at(-1).players[raxDebug().seat]?.flipSeries?.count === 1);
    await page.evaluate(() => steer(.55));
    await page.waitForFunction(() => rx.at(-1).players[raxDebug().seat]?.flipSeries?.count === 2, null, {
      timeout: 7000,
    });
    // Once the third turn is underway, release to finish it without initiating a fourth.
    await page.evaluate(() => { press(1, false); steer(0); });
    await page.waitForFunction(
      () => rx.at(-1).players[raxDebug().seat]?.footAward?.name === 'triple flip'
    );
    assert.equal(match.seats[seat].player.footAward.name, 'triple flip');
    assert(!match.seats[seat].player.wings);

    const figures = await page.waitForFunction(
      () => {
        const s = document.querySelector('#game').raxStats;
        if (!s || Math.abs(s.grid.width / s.grid.height - window.innerWidth / window.innerHeight) > 0.02)
          return false;
        const boxes = s.hudRegions || [],
          award = boxes.find((b) => b.id === 'trick-award');
        const qr = boxes.find((b) => ['invite', 'pair', 'invite-link'].includes(b.id));
        const timing = boxes.find((b) => b.id === 'trampoline-timing');
        return timing && award && qr && { timing, award, qr, grid: s.grid };
      },
      null,
      { timeout: 1500 }
    );
    const { award, qr, timing, grid } = await figures.jsonValue();
    for (const b of [qr, award])
      assert(
        timing.x + timing.w <= b.x ||
          b.x + b.w <= timing.x ||
          timing.y + timing.h <= b.y ||
          b.y + b.h <= timing.y,
        JSON.stringify({ timing, b })
      );
    assert(
      award.x >= 0 && award.x + award.w <= grid.width && award.y >= 0 && award.y + award.h <= grid.height
    );
    assert(
      award.x + award.w <= qr.x ||
        qr.x + qr.w <= award.x ||
        award.y + award.h <= qr.y ||
        qr.y + qr.h <= award.y,
      JSON.stringify({ width, award, qr })
    );
    if (process.env.RAX_TRAMPOLINE_TRIPLE_CAPTURE)
      await page.screenshot({ path: process.env.RAX_TRAMPOLINE_TRIPLE_CAPTURE + '-' + width + '.png' });
    assert.deepEqual(errors, []);
    await page.close();
  }
  console.log(
    'Xbox B charges the mat without sitting; release and re-tuck land an unassisted triple. Small HUDs clear the QR.'
  );
} finally {
  await browser?.close();
  await app.close();
}
