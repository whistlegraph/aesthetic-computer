// Real Xbox + pointer input through a live practice room.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { STAGE, STAGE_HALF } from '../world.mjs';
import { CHALK_COLORS } from '../bowl-chalk.mjs';
import { bowlHeight } from '../skate-bowl.mjs';
const id = 'house-chalk-stage',
  dir = await mkdtemp(join(tmpdir(), 'rax-pastel-'));
const app = createRaxServer({ stateDir: dir, guests: true, listHandles: async () => [] });
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  browser = await chromium.launch({ channel: 'chrome', args: ['--enable-unsafe-webgpu'] });
  const url = 'http://127.0.0.1:' + app.server.address().port + '/?debug';
  const page = await browser.newPage({ viewport: { width: 720, height: 450 } }),
    errors = [];
  page.on('pageerror', (e) => errors.push(e.message));
  page.setDefaultTimeout(7500);
  const observer = await browser.newPage({ viewport: { width: 480, height: 320 } });
  await observer.addInitScript(() => {
    window.seen = []; window.stock = null;
    const WS = window.WebSocket;
    window.WebSocket = class extends WS {
      constructor(...a) {
        super(...a);
        this.addEventListener('message', ({ data }) => {
          const p = JSON.parse(data);
          if (p.type === 'chalk-ops') seen.push(...p.ops);
          if (p.items) window.stock = p.items.find(i=>i.kind==='chalk');
        });
      }
    };
  });
  observer.setDefaultTimeout(7000);
  await observer.goto(url);
  await observer.waitForFunction(() => window.rax?.state().connected);
  await page.addInitScript(() => {
    const p = {
      id: 'Xbox Controller',
      connected: true,
      index: 0,
      mapping: 'standard',
      buttons: Array.from({ length: 17 }, () => ({ pressed: false, value: 0 })),
      axes: [0, 0, 0, 0],
    };
    Object.defineProperty(navigator, 'getGamepads', { value: () => [p] });
    window.pad = p;
    window.rt = (v) => {
      p.buttons[7] = { pressed: v, value: Number(v) };
    };
  });
  await page.goto(url);
  await page.waitForFunction(() => window.raxDebug?.().player);
  const seat = await page.evaluate(() => raxDebug().seat),
    match = app.rooms.get(STAGE).match,
    item = match.items.get(id);
  const body = match.seats[seat].player;
  Object.assign(body, { x: item.x, z: item.z - 0.22, y: 1.7, vx: 0, vy: 0, vz: 0, onGround: true });
  body.life++;
  await page.waitForFunction((id) => raxDebug().holding === id, id);
  await page.evaluate(async()=>{
    pad.buttons[2] = {pressed:true,value:1};
    await new Promise(resolve=>setTimeout(resolve,90));
    pad.buttons[2] = {pressed:false,value:0};
  });
  await observer.waitForFunction(expected=>window.stock?.chalkColor===expected,CHALK_COLORS[1]);
  assert.equal(item.holder,seat);
  await page.evaluate(() => rax.look({ yaw: 0, pitch: -54 }));
  await page.waitForTimeout(160);
  await page.evaluate(() => {
    rt(true);
    pad.axes[2] = 0.52;
  });
  await observer.waitForFunction((seat) => seen.filter((o) => o[0] === seat && o[1] === 0).length >= 5, seat);
  await page.evaluate(() => {
    rt(false);
    pad.axes[2] = 0;
  });
  await page.waitForTimeout(180);
  await page.evaluate(() => rax.look({ yaw: 0, pitch: -54 }));
  if (!(await page.evaluate(() => raxDebug().freeCursor))) await page.keyboard.press('Escape');
  await page.waitForFunction(() => raxDebug().freeCursor);
  const box = await page.locator('#game').boundingBox(),
    mx = box.x + box.width * 0.5,
    my = box.y + box.height * 0.54;
  await page.mouse.move(mx - 55, my);
  await page.mouse.down();
  for (let i = 1; i <= 12; i++) {
    await page.mouse.move(mx - 55 + 10 * i, my + i);
    await page.waitForTimeout(22);
  }
  await page.mouse.up();
  await observer.waitForFunction((seat) => seen.filter((o) => o[0] === seat && o[1] === 1).length >= 3, seat);
  await page.keyboard.press('x');
  await observer.waitForFunction(expected=>window.stock?.chalkColor===expected,CHALK_COLORS[2]);
  assert.equal(item.holder,seat);
  const lines = match.chalk[seat];
  assert.equal(lines.length, 2);
  for (const line of lines) {
    assert(line.length >= 3);
    for (const v of line) assert(Math.abs(v.y - bowlHeight(v.x, v.z, STAGE_HALF)) < 0.06);
  }
  assert.deepEqual(errors, []);
  if (process.env.RAX_CHALK_CAPTURE) await page.screenshot({ path: process.env.RAX_CHALK_CAPTURE });
  console.log(
    'Walk-over picks up physical chalk; Xbox aim and pointer drag each leave a separate line visible to a second client.'
  );
} finally {
  await browser?.close();
  await app.close();
  await rm(dir, { recursive: true, force: true });
}
