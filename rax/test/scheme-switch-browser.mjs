import assert from 'node:assert/strict';
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import WebSocket from 'ws';
import { createRaxServer } from '../server.mjs';
import { PROTOCOL, STAGE } from '../world.mjs';
import { SCHEME_SWITCH } from '../stage-furniture.mjs';

const dir = await mkdtemp(join(tmpdir(), 'rax-wave-switch-'));
const app = createRaxServer({
  guests: true,
  stateDir: dir,
  listHandles: async () => [],
});
let browser, watch;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  const host = '127.0.0.1:' + app.server.address().port;
  browser = await chromium.launch(
    existsSync('/Applications/Google Chrome.app') ? { channel: 'chrome' } : {},
  );
  const page = await browser.newPage({ viewport: { width: 720, height: 450 } });
  const errors = [];
  page.on('pageerror', (e) => errors.push(e.message));
  await page.addInitScript(() => {
    const pad = (window.testPad = {
      id: 'Xbox Controller',
      connected: true,
      mapping: 'standard',
      index: 0,
      axes: [0, 0, 0, 0],
      buttons: Array.from({ length: 17 }, () => ({ pressed: false, value: 0 })),
    });
    Object.defineProperty(navigator, 'getGamepads', { value: () => [pad] });
  });
  await page.goto('http://' + host + '/?debug');
  await page.waitForFunction(
    () => window.raxDebug?.().seat >= 0 && raxDebug().tick > 3,
  );
  await page.locator('#game').click({ position: { x: 120, y: 100 } });
  const match = app.rooms.get(STAGE).match;
  watch = new WebSocket(
    'ws://' + host + '/play?protocol=' + PROTOCOL + '&watch=1&room=' + STAGE,
  );
  let snapshot;
  watch.on('message', (raw) => {
    const d = JSON.parse(raw);
    if (d.type === 'snapshot') snapshot = d;
  });
  await once(watch, 'open');
  async function waitFor(check) {
    for (let i = 0; i < 250; i++) {
      if (check()) return;
      await new Promise((resolve) => setTimeout(resolve, 40));
    }
    assert(check());
  }
  async function stand() {
    const body = match.seats.find(Boolean).player;
    Object.assign(body, {
      alive: true,
      health: 100,
      respawnAt: 0,
      x: SCHEME_SWITCH.x,
      y: 1.7,
      z: SCHEME_SWITCH.z + 1.7,
      yaw: 180,
      pitch: -21,
      vx: 0,
      vy: 0,
      vz: 0,
      onGround: true,
    });
    await page.waitForFunction((x) => {
      raxLook({ yaw: 180, pitch: -21 });
      return Math.abs((raxDebug().player?.x ?? 0) - x) < 0.15;
    }, SCHEME_SWITCH.x);
  }
  for (const input of ['E', 'RT']) {
    await stand();
    if (input==='RT' && await page.evaluate(()=>raxDebug().wristOpen)) {
      await page.keyboard.press('Escape');
      await page.waitForFunction(()=>!raxDebug().wristOpen);
    }
    if (input === 'E') {
      if (process.env.RAX_SWITCH_PREVIEW)
        await page.screenshot({ path: process.env.RAX_SWITCH_PREVIEW });
      await page.keyboard.press('e');
    } else {
      await page.evaluate(() => {
        testPad.buttons[7] = { pressed: true, value: 1 };
      });
    }
    await waitFor(() => snapshot?.stageScheme === 'flying-heads');
    assert(snapshot.schemeStartTick > snapshot.tick);
    assert(snapshot.items.some((it) => it.stageSlot === 0));
    assert(
      !snapshot.balloons &&
        !snapshot.items.some((it) => it.id.startsWith('house-nade-')),
    );
    if (input === 'RT')
      await page.evaluate(() => {
        testPad.buttons[7] = { pressed: false, value: 0 };
      });
    if (input === 'RT') {
      const stick = match.items.get('house-chalk-stage'), body = match.seats[0].player;
      const marbleBefore = match.bowlPaint.revision;
      Object.assign(body,{x:stick.x,z:stick.z-.18,y:stick.y+1.7,vx:0,vy:0,vz:0,onGround:true});
      body.life++;
      await page.waitForFunction(() => raxDebug().holding==='house-chalk-stage');
      await page.evaluate(() => rax.look({yaw:0,pitch:-70}));
      await page.evaluate(() => {testPad.buttons[7]={pressed:true,value:1};});
      await waitFor(()=>match.platformPaint.revision>0);
      await page.evaluate(() => {testPad.buttons[7]={pressed:false,value:0};});
      assert.equal(match.bowlPaint.revision,marbleBefore);
    }
    match.damage(0, 150, -1);
    await waitFor(() => snapshot?.stageScheme === 'practice');
    assert(
      snapshot.balloons &&
        snapshot.items.some((it) => it.id === 'house-gun-stage'),
    );
  }
  assert.deepEqual(errors, []);
  console.log(
    'E and controller RT start the shared Flying Heads run. An observer sees the elevator, wipe and restored practice rack.',
  );
} finally {
  watch?.terminate();
  await browser?.close();
  await app.close();
  await rm(dir, { recursive: true, force: true });
}
