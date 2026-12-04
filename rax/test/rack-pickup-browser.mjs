// Run with node rax/test/rack-pickup-browser.mjs to exercise RT through the client and socket.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { STAGE, STAGE_RACK } from '../world.mjs';

const stateDir = await mkdtemp(join(tmpdir(), 'rax-rack-'));
const app = createRaxServer({ guests: true, stateDir, listHandles: async () => [] });
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  browser = await chromium.launch({ channel: existsSync('/Applications/Google Chrome.app') ? 'chrome' : undefined, args: ['--enable-unsafe-webgpu'] });
  const page = await browser.newPage({ viewport: { width: 760, height: 480 } });
  page.setDefaultTimeout(15000);
  const errors = [];
  page.on('pageerror', error => errors.push(error.message));
  await page.addInitScript(() => {
    const buttons = Array.from({ length: 18 }, () => ({ pressed: false, value: 0 }));
    const pad = { id: 'rack-test', index: 0, mapping: 'standard', connected: true, axes: [0, 0, 0, 0], buttons };
    Object.defineProperty(navigator, 'getGamepads', { value: () => [pad] });
    window.setRT = value => { buttons[7].value = value; buttons[7].pressed = value > .5; };
  });
  await page.goto('http://127.0.0.1:' + app.server.address().port + '/?debug');
  await page.waitForFunction(() => window.raxDebug?.().player);
  const match = app.rooms.get(STAGE).match;
  const player = match.seats.find(Boolean).player;
  const smg = match.items.get('house-smg-stage');
  Object.assign(player, { x: smg.x, y: 1.7, z: STAGE_RACK.z - 1.8, yaw: 0, pitch: -19, vx: 0, vy: 0, vz: 0 });
  player.life++;
  await page.waitForFunction(z => Math.abs(raxDebug().player.z - z) < .08, player.z);
  await page.evaluate(() => raxLook({ yaw: 0, pitch: -19 }));
  await page.waitForFunction(() => raxDebug().focus === 'house-smg-stage');
  const rounds = smg.ammo;
  await page.evaluate(() => setRT(1));
  await page.waitForFunction(() => rax.state().you.holding === 'house-smg-stage');
  const gun = match.held(player.seat);
  assert.equal(gun?.id, 'house-smg-stage');
  await page.waitForFunction(t => raxDebug().tick > t, match.tick + 12);
  assert.equal(gun.ammo, rounds, 'holding pickup through the reach cannot fire the SMG');
  await page.evaluate(() => setRT(0));
  await page.waitForFunction(t => raxDebug().tick > t, match.tick + 6);
  await page.evaluate(() => setRT(1));
  await page.waitForFunction(t => raxDebug().tick > t, match.tick + 18);
  assert(gun.ammo < rounds, 'the next RT squeeze fires');
  assert.deepEqual(errors, []);
  console.log('RT selected the SMG, reached, and fired on the next squeeze.');
} finally {
  await browser?.close();
  await app.close();
  await rm(stateDir, { recursive: true, force: true });
}
