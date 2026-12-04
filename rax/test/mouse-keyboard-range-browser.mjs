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
  await page.goto('http://127.0.0.1:' + app.server.address().port + '/?debug');
  await page.waitForFunction(() => window.raxDebug?.().player);
  const match = app.rooms.get(STAGE).match;
  const seat = match.seats.find(Boolean);
  async function until(check, message) {
    const deadline = Date.now() + 5000;
    while (!check() && Date.now() < deadline) await new Promise(resolve => setTimeout(resolve, 20));
    assert.ok(check(), message);
  }
  await page.keyboard.down('c');
  await until(() => seat.player.crouchT > .65, 'C crouches');
  await page.keyboard.up('c');
  await until(() => seat.player.crouchT < .1, 'release stands up');
  Object.assign(seat.player, {x: 3, z: -5, yaw: 0, vx: 0, vz: 0});
  seat.player.life++;
  await page.waitForFunction(() => Math.abs(raxDebug().player.x - 3) < .1);
  await page.evaluate(() => raxLook({ yaw: 0, pitch: 0 }));
  await page.keyboard.down('Alt');
  await page.keyboard.down('w');
  await until(() => seat.player.vz > 3, 'Alt+W moves');
  await until(() => seat.player.vz > 4, 'walking pace reached');
  assert.ok(seat.player.vz < 6 && seat.player.crouchT < .1, 'Alt walks upright');
  await page.keyboard.up('Alt');
  await until(() => seat.player.vz > 7, 'releasing Alt restores running');
  await page.keyboard.up('w');
  const smg = match.items.get('house-smg-stage');
  Object.assign(seat.player, { x: smg.x, y: 1.7, z: STAGE_RACK.z - 1.8, yaw: 0, pitch: -19, vx: 0, vy: 0, vz: 0 });
  seat.player.life++;
  await page.waitForFunction(z => Math.abs(raxDebug().player.z - z) < .08, seat.player.z);
  await page.evaluate(() => raxLook({ yaw: 0, pitch: -19 }));
  await page.waitForFunction(() => raxDebug().focus === 'house-smg-stage');
  const ammo = smg.ammo;
  await page.locator('#game').click({position:{x:380,y:240}});
  await until(() => match.held(seat.player.seat)?.id === smg.id, 'first mouse click reaches for the aimed rack gun');
  assert.equal(smg.ammo, ammo);
  assert.deepEqual(errors, []);
  console.log('Keyboard crouch and walk and first-click rack pickup passed.');
} finally {
  await browser?.close();
  await app.close();
  await rm(stateDir, { recursive: true, force: true });
}
