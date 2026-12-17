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
    localStorage.setItem('rax-stats', '1');
    const buttons = Array.from({ length: 18 }, () => ({ pressed: false, value: 0 }));
    const pad = { id: 'rack-test', index: 0, mapping: 'standard', connected: true, axes: [0, 0, 0, 0], buttons };
    Object.defineProperty(navigator, 'getGamepads', { value: () => [pad] });
    const read = KeyboardEvent.prototype.getModifierState;
    KeyboardEvent.prototype.getModifierState = function(key) {
      return key === 'CapsLock' ? !!window.testCaps : read.call(this, key);
    };
    window.setRB = value => { buttons[5].value = value; buttons[5].pressed = !!value; };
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
  await page.waitForFunction(() => {
    const r = document.querySelector('#game').raxStats.hudRegions;
    return ['controls', 'trigger', 'trigger-keys'].every(id => r?.some(b => b.id === id));
  });
  const hud = await page.evaluate(() => document.querySelector('#game').raxStats.hudRegions);
  const hints = hud.find(r => r.id === 'controls');
  for (const r of hud.filter(r => ['trigger', 'trigger-keys', 'worn-wrist', 'sight-control'].includes(r.id)))
    assert(hints.x + hints.w <= r.x || r.x + r.w <= hints.x || hints.y + hints.h <= r.y || r.y + r.h <= hints.y, 'quick controls overlap ' + r.id);
  const gun = match.held(player.seat);
  assert.equal(gun?.id, 'house-smg-stage');
  await page.waitForFunction(t => raxDebug().tick > t, match.tick + 12);
  assert.equal(gun.ammo, rounds, 'holding pickup through the reach cannot fire the SMG');
  await page.evaluate(() => setRT(0));
  await page.waitForFunction(t => raxDebug().tick > t, match.tick + 6);
  // The nearer rack is directly in front. The training balloon is behind us.
  const balloon = match.balloons.balls.find(b => b.tethered) || match.balloons.balls[0];
  assert(balloon);
  const awayYaw = Math.atan2(player.x - balloon.x, player.z - balloon.z) * 180 / Math.PI;
  await page.evaluate(yaw => { raxLook({ yaw, pitch: 0 }); window.testCaps = true; }, awayYaw);
  await page.keyboard.press('CapsLock');
  await page.waitForFunction(()=>raxDebug().keyboardLockEnabled);
  assert.equal(await page.evaluate(()=>raxDebug().lock), null);
  assert.equal(gun.ammo, rounds, 'switching on tracking never fires');
  await page.evaluate(() => { window.testCaps = false; });
  await page.keyboard.press('CapsLock');
  await page.waitForFunction(() => !raxDebug().lock);
  await page.evaluate(async yaw => {
    raxLook({ yaw, pitch: 0 });
    setRB(1);
    await new Promise(done => requestAnimationFrame(() => requestAnimationFrame(done)));
    setRB(0);
  }, awayYaw);
  await page.waitForFunction(t=>raxDebug().tick>t,match.tick+5);
  assert.equal(await page.evaluate(()=>raxDebug().lock),null);
  // Aim at the balloon by hand instead of relying on automatic tracking.
  await page.evaluate(({x,y,z})=>{
    const from=raxDebug().origin;
    raxLook({yaw:Math.atan2(x-from.x,z-from.z)*180/Math.PI,
      pitch:Math.atan2(y-from.y,Math.hypot(x-from.x,z-from.z))*180/Math.PI});
  },balloon);
  await page.evaluate(() => setRT(1));
  await page.waitForFunction(t => raxDebug().tick > t, match.tick + 18);
  assert(gun.ammo < rounds, 'the next RT squeeze fires');
  assert.equal(await page.evaluate(()=>raxDebug().lock),null);
  assert(!match.balloons.balls.includes(balloon), 'a manually aimed burst can pop a balloon');
  assert.deepEqual(errors, []);
  console.log('RT selected the SMG, reached, and fired on the next squeeze.');
} finally {
  await browser?.close();
  await app.close();
  await rm(stateDir, { recursive: true, force: true });
}
