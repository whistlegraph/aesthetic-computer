// node rax/test/sideflip-browser.mjs
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { setTimeout as delay } from 'node:timers/promises';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';

const dir = await mkdtemp(join(tmpdir(), 'rax-sideflip-'));
const app = createRaxServer({guests:true, oneRoom:true, stateDir:dir, listHandles:async()=>[]});
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  browser = await chromium.launch({ ...(existsSync('/Applications/Google Chrome.app') ? {channel:'chrome'} : {}), args:['--enable-unsafe-webgpu'] });
  const page = await browser.newPage({viewport:{width:640,height:400}});
  const errors = [];
  page.on('pageerror', e => errors.push(e.message));
  await page.goto('http://127.0.0.1:' + app.server.address().port + '/?debug=1');
  await page.waitForFunction(() => window.rax?.state().you.seated && window.raxDebug().player);
  await page.evaluate(async () => {
    window.raxLook({yaw:0,pitch:0});
    const { Projector } = await import('./project.mjs');
    const camera = Projector.prototype.camera;
    window.flips = [];
    Projector.prototype.camera = function(eye, target, aspect, roll, shortFov) {
      camera.call(this, eye, target, aspect, roll, shortFov);
      if (shortFov && window.flips.length < 400) window.flips.push({
        roll: roll || 0, forward:[...this.forward], up:[...this.up],
      });
    };
  });
  const match = app.rooms.get('origin').match;
  const seat = await page.evaluate(() => window.raxDebug().seat);
  const rail = match.items.get('house-railgun-stage');
  rail.holder = seat;
  const target = {id:'flip-target', total:0, box:{xMin:-8, xMax:8, yMin:0, yMax:12, zMin:-1.5, zMax:-1.4}};
  match.targets.push(target);
  await page.waitForFunction(id => window.raxDebug().holding === id, rail.id);

  // Both tricks have clear ground around the same heading.
  for (const [key, side] of [['KeyD', 1], ['KeyA', -1]]) {
    while(match.tick < rail.ready) await delay(10);
    Object.assign(match.seats[seat].player, {x:0, y:1.7, z:-3, vx:0, vy:0, vz:0, onGround:true});
    await page.waitForFunction(() => Math.abs(window.raxDebug().player.z+3) < .2);
    await page.evaluate(() => { window.raxLook({yaw:0,pitch:0}); window.flips.length=0; });
    await page.keyboard.down('Shift');
    await page.keyboard.down(key);
    await page.keyboard.press('Space');
    await page.waitForFunction(side => window.flips.some(f => -f.roll*side > .65 && -f.roll*side < 2.6), side, {timeout:3500});
    const before = target.total;
    await page.keyboard.down('KeyE');
    await page.waitForTimeout(55);
    await page.keyboard.up('KeyE');
    const end = Date.now() + 1000;
    while (Date.now() < end && target.total === before) await delay(10);
    assert(target.total > before, 'the authoritative shot hit the target ahead during the flip');
    const shot = match.events.findLast(e => e.type === 'shot' && e.seat === seat && e.beam);
    assert(shot && Math.abs(shot.beam.z - target.box.zMin) < .02);
    await page.keyboard.up(key);
    await page.keyboard.up('Shift');
    await page.waitForFunction(side => {
      const flipped = window.flips.findIndex(f => -f.roll*side > 4.8);
      return flipped >= 0 && window.flips.slice(flipped).some(f => Math.abs(f.roll) < .03);
    }, side, {timeout:3500});
    const frames = await page.evaluate(() => window.flips);
    const quarter = frames.find(f => -f.roll*side > .65 && -f.roll*side < 2.6);
    assert(quarter.up[0] * side < -.5, 'the rendered head tips to the side of travel');
    assert(quarter.forward[2] > .99, 'aim stays forward while the world banks');
    assert(frames.at(-1).up[1] > .99, 'the world settles upright');
    assert(match.seats[seat].player.x * side < -.15, 'the server moved the body in the same direction');
    await page.waitForTimeout(500);
  }
  assert.deepEqual(errors, []);
  console.log('Both keyboard side flips tip the first-person camera toward travel, hold forward aim and settle upright.');
} finally {
  await browser?.close();
  await app.close();
  await rm(dir,{recursive:true,force:true});
}
