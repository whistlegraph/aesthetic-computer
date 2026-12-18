// node rax/test/free-walk-browser.mjs
import { scrollCamera } from './camera-wheel.mjs';
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';

// Use the fixture with the equipment rack. The live bowl has no gun pad.
process.env.RAX_FULL_STAGE = '1';
const { createRaxServer } = await import('../server.mjs');
const { STAGE, STAGE_RACK } = await import('../world.mjs');

const dir = await mkdtemp(join(tmpdir(), 'rax-free-walk-'));
process.env.RAX_BOWL_WRIST = 'attached';
const app = createRaxServer({ guests: true, stateDir: dir, listHandles: async () => [] });
const errorAngle = (a, b) => Math.abs(((a - b + 540) % 360 + 360) % 360 - 180);
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  browser = await chromium.launch({channel: existsSync('/Applications/Google Chrome.app') ? 'chrome' : undefined});
  const page = await browser.newPage({viewport: {width: 640, height: 400}});
  const errors = [];
  page.on('pageerror', e => errors.push(e.message));
  page.setDefaultTimeout(12000);
  await page.addInitScript(() => {
    const buttons = Array.from({length: 17}, () => ({value: 0, pressed: false}));
    const pad = window.testPad = {id: 'Xbox Controller', index: 0, connected: true, mapping: 'standard', axes: [0,0,0,0], buttons};
    Object.defineProperty(navigator, 'getGamepads', {value: () => [pad]});
  });
  await page.goto('http://127.0.0.1:' + app.server.address().port + '/?debug');
  await page.waitForFunction(() => window.raxDebug?.().player && raxDebug().tick > 8);
  const match = app.rooms.get(STAGE).match;
  const seat = await page.evaluate(() => raxDebug().seat);
  const sample = () => page.evaluate(() => {
    const {yaw, player, tick, forward} = raxDebug();
    return {camera: yaw, rendered: Math.atan2(forward.x, forward.z) * 180 / Math.PI, ...player, tick};
  });
  const sticks = (x = 0, y = 0, orbit = 0) => page.evaluate(axes => { testPad.axes = axes; }, [x, y, orbit, 0]);
  async function button(index, down) {
    await page.evaluate(async ({index, down}) => {
      testPad.buttons[index] = {value: Number(down), pressed: down};
      await new Promise(done => requestAnimationFrame(() => requestAnimationFrame(done)));
    }, {index, down});
  }
  async function tap(index) {
    await button(index, true);
    await button(index, false);
  }
  async function stand(x, z, pitch = 0) {
    const p = match.seats[seat].player;
    Object.assign(p, {x, z, y: 1.7, vx: 0, vy: 0, vz: 0, yaw: 0, pitch});
    p.life++;
    await page.waitForFunction(({x,z}) => Math.hypot(raxDebug().player.x-x, raxDebug().player.z-z) < .12, {x,z});
    await page.evaluate(pitch => raxLook({yaw: 0, pitch}), pitch);
  }
  async function move(x, y, offset, free, canTurnCamera = false, keys = []) {
    // Compare each new input from rest, after any momentum from the previous stick release.
    await page.waitForFunction(t => raxDebug().tick >= t + 24, (await sample()).tick);
    const from = await sample();
    const wanted = from.camera + offset;
    if (keys.length) {
      for (const key of keys) await page.keyboard.down(key);
    } else await sticks(x, y);
    try {
      await page.waitForFunction(({x, z, wanted, free}) => {
        const {player, yaw} = raxDebug(), target = free ? wanted : yaw;
        const turned = Math.abs(((player.yaw - target + 540) % 360) - 180) < 7;
        return turned && Math.hypot(player.x - x, player.z - z) >= .9;
      }, {x: from.x, z: from.z, wanted, free});
      const to = await sample();
      const travel = Math.atan2(to.x - from.x, to.z - from.z) * 180 / Math.PI;
      assert(errorAngle(travel, wanted) < 22, 'movement follows the screen direction: ' + JSON.stringify({travel, wanted}));
      if (!canTurnCamera) {
        assert(errorAngle(to.camera, from.camera) < 1, 'left stick kept the camera steady');
        assert(errorAngle(to.rendered, from.rendered) < 6, 'the rendered centre ray kept its heading');
      }
      const facing = free ? wanted : to.camera;
      // Let the predicted turn travel to the room before checking its pose.
      for (let i=0; i<15 && errorAngle(match.seats[seat].player.yaw,facing)>=18; i++)
        await page.waitForTimeout(16);
      const authoritative = match.seats[seat].player;
      assert(errorAngle(authoritative.yaw, facing) < 18, 'authoritative facing: ' + JSON.stringify({facing, actual: authoritative.yaw}));
      assert(errorAngle(to.yaw, facing) < 14, 'local facing: ' + JSON.stringify({facing, to}));
      assert.equal(!!to.freeWalk, free);
      return to;
    } finally {
      for (const key of keys) await page.keyboard.up(key);
      await sticks();
    }
  }

  // +Z looks into the scene. Screen right heads toward -X in Rax.
  await stand(5, 1);
  assert.equal(await page.evaluate(() => raxDebug().holding ?? null), null);
  assert.equal(await page.evaluate(() => raxDebug().third), false, 'an idle pad keeps the initial POV');
  // The first empty-handed step keeps the eye: behind the body is chosen, never given (2026-12-12).
  const stepFrom = await page.evaluate(() => raxDebug().tick);
  await page.keyboard.down('w');
  await page.waitForFunction(t => raxDebug().tick >= t + 20, stepFrom);
  assert.equal(await page.evaluate(() => raxDebug().third), false, 'walking empty-handed keeps the initial POV');
  await page.keyboard.up('w');
  await scrollCamera(page);
  await page.waitForFunction(() => raxDebug().third);
  // The wheel stops just behind the head. Step out with View.
  await tap(8);
  await page.waitForFunction(() => raxDebug().boomLength > 1);
  await page.keyboard.down('w');
  await page.waitForFunction(() => raxDebug().third && raxDebug().player.freeWalk);
  await page.keyboard.up('w');
  await page.waitForFunction(() => {
    const {origin, player, forward, yaw} = raxDebug();
    const rendered = Math.atan2(forward.x, forward.z) * 180 / Math.PI;
    return Math.hypot(origin.x - player.x, origin.z - player.z) > 1 && Math.abs(((rendered - yaw + 540) % 360) - 180) < 8;
  });
  await move(0, 0, 180, true, false, ['s']);
  await move(0, 0, -45, true, false, ['w', 'd']);
  await move(0, .75, 180, true);
  const sideways = await move(.75, 0, -90, true);
  await page.waitForFunction(t => raxDebug().tick >= t + 12, sideways.tick);
  let idle = await sample();
  assert(errorAngle(idle.yaw, sideways.yaw) < 1, 'neutral holds the direction last walked');

  await sticks(0, 0, .7);
  await page.waitForFunction(yaw => Math.abs(((raxDebug().yaw - yaw + 540) % 360) - 180) > 60, idle.camera);
  await sticks();
  idle = await sample();
  assert(errorAngle(idle.yaw, sideways.yaw) < 1, 'orbiting at rest leaves the body facing its last direction');
  await move(0, -.75, 0, true);

  await tap(3); // An explicit first-person choice survives the next deliberate stick movement.
  await page.waitForFunction(() => !raxDebug().third);
  await move(0, .75, 180, false);
  await move(0, 0, 90, false, false, ['a']);
  assert.equal(await page.evaluate(() => raxDebug().third), false);
  await tap(3);
  await page.waitForFunction(() => raxDebug().third);

  // A nearby bag cannot take over the camera while walking empty-handed.
  await stand(4, -6);
  await tap(5);
  assert.equal(await page.evaluate(()=>raxDebug().lock), null);
  assert.equal(await page.evaluate(() => raxDebug().third), true);
  await move(.75, 0, -90, true);
  await tap(5);
  await page.waitForFunction(() => !raxDebug().lock);

  const gun = match.items.get('house-smg-stage');
  await stand(gun.x, STAGE_RACK.z - 1.8, -19);
  await page.waitForFunction(id => raxDebug().focus === id, gun.id);
  await button(7, true);
  try { await page.waitForFunction(id => raxDebug().holding === id, gun.id); }
  finally { await button(7, false); }
  await move(0, .75, 180, false);
  await move(0, 0, 180, false, false, ['s']);
  // The first stroke must work even when the hit interrupted an armed
  // third-person view. Keep holding the same key through the fall.
  assert.ok(await page.evaluate(() => raxDebug().third));
  const before = match.seats[seat].player.life;
  await page.keyboard.down('w');
  match.damage(seat,1000,-1);
  try {
    for (let i=0; i<100 && match.seats[seat].player.midlife?.phase!=='hall'; i++)
      await page.waitForTimeout(25);
    const p = match.seats[seat].player;
    assert.equal(p.life,before);
    assert.equal(p.midlife?.phase,'hall');
    await page.locator('.gib-wall:visible').first().waitFor();
    assert.ok(await page.locator('#gib-item').isHidden());
  } finally { await page.keyboard.up('w'); }
  assert.deepEqual(errors, []);
  console.log('Third-person free walk, aim and a held stroke into the Gib Room passed.');
} finally {
  await browser?.close();
  await app.close();
  await rm(dir, {recursive:true, force:true});
}
