// node rax/test/monowheel-browser.mjs
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { STAGE } from '../world.mjs';

const stateDir = await mkdtemp(join(tmpdir(), 'rax-wheel-'));
const app = createRaxServer({ stateDir, guests: true, listHandles: async () => [], verifyIdentity: async token => ({handle:token,sub:'test-wheel'}) });
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  browser = await chromium.launch({
    channel: existsSync('/Applications/Google Chrome.app') ? 'chrome' : undefined,
  });
  const page = await browser.newPage({ viewport: { width: 900, height: 560 } });
  const errors = [];
  page.on('pageerror', (e) => errors.push(e.message));
  await page.addInitScript(() => {
    window.acTOKEN = 'wheelpilot';
    localStorage.setItem('rax-stats','1');
    const buttons = Array.from({ length: 17 }, () => ({ value: 0, pressed: false }));
    window.testPad = {
      id: 'Xbox Controller',
      index: 0,
      connected: true,
      mapping: 'standard',
      axes: [0, 0, 0, 0],
      buttons,
    };
    Object.defineProperty(navigator, 'getGamepads', { value: () => [testPad] });
    const Base = window.WebSocket;
    window.WebSocket = class extends Base {
      constructor(...args) {
        super(...args);
        this.addEventListener('message', (ev) => {
          const data = JSON.parse(ev.data);
          if (data.type === 'snapshot') window.testSnapshot = data;
        });
      }
    };
  });
  await page.goto('http://127.0.0.1:' + app.server.address().port + '/?debug');
  await page.waitForFunction(
    () => window.raxDebug?.().player && window.rax?.state().you.handle === 'wheelpilot' && window.testSnapshot?.bikes?.some((b) => b[0] === 'monowheel-1')
  );
  const match = app.rooms.get(STAGE).match,
    seat = await page.evaluate(() => raxDebug().seat);
  const board = match.bikes.find((b) => b.id === 'monowheel-1');
  async function stand(x,z) {
    const p = match.seats[seat].player;
    Object.assign(p,{ x,z,y:1.7,yaw:0,pitch:0,vx:0,vy:0,vz:0,onGround:true });
    p.life++;
    await page.waitForFunction(([x,z]) => {
      const p = raxDebug().player;
      return p && Math.hypot(p.x-x,p.z-z) < .2;
    },[x,z]);
  }
  async function button(index, pressed) {
    await page.evaluate(async ([i,pressed]) => {
      testPad.buttons[i] = {pressed,value:Number(pressed)};
      await new Promise(done => requestAnimationFrame(() => requestAnimationFrame(done)));
    },[index,pressed]);
  }
  async function tap(index) {
    await button(index,true);
    await button(index,false);
  }
  await stand(3,3);
  const initial = await page.evaluate(() => raxDebug().third);
  await button(3,true);
  assert.equal(await page.evaluate(() => raxDebug().third), initial);
  await button(3,false);
  await page.waitForFunction(before => raxDebug().third !== before, initial);
  await stand(board.x,board.z - .5);
  await button(3,true);
  await page.waitForFunction(() => raxDebug().seat < 0);
  assert.equal(await page.evaluate(() => raxDebug().droneView), false);
  await button(3,false);
  assert.equal(await page.evaluate(() => raxDebug().droneView), false, 'hold release leaves the drone camera alone');
  assert.equal(board.rider,-1);
  await tap(3);
  await page.waitForFunction(() => raxDebug().droneView);
  await button(3,true);
  await page.waitForFunction(() => raxDebug().seat >= 0);
  await button(3,false);
  assert.equal(board.rider,-1,'returning to a body beside the board does not mount it');
  await stand(board.x,board.z - .5);
  const beforeMount = await page.evaluate(() => raxDebug().third);
  await button(3,true);
  assert.equal(board.rider,-1);
  assert.equal(await page.evaluate(() => raxDebug().third),beforeMount);
  await button(3,false);
  await page.waitForFunction((id) => {
    const seat = raxDebug().seat,
      b = testSnapshot.bikes.find((b) => b[0] === id);
    return raxDebug().third && testSnapshot.players[seat].monowheel && b[5] === seat;
  }, board.id);
  await page.evaluate(() => {
    testPad.axes[1] = -0.85;
    testPad.axes[0] = 0.55;
  });
  await page.waitForFunction(() => {
    const p = testSnapshot.players[raxDebug().seat];
    return p.monowheel.speed > 3 && Math.abs(p.monowheel.lean) > 0.18 && Math.hypot(p.vx, p.vz) > 3;
  });
  await page.waitForFunction(() => document.querySelector('#game').raxStats.hudRegions?.some(r => r.id === 'vehicle-speed'));
  assert(match.seats[seat].player.yaw > 260);
  await tap(0);
  await page.waitForFunction(() => {
    const p = testSnapshot.players[raxDebug().seat];
    return p.monowheel && !p.onGround && p.vy > 1;
  });
  await page.evaluate(() => {
    testPad.axes = [0, 0, 0, 0];
  });
  if (process.env.RAX_WHEEL_CAPTURE) await page.screenshot({ path: process.env.RAX_WHEEL_CAPTURE });
  await tap(3);
  await page.waitForFunction(
    (id) =>
      !testSnapshot.players[raxDebug().seat].bike && testSnapshot.bikes.find((b) => b[0] === id)[5] === -1,
    board.id
  );
  assert.equal(await page.evaluate(() => raxDebug().third),true,'stepping off preserves third person');
  const skate = match.bikes.find(b => b.id === 'skateboard-1');
  assert.ok(skate);
  await stand(skate.x,skate.z + .4);
  await tap(3);
  await page.waitForFunction(() => testSnapshot.players[raxDebug().seat].monowheel?.type === 'skateboard');
  await tap(14);
  await page.waitForFunction(() => !testSnapshot.players[raxDebug().seat].bike);
  // A normal cabin vehicle has the same input path, without a forced chase camera.
  const cabin = {id:'bike-cabin-test',x:2,y:2.7,z:-6,yaw:0,rider:-1,vy:0,lidAt:-9999};
  match.bikes.push(cabin);
  await stand(cabin.x,cabin.z+.5);
  const beforeCabin = await page.evaluate(() => raxDebug().third);
  await tap(3);
  await page.waitForFunction(() => testSnapshot.bikes.find(b => b[0]==='bike-cabin-test')?.[5] === raxDebug().seat);
  assert.equal(await page.evaluate(() => raxDebug().third),beforeCabin);
  await page.keyboard.press('b');
  await page.waitForFunction(() => !testSnapshot.players[raxDebug().seat].bike);
  const other = {...cabin,id:'bike-@other',owner:'other',x:5,z:5,rider:-1};
  match.bikes.push(other);
  await stand(other.x,other.z+.4);
  await tap(3);
  await page.waitForFunction(before => raxDebug().third !== before,beforeCabin);
  assert.equal(other.rider,-1,'an unavailable bike leaves Y available for camera');
  assert.deepEqual(errors, []);
  console.log('Y tap switches POV or boards/leaves vehicles, Y hold transfers body/drone without a tap, D-pad and keyboard aliases work.');
} finally {
  await browser?.close();
  await app.close();
  await rm(stateDir, { recursive: true, force: true });
}
