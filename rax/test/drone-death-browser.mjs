// node rax/test/drone-death-browser.mjs
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { setTimeout as delay } from 'node:timers/promises';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { DRONE_RESPAWN_MS, STAGE, STAGE_FLAG, TOWER_DIAL } from '../world.mjs';

const app = createRaxServer({
  guests: false,
  oneRoom: true,
  listHandles: async () => [],
});
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  browser = await chromium.launch(
    existsSync('/Applications/Google Chrome.app') ? { channel: 'chrome' } : {},
  );
  const page = await browser.newPage({ viewport: { width: 720, height: 450 } });
  page.setDefaultTimeout(8000);
  const errors = [],
    uploads = [];
  page.on('pageerror', (e) => errors.push(e.message));
  page.on('request', (r) => {
    if (r.method() === 'POST' && /tapes?/.test(r.url())) uploads.push(r.url());
  });
  await page.addInitScript(() => {
    const pad = {
      id: 'Xbox Controller',
      mapping: 'standard',
      connected: true,
      index: 0,
      axes: [0, 0, 0, 0],
      buttons: Array.from({ length: 17 }, () => ({ value: 0, pressed: false })),
    };
    Object.defineProperty(navigator, 'getGamepads', { value: () => [pad] });
    window.testPad = pad;
  });
  await page.goto('http://127.0.0.1:' + app.server.address().port + '/?debug');
  await page.waitForFunction(
    () => window.raxDebug?.().tick > 5 && raxDebug().seat < 0,
  );
  const room = app.rooms.get(STAGE),
    match = room.match,
    member = [...room.sessions.values()][0];
  const sample = () =>
    page.evaluate(() => {
      const d = raxDebug(),
        camera = document.querySelector('canvas').raxStats.camera;
      return {
        began: d.droneDeathAt,
        dead: d.droneDeathAt !== null,
        tick: d.tick,
        camera,
        dock: d.dock,
        warping: d.warping,
        tapes: [d.hasDeathTape, d.pendingDeathTapes, d.wristSnapshots],
      };
    });
  async function shot() {
    const until = Date.now() + 3000;
    while (
      !match.watchers.some((w) => w.eye === member.eye) &&
      Date.now() < until
    )
      await delay(15);
    const watcher = match.watchers.find((w) => w.eye === member.eye);
    assert(watcher, 'drone is present in the authoritative shot targets');
    match.roundImpact(
      { owner: 0, x: watcher.x, y: watcher.y, z: watcher.z },
      { x: 0, y: 0, z: 1 },
      { watcher },
    );
    assert.equal(member.look, null);
    assert(Math.abs(member.respawnAt - Date.now() - 2000) < 40);
  }
  async function watchesThenReturns() {
    await page.waitForFunction(
      () =>
        raxDebug().droneDeathAt !== null &&
        document.querySelector('canvas').raxStats.camera?.pitch === -22,
    );
    const initial = await sample();
    assert.equal(initial.warping, false);
    assert.equal(initial.dock, null);
    await page.waitForFunction(
      () => performance.now() - raxDebug().droneDeathAt > 1400,
    );
    const later = await sample();
    assert(
      later.dead && later.tick > initial.tick + 15,
      'live snapshots continue during death',
    );
    assert.deepEqual(later.camera, initial.camera);
    assert.deepEqual(later.tapes, [false, 0, 0]);
    await page.waitForFunction(
      () => raxDebug().droneDeathAt === null && raxDebug().warping,
    );
    const elapsed = await page.evaluate(began => performance.now() - began, initial.began);
    assert(elapsed >= DRONE_RESPAWN_MS && elapsed < DRONE_RESPAWN_MS + 700, 'returns at the two-second deadline');
    await page.waitForFunction(
      () => !raxDebug().warping && Math.abs(raxDebug().eye.y - 2.1) < 0.05,
    );
  }
  assert.equal(DRONE_RESPAWN_MS, 2000);
  const yaw = (TOWER_DIAL.yaw * Math.PI) / 180;
  const dockPose = {
    x: TOWER_DIAL.x - Math.sin(yaw) * 2,
    y: TOWER_DIAL.y,
    z: TOWER_DIAL.z - Math.cos(yaw) * 2,
    yaw: TOWER_DIAL.yaw,
    pitch: 0,
  };
  await page.waitForFunction((p) => {
    raxLook(p);
    return raxDebug().focus === 'panel:tower-dial';
  }, dockPose);
  await page.evaluate(() =>
    Object.assign(testPad.buttons[2], { pressed: true, value: 1 }),
  );
  await page.waitForFunction(() => raxDebug().dock?.id === 'panel:tower-dial');
  await page.evaluate(() =>
    Object.assign(testPad.buttons[2], { pressed: false, value: 0 }),
  );
  await shot();
  await watchesThenReturns();
  // Interrupt the inbound warp before it reaches home.
  await page.evaluate(() => raxLook({ x: -5, y: 4, z: 1, yaw: 90, pitch: -5 }));
  await page.keyboard.press('b');
  await page.waitForFunction(() => raxDebug().warping);
  await shot();
  await watchesThenReturns();
  // A flown collision predicts the same death locally and the server's acknowledgement keeps the original timer.
  await page.evaluate((p) => raxLook(p), {
    x: STAGE_FLAG.x,
    y: 2.2,
    z: -1.4,
    yaw: 0,
    pitch: 0,
  });
  await page.evaluate(() => (testPad.axes[1] = -0.9));
  await page.waitForFunction(() => raxDebug().droneDeathAt !== null);
  await page.evaluate(() => (testPad.axes[1] = 0));
  assert(match.events.some((e) => e.type === 'downed' && e.crash && e.solid));
  await watchesThenReturns();
  assert.deepEqual(errors, []);
  assert.deepEqual(uploads, []);
  console.log(
    'Docked gunfire, mid-warp gunfire and a flown mast collision each watched the live world for two seconds and returned home without a tape.',
  );
} finally {
  await browser?.close();
  await app.close();
}
