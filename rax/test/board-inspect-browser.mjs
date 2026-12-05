// node rax/test/board-inspect-browser.mjs
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { STAGE } from '../world.mjs';

const dir = await mkdtemp(join(tmpdir(), 'rax-board-inspect-'));
const app = createRaxServer({
  stateDir: dir,
  guests: true,
  listHandles: async () => [],
});
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  browser = await chromium.launch(existsSync('/Applications/Google Chrome.app') ? { channel: 'chrome' } : {});
  const page = await browser.newPage({ viewport: { width: 900, height: 560 } });
  const errors = [];
  page.on('pageerror', (error) => errors.push(error.message));
  await page.addInitScript(() => localStorage.setItem('rax-stats', '1'));
  await page.goto('http://127.0.0.1:' + app.server.address().port + '/?debug');
  await page.waitForFunction(
    () => window.raxDebug?.().player && window.rax?.state().nearby.some((o) => o.kind === 'vehicle')
  );
  const vehicles = await page.evaluate(() => rax.state().nearby.filter((o) => o.kind === 'vehicle'));
  assert.deepEqual(vehicles.map((v) => [v.id, v.code]).sort(), [
    ['monowheel-1', '6oj'],
    ['monowheel-2', '6oj'],
    ['skateboard-1', 'mq3'],
  ]);
  const seat = await page.evaluate(() => raxDebug().seat);
  for (const v of vehicles) {
    const body = app.rooms.get(STAGE).match.seats[seat].player;
    Object.assign(body, { x: v.x, z: v.z - 1.5, y: 1.7, yaw: 0, pitch: 0 });
    body.life++;
    await page.waitForFunction(
      (v) => Math.hypot(raxDebug().player.x - v.x, raxDebug().player.z - v.z + 1.5) < 0.04,
      v
    );
    assert((await page.evaluate((id) => rax.look(id), v.id)).ok);
    await page.waitForFunction(
      (id) =>
        raxDebug().focus === id &&
        document.querySelector('#game').raxStats?.hudRegions?.some((r) => r.id === 'code'),
      v.id,
      { timeout: 6000 }
    );
  }
  await page.evaluate(() => rax.look({ yaw: 0, pitch: 70 }));
  await page.waitForFunction(
    () =>
      !raxDebug().focus && !document.querySelector('#game').raxStats?.hudRegions?.some((r) => r.id === 'code')
  );
  assert.deepEqual(errors, []);
  console.log('All three unique board IDs resolve to their correct $code and use the aimed inspector.');
} finally {
  await browser?.close();
  await app.close();
  await rm(dir, { recursive: true, force: true });
}
