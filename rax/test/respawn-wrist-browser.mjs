// A live enemy bite, the respawn and the recorded death on the seated player's wrist.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { HZ, STAGE } from '../world.mjs';

const dir = await mkdtemp(join(tmpdir(), 'rax-respawn-'));
process.env.RAX_BOWL_WRIST='attached';
const room = createRaxServer({ stateDir: dir, guests: true });
await room.ready;
room.server.listen(0, '127.0.0.1');
await once(room.server, 'listening');
const browser = await chromium.launch({ channel: 'chrome', headless: true, args: ['--enable-unsafe-webgpu'] });
try {
  const page = await browser.newPage({ viewport: { width: 800, height: 450 } });
  const errors = [];
  page.on('pageerror', error => errors.push(error.message));
  await page.goto('http://127.0.0.1:' + room.server.address().port + '/?debug');
  await page.waitForFunction(() => window.raxDebug?.().alive && window.raxReplayDbg?.last - window.raxReplayDbg?.first > 110);
  const seat = await page.evaluate(() => raxDebug().seat);
  const match = room.rooms.get(STAGE).match, player = match.seats[seat].player;
  match.heads = [{ ...match.skyArrival(), born: match.tick - HZ,
    x: player.x, y: player.y, z: player.z + .4, vx: 0, vy: 0, vz: 0 }];
  await page.waitForFunction(() => !raxDebug().alive && raxReplayDbg.has);
  assert.ok(match.seats[seat].player.gibbed);
  assert.equal(await page.evaluate(() => raxDebug().wristOpen), false);
  await page.waitForTimeout(900);
  assert.equal(await page.evaluate(() => raxDebug().wristOpen), false);
  await page.waitForFunction(() => raxDebug().alive);
  assert.equal(match.seats[seat].player.sitting, true);
  assert.ok(Number.isFinite(match.seats[seat].player.respawnTick));
  await page.waitForFunction(() => raxDebug().wristBounds && raxDebug().wristVideo?.frame && window.raxReplayAt);
  const start = await page.evaluate(() => window.raxReplayAt[0]);
  await page.waitForFunction(tick => raxDebug().wristTab === 'replay' && raxDebug().wristVideo?.rate > 0 &&
    Math.abs(window.raxReplayAt[0] - tick) >= 2, start);
  if (process.env.RAX_RESPAWN_SCREENSHOT) await page.screenshot({path: process.env.RAX_RESPAWN_SCREENSHOT});
  assert.deepEqual(errors, []);
  console.log('Gib, seated respawn and advancing wrist replay passed in Chromium.');
} finally {
  await browser.close();
  await room.close();
  await rm(dir, { recursive: true, force: true });
}
