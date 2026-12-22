import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { CFG, STAGE } from '../world.mjs';
import { BOWL_TRAMPOLINE } from '../trampoline.mjs';

const dir = await mkdtemp(join(tmpdir(), 'rax-bowl-combo-'));
const app = createRaxServer({ stateDir: dir, guests: true, defaultBowlMode: 'open', listHandles: async () => ['jumper'],
  ballVoice: { get: async () => null },
  verifyIdentity: async token => ({ handle: token, sub: 'test:' + token }) });
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  browser = await chromium.launch({ channel: process.env.RAX_CHROME_CHANNEL || undefined,
    args: ['--disable-webgl'] });
  const page = await browser.newPage({ viewport: { width: 800, height: 480 } });
  const errors = [];
  page.on('pageerror', e => errors.push(e.message));
  await page.addInitScript(() => {
    window.acTOKEN = 'jumper';
    window.RTCPeerConnection = undefined;
  });
  await page.goto('http://127.0.0.1:' + app.server.address().port + '/?debug&grain=0&lens=0');
  await page.waitForFunction(() => window.raxDebug?.().seat >= 0 && raxDebug().player);
  const seat = await page.evaluate(() => {
    document.querySelector('#game').setAttribute('data-inspect-hud', '');
    return raxDebug().seat;
  });
  const match = app.rooms.get(STAGE).match;
  // Keep the pool drained for the whole run.
  match.lastWash = null;
  match.now = () => Date.UTC(2026, 11, 13, 0, 1, 30);
  const rider = () => match.seats[seat].player;
  const combo = async count => {
    const result = await page.waitForFunction(expected => {
      const { grid, hudRegions, trampolineBeat } = document.querySelector('#game').raxStats || {};
      if (!hudRegions) return;
      const marker = hudRegions.find(r => r.id === 'trampoline-combo');
      const left = hudRegions.find(r => r.id === 'trampoline-left');
      const right = hudRegions.find(r => r.id === 'trampoline-right');
      if (!expected) return !marker && !left && !right && !trampolineBeat?.rebounds;
      return marker && trampolineBeat?.rebounds === expected && { grid, marker, left, right };
    }, count, { timeout: 16000 });
    return result.jsonValue();
  };
  await combo(0);
  Object.assign(rider(), { x: 0, z: 0, y: CFG.eyeHeight, vx: 0, vy: 0, vz: 0,
    onGround: true, sitting: false, skyEntry: false, life: rider().life + 1 });
  await page.waitForFunction(() => Math.hypot(raxDebug().player.x, raxDebug().player.z) < .1);
  await page.keyboard.down('Space');
  const first = await combo(1);
  assert.ok(first.marker.h > 10 && !first.left && !first.right);
  await page.keyboard.up('Space');
  const centered = (marker, grid) => {
    assert.ok(marker.w > 0 && marker.h > 0, JSON.stringify(marker));
    assert.ok(Math.abs(marker.x + marker.w/2 - grid.width/2) <= 2, JSON.stringify(marker));
    assert.ok(marker.x >= 0 && marker.y >= 0 && marker.x + marker.w <= grid.width && marker.y + marker.h <= grid.height);
  };
  for (const [width, height, count] of [[800, 480, 2], [360, 640, 3], [800, 480, 5], [360, 640, 6]]) {
    await page.setViewportSize({ width, height });
    const { grid, marker, left, right } = await combo(count);
    centered(marker, grid);
    assert.ok(marker.y + marker.h < grid.height / 2, 'keep the sight clear');
    if (width === 800) assert.ok(marker.h > first.marker.h);
    if (count < 5) assert.ok(!left && !right);
    else {
      assert.ok(left && right, 'both expressions share the number');
      assert.ok(left.x >= 0 && left.x + left.w < marker.x);
      assert.ok(right.x > marker.x + marker.w && right.x + right.w <= grid.width);
    }
    // Confirm an award on the server during a real run.
    rider().footAward = {name: 'frontflip', seq: 1e6 + count};
    const stacked = await page.waitForFunction(() => {
      const { grid, hudRegions } = document.querySelector('#game').raxStats;
      const trick = hudRegions.find(r => r.id === 'trick-award');
      const combo = hudRegions.find(r => r.id === 'trampoline-combo');
      return trick && combo && { trick, combo, grid };
    });
    const pair = await stacked.jsonValue();
    centered(pair.trick, pair.grid);
    assert.ok(pair.trick.h <= 10);
    assert.ok(pair.trick.y + pair.trick.h < pair.combo.y);
    assert.ok(pair.combo.y - pair.trick.y <= 14);
    if (process.env.RAX_COMBO_CAPTURE) await page.screenshot({ path: join(process.env.RAX_COMBO_CAPTURE, 'combo-' + count + '.png') });
  }
  await page.keyboard.down('KeyW');
  await page.waitForFunction(radius => Math.hypot(raxDebug().player.x, raxDebug().player.z) > radius, BOWL_TRAMPOLINE.half);
  await page.keyboard.up('KeyW');
  await combo(0);
  assert.deepEqual(errors, []);
  console.log('Rebounds grow into equations below trick awards in wide and tall views. Leaving the mat clears all three parts.');
} finally {
  await browser?.close();
  await app.close();
  await rm(dir, { recursive: true, force: true });
}
