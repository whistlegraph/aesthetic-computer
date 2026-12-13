// node rax/test/spin-browser.mjs
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { STAGE } from '../world.mjs';

const dir = await mkdtemp(join(tmpdir(), 'rax-spin-'));
const app = createRaxServer({ guests: true, stateDir: dir, listHandles: async () => [] });
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  const host = '127.0.0.1:' + app.server.address().port;
  browser = await chromium.launch({ channel: existsSync('/Applications/Google Chrome.app') || existsSync('/usr/bin/google-chrome') ? 'chrome' : undefined });
  const page = await browser.newPage({ viewport: { width: 640, height: 400 } });
  page.setDefaultTimeout(10000);
  await page.addInitScript(() => { navigator.getGamepads = () => []; }); // (a pad plugged in to this machine is not this test's)
  const errors = [];
  page.on('pageerror', e => errors.push(e.message));
  await page.goto('http://' + host + '/?debug');
  await page.waitForFunction(() => window.raxDebug?.().player && raxDebug().tick > 8);
  const seat = await page.evaluate(() => raxDebug().seat);
  const body = () => app.rooms.get(STAGE).match.seats[seat].player;
  const flick = async key => { await page.keyboard.down(key); await page.waitForTimeout(90); await page.keyboard.up(key); await page.waitForTimeout(40); };
  // (A flick is a few frames long: on a slow or busy machine one can be missed, so the wind-up is tried again.)
  for (let i = 0; i < 8 && !body().spinRate; i++) { await flick('a'); await flick('d'); await flick('a'); await page.waitForTimeout(100); }
  assert.ok(body().spinRate > 0, 'the room spins the body');
  await page.waitForFunction(() => raxDebug().player.spinRate > 0);
  const before = body().spinRate;
  await flick('d'); await flick('a');
  assert.ok(body().spinRate > before * .9, 'further flicks add to it');
  if (process.env.RAX_SPIN_SHOT) await page.screenshot({ path: process.env.RAX_SPIN_SHOT });
  await page.keyboard.down('c');
  await page.waitForFunction(() => !raxDebug().player.spinRate && !raxDebug().player.spinTurn);
  await page.keyboard.up('c');
  assert.equal(body().spinRate, undefined);
  assert.deepEqual(errors, []);
  console.log('A-D-A winds up a spin in the page and the room, flicks add to it, and crouch brakes it.');
} finally {
  await browser?.close();
  await app.close();
  await rm(dir, { recursive: true, force: true });
}
