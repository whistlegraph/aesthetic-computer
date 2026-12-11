import assert from 'node:assert/strict';
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';

const dir = await mkdtemp(join(tmpdir(), 'rax-watch-'));
const app = createRaxServer({ guests: true, stateDir: dir, listHandles: async () => ['pilot'],
  verifyIdentity: async () => ({ handle: 'pilot', sub: 'test:pilot' }) });
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  browser = await chromium.launch(existsSync('/Applications/Google Chrome.app') ? { channel: 'chrome' } : {});
  const page = await browser.newPage({ viewport: { width: 900, height: 600 } });
  const errors = [];
  page.on('pageerror', e => { errors.push(e.message); console.error(e.message); });
  await page.addInitScript(() => { window.acTOKEN = 'pilot'; });
  const slow = process.env.RAX_LAUNCH_SHOT ? '&device=2' : '';
  await page.goto('http://127.0.0.1:' + app.server.address().port + '/?debug' + slow);
  await page.waitForFunction(() => window.raxDebug?.().alive && raxDebug().seat >= 0);
  await page.mouse.click(450, 300);
  if (await page.evaluate(() => raxDebug().third)) await page.keyboard.press('KeyV');
  await page.waitForFunction(() => raxDebug().deviceProgress === 0);
  await page.evaluate(() => {
    window.launchSounds = [];
    const play = raxSfx.device.bind(raxSfx);
    raxSfx.device = cue => { launchSounds.push(cue); play(cue); };
  });
  const wheel = dy => page.mouse.wheel(0, dy);
  await wheel(120);
  await wheel(120);
  await page.waitForFunction(() => raxDebug().fov > 2.45);
  await wheel(-120);
  await wheel(-120);
  assert.equal(await page.evaluate(() => raxDebug().deviceProgress), 0);
  await page.waitForTimeout(200);
  for (let i = 0; i < 6; i++) { await wheel(-10); await page.waitForTimeout(50); }
  await page.waitForFunction(() => Math.abs(raxDebug().deviceProgress - .165) < .000001);
  assert.deepEqual(await page.evaluate(() => launchSounds), []);
  assert.ok(await page.evaluate(() => raxDebug().fov <= 1.02));
  if (process.env.RAX_LAUNCH_SHOT) await page.screenshot({ path: process.env.RAX_LAUNCH_SHOT.replace('.png', '-hand.png') });
  for (let i = 0; i < 4; i++) { await wheel(-10); await page.waitForTimeout(50); }
  await page.waitForFunction(() => Math.abs(raxDebug().deviceProgress - .275) < .000001 && !raxDebug().third);
  const held = await page.evaluate(() => raxDebug().deviceProgress);
  await page.waitForTimeout(350);
  assert.equal(await page.evaluate(() => raxDebug().deviceProgress), held);
  if (process.env.RAX_LAUNCH_SHOT) await page.screenshot({ path: process.env.RAX_LAUNCH_SHOT });
  await wheel(20);
  await page.waitForFunction(() => raxDebug().deviceProgress < .23);
  await wheel(-60);
  if (process.env.RAX_LAUNCH_SHOT) {
    await page.waitForFunction(() => raxDebug().deviceProgress >= .43);
    await page.screenshot({ path: process.env.RAX_LAUNCH_SHOT.replace('.png', '-leap.png') });
  }
  await page.waitForFunction(() => raxDebug().deviceProgress === 1 && raxDebug().third);
  const cues = ['clasp', 'brace', 'rotors', 'lift', 'spin', 'vent', 'flap', 'hello', 'flap'];
  assert.deepEqual(await page.evaluate(() => launchSounds), ['clasp', 'brace', 'clasp', ...cues.slice(1)]);
  await page.evaluate(() => { launchSounds.length = 0; });
  await page.keyboard.press('KeyV');
  await page.waitForFunction(() => raxDebug().deviceProgress === 0);
  assert.deepEqual(await page.evaluate(() => launchSounds), ['lift', 'rotors', 'brace', 'clasp', 'dock']);
  await page.evaluate(() => { launchSounds.length = 0; });
  await page.keyboard.press('KeyQ');
  await page.waitForFunction(() => raxDebug().deviceProgress > .1 && raxDebug().seat >= 0);
  await page.waitForFunction(() => raxDebug().seat < 0);
  assert.deepEqual(await page.evaluate(() => launchSounds), cues);
  assert.deepEqual(errors, []);
  console.log('Scroll held, reversed and released the watch. Drone key launched before the seat handoff. Both played every cue once.');
} finally {
  await browser?.close();
  await app.close();
  await rm(dir, { recursive: true, force: true });
}
