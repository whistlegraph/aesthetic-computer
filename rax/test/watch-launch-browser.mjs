import { scrollCamera } from './camera-wheel.mjs';
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';

const dir = await mkdtemp(join(tmpdir(), 'rax-watch-'));
process.env.RAX_BOWL_WRIST = 'attached';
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
  await page.addInitScript(() => { window.acTOKEN = 'pilot'; window.raxPointerKind = 'trackpad'; }); // (two fingers: each event is spent as it comes, to the pixel)
  const slow = process.env.RAX_LAUNCH_SHOT ? '&device=2' : '';
  await page.goto('http://127.0.0.1:' + app.server.address().port + '/?debug' + slow);
  await page.waitForFunction(() => window.raxDebug?.().alive && raxDebug().seat >= 0);
  await page.mouse.click(450, 300);
  if (await page.evaluate(() => raxDebug().third)) await scrollCamera(page, false);
  await page.waitForFunction(() => raxDebug().deviceProgress === 0);
  await page.evaluate(() => {
    window.launchSounds = [];
    const play = raxSfx.device.bind(raxSfx);
    raxSfx.device = cue => { launchSounds.push(cue); play(cue); };
  });
  const wheel = dy => page.mouse.wheel(0, dy);
  const state = () => page.evaluate(() => ({ ...raxDebug(), range: document.querySelector('#game').raxStats.wristRange }));
  const shot = async suffix => {
    if (process.env.RAX_LAUNCH_SHOT) await page.screenshot({ path: process.env.RAX_LAUNCH_SHOT.replace('.png', suffix + '.png') });
  };
  await wheel(240);
  await page.waitForFunction(() => raxDebug().fov === 2.5);
  await wheel(-235);
  await page.waitForFunction(() => raxDebug().deviceProgress === 0 && raxDebug().fov === 1);
  await wheel(-28);
  await page.waitForFunction(() => document.querySelector('#game').raxStats.zoomStage === 'docking');
  await wheel(-32);
  await page.waitForFunction(() => Math.abs(raxDebug().deviceProgress - .165) < .000001);
  assert.deepEqual(await page.evaluate(() => launchSounds), []);
  await shot('-hand');
  await wheel(-40);
  await page.waitForFunction(() => Math.abs(raxDebug().deviceProgress - .275) < .000001);
  await page.waitForTimeout(250);
  assert.ok(Math.abs((await state()).deviceProgress - .275) < .000001);
  assert.ok((await state()).range > 0);
  await shot('-wrist');
  await wheel(20);
  await page.waitForFunction(() => raxDebug().deviceProgress < .23);
  await wheel(-85);
  await page.waitForFunction(() => raxDebug().deviceProgress > .44);
  await shot('-lift');
  await wheel(-260);
  await page.waitForFunction(() => raxDebug().deviceProgress === 1 && raxDebug().third);
  assert.ok((await state()).range > .3048);
  await shot('-drone');
  const cues = ['clasp', 'brace', 'rotors', 'letGo', 'lift', 'spin', 'vent', 'flap', 'hello', 'flap'];
  assert.deepEqual(await page.evaluate(() => launchSounds), ['clasp', 'brace', 'clasp', ...cues.slice(1)]);
  await page.evaluate(() => { launchSounds.length = 0; });
  // One fast inward event spends its remainder in ADS, through the entire flight.
  await wheel(500);
  await page.waitForFunction(() => raxDebug().fov > 1.45 && raxDebug().deviceProgress === 0);
  assert.deepEqual(await page.evaluate(() => launchSounds), ['holdOn', 'brake', 'lift', 'rotors', 'brace', 'clasp', 'dock', 'goodbye']);
  await shot('-ads');
  await wheel(-65);
  await page.waitForFunction(() => raxDebug().fov === 1 && raxDebug().deviceProgress === 0);
  await page.evaluate(() => { launchSounds.length = 0; });
  await page.keyboard.press('KeyQ');
  await page.waitForFunction(() => raxDebug().deviceProgress > .1 && raxDebug().seat >= 0);
  await page.waitForFunction(() => raxDebug().seat < 0);
  assert.deepEqual(await page.evaluate(() => launchSounds), cues);
  await page.waitForFunction(() => document.querySelector('#game').raxStats.wristRange > 0);
  await page.evaluate(() => { launchSounds.length = 0; });
  await page.keyboard.press('KeyQ');
  await page.waitForFunction(() => raxDebug().seat >= 0 && launchSounds.includes('goodbye'));
  assert.deepEqual(await page.evaluate(() => launchSounds), ['holdOn', 'brake', 'lift', 'rotors', 'brace', 'clasp', 'dock', 'goodbye']);
  await page.waitForFunction(() => raxDebug().deviceProgress === 0);
  await wheel(-182);
  await page.waitForFunction(() => raxDebug().deviceProgress === 1);
  await wheel(182);
  await page.waitForFunction(() => raxDebug().deviceProgress === 0);
  // A mouse's notch is one size whatever the hardware calls it, and is paid out over frames.
  await page.evaluate(() => { window.raxPointerKind = 'mouse'; });
  const notch = (1 / .0045 / 3) / (120 / .33);
  for (const [pixels, clicks] of [[-120, 1], [-100, 2], [-53, 3]]) {
    await page.evaluate(() => { window.notchSteps = new Set(); const watch = () => { if (!notchSteps) return; notchSteps.add(raxDebug().deviceProgress); requestAnimationFrame(watch); }; watch(); });
    await wheel(pixels);
    await page.waitForFunction(at => Math.abs(raxDebug().deviceProgress - at) < .000001, notch * clicks);
    const steps = await page.evaluate(() => { const n = notchSteps.size; notchSteps = null; return n; });
    assert.ok(steps >= 3, `a notch is eased through ${steps} poses`); // (where it was, at least one pose on the way, where it ends: more at a full frame rate)
  }
  await wheel(300); // (three notches back)
  await page.waitForFunction(() => raxDebug().deviceProgress === 0 && raxDebug().fov === 1);
  // The eye is a stop: a click that would cross it ends in it, from the wrist's side and from the lens's.
  for (const [off, click] of [[-40, 100], [30, -120], [-45, 240]]) {
    await wheel(off); // (under a notch's size: spent to the pixel, so the camera stands off the notches' grid)
    await page.waitForFunction(() => raxDebug().deviceProgress > 0 || raxDebug().fov > 1);
    await wheel(click);
    await page.waitForFunction(() => raxDebug().deviceProgress === 0 && raxDebug().fov === 1);
    await page.waitForTimeout(450);
    const rest = await state();
    assert.ok(rest.deviceProgress === 0 && rest.fov === 1 && !rest.third, 'a click across the eye stays in it');
    assert.notEqual(await page.evaluate(() => document.querySelector('#game').raxStats.zoomStage), 'docking', 'in the eye the lens is said, not a docking');
  }
  const levels = await page.evaluate(async () => {
    async function rms(work) {
      const rate = 24000, audio = new OfflineAudioContext(1, rate * 2, rate);
      const sound = { ready: true, audio, environmentOutput: () => audio.destination };
      raxSfx.drone.call(sound, 1, work);
      const samples = (await audio.startRendering()).getChannelData(0).subarray(rate);
      return Math.sqrt(samples.reduce((sum, sample) => sum + sample * sample, 0) / samples.length);
    }
    return [await rms(0), await rms(1)];
  });
  assert.ok(levels[0] > .005 && levels[1] > 2 * levels[0], 'audible hover and distinct thrust');
  console.log('Rendered hover and thrust RMS:', levels);
  assert.deepEqual(errors, []);
  console.log('Scroll held, reversed and released the watch. Drone key launched before the seat handoff. Both played every cue once.');
} finally {
  await browser?.close();
  await app.close();
  await rm(dir, { recursive: true, force: true });
}
