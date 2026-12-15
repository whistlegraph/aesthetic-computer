// 🎥 Behind the body, running toward the camera, the camera keeps its distance frame by frame
// (2026-12-06, @jeffrey: "when i run toward myself i see it stutter at times").
//   node rax/test/camera-smooth-browser.mjs     (THROTTLE=3: a slow processor, so frames of one, two and three ticks)
import { scrollCamera } from './camera-wheel.mjs';
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { setTimeout as delay } from 'node:timers/promises';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';

const dir = await mkdtemp(join(tmpdir(), 'rax-cam-'));
process.env.RAX_BOWL_WRIST = 'attached';
const app = createRaxServer({ guests: true, stateDir: dir, listHandles: async () => ['jeffrey'], verifyIdentity: async (token) => ({ handle: token, sub: `account:${token}` }) });
await app.ready;
app.server.listen(0, '127.0.0.1');
await once(app.server, 'listening');
const browser = await chromium.launch({ ...(existsSync('/Applications/Google Chrome.app') ? { channel: 'chrome' } : {}), headless: true, args: ['--enable-unsafe-webgpu', '--mute-audio'] });
try {
  const page = await browser.newPage({ viewport: { width: 640, height: 400 } });
  await page.addInitScript(() => { window.acTOKEN = 'jeffrey'; });
  await page.goto(`http://127.0.0.1:${app.server.address().port}/?debug`);
  await page.waitForFunction(() => window.rax?.state().connected && window.raxDebug?.().player, null, { timeout: 30000 });
  await page.mouse.click(320, 200);
  if (process.env.THROTTLE) await (await page.context().newCDPSession(page)).send('Emulation.setCPUThrottlingRate', { rate: Number(process.env.THROTTLE) });
  const room = [...app.rooms.values()][0], seat = await page.evaluate(() => raxDebug().seat);
  await scrollCamera(page);
  const steps = [];
  for (let pass = 0; pass < 4; pass++) {
    // On the court beside the middle, looking north: S runs the body south, at the camera.
    const p = room.match.seats[seat].player;
    Object.assign(p, { x: 4, z: 8.5, y: 1.7, vx: 0, vy: 0, vz: 0 }); p.life++;
    await page.waitForFunction(() => Math.hypot(raxDebug().player.x - 4, raxDebug().player.z - 8.5) < .2);
    await page.evaluate(() => window.raxLook({ yaw: 0, pitch: -8 }));
    await delay(700);
    await page.keyboard.down('KeyS');
    await page.waitForFunction(() => window.raxShown?.[2] < 4.5, null, { polling: 30 });
    await page.evaluate(() => { window.raxCamLog = []; });
    await page.waitForFunction(() => window.raxShown?.[2] < -5, null, { polling: 30 });
    const log = await page.evaluate(() => { const l = window.raxCamLog; window.raxCamLog = null; return l; });
    await page.keyboard.up('KeyS');
    for (let i = 1; i < log.length; i++) {
      const a = log[i - 1], b = log[i];
      if (b[10] !== a[10]) break; // (the room put the body right: that is the body's own step, not the camera's)
      steps.push({ body: Math.hypot(b[1] - a[1], b[3] - a[3]), gap: Math.hypot(b[1] - b[4], b[3] - b[6]) - Math.hypot(a[1] - a[4], a[3] - a[6]) });
    }
    await delay(300);
  }
  const step = steps.reduce((sum, s) => sum + s.body, 0) / steps.length, worst = Math.max(...steps.map((s) => Math.abs(s.gap)));
  console.log(JSON.stringify({ frames: steps.length, bodyStep: step, worstGapChange: worst, ofAStep: worst / step }));
  assert.ok(steps.length > 100, 'the body ran');
  assert.ok(worst < step * 0.05, `the camera's distance from the body changed by ${worst.toFixed(4)} m in one frame, of a ${step.toFixed(4)} m step`);
} finally {
  await browser.close();
  await app.close().catch(() => {});
  await rm(dir, { recursive: true, force: true }).catch(() => {});
}
