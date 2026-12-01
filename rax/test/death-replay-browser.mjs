import { once } from 'node:events';
import assert from 'node:assert/strict';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { STAGE } from '../world.mjs';

const dir = await mkdtemp(join(tmpdir(), 'rax-watch-'));
const room = createRaxServer({ stateDir: dir, guests: true, verifyIdentity: async t => ({ handle: t, sub: 'account:' + t }) });
await room.ready;
room.server.listen(0, '127.0.0.1');
await once(room.server, 'listening');
const browser = await chromium.launch({ channel: 'chrome', args: ['--enable-unsafe-webgpu'] });
try {
  const page = await browser.newPage({ viewport: { width: 640, height: 400 } });
  await page.addInitScript(() => { window.acTOKEN = 'wrist-test'; });
  await page.goto('http://127.0.0.1:' + room.server.address().port + '/?debug');
  await page.waitForFunction(() => window.raxDebug?.().player && document.querySelector('#game').dataset.engine === 'webgpu');
  await page.mouse.click(320, 200);
  const levels = await page.evaluate(async () => {
    const { FrameQuality } = await import('./lens-host.mjs');
    const q = new FrameQuality(), levels = [];
    let t = 0;
    const frames = (n, gap, draw, gpu, active = true) => {
      for (let i = 0; i < n; i++) q.sample(t += gap, active, draw, gpu);
      levels.push(q.level);
    };
    frames(180, 1000/30, 3, 5); // refresh-capped, inexpensive frames
    frames(1, 190, 90, 50);    // one join hitch
    frames(150, 25, 13, 17);   // sustained misses at 40 fps
    frames(120, 250, 40, 30, false);
    frames(1800, 1000/60, 4, 5);
    return levels;
  });
  assert.deepEqual(levels, [0, 0, 3, 3, 0]);
  await page.waitForFunction(() => window.raxSfx?.limiter?.port && raxSfx.audio.state === 'running');
  await page.waitForTimeout(3300);
  await page.evaluate(() => raxSfx.shot());
  const seat = await page.evaluate(() => raxDebug().seat);
  room.rooms.get(STAGE).match.damage(seat, 1000, -1);
  await page.waitForFunction(() => raxDebug().wristOpen && raxDebug().wristFrames > 15 && raxSfx.clipPlay?.source.buffer.duration > 2);
  const film = await page.evaluate(() => {
    const clip = raxSfx.clipPlay.source.buffer;
    return { frames: raxDebug().wristFrames, level: document.querySelector('#game').raxStats.qualityLevel,
      channels: clip.numberOfChannels, audible: clip.getChannelData(0).some(v => Math.abs(v) > .005) };
  });
  assert.equal(film.channels, 2);
  assert.ok(film.audible);
  await page.waitForFunction(() => raxSfx.clipPlay?.source.playbackRate.value === .75);
  let x = 320, y = 200;
  await page.mouse.move(x, y);
  for (let i = 0; i < 6; i++) {
    const at = await page.evaluate(() => raxDebug().wristPoint);
    if (at.x < -.06 && at.x > -.9 && at.y < -.51 && at.y > -.91) break;
    x += Math.round((-.45 - at.x) * 640 * .32);
    y -= Math.round((-.7 - at.y) * 400 * .22);
    await page.mouse.move(x, y);
  }
  const downloaded = page.waitForEvent('download', { timeout: 20000 });
  await page.mouse.click(x, y);
  const file = await downloaded;
  assert.match(file.suggestedFilename(), /rax-death-.*\.mp4$/);
  assert.equal(await file.failure(), null);
  await page.mouse.move(320, 200);
  await page.mouse.click(320, 200);
  await page.waitForFunction(() => !raxDebug().wristOpen && !raxSfx.clipPlay);
  console.log('Adaptive quality, two replay cuts, recorded stereo and one-click return passed.', film);
} finally {
  await browser.close();
  await room.close();
  await rm(dir, { recursive: true, force: true });
}
