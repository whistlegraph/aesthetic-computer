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
  page.setDefaultTimeout(20000);
  let exporters = 0;
  page.on('worker', worker => { if (worker.url().includes('/demo-camera.mjs')) exporters++; });
  await page.addInitScript(() => {
    window.acTOKEN = 'wrist-test';
    window.gameCopies = window.gpuReadbacks = 0;
    const map = GPUBuffer.prototype.mapAsync;
    GPUBuffer.prototype.mapAsync = function(...args) { window.gpuReadbacks++; return map.apply(this, args); };
    const draw = CanvasRenderingContext2D.prototype.drawImage;
    CanvasRenderingContext2D.prototype.drawImage = function(source, ...args) {
      if (source.id === 'game') window.gameCopies++;
      if (source instanceof ImageBitmap && this.canvas.width === 1080 && this.canvas.height === 1920) {
        window.exportFrame = [source.width, source.height];
      }
      return draw.call(this, source, ...args);
    };
  });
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
  assert.equal(await page.evaluate(() => window.gameCopies), 0);
  assert.equal(await page.evaluate(() => window.gpuReadbacks), 0);
  assert.equal(exporters, 0);
  room.rooms.get(STAGE).match.damage(seat, 1000, -1);
  await page.waitForFunction(() => raxDebug().wristOpen && raxDebug().wristSnapshots > 15 && raxSfx.clipPlay?.source.buffer.duration > 2);
  const film = await page.evaluate(() => {
    const clip = raxSfx.clipPlay.source.buffer;
    return { snapshots: raxDebug().wristSnapshots, level: document.querySelector('#game').raxStats.qualityLevel,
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
  // Exercise save through the wrist, keeping the encoded file local to the test.
  assert.equal(exporters, 0);
  let video;
  await page.route('**/presigned-upload-url/mp4**', route => route.fulfill({
    json: { uploadURL: 'https://aesthetic.computer/test-death.mp4', slug: 'test-death' },
  }));
  await page.route('**/test-death.mp4', route => {
    video = route.request().postDataBuffer();
    return route.fulfill({ status: 200, body: '' });
  });
  await page.route('**/api/track-tape', route => route.fulfill({ json: { code: 'test-death' } }));
  const posted = page.waitForResponse('**/api/track-tape', { timeout: 45000 });
  await page.mouse.click(x, y);
  await posted;
  assert.equal(exporters, 1);
  assert.equal(video.toString('ascii', 4, 8), 'ftyp');
  const picture = await page.evaluate(async base64 => {
    const movie = document.createElement('video');
    movie.src = 'data:video/mp4;base64,' + base64;
    await new Promise((resolve, reject) => { movie.onloadeddata = resolve; movie.onerror = reject; });
    movie.currentTime = .3;
    await new Promise(resolve => { movie.onseeked = resolve; });
    const canvas = document.createElement('canvas');
    canvas.width = 99; canvas.height = 176;
    const ctx = canvas.getContext('2d');
    ctx.drawImage(movie, 0, 0, canvas.width, canvas.height);
    return { width: movie.videoWidth, height: movie.videoHeight,
      colors: new Set(new Uint32Array(ctx.getImageData(0, 0, canvas.width, canvas.height).data.buffer)).size };
  }, video.toString('base64'));
  assert.deepEqual(await page.evaluate(() => window.exportFrame), [1080, 1920], 'the scene was rendered at export resolution');
  assert.deepEqual([picture.width, picture.height], [1080, 1920]);
  assert.ok(picture.colors > 16, 'the exported camera shows the reconstructed scene');
  assert.equal(await page.evaluate(() => window.gameCopies), 0);
  await page.mouse.move(320, 200);
  await page.mouse.click(320, 200);
  await page.waitForFunction(() => !raxDebug().wristOpen && !raxSfx.clipPlay);
  console.log('Adaptive quality, two replay cuts, recorded stereo and one-click return passed.', film);
} finally {
  await browser.close();
  await room.close();
  await rm(dir, { recursive: true, force: true });
}
