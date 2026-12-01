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
  // The first preview is local. Delay the upload to prove a death can be
  // viewed before it has a public code, without publishing test footage.
  await page.route('**/video~rax-preview', route => route.fulfill({ contentType: 'text/html', body: `
    <script>
    addEventListener('message', event => { if(event.data.type === 'rax:replay') window.preview = event.data.preview; });
    parent.postMessage({type:'rax:replay-ready'}, '*');
    </script>` }));
  let uploaded, release;
  const gate = new Promise(resolve => { release = resolve; });
  await page.route('**/presigned-upload-url/zip/**', route => route.fulfill({
    json: { uploadURL: 'https://aesthetic.computer/test-death.zip', slug: 'account:wrist-test/test-death.zip' },
  }));
  await page.route('**/test-death.zip', async route => {
    uploaded = route.request().postDataBuffer();
    await gate;
    await route.fulfill({ status: 200, body: '' });
  });
  let posts = 0;
  await page.route('**/api/track-tape', route => {
    posts++;
    assert.equal(route.request().headers().authorization, 'Bearer wrist-test');
    assert.equal(route.request().postDataJSON().metadata.source, 'rax-demo');
    return route.fulfill({ json: { code: 'test-death' } });
  });
  room.rooms.get(STAGE).match.damage(seat, 1000, -1);
  const player = page.frameLocator('iframe[title="Scrubbable death replay"]');
  await player.locator('body').waitFor();
  const embedded = page.frames().find(f => f.url().includes('video~rax-preview'));
  await embedded.waitForFunction(() => window.preview?.size > 0);
  assert.equal(posts, 0);
  release();
  const qr = page.getByRole('link', { name: 'Open tape !test-death' });
  await qr.waitFor();
  assert.equal(await qr.getAttribute('href'), 'https://aesthetic.computer/!test-death');
  assert.equal(posts, 1);
  assert.equal(exporters, 1);
  assert.equal(uploaded.toString('ascii', 0, 2), 'PK');
  assert.equal(await page.evaluate(() => window.gameCopies), 0);
  await embedded.evaluate(() => parent.postMessage({type:'rax:replay-back'}, '*'));
  await page.locator('iframe[title="Scrubbable death replay"]').waitFor({ state: 'detached' });
  console.log('Death opened a local tape, posted once as its player and showed its QR.');
} finally {
  await browser.close();
  await room.close();
  await rm(dir, { recursive: true, force: true });
}
