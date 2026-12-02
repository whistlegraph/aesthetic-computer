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
  const page = await browser.newPage({ viewport: { width: 640, height: 400 }, deviceScaleFactor: 2 });
  page.setDefaultTimeout(25000);
  page.on('pageerror', e => console.error(e.message));
  let exporters = 0;
  page.on('worker', worker => { if (worker.url().includes('/demo-camera.mjs')) exporters++; });
  await page.addInitScript(() => {
    localStorage.setItem('rax-stats', '1');
    window.acTOKEN = 'wrist-test';
    navigator.mediaDevices.getUserMedia = async () => { throw new DOMException('Test microphone', 'NotAllowedError'); };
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
  await page.evaluate(() => dispatchEvent(new CustomEvent('ac:caption', { detail: { text: 'mic check' } })));
  const layout = () => page.evaluate(() => {
    const canvas = document.querySelector('#game');
    const region = id => canvas.raxStats.hudRegions.find(r => r.id === id);
    return { grid: [canvas.width, canvas.height], portrait: region('avatar'), handle: region('handle'), stats: region('profile-stats'), mic: region('profile-mic') };
  });
  await page.waitForFunction(() => document.querySelector('#game').raxStats?.hudRegions?.some(r => r.id === 'profile-mic') && document.querySelector('#game').raxStats.hudRegions.some(r => r.id === 'profile-stats'));
  const lowered = await layout();
  await page.keyboard.down('r');
  await page.waitForFunction(() => raxDebug().wristBounds);
  await page.keyboard.up('r');
  const raised = await layout();
  assert.deepEqual(raised.grid, lowered.grid, 'raising the wrist preserves the selected display density');
  for (const block of ['portrait', 'handle', 'stats', 'mic']) {
    assert.deepEqual([raised[block].w, raised[block].h], [lowered[block].w, lowered[block].h], block + ' keeps its dimensions');
  }
  assert.ok(lowered.handle.y >= lowered.portrait.y + lowered.portrait.h);
  assert.ok(raised.handle.x >= raised.portrait.x + raised.portrait.w);
  assert.ok(raised.stats.y + raised.stats.h <= raised.handle.y);
  assert.ok(raised.mic.x >= raised.handle.x + raised.handle.w);
  await page.keyboard.press('r');
  await page.waitForFunction(() => !raxDebug().wristOpen && !raxDebug().wristBounds);
  assert.deepEqual(await layout(), lowered);
  await page.keyboard.press('Backquote');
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
  await page.waitForFunction(() => !raxDebug().alive && raxDebug().wristBounds && raxDebug().wristVideo?.frame && window.raxReplayAt);
  assert.deepEqual(await page.evaluate(() => [raxDebug().canvas.w, raxDebug().canvas.h]), lowered.grid);
  assert.equal(await page.locator('iframe[title="Scrubbable death replay"], [aria-label="Death replay"]').count(), 0);
  assert.equal(posts, 0);
  await page.keyboard.press('Space');
  const paused = await page.evaluate(() => raxDebug().wristVideo.progress);
  await page.waitForTimeout(150);
  assert.equal(await page.evaluate(() => raxDebug().wristVideo.progress), paused);
  await page.keyboard.press('Space');
  await page.waitForFunction(p => raxDebug().wristVideo.progress !== p, paused);
  const touch = await page.context().newCDPSession(page);
  const finger = async (type, x, y) => {
    const r = await page.evaluate(() => raxDebug().wristBounds);
    await touch.send('Input.dispatchTouchEvent', { type, touchPoints: type === 'touchEnd' ? [] : [{ x: r.x + x*r.w, y: r.y + y*r.h }] });
  };
  await page.waitForFunction(() => raxDebug().alive && raxDebug().wristBounds);
  await finger('touchStart', .35, .925);
  await finger('touchMove', .59, .925);
  await page.waitForFunction(() => raxDebug().wristVideo.rate === 0 && raxDebug().wristVideo.progress > .52);
  await finger('touchEnd');
  await finger('touchStart', .8, .45);
  await finger('touchMove', .4, .45);
  await finger('touchMove', .16, .45);
  await finger('touchEnd');
  await page.waitForFunction(() => raxDebug().wristVideo.rate < -.05 && raxSfx.clipPlay?.rate < 0);
  assert.equal(posts, 0);
  release();
  await page.waitForFunction(() => raxDebug().wristVideo?.code === 'test-death');
  assert.equal(posts, 1);
  assert.equal(exporters, 1);
  assert.equal(uploaded.toString('ascii', 0, 2), 'PK');
  assert.equal(await page.evaluate(() => window.gameCopies), 0);
  if (process.env.RAX_WRIST_SCREENSHOT) await page.screenshot({ path: process.env.RAX_WRIST_SCREENSHOT });
  await finger('touchStart', .065, .915);
  await finger('touchEnd');
  await page.waitForFunction(() => !raxDebug().wristOpen);
  console.log('Death stayed in 3D. The wrist video paused, sought, scratched in reverse, posted once and returned to play.');
} finally {
  await browser.close();
  await room.close();
  await rm(dir, { recursive: true, force: true });
}
