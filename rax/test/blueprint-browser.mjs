// Exercise Esc, live sound and return through the real game client.
// Run on Linux with xvfb-run -a node rax/test/blueprint-browser.mjs
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { chromium } from 'playwright';
import { PNG } from 'pngjs';
import { createRaxServer } from '../server.mjs';
import { PAPER_FPS } from '../idle-sleep.mjs';

const app = createRaxServer({ guests: true, listHandles: async () => [] });
await app.ready;
app.server.listen(0, '127.0.0.1');
await once(app.server, 'listening');
const linux = process.platform === 'linux';
const backend = process.env.RAX_CANVAS ? 'canvas2d' : process.env.RAX_GL ? 'webgl2' : 'webgpu';
let browser;
try {
  const args = backend === 'canvas2d' ? ['--disable-webgl']
    : backend === 'webgl2' ? (linux ? ['--use-angle=gl', '--ignore-gpu-blocklist'] : [])
    : ['--enable-unsafe-webgpu', ...(linux ? ['--enable-gpu', '--ignore-gpu-blocklist',
      '--enable-features=Vulkan', '--use-vulkan=native', '--use-angle=vulkan'] : [])];
  browser = await chromium.launch({ channel: 'chrome', headless: !linux || backend !== 'webgpu', args });
  const page = await browser.newPage({ deviceScaleFactor: 2, viewport: { width: 960, height: 540 } });
  const errors = [];
  page.on('pageerror', error => errors.push(error.message));
  // Match the parent's colour scheme so Chrome leaves the empty frame transparent.
  await page.route(/\/prompt(\?[^/]*)?$/, route => route.fulfill({contentType:'text/html', body:'<meta name="color-scheme" content="dark"><body></body>'}));
  await page.goto('http://127.0.0.1:' + app.server.address().port + '/?debug' + (backend === 'webgpu' ? '' : '&gl'));
  await page.waitForFunction(() => window.raxDebug?.().player && document.querySelector('canvas').raxStats);
  await page.mouse.click(480, 270);
  await page.waitForFunction(() => window.raxSfx?.audio?.state === 'running');
  const mix = await page.evaluate(async () => {
    const { Sfx } = await import('./sfx.mjs');
    const rate = 48000, audio = new OfflineAudioContext(2, rate * 1.5, rate);
    const sfx = new Sfx(), input = audio.createChannelMerger(2);
    sfx.audio = audio;
    [120, 6000].forEach((frequency, i) => {
      const tone = audio.createOscillator();
      tone.frequency.value = frequency;
      tone.connect(input, 0, i);
      tone.start();
    });
    sfx.paperMix(audio, input).connect(audio.destination);
    const switches = [.25, .9].map((time, i) => audio.suspend(time).then(() => {
      sfx.blueprint(i === 0);
      return audio.resume();
    }));
    const [buffer] = await Promise.all([audio.startRendering(), ...switches]);
    return [0, 1].map(ch => [.1, .75, 1.3].map(start => {
      const samples = buffer.getChannelData(ch).subarray(rate*start, rate*start + rate/10);
      return Math.sqrt(samples.reduce((n, v) => n + v*v, 0) / samples.length);
    }));
  });
  const [bass, treble] = mix;
  assert.ok(bass[1] > .3*bass[0] && bass[1] < .5*bass[0]);
  assert.ok(treble[1] < .02*treble[0]);
  for (const [before, , after] of mix) assert.ok(Math.abs(before - after) < .001);
  await page.waitForFunction(() => window.raxDebug().orbitMix === 0);
  const playWidth = await page.evaluate(() => document.querySelector('canvas').width);
  await page.keyboard.press('Escape');
  await page.waitForFunction(() => window.raxDebug().blueprint &&
    document.querySelector('canvas').raxStats.blueprint && window.raxSfx.paperDry.gain.value < .01);
  const { draws, elapsed, ticks, refreshes } = await page.evaluate(async () => {
    const canvas = document.querySelector('canvas'), start = performance.now();
    let last = canvas.raxStats, count = last.paperFrames, draws = 0, ticks = 0, refreshes = 0;
    while (performance.now() - start < 1250) {
      await new Promise(requestAnimationFrame);
      ticks++;
      if (canvas.raxStats !== last) { last = canvas.raxStats; draws++; }
      else if (last.paperFrames > count) refreshes++;
      count = last.paperFrames;
    }
    return { draws, ticks, refreshes, elapsed: performance.now() - start };
  });
  assert.ok(draws > 1 && draws <= Math.ceil(elapsed * PAPER_FPS / 1000) + 1, `${draws} draws in ${elapsed} ms`);
  if (backend === 'canvas2d') assert.equal(refreshes, 0);
  else {
    // Leave room for the first pose and occasional stalls.
    assert.ok(refreshes > 0 && draws + refreshes >= .8*ticks, JSON.stringify({ draws, refreshes, ticks }));
    assert.equal(await page.evaluate(() => document.querySelector('canvas').width), 960);
  }
  const stats = await page.evaluate(() => {
    const { backend, glass } = document.querySelector('canvas').raxStats;
    return { backend, glass, connected: window.rax.state().connected, audio: window.raxSfx.audio.state };
  });
  assert.equal(stats.backend, backend);
  assert.equal(stats.connected, true);
  assert.equal(stats.audio, 'running');
  assert.equal(stats.glass, null);
  const image = PNG.sync.read(await page.screenshot({path:process.env.RAX_BLUEPRINT_CAPTURE}));
  let dark = 0, lines = 0, soft = 0, bright = 0;
  for (let i = 0; i < image.data.length; i += 4) {
    const r = image.data[i], g = image.data[i+1], b = image.data[i+2];
    if (b > r+30 && g < 40) dark++;
    if (b > r+50 && g >= 40 && g < 65) soft++;
    if (b > r+60 && g >= 65) lines++;
    if (b > r+60 && g > 115) bright++;
  }
  // A high-DPI display must repeat the full virtual pixel after lens distortion.
  let broken=0;
  for (let y=0;y<image.height;y+=2) for (let x=0;x<image.width;x+=2) {
    const i=(y*image.width+x)*4+1;
    // Allow one channel step of compositor dithering.
    for (const offset of [4,4*image.width,4*image.width+4]) {
      if (Math.abs(image.data[i]-image.data[i+offset])>1) { broken++; break; }
    }
  }
  assert.ok(broken < image.width*image.height*.001, `${broken} split virtual pixels`);
  assert.ok(dark > image.width * image.height * .4 && lines > 300, 'visible mesh over dark blue');
  assert.ok(soft > 300 && bright < lines * .01, 'dim lines with fractional edge coverage');
  await page.emulateMedia({ reducedMotion: 'reduce' });
  const prior = await page.evaluateHandle(() => document.querySelector('canvas').raxStats);
  await page.waitForFunction(last => document.querySelector('canvas').raxStats !== last, prior);
  await prior.dispose();
  const reduced = await page.evaluate(async () => {
    const canvas = document.querySelector('canvas');
    for (let i = 0; i < 12; i++) {
      await new Promise(requestAnimationFrame);
      if (canvas.raxStats.paperFrames) return false;
    }
    return true;
  });
  assert.ok(reduced, 'reduced motion disables intermediate frames');
  await page.emulateMedia({ reducedMotion: 'no-preference' });
  await page.evaluate(() => history.back());
  await page.waitForFunction(() => window.raxDebug().sheetOpen &&
    !document.querySelector('canvas').raxStats.blueprint && window.raxSfx.paperDry.gain.value > .99);
  assert.equal(await page.evaluate(() => document.querySelector('canvas').width), playWidth);
  assert.deepEqual(errors, []);
  console.log('Blueprint and full mix restored', {stats, mix, draws, elapsed, ticks, refreshes, lines, soft, bright});
} finally {
  await browser?.close();
  await app.close();
}
