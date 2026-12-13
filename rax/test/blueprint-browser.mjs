// Exercise Esc, live sound and return through the real game client.
// Run on Linux with xvfb-run -a node rax/test/blueprint-browser.mjs
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { chromium } from 'playwright';
import { PNG } from 'pngjs';
import { createRaxServer } from '../server.mjs';

const app = createRaxServer({ guests: true, listHandles: async () => [] });
await app.ready;
app.server.listen(0, '127.0.0.1');
await once(app.server, 'listening');
const linux = process.platform === 'linux';
let browser;
try {
  browser = await chromium.launch({ channel: 'chrome', headless: !linux,
    args: ['--enable-unsafe-webgpu', ...(linux ? ['--enable-gpu', '--ignore-gpu-blocklist',
      '--enable-features=Vulkan', '--use-vulkan=native', '--use-angle=vulkan'] : [])] });
  const page = await browser.newPage({ viewport: { width: 960, height: 540 } });
  const errors = [];
  page.on('pageerror', error => errors.push(error.message));
  // Leave the overlaid frame transparent so only the world is sampled.
  await page.route('**/prompt', route => route.fulfill({contentType:'text/html', body:'<body></body>'}));
  await page.goto('http://127.0.0.1:' + app.server.address().port + '/?debug');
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
  await page.keyboard.press('Escape');
  await page.waitForFunction(() => window.raxDebug().blueprint &&
    document.querySelector('canvas').raxStats.blueprint && window.raxSfx.paperDry.gain.value < .01);
  await page.waitForTimeout(300);
  const stats = await page.evaluate(() => {
    const { backend, glass } = document.querySelector('canvas').raxStats;
    return { backend, glass, connected: window.rax.state().connected, audio: window.raxSfx.audio.state };
  });
  assert.equal(stats.backend, 'webgpu');
  assert.equal(stats.connected, true);
  assert.equal(stats.audio, 'running');
  assert.equal(stats.glass, null);
  const image = PNG.sync.read(await page.screenshot());
  let dark = 0, lines = 0;
  for (let i = 0; i < image.data.length; i += 4) {
    const r = image.data[i], g = image.data[i+1], b = image.data[i+2];
    if (b > r+30 && g < 85) dark++;
    if (b > r+60 && g > 95) lines++;
  }
  assert.ok(dark > image.width * image.height * .4 && lines > 300, 'cyan mesh over blue');
  await page.evaluate(() => history.back());
  await page.waitForFunction(() => window.raxDebug().sheetOpen &&
    !document.querySelector('canvas').raxStats.blueprint && window.raxSfx.paperDry.gain.value > .99);
  assert.deepEqual(errors, []);
  console.log('Blueprint and full mix restored', {stats, mix, lines});
} finally {
  await browser?.close();
  await app.close();
}
