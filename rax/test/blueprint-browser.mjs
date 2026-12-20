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
  // Match the two CSS pixels per cell reported by the mock below.
  await page.addInitScript(() => {
    if (window === top) sessionStorage.setItem('ac-density', '2');
  });
  page.on('pageerror', error => errors.push(error.message));
  // Match the parent's colour scheme so Chrome leaves the empty frame transparent.
  await page.route(/\/prompt:noglaze(\?[^/]*)?$/, route => route.fulfill({
    contentType: 'text/html', body: `
      <meta name="color-scheme" content="dark"><body><script>
        const value = {pixel:2, width:480, height:270, raxCornerSize:32};
        parent.postMessage({type:"rax:prompt", action:"ready", value}, location.origin);
        onpointerdown = () => parent.postMessage({type:"rax:prompt", action:"show"}, location.origin);
      </script></body>`,
  }));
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
  const [playWidth, arenaMeshes] = await page.evaluate(() => {
    const canvas = document.querySelector('#game');
    return [canvas.width, canvas.raxStats.arenaMeshes];
  });
  assert.ok(arenaMeshes > 0);
  await page.keyboard.press('Escape');
  await page.waitForFunction(() => window.raxDebug().blueprint &&
    document.querySelector('canvas').raxStats.blueprint && window.raxSfx.paperDry.gain.value < .01);
  const { draws, ticks, elapsed } = await page.evaluate(async () => {
    const canvas = document.querySelector('canvas'), start = performance.now();
    let last = canvas.raxStats, draws = 0, ticks = 0;
    while (performance.now() - start < 1250) {
      await new Promise(requestAnimationFrame);
      ticks++;
      if (canvas.raxStats !== last) { last = canvas.raxStats; draws++; }
    }
    return { draws, ticks, elapsed: performance.now() - start };
  });
  assert.ok(draws > 1 && draws >= ticks - 1, JSON.stringify({ draws, ticks, elapsed }));
  if (backend !== 'canvas2d') {
    const density = await page.evaluate(() => Number(new URL(document.querySelector('iframe[name=rax-prompt]').src).searchParams.get('density')));
    assert.ok(density > 0);
    // 🪡 The wires are drawn once per screen pixel: two CSS pixels to a cell, two screen pixels to a CSS pixel.
    assert.equal(await page.evaluate(() => document.querySelector('#game').width), Math.ceil(page.viewportSize().width / density) * 4);
  }
  const stats = await page.evaluate(() => {
    const { backend, glass, arenaMeshes } = document.querySelector('canvas').raxStats;
    return { backend, glass, arenaMeshes, connected: window.rax.state().connected, audio: window.raxSfx.audio.state };
  });
  assert.equal(stats.arenaMeshes, arenaMeshes, 'Esc should reuse the bowl built for play');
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
  // 🫧 Under the paper the world is soft filled forms with faint seams, drawn per screen pixel,
  // so many cells hold more than one level. (Software drawing still repeats the whole cell and keeps its wires.)
  let broken=0;
  for (let y=0;y<image.height;y+=2) for (let x=0;x<image.width;x+=2) {
    const i=(y*image.width+x)*4+1;
    // Allow one channel step of compositor dithering.
    for (const offset of [4,4*image.width,4*image.width+4]) {
      if (Math.abs(image.data[i]-image.data[i+offset])>1) { broken++; break; }
    }
  }
  if (backend === 'canvas2d') assert.ok(broken < image.width*image.height*.001, `${broken} split virtual pixels`);
  else assert.ok(broken > image.width*image.height*.01, `${broken} eased cells`);
  console.log(JSON.stringify({ broken, dark, lines, soft, bright }));
  if (backend === 'canvas2d') {
    assert.ok(dark > image.width * image.height * .4 && lines > 300, 'visible mesh over dark blue');
    assert.ok(soft > 300 && bright < lines * .01, 'dim lines with fractional edge coverage');
  } else {
    assert.ok(soft > image.width * image.height * .3 && dark > image.width * image.height * .03, 'filled forms with darker gaps between them');
    assert.ok(lines + bright < image.width * image.height * .01, 'no bright net of wires');
  }
  if (backend !== 'canvas2d') {
    // The 32-cell triangle uses the same four device pixels per cell
    // as the rest of this 2x-density, 2x-device-scale page.
    let colored = 0, spill = 0;
    for (let y=0;y<160;y++) for (let x=0;x<160;x++) {
      const i=((image.height-1-y)*image.width+image.width-1-x)*4;
      if (image.data[i] <= 55) continue;
      if (x+y < 124) colored++;
      if (x+y > 136) spill++;
    }
    assert.ok(colored>100 && !spill, JSON.stringify({colored,spill}));
  }
  // Press the paper, reverse the turn partway with Escape, and verify
  // reduced motion and Back leave no overlay above the resumed game.
  const overlay = 'iframe[name=rax-prompt]';
  await page.mouse.click(925, 510);
  await page.waitForFunction(() => window.raxDebug().sheetOpen);
  const turning = await page.evaluate(selector => {
    const sheet = document.querySelector(selector), turn = sheet.getAnimations()[0];
    if (!turn) return false;
    turn.pause();
    turn.currentTime = turn.effect.getTiming().duration / 2;
    const style = getComputedStyle(sheet);
    return sheet.inert && style.visibility === 'visible' && style.clipPath.startsWith('polygon(') &&
      Number(style.opacity) > 0 && Number(style.opacity) < .76 && turn.playbackRate < 0;
  }, overlay);
  assert.ok(turning, 'outgoing paper is visible but releases input');
  await page.keyboard.press('Escape');
  await page.waitForFunction(selector => {
    const sheet = document.querySelector(selector);
    return window.raxDebug().blueprint && !sheet.inert && !sheet.getAnimations().length;
  }, overlay);
  await page.emulateMedia({ reducedMotion: 'reduce' });
  await page.evaluate(() => history.back());
  await page.waitForFunction(() => window.raxDebug().sheetOpen &&
    !document.querySelector('canvas').raxStats.blueprint && window.raxSfx.paperDry.gain.value > .99);
  assert.equal(await page.evaluate(() => document.querySelector('#game').width), playWidth);
  assert.ok(await page.evaluate(selector => {
    const sheet = document.querySelector(selector);
    return sheet.inert && getComputedStyle(sheet).visibility === 'hidden' && !sheet.getAnimations().length;
  }, overlay));
  assert.deepEqual(errors, []);
  console.log('Blueprint and full mix restored', {stats, mix, draws, ticks, elapsed, lines, soft, bright});
} finally {
  await browser?.close();
  await app.close();
}
