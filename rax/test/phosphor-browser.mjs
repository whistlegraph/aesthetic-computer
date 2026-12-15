// node rax/test/phosphor-browser.mjs
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';

const app = createRaxServer({ guests: true, oneRoom: true, listHandles: async () => [] });
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  const base = 'http://127.0.0.1:' + app.server.address().port;
  browser = await chromium.launch({
    channel: existsSync('/Applications/Google Chrome.app') ? 'chrome' : undefined,
    args: ['--enable-unsafe-webgpu'],
  });
  const page = await browser.newPage({ viewport: {width: 384, height: 240}, deviceScaleFactor: 2, reducedMotion: 'reduce' });
  const errors = [];
  page.on('pageerror', e => errors.push(e.message));
  page.on('console', m => { if (/validation error|invalid shader|invalid render|invalid texture/i.test(m.text())) errors.push(m.text()); });
  await page.route('**/client.mjs*', route => route.fulfill({ contentType: 'text/javascript', body: '' }));
  await page.goto(base);
  const result = await page.evaluate(async () => {
    const { LensScene3D, createSplitDisplay } = await import('./lens-host.mjs');
    const canvas = document.querySelector('#game');
    const host = await LensScene3D.create(canvas);
    host.resize(128, 80);
    const lens = { sx:1, sy:1, wide:1, lens:0, fovea:.5, time:1, glaze:0, mist:0 };
    const draw = () => {
      host.beginFrame();
      // A grey HUD triangle on a black field. Three neighbouring display
      // columns inside the same HUD texel should pick out R, G and B.
      host.scene.vertices.set([-1,-1,-1,.5,.5,.5, 1,-1,-1,.5,.5,.5, -1,1,-1,.5,.5,.5]);
      host.scene.triangleCount = 1;
      host.present({ lens, hudRuns:[0,1] });
      return canvas.toDataURL();
    };
    const off = draw(), before = host.worldPixels;
    host.togglePhosphor();
    const on = draw(), after = host.worldPixels;
    const output = [canvas.width, canvas.height];
    const probe = document.createElement('canvas').getContext('2d');
    probe.drawImage(canvas, 60, 240, 3, 1, 0, 0, 3, 1);
    const stripes = Array.from(probe.getImageData(0, 0, 3, 1).data);
    const mirror = host.replayTarget({mirror:true});
    const held = host.phosphor.index;
    mirror.present({lens});
    const skipped = held === host.phosphor.index;
    mirror.destroy();
    const still = draw() === on;
    host.resize(192,120);
    draw();
    const resized = [host.depth.width, host.phosphor.frames[0].width, canvas.width];
    host.togglePhosphor();
    host.resize(128,80);
    const restored = draw() === off && !host.phosphor;
    host.destroy();

    const layout = document.createElement('canvas');
    document.body.appendChild(layout);
    const split = await createSplitDisplay(layout, {});
    const camera = split.attach(layout, 0);
    const display = document.querySelector('[data-rax-display]');
    camera.resize(128,80);
    camera.present({ lens });
    const splitSize = [layout.width, display.width];
    camera.togglePhosphor();
    camera.present({ lens });
    splitSize.push(display.width);
    await camera.device.queue.onSubmittedWorkDone();
    camera.destroy();
    return { before, after, output, stripes, skipped, still, resized, restored, splitSize };
  });
  assert.deepEqual(result.before, result.after);
  assert.deepEqual(result.output, [768,480]);
  for (let i = 0; i < 3; i++) {
    const rgb = result.stripes.slice(4*i, 4*i+3);
    assert.equal(rgb.indexOf(Math.max(...rgb)), i, JSON.stringify(result.stripes));
  }
  assert(result.skipped && result.still && result.restored);
  assert.deepEqual(result.resized, [192,192,768]);
  assert.deepEqual(result.splitSize, [128,768,128]);
  await page.unroute('**/client.mjs*');
  await page.addInitScript(() => {
    localStorage.setItem('ac-density', '3');
    window.pad = { id:'Xbox test pad', index:0, connected:true, mapping:'standard', axes:[0,0,0,0],
      buttons:Array.from({length:17}, () => ({pressed:false,value:0})) };
    Object.defineProperty(navigator, 'getGamepads', {value: () => [window.pad]});
    window.fullscreenCount = 0;
    Element.prototype.requestFullscreen = () => { window.fullscreenCount++; };
  });
  await page.reload();
  const width = w => page.waitForFunction(w => {
    const c = document.querySelector('#game');
    return c?.raxStats?.grid.width === 128 && c.width === w;
  }, w, {timeout:15000});
  await width(768);
  await page.keyboard.press('Shift+p');
  await width(128);
  await page.keyboard.press('Shift+p');
  await width(768);
  const taps = count => page.evaluate(async count => {
    const frame = () => new Promise(requestAnimationFrame);
    for (let i = 0; i < count; i++) {
      for (const pressed of [true,false]) {
        Object.assign(window.pad.buttons[8], {pressed,value:Number(pressed)});
        await frame(); await frame();
      }
    }
  }, count);
  await taps(2);
  await width(128);
  await taps(2);
  await width(768);
  assert.equal(await page.evaluate(() => window.fullscreenCount),0);
  await taps(1);
  await page.waitForFunction(() => window.fullscreenCount === 1, undefined, {timeout:3500});
  await width(768);
  assert.deepEqual(errors, []);
  console.log('Phosphor passed HUD, native resolution, camera isolation, reduced motion, resize, split display, default on, Shift+P and View taps.');
} finally {
  await browser?.close();
  await app.close();
}
