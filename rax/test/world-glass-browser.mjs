// node rax/test/world-glass-browser.mjs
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
    const lens = { sx:1, sy:1, wide:1, lens:0, fovea:0, time:1, glaze:0, mist:0 };
    const probe = document.createElement('canvas').getContext('2d',{willReadFrequently:true});
    const draw = hud => {
      host.beginFrame();
      // The same staircase in the scene, then on a transparent HUD.
      const z = hud ? -1 : 0;
      host.scene.vertices.set([-1,-1,z,1,1,1, 1,-1,z,1,1,1, -1,1,z,1,1,1]);
      host.scene.triangleCount = 1;
      host.present({ lens, hudRuns:hud ? [0,1] : [] });
      probe.drawImage(canvas,0,0);
      const image = probe.getImageData(0,0,128,80).data;
      const soft = image.filter((x,i)=>i%4===0 && x>5 && x<250).length;
      return {soft, pixels:probe.canvas.toDataURL()};
    };
    const hudOn = draw(true), on = draw(false), before = host.worldPixels;
    host.toggleWorldGlass();
    const hudOff = draw(true), off = draw(false), after = host.worldPixels;
    host.toggleWorldGlass();
    const restored = draw(false).pixels === on.pixels;
    host.resize(192,120);
    const resized = [host.depth.width,canvas.width];
    host.destroy();

    const layout = document.createElement('canvas');
    document.body.appendChild(layout);
    const split = await createSplitDisplay(layout, {});
    const camera = split.attach(layout, 0);
    const display = document.querySelector('[data-rax-display]');
    camera.resize(128,80);
    camera.present({ lens });
    const splitSize = [layout.width, display.width];
    const second = split.attach(document.createElement('canvas'), 1);
    second.toggleWorldGlass();
    const shared = !camera.optics.worldGlass;
    second.destroy();
    camera.present({ lens });
    splitSize.push(display.width);
    await camera.device.queue.onSubmittedWorkDone();
    camera.destroy();
    return { before, after, hudSame:hudOff.pixels===hudOn.pixels, hudSoft:hudOn.soft,
      soft:on.soft, hard:off.soft, restored, resized, shared, splitSize };
  });
  assert.deepEqual(result.before, result.after);
  assert.ok(result.hudSame && result.restored && result.shared);
  assert.equal(result.hudSoft,0);
  assert.ok(result.soft>result.hard+80,JSON.stringify(result));
  assert.deepEqual(result.resized, [192,192]);
  assert.deepEqual(result.splitSize, [128,128,128]);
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
  const glass = on => page.waitForFunction(on => {
    const c = document.querySelector('#game');
    return c?.raxStats?.grid.width === 128 && c.width === 128 && c.raxStats.worldGlass === on;
  }, on, {timeout:20000});
  await glass(true);
  await page.keyboard.press('Shift+p');
  await glass(false);
  await page.keyboard.press('Shift+p');
  await glass(true);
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
  await glass(false);
  await taps(2);
  await glass(true);
  assert.equal(await page.evaluate(() => window.fullscreenCount),0);
  await taps(1);
  await page.waitForFunction(() => window.fullscreenCount === 1, undefined, {timeout:3500});
  await glass(true);
  assert.deepEqual(errors, []);
  console.log('World glass passed world smoothing, unchanged HUD pixels, resize, split display, default on, Shift+P and View taps.',result);
} finally {
  await browser?.close();
  await app.close();
}
