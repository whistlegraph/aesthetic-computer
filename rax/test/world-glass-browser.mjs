// node rax/test/world-glass-browser.mjs
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';

// Test the first-person View tap. A tap behind the POVkite steps its distance.
process.env.RAX_BOWL_WRIST = 'attached';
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
  page.on('console', m => { if (/validation error|invalid shader|invalid render|invalid texture|invalid commandbuffer|write range|too small/i.test(m.text())) errors.push(m.text()); });
  await page.route('**/client.mjs*', route => route.fulfill({ contentType: 'text/javascript', body: '' }));
  await page.goto(base);
  const result = await page.evaluate(async () => {
    const { LensScene3D, createSplitDisplay, FloaterDrift } = await import('./lens-host.mjs');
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
      const center = image.filter((x,i)=>i%4===0 && Math.abs((i/4)%128-63.5)<6 && x>5 && x<250).length;
      return {soft, center, pixels:probe.canvas.toDataURL()};
    };
    const hudOn = draw(true), on = draw(false), before = host.worldPixels;
    host.toggleWorldGlass();
    const hudOff = draw(true), off = draw(false), after = host.worldPixels;
    host.toggleWorldGlass();
    const restored = draw(false).pixels === on.pixels;
    // Hold the world still. Only the periphery of a bright field should
    // change, and reduced motion must suppress turn and pulse as well.
    const field = (time, motion={}) => {
      host.beginFrame();
      host.present({ lens:{...lens, grain:.09, time, ...motion}, clear:[.84,.84,.84,1], hudRuns:[] });
      probe.drawImage(canvas,0,0);
      return probe.getImageData(0,0,128,80).data;
    };
    const baseline = field(0,{grain:0}), frame = field(1);
    field(1.05,{turnX:-.10});
    const next = field(1.15);
    let centerChanges = 0, drift = 0;
    for (let y=0;y<80;y++) for (let x=0;x<128;x++) {
      const i = (y*128+x)*4;
      if (Math.hypot((x-63.5)/64,(y-39.5)/40) < .35 && baseline[i]!==frame[i]) centerChanges++;
      if (frame[i]!==next[i]) drift++;
    }
    const fixed = field(2,{still:true}), turned = field(2.1,{still:true,turnX:.3,floaterPulse:1});
    const frozen = fixed.every((v,i)=>v===turned[i]);
    // Replay the 120 ms glance from the side-by-side study. Track the
    // same joint at different refresh rates, including a mid-turn reversal.
    const path = (hz,reverse=false) => {
      const eye = new FloaterDrift();
      const ease = t => { const a = Math.max(0,Math.min(1,t)); return a*a*(3-2*a); };
      let previous = 0, peak = 0, at = 0, stretch = 0;
      for (let i=0;i<=4*hz;i++) {
        const time = i/hz;
        const yaw = -.205*(ease((time-.35)/.12)-(reverse ? 1.55*ease((time-.72)/.15) : 0));
        eye.step({time,turnX:yaw-previous});
        previous = yaw;
        const {nodes} = eye.strands[0], point = nodes[2];
        const travel = Math.hypot(point.x-point.ox,point.y-point.oy);
        if (travel>peak) { peak=travel; at=time; }
        for (let j=1;j<nodes.length;j++) {
          const a=nodes[j-1], b=nodes[j];
          stretch = Math.max(stretch,Math.abs(Math.hypot(b.x-a.x,b.y-a.y)/b.length-1));
        }
      }
      const reset = eye.step({time:10}).every((v,i)=>v===origin[i]);
      return {peak,at,stretch,reset};
    };
    const origin = new FloaterDrift().step({time:0});
    const paths = [30,60,120,144].map(hz=>path(hz));
    const reverse = path(120,true);
    const inertia = paths.every(p=>p.peak>11 && p.peak<12.5 && p.at>.53 && p.at<.65 && p.stretch<.01);
    const reset = paths.every(p=>p.reset) && reverse.reset;
    const reversal = reverse.at>.87 && reverse.at<1.16 && reverse.stretch<.01;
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
      center:on.center, centerChanges, drift, frozen, inertia, reset, reversal,
      soft:on.soft, hard:off.soft, restored, resized, shared, splitSize };
  });
  assert.deepEqual(result.before, result.after);
  assert.ok(result.hudSame && result.restored && result.shared);
  assert.equal(result.hudSoft,0);
  assert.equal(result.center,0);
  assert.ok(result.centerChanges===0 && result.drift>10 && result.frozen && result.inertia && result.reset && result.reversal, JSON.stringify(result));
  assert.ok(result.soft>result.hard+80,JSON.stringify(result));
  assert.deepEqual(result.resized, [192,192]);
  assert.deepEqual(result.splitSize, [128,128,128]);
  await page.unroute('**/client.mjs*');
  await page.addInitScript(() => {
    sessionStorage.setItem('ac-density', '3');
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
  console.log('World glass passed sharp center, liquid floaters, reversals, peripheral smoothing, unchanged HUD pixels, resize, split display, default on, Shift+P and View taps.',result);
} finally {
  await browser?.close();
  await app.close();
}
