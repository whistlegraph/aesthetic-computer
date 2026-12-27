// Exercise a real Web Audio side tap and the drone lens on local, silent fixtures.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { chromium } from 'playwright';
import { PNG } from 'pngjs';
import { createRaxServer } from '../server.mjs';

async function scene() {
  const { createView } = await import('./view.mjs');
  const { spawn } = await import('./world.mjs');
  const { sightFrame, heardBodies, heard, sightBus, sightDrop, sightMarks } = await import('./sound-sight.mjs');
  const canvas = document.querySelector('#game'), view = await createView(canvas);
  const audio = new AudioContext(), mute = audio.createGain(), tone = audio.createOscillator();
  await audio.resume();
  mute.gain.value = 0;
  mute.connect(audio.destination);
  tone.frequency.value = 380;
  tone.connect(sightBus(audio, 'eye:7', mute));
  tone.start();
  const player = { ...spawn(0), alive:true, onGround:true, x:1.35, y:1.7, z:-7, yaw:180, phones:1, loud:50 };
  const drone = { id:7, x:-1.35, y:1.65, z:-7, yaw:180, pitch:0 };
  const camera = { x:0, y:1.7, z:-13, yaw:0, pitch:-3 };
  const state = { inspectHud:true, camera, seat:-1, players:[player], eyes:[drone],
    input:'keys', shadows:false, scanner:true, nearZoom:1.5 };
  window.soundFrame = async (on, hz=380) => {
    tone.frequency.value = hz;
    for (let i=0; i<5; i++) {
      if (sightFrame(on)) {
        heardBodies([player]);
        heard('eye:7', 'drone', drone, .86, {can:true});
      }
      view.render(state);
      await new Promise(requestAnimationFrame);
    }
    const { backend, grid, scanning, scanSounds: boxes, hudRegions } = canvas.raxStats;
    const project = (x,y,z) => window.raxProjector.project(x,y,z);
    const marks = sightMarks(project, grid.width, grid.height).map(m => ({
      id:m.id, meter:m.meter, min:Math.min(...m.wave), max:Math.max(...m.wave),
      crossings:m.wave.reduce((count,v,i) => count + (v > 0 && m.wave[i-1] <= 0), 0),
      px:grid.width/2 + m.x, py:grid.height/2 - m.y,
    }));
    return {backend, grid, scanning, boxes, marks, hudRegions};
  };
  window.soundClose = async () => {
    sightFrame(false);
    tone.stop();
    sightDrop('eye:7');
    await audio.close();
  };
}

const app = createRaxServer({guests:true, listHandles:async()=>[]});
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  const origin = 'http://127.0.0.1:' + app.server.address().port;
  browser = await chromium.launch({channel:'chrome', args:['--enable-unsafe-swiftshader','--autoplay-policy=no-user-gesture-required']});
  const page = await browser.newPage({viewport:{width:920,height:520}});
  const errors = [];
  page.on('pageerror',e=>{ errors.push(e.message); console.error(e.message); });
  await page.route('**/*',r=>new URL(r.request().url()).origin===origin?r.continue():r.abort());
  await page.route('**/client.mjs*',r=>r.fulfill({contentType:'application/javascript',body:'await ('+scene.toString()+')()'}));
  await page.goto(origin + '/?gl=1&grain=0');
  await page.waitForFunction(()=>window.soundFrame, null, {timeout:15000});
  const capture = async name => PNG.sync.read(await page.screenshot(process.env.ART_CAPTURE
    ? {path:process.env.ART_CAPTURE+'.'+name+'.png'} : {}));
  const off = await page.evaluate(()=>soundFrame(false));
  const before = await capture('before');
  const on = await page.evaluate(()=>soundFrame(true));
  const after = await capture('on');
  const count = (image, {x,y,w,h}, matches) => {
    const sx = image.width / on.grid.width, sy = image.height / on.grid.height;
    let n = 0;
    for (let j=Math.floor(y*sy); j<(y+h)*sy; j++) for (let i=Math.floor(x*sx); i<(x+w)*sx; i++) {
      const at = (j*image.width + i)*4;
      if (matches(image.data[at], image.data[at+1], image.data[at+2])) n++;
    }
    return n;
  };
  assert(on.scanning);
  assert.equal(off.boxes.length,0);
  assert.equal(on.boxes.length,2);
  assert.equal(on.marks.length,2);
  const drone = on.marks.find(m=>m.id==='eye:7');
  assert(!drone.meter && drone.min < -.5 && drone.max > .5);
  const phones = on.marks.find(m=>m.id==='phones:0');
  assert(phones.meter && phones.min === 0 && phones.max > 0);
  const cyan = (r,g,b) => r < 35 && g > 218 && b > 218;
  for (const {px,py} of [drone,phones]) {
    const region = {x:px-18, y:py-9, w:36, h:19};
    assert(count(after, region, cyan) > count(before, region, cyan) + 32, 'visible model acquired a cyan contour');
  }
  const wave = on.boxes.find(b=>!b.meter);
  assert(count(after, wave, (r,g,b)=>r>135 && g>210 && b<150) > 70, 'the trace is visible below the drone');
  for (const box of on.boxes) for (const other of on.hudRegions) {
    assert(box.x+box.w <= other.x || box.y+box.h <= other.y || box.x >= other.x+other.w ||
      box.y >= other.y+other.h, 'sound overlaps '+other.id);
  }
  assert(on.boxes.find(b=>b.meter).y > phones.py + 35, 'the meter clears the body');
  const faster = await page.evaluate(()=>soundFrame(true,760));
  assert(faster.marks.find(m=>m.id==='eye:7').crossings > drone.crossings);
  const closed = await page.evaluate(()=>soundFrame(false));
  assert(!closed.boxes.length && !closed.marks.length);
  await page.evaluate(()=>soundClose());
  assert.deepEqual(errors,[]);
  console.log('Drone sight draws the measured waveform and private headphones meter.');
} finally {
  await browser?.close();
  await app.close();
}
