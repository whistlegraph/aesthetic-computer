// The same patch of stone should catch the sun from only one of two opposing cameras.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, rm, writeFile } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { PNG } from 'pngjs';
import { createRaxServer } from '../server.mjs';

const dir = await mkdtemp(join(tmpdir(), 'rax-marble-'));
const app = createRaxServer({ stateDir: dir, guests: false, listHandles: async () => [] });
const probe = `
import { createView } from './view.mjs';
import { STAGE, STAGE_HALF, spawn } from './world.mjs';
import { skyAt } from './sky.mjs';
import { model } from './paint.mjs';
const game = document.querySelector('#game'), view = await createView(game);
// The box stays behind the down-facing camera. Only its reflection reaches the centre.
const sampleModel = color => model(({box})=>box(0,0,0,.85,1,.85,color,color,color));
window.sampleMirror = async color => {
  const camera = {x:3,y:2,z:2,yaw:0,pitch:-72};
  view.stage([{model:sampleModel(color), x:3,y:4,z:2+6*Math.tan(Math.PI/10)}]);
  for(let i=0;i<5;i++){view.render({roomKey:STAGE,half:STAGE_HALF,seat:-1,camera,roof:true,bare:true,shadows:false,sunAt:.34});await new Promise(requestAnimationFrame);}
};
window.rapidMirror = () => {
  const camera = {x:3,y:2,z:2,yaw:0,pitch:-72};
  const patch = document.createElement('canvas');
  patch.width = patch.height = 20;
  const ctx = patch.getContext('2d',{willReadFrequently:true});
  let clock = performance.now() + 40;
  const ownClock = Object.getOwnPropertyDescriptor(performance,'now');
  Object.defineProperty(performance,'now',{configurable:true,value:()=>clock});
  try {
    return [0xff2222,0x2233ff,0xff2222,0x2233ff].map(color => {
      clock += 8;
      view.stage([{model:sampleModel(color),x:3,y:4,z:2+6*Math.tan(Math.PI/10)}]);
      view.render({roomKey:STAGE,half:STAGE_HALF,seat:-1,camera,roof:true,bare:true,shadows:false,sunAt:.34});
      ctx.drawImage(game,game.width/2-10,game.height/2-10,20,20,0,0,20,20);
      const pixels = ctx.getImageData(0,0,20,20).data;
      let tint = 0;
      for(let i=0;i<pixels.length;i+=4) tint += pixels[i]-pixels[i+2];
      return tint/400;
    });
  } finally {
    if (ownClock) Object.defineProperty(performance,'now',ownClock); else delete performance.now;
  }
};
window.sampleOwnFace = async color => {
  view.stage([]);
  const me={...spawn(0),x:3,z:2,yaw:0,pitch:-78};
  for(let i=0;i<5;i++){view.render({roomKey:STAGE,half:STAGE_HALF,seat:0,me,players:[me],
    members:[{seat:0,handle:'mirror',colors:[color]}],roof:true,bare:true,shadows:false,sunAt:.34});await new Promise(requestAnimationFrame);}
};
window.sampleRoof = async (wanted, wave) => {
  const sunAt = .32, sun = skyAt(sunAt).sun;
  const yaw = Math.atan2(sun.x, sun.z) * 180 / Math.PI + (wanted ? 0 : 180);
  const pitch = -Math.asin(sun.y) * 180 / Math.PI;
  const h = 1.5, side = wanted ? 1 : -1;
  const camera = { x: 3 - side*h*sun.x/sun.y, y: h + (wave ? 6.5 : 0), z: 4 - side*h*sun.z/sun.y, yaw, pitch };
  const state = { roomKey:STAGE, half:STAGE_HALF, seat:-1, camera, roof:true, bare:true,
    stageScheme:wave ? 'flying-heads' : 'practice', wave:1, shadows:false, sunAt };
  for (let i=0; i<8; i++) { view.render(state); await new Promise(requestAnimationFrame); }
  return game.dataset.engine;
};`;
function patchMean(buffer) {
  const {width, height, data} = PNG.sync.read(buffer);
  let light = 0, n = 0;
  for (let y = height/2-7; y < height/2+7; y++) for (let x = width/2-7; x < width/2+7; x++) {
    const i = (y*width+x)*4;
    light += (data[i]+data[i+1]+data[i+2])/3; n++;
  }
  return light/n;
}
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  browser = await chromium.launch({channel:'chrome', args:['--enable-unsafe-webgpu']});
  for (const webgl of [false, true]) {
    const page = await browser.newPage({viewport:{width:640,height:400}});
    if (webgl) await page.addInitScript(() => Object.defineProperty(navigator,'gpu',{value:undefined}));
    await page.addInitScript(() => localStorage.setItem('rax:glaze','off'));
    await page.route('**/client.mjs*', r => r.fulfill({contentType:'application/javascript',body:probe}));
    const errors = [];
    page.on('pageerror', e => errors.push(e.message));
    await page.goto('http://127.0.0.1:'+app.server.address().port+'/?grain=0&lens=0&fovea=0'+(webgl?'&console=ff1':''));
    await page.waitForFunction(() => window.sampleRoof);
    for (const wave of [false,true]) {
      const means = [];
      for (const toward of [true,false]) {
        const engine = await page.evaluate(([s,w])=>sampleRoof(s,w),[toward,wave]);
        assert.equal(engine, webgl ? 'webgl2' : 'webgpu');
        const shot = await page.screenshot();
        if (process.env.RAX_MARBLE_CAPTURE) await writeFile(join(process.env.RAX_MARBLE_CAPTURE,
          [engine,wave?'waves':'practice',toward?'sun':'away'].join('-')+'.png'),shot);
        means.push(patchMean(shot));
      }
      assert.ok(means[0]>means[1]+14, 'sun glint follows the reflected view: '+[webgl,wave,...means]);
    }
    const colors=[];
    for(const color of [0xff2222,0x2233ff]) {
      await page.evaluate(c=>sampleMirror(c),color);
      const {data,width,height}=PNG.sync.read(await page.screenshot());
      let red=0,blue=0;
      for(let y=height/2-12;y<height/2+12;y++) for(let x=width/2-12;x<width/2+12;x++) {
        const i=(y*width+x)*4; red+=data[i];blue+=data[i+2];
      }
      colors.push((red-blue)/576);
    }
    assert(colors[0]>colors[1]+15,'off-camera model colors appear on marble: '+[webgl,...colors]);
    const rapid=await page.evaluate(()=>rapidMirror());
    assert.ok(Math.min(rapid[0],rapid[2]) > Math.max(rapid[1],rapid[3])+15,
      'alternating reflected actors update on four consecutive 8 ms frames: '+[webgl,...rapid]);
    const cheeks=[];
    for(const color of [0xff4422,0x2244ff]) {
      await page.evaluate(c=>sampleOwnFace(c),color);
      const frame=await page.screenshot();
      // In this pose the reflection of the face sits beyond the fingertips.
      const {data,width,height}=PNG.sync.read(frame);
      let cheek=0;
      for(let y=height*.59;y<height*.61;y++) for(let x=width/2-4;x<width/2+4;x++) {
        const at=(Math.floor(y)*width+x)*4;
        cheek+=data[at]-data[at+2];
      }
      cheeks.push(cheek/64);
      if(process.env.RAX_MARBLE_CAPTURE) await writeFile(join(process.env.RAX_MARBLE_CAPTURE,
        'own-face-'+(webgl?'gl':'gpu')+'-'+color+'.png'),frame);
    }
    assert(cheeks[0]>cheeks[1]+20,'first-person reflected face follows the player palette: '+cheeks);
    assert.deepEqual(errors,[]);
    await page.close();
  }
  console.log('WebGPU and WebGL2 show the sun glint, an off-camera model and the wearer’s face in the marble.');
} finally {
  await browser?.close(); await app.close();
  await rm(dir,{recursive:true,force:true});
}
