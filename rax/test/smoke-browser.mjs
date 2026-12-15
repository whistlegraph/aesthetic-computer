// Render a plume on the stage, then place it on each side of an opaque cabinet.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { PNG } from 'pngjs';
import { createRaxServer } from '../server.mjs';

const dir = await mkdtemp(join(tmpdir(), 'rax-smoke-'));
const app = createRaxServer({ stateDir:dir, guests:true, listHandles:async () => [] });
let browser;
try {
  await app.ready; app.server.listen(0, '127.0.0.1'); await once(app.server, 'listening');
  const base = 'http://127.0.0.1:' + app.server.address().port;
  browser = await chromium.launch({channel:'chrome', args:['--enable-unsafe-webgpu']});
  for (const engine of ['webgpu','webgl2','canvas2d']) {
    const page = await browser.newPage({viewport:{width:640,height:400}});
    const errors = [];
    page.on('pageerror', e => errors.push(e.message));
    await page.route('**/smoke-fixture?*', route => route.fulfill({contentType:'text/html', body:`<style>*{margin:0}canvas{width:100vw;height:100vh;display:block;image-rendering:pixelated}</style><canvas></canvas>
      <script type="importmap">{"imports":{"/system/public/aesthetic.computer/lib/pmove.mjs":"./pmove.mjs","/system/public/aesthetic.computer/lib/gamepad.mjs":"./gamepad.mjs","/system/public/aesthetic.computer/lib/note-colors.mjs":"./note-colors.mjs"}}</script>`}));
    await page.goto(base + '/smoke-fixture?grain=0&lens=0&fovea=0&planet=0&sun=.42');
    await page.evaluate(async engine => {
      if (engine !== 'webgpu') Object.defineProperty(navigator,'gpu',{value:undefined});
      if (engine === 'canvas2d') {
        const get = HTMLCanvasElement.prototype.getContext;
        HTMLCanvasElement.prototype.getContext = function(kind,...args) { return kind.startsWith('webgl') ? null : get.call(this,kind,...args); };
      }
      localStorage.setItem('rax:glaze','off');
      const { createView } = await import('./view.mjs'), { STAGE, HZ } = await import('./world.mjs');
      const canvas = document.querySelector('canvas'), view = await createView(canvas);
      const {model} = await import('./paint.mjs'), {voyage} = await import('./bowl-ship.mjs');
      const windSeconds = Date.UTC(2026,11,14)/1000+40;
      // The bare bowl no longer includes the radio. Stage a fixed occluder instead.
      view.stage([{model:model(({box})=>box(0,0,0,.5,1.2,1.2,0x395481,0x2a364b,0x7182a2)),x:7.8,y:1.1,z:1.5}]);
      performance.now = () => 2000;
      window.fire = (sunAt) => {
        const {right,up,forward,drift,heave} = voyage(windSeconds);
        const [x,y,z] = forward.map((v,i)=>v*(490-drift[1])-right[i]*drift[0]+up[i]*43);
        const camera = {x:0,y:18,z:0,yaw:Math.atan2(x,z)*180/Math.PI,
          pitch:Math.atan2(y-18+heave,Math.hypot(x,z))*180/Math.PI,focalLength:64};
        view.render({camera,roof:true,roomKey:STAGE,bare:true,shadows:false,windSeconds,sunAt});
      };
      window.frame = (age, pos, close = false) => {
        const at = close ? {x:pos,y:.75,z:1.5} : {x:3,y:.2,z:1};
        const fx = {effect:'smoke', start:60, end:60 + HZ * 4.5, at, wind: close ? {x:0,y:0,z:0} : {x:.7,y:0,z:0}};
        const camera = close ? {x:5.25,y:1.1,z:1.5,yaw:90,pitch:0} : {x:3,y:1.8,z:-4,yaw:0,pitch:-3};
        view.render({camera, roof:true, roomKey:STAGE, bare:true, shadows:false,
          windSeconds,worldTime:1 + Math.max(0, age), nadeEffects:age > 0 ? [fx] : []});
      };
    },engine);
    assert.equal(await page.locator('canvas').first().getAttribute('data-engine'),engine);
    async function shot(age, pos, close, path) {
      await page.evaluate(([age,pos,close]) => frame(age,pos,close),[age,pos,close]);
      return PNG.sync.read(await page.screenshot({path}));
    }
    const absent = await shot(0), active = await shot(1.65,0,false,process.env.RAX_SMOKE_PREVIEW && engine==='webgpu' ? process.env.RAX_SMOKE_PREVIEW : undefined);
    const later = await shot(2.35);
    const baseCover = await shot(0,9,true), behind = await shot(.7,9.65,true), front = await shot(.7,6.7,true);
    const inside = await shot(.7,5.18,true);
    function delta(a,b,x0=0,y0=0,x1=a.width,y1=a.height) {
      let pixels=0; const shades=new Set();
      for(let y=y0;y<y1;y++) for(let x=x0;x<x1;x++) {
        const i=(y*a.width+x)*4;
        if(Math.max(...[0,1,2].map(c=>Math.abs(a.data[i+c]-b.data[i+c])))>8) { pixels++; shades.add(b.data[i]); }
      }
      return {pixels,shades:shades.size};
    }
    const plume = delta(absent,active), evolution = delta(active,later);
    const cabinet = a => delta(baseCover,a,302,184,338,214).pixels;
    const cover = cabinet(behind), exposed = cabinet(front);
    console.log(engine, plume, evolution, {cover,exposed});
    assert(plume.pixels > 900 && plume.shades > 28 && evolution.pixels > 700);
    assert(exposed > 500 && cover < exposed * .1, 'foreground cabinet retains its pixels');
    assert(cabinet(inside) > 500, 'the cloud remains visible while flying through its center');
    for (const sun of [.34,.84]) {
      await page.evaluate(sun=>window.fire(sun),sun);
      const {data}=PNG.sync.read(await page.screenshot());
      let flame=0;
      for(let i=0;i<data.length;i+=4) if (data[i]>200 && data[i]-data[i+2]>110) flame++;
      assert.ok(flame>300,engine+' visible offshore fire at sun '+sun+' ('+flame+' pixels)');
    }
    assert.deepEqual(errors,[]);
    await page.close();
  }
} finally {
  await browser?.close(); await app.close(); await rm(dir, {recursive:true, force:true});
}
