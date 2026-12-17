// Render the actual radio, then put the same striped surface near the cone and eight metres behind it.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { launchChrome, importMap, finishRenderPage } from './render-fixture.mjs';
import { PNG } from 'pngjs';
import { createRaxServer } from '../server.mjs';

const dir = await mkdtemp(join(tmpdir(), 'rax-radio-field-'));
const app = createRaxServer({ stateDir:dir, guests:true, listHandles:async () => [] });
let browser;
try {
  await app.ready; app.server.listen(0, '127.0.0.1'); await once(app.server, 'listening');
  const base = 'http://127.0.0.1:' + app.server.address().port;
  browser = await launchChrome();
  for (const engine of ['webgpu','webgl2','canvas2d']) {
    const page = await browser.newPage({viewport:{width:640,height:400}});
    const errors = [];
    page.on('pageerror', e => errors.push(e.message));
    await page.route('**/radio-field-fixture?*', route => route.fulfill({contentType:'text/html', body:`<style>*{margin:0}canvas{width:100vw;height:100vh;display:block;image-rendering:pixelated}</style><canvas></canvas>
      ${importMap}`}));
    await page.goto(base + '/radio-field-fixture?grain=0&lens=0&fovea=0&planet=0&sun=.42');
    await page.evaluate(async engine => {
      if (engine !== 'webgpu') Object.defineProperty(navigator,'gpu',{value:undefined});
      if (engine === 'canvas2d') {
        const get = HTMLCanvasElement.prototype.getContext;
        HTMLCanvasElement.prototype.getContext = function(kind,...args) { return kind.startsWith('webgl') ? null : get.call(this,kind,...args); };
      }
      localStorage.setItem('rax:glaze','off');
      sessionStorage.setItem('ac-density','1');
      const { createView } = await import('./view.mjs'), { STAGE, STAGE_SPEAKER, BARE_STAGE } = await import('./world.mjs');
      const at = BARE_STAGE ? (await import('./bowl-walk.mjs')).POOL_SPEAKER : STAGE_SPEAKER;
      const {model} = await import('./paint.mjs');
      const canvas = document.querySelector('canvas'), view = await createView(canvas);
      performance.now = () => 2000; Date.now = () => 1750000000000;
      const stripes = model(({rect}) => {
        for (let i=-100; i<100; i++) rect(i*.10, -8, 0, .10, 16, i%2 ? 0xf1ca77 : 0x285a60);
      });
      window.frame = (active, plane, pressure) => {
        // Look across the rail so the far plane clears both the wall and the TV.
        const camera = plane ? {x:at.x,y:at.y+1.8,z:at.z-6,yaw:0,pitch:0}
          : {x:at.x-2.1,y:at.y+.52,z:at.z+1.05,yaw:116.6,pitch:-12.5};
        // Both planes present the same angular spatial frequency.
        const depth = plane === 'near' ? 5.3 : plane === 'foreground' ? .3 : 14;
        view.stage(plane ? [{model:stripes,x:camera.x,y:camera.y,z:camera.z+depth,scale:depth/5.3}] : []);
        view.render({camera,roof:true,roomKey:STAGE,bare:true,shadows:false,worldTime:2.75,
          radio: active && !pressure ? {delay:1,uneven:.7} : null, speakerPressure:active && pressure ? .94 : 0});
      };
    },engine);
    assert.equal(await page.locator('canvas').first().getAttribute('data-engine'),engine);
    async function shot(active,plane=null,pressure=false,path) {
      await page.evaluate(([active,plane,pressure])=>frame(active,plane,pressure),[active,plane,pressure]);
      return PNG.sync.read(await page.screenshot({path}));
    }
    function changed(a,b,x0,y0,x1,y1) {
      let changed=0;
      for(let y=y0;y<y1;y++) for(let x=x0;x<x1;x++) {
        const i=(y*a.width+x)*4;
        if (Math.abs(a.data[i]-b.data[i])+Math.abs(a.data[i+1]-b.data[i+1])+Math.abs(a.data[i+2]-b.data[i+2]) > 40) changed++;
      }
      return changed;
    }
    await page.evaluate(() => { for (let i = 0; i < 3; i++) frame(false); });
    const still = await shot(false), active = await shot(true,null,false,
      process.env.RAX_RADIO_PREVIEW && engine==='webgpu' ? process.env.RAX_RADIO_PREVIEW : undefined);
    const near = await shot(false,'near'), nearOn = await shot(true,'near'), bass = await shot(true,'near',true);
    const far = await shot(false,'far'), farOn = await shot(true,'far');
    const foreground = await shot(false,'foreground'), foregroundOn = await shot(true,'foreground');
    // This patch sees unobstructed stripes, next to the cone in the near
    // capture and beyond the 5.5 m reach in the far capture, on identical rays.
    const patch = (a,b)=>changed(a,b,200,135,310,192);
    const report={stage:changed(still,active,80,80,560,350),near:patch(near,nearOn),bass:patch(near,bass),far:patch(far,farOn),foreground:patch(foreground,foregroundOn)};
    console.log(engine,report);
    assert(report.stage > 12, 'the cabinet and nearby stage surfaces refract');
    assert(report.near > 90 && report.bass > 50 && report.far < 5 && report.foreground < 5,'depth selects the reacting surface');
    assert.deepEqual(errors,[]);
    await finishRenderPage(page);
  }
} finally {
  await browser?.close(); await app.close(); await rm(dir, {recursive:true, force:true});
}
