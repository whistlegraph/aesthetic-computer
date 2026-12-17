// Exercise the game renderer inside the real opaque stone, including machines
// where WebGPU works but WebGL2 contexts cannot be allocated.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';
import { starterEngineGame } from '../../system/public/oskie/format.mjs';
import { gardenPlayer, probeGarden } from './oskie-probe.mjs';

const app = createRaxServer(gardenPlayer);
let browser;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const base = 'http://127.0.0.1:' + app.server.address().port;
  browser = await chromium.launch({args:['--enable-unsafe-webgpu','--enable-unsafe-swiftshader',
    '--use-angle=swiftshader','--enable-features=Vulkan','--use-vulkan=swiftshader']});
  const page = await browser.newPage({viewport:{width:640,height:440}});
  const errors = [];
  page.on('pageerror', e=>errors.push(e.message));
  page.on('console', m=>{if (m.text().startsWith('Oskie panel:')) { console.log(m.text()); errors.push(m.text()); }});
  await page.addInitScript(()=>{
    if (window === top) {
      sessionStorage.setItem('ac-density','3');
      // Let the Rax lens run against Chromium's software GPU in CI.
      if (window.GPUAdapter) {
        Object.defineProperty(GPUAdapter.prototype,'info',{get:()=>({})});
        Object.defineProperty(GPUAdapter.prototype,'isFallbackAdapter',{get:()=>false});
      }
    } else {
      const get = OffscreenCanvas.prototype.getContext;
      OffscreenCanvas.prototype.getContext = function(type,...args) {
        if (type === 'webgl2') return null;
        const context = get.call(this,type,...args);
        if (type === 'webgpu' && context) window.usedWebGPU = true;
        return context;
      };
    }
  });
  await page.addInitScript(probeGarden);
  await page.goto(base+'/~bell-garden?debug');
  await page.waitForFunction(()=>window.raxDebug?.().dock?.t===1 && raxDebug().inside?.id==='oskie-panel');
  assert.equal(await page.evaluate(()=>document.querySelector('#game').dataset.engine),'webgpu');
  await page.waitForFunction(()=>window.gamePixels?.[(180*256+128)*4+2]<150);
  assert.ok(page.workers().some(worker=>worker.url().startsWith('blob:null/')));
  const game = starterEngineGame();
  // A DOM cartridge takes the frame renderer, even when a worker can draw the garden.
  game.files['game.mjs'].text = "document.body.dataset.wheel='yes';\n"+game.files['game.mjs'].text;
  // A standalone screen effect must not redirect the panel to a display-only canvas.
  game.files['screen-effect.txt'] = {type:'text/plain',text:'sonar'};
  await page.evaluate(game=>{
    const dataTransfer=new DataTransfer();
    dataTransfer.items.add(new File([JSON.stringify(game)],'wheel.oskie'));
    window.dispatchEvent(new DragEvent('drop',{dataTransfer}));
  },game);
  await page.waitForFunction(()=>{
    if (window.gamePixels?.[(10*256+128)*4+2] !== 49) return false;
    // The checkerboard is 3D geometry. A working 2D backdrop alone is insufficient.
    const pixels = gamePixels.subarray(128*256*4);
    for (let i=0; i<pixels.length; i+=4)
      if (pixels[i+1] === 85 && pixels[i+2] === 90) return true;
    return false;
  },null,{polling:100,timeout:35000});
  const frame = await page.waitForSelector('iframe[title="Monowheel garden"]',{state:'attached',timeout:12000});
  const wheel = await frame.contentFrame();
  assert.ok(wheel, 'The game should stay open when WebGL2 is unavailable');
  assert.ok(await wheel.evaluate(()=>window.usedWebGPU && document.body.dataset.wheel==='yes'));
  await page.keyboard.down('ArrowRight');
  await wheel.waitForFunction(()=>window.__oskiewarKeys.has('ArrowRight'),null,{polling:100});
  await page.keyboard.up('ArrowRight');
  assert.deepEqual(errors,[]);
  console.log('WebGPU Rax and .oskie without WebGL2 passed.');
} finally {
  await browser?.close();
  await app.close();
}
