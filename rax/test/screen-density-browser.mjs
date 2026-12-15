// Open real screens outside film mode, where the HUD and its grid are visible.
// RAX_GPU=1 exercises WebGPU instead of WebGL 2.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';

const stateDir = await mkdtemp(join(tmpdir(),'rax-screen-'));
const app = createRaxServer({stateDir, guests:true, listHandles:async () => []});
const gpu = !!process.env.RAX_GPU;
let browser;
try {
  await app.ready;
  app.server.listen(0,'127.0.0.1');
  await once(app.server,'listening');
  const base = 'http://127.0.0.1:' + app.server.address().port;
  browser = await chromium.launch({channel:process.env.RAX_CHROME_CHANNEL || undefined,
    args:['--enable-unsafe-webgpu','--enable-unsafe-swiftshader']});
  // At the 2× default, tripling 540 HUD rows exceeds the 1600 px limit.
  // Focusing a screen must preserve both the HUD and the 1080-row canvas.
  const viewport = {width:864,height:1080};
  for (const density of [null, '1.5']) {
    const page = await browser.newPage({viewport,deviceScaleFactor:2});
    const errors = [];
    page.on('pageerror', e => errors.push(e.message));
    page.on('console', m => {
      if (/validation error|invalid shader|invalid render|Oskie panel:/i.test(m.text())) errors.push(m.text());
    });
    await page.addInitScript(value => {
      if (self === top && value) sessionStorage.setItem('ac-density',value);
    },density);
    await page.goto(base + '/~bell-garden?debug' + (gpu ? '' : '&gl=1'));
    const measure = async id => {
      const frame = await page.waitForFunction(id => {
        const canvas = document.querySelector('#game'), stats = canvas?.raxStats;
        if (!stats || stats.bare || !window.raxDebug) return false;
        const {dock} = raxDebug();
        if (id ? dock?.id !== id || dock.t !== 1 || !stats.screenPass : dock || stats.screenPass) return false;
        return {backend:stats.backend, grid:stats.grid, width:canvas.width, height:canvas.height,
          density:sessionStorage.getItem('ac-density'), pass:stats.screenPass};
      },id);
      const {backend,pass,...presentation} = await frame.jsonValue();
      assert.equal(backend,gpu ? 'webgpu':'webgl2');
      const scale = Number(density) || 2;
      const width = viewport.width / scale, height = viewport.height / scale;
      const detail = density ? 1 : 2;
      assert.deepEqual(presentation,{width:width*detail,height:height*detail,grid:{width,height},density});
      if (id) {
        // The high resolution target covers only a fraction of the view.
        assert.ok(pass.fovea > 0 && pass.fovea < 1);
        assert.ok(pass.middle[0] > width * pass.fovea && pass.middle[1] > height * pass.fovea);
      }
      console.log(backend, density || 'auto', id || 'room', width, height, pass?.middle || '');
    };
    await measure('panel:oskie-panel');
    await page.waitForSelector('iframe[title="Bell garden"]',{state:'attached'});
    if (process.env.ART_CAPTURE) {
      await page.waitForTimeout(600);
      await page.screenshot({path:process.env.ART_CAPTURE + '.' + (density || 'auto') + '.png',scale:'css'});
    }
    await page.keyboard.press('[');
    await measure('panel:pool-panel');
    await page.keyboard.press('Escape');
    await measure(null);
    assert.deepEqual(errors,[]);
    await page.close();
  }
} finally {
  await browser?.close();
  await app.close();
  await rm(stateDir,{recursive:true,force:true});
}
