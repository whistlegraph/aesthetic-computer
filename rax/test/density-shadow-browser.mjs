// Every rendered frame must end with its stencil volumes, including the
// frames where changing density adds a temporary label to the HUD.
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';

const dir = await mkdtemp(join(tmpdir(), 'rax-density-shadow-'));
const app = createRaxServer({ guests: true, oneRoom: true, stateDir: dir, listHandles: async () => [],
  verifyIdentity: async handle => ({ handle, sub: 'test:' + handle }) });
await app.ready;
app.server.listen(0, '127.0.0.1');
await once(app.server, 'listening');
const browser = await chromium.launch({ channel: 'chrome', args: ['--enable-unsafe-webgpu'] });
try {
  for (const backend of ['webgpu', 'webgl2']) {
    const page = await browser.newPage({ viewport: { width: 720, height: 480 } });
    page.setDefaultTimeout(18000);
    page.on('pageerror', error => console.error(error.message));
    await page.addInitScript(() => {
      window.acTOKEN = 'density-test';
      window.acElectron = { platform: 'linux', isElectron: true };
      localStorage.setItem('ac:fps-hud', '1');
      sessionStorage.setItem('ac-density', '2');
    });
    await page.goto('http://127.0.0.1:' + app.server.address().port + '/?debug&sun=0.42&smooth=0' + (backend === 'webgl2' ? '&gl' : ''));
    await page.waitForFunction(() => window.raxDebug?.().alive && window.raxDebug().orbitMix === 0);
    assert.equal(await page.evaluate(() => document.querySelector('#game').raxStats.backend), backend);
    await page.evaluate(async backend => {
      const Host = backend === 'webgpu' ? (await import('./lens-host.mjs')).LensScene3D : (await import('./lens-host-gl.mjs')).LensScene3DGL;
      const present = Host.prototype.present;
      window.checked = 0;
      window.invalid = 0;
      Host.prototype.present = function (options) {
        if (this.canvas?.id === 'game' && options?.shadow?.count) {
          window.checked++;
          const { first, count } = options.shadow;
          if (first + count !== this.scene.triangleCount) window.invalid++;
        }
        return present.call(this, options);
      };
    }, backend);
    await page.waitForFunction(() => window.checked > 0);
    for (const [step, width] of [[1, 240], [-1, 360], [-1, 720], [0, 360]]) {
      const before = await page.evaluate(step => { window.acChangeDensity(step); return window.checked; }, step);
      await page.waitForFunction(([before, width]) => {
        const stats = document.querySelector('#game').raxStats;
        return window.checked > before && stats.grid.width === width && stats.hudRegions.some(r => r.id === 'density');
      }, [before, width]);
      if (process.env.AC_SHOT_DIR) await page.screenshot({ path: join(process.env.AC_SHOT_DIR, backend + '-' + width + '.png') });
    }
    const result = await page.evaluate(() => ({ checked, invalid }));
    console.log(backend, result);
    assert.equal(result.invalid, 0, 'a HUD label after the stencil volumes draws black shadow geometry');
    await page.close();
  }
} finally {
  await browser.close();
  await app.close();
  await rm(dir, { recursive: true, force: true });
}
