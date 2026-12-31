// node rax/test/ocean-light-browser.mjs
import assert from 'node:assert/strict';
import { once } from 'node:events';
import { existsSync } from 'node:fs';
import { mkdtemp, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';
import { createRaxServer } from '../server.mjs';

const stateDir = await mkdtemp(join(tmpdir(), 'rax-ocean-light-'));
const app = createRaxServer({ stateDir, guests: false, listHandles: async () => [] });
let browser;
try {
  await app.ready;
  app.server.listen(0, '127.0.0.1');
  await once(app.server, 'listening');
  browser = await chromium.launch({
    channel: existsSync('/Applications/Google Chrome.app') ? 'chrome' : undefined,
    args: ['--enable-unsafe-webgpu'],
  });
  for (const engine of ['webgpu', 'webgl2']) {
    const page = await browser.newPage({ viewport: { width: 640, height: 400 } });
    await page.route('**/client.mjs*', route => route.fulfill({ contentType: 'text/javascript', body: '' }));
    await page.goto('http://127.0.0.1:' + app.server.address().port + (engine === 'webgl2' ? '/?gl' : '/'));
    const result = await page.evaluate(async () => {
      const { createView } = await import('./view.mjs');
      const { STAGE, STAGE_HALF } = await import('./world.mjs');
      const canvas = document.querySelector('#game'), view = await createView(canvas);
      const host = canvas.dataset.engine === 'webgpu'
        ? (await import('./lens-host.mjs')).LensScene3D.prototype
        : (await import('./lens-host-gl.mjs')).LensScene3DGL.prototype;
      const present = host.present, rolls = [];
      host.present = function (frame, ...args) {
        // Lamp and deck up are both in camera space.
        const { lamp, up, power } = frame.metal;
        rolls.at(-1).samples.push({ power, height: lamp.reduce((sum, v, i) => sum + v * up[i], 0) });
        return present.call(this, frame, ...args);
      };
      const camera = { x: 0, y: 5.8, z: -15, yaw: 174, pitch: -9 };
      for (const [sunAt, expectedPower] of [[.249, .5], [.251, 1], [.747, 1], [.751, .5]]) {
        rolls.push({ sunAt, expectedPower, samples: [] });
        // One roll tips the deck above and below the light at a fixed sky phase.
        for (const age of [42, 44, 46]) {
          view.render({ roomKey: STAGE, half: STAGE_HALF, seat: -1, camera, roof: true,
            bare: true, stageScheme: 'practice', shadows: false, sunAt,
            windSeconds: Date.UTC(2026, 11, 13) / 1000 + age });
          await new Promise(requestAnimationFrame);
        }
      }
      return { engine: canvas.dataset.engine, rolls };
    });
    assert.equal(result.engine, engine);
    for (const { sunAt, expectedPower, samples } of result.rolls) {
      assert.deepEqual(samples.map(s => s.power), Array(3).fill(expectedPower), 'light changed during roll at ' + sunAt);
      assert(samples.some(s => s.height < 0) && samples.some(s => s.height > 0), 'light crosses the deck plane');
    }
    await page.close();
    console.log(engine, 'ocean light follows the sky through a roll');
  }
} finally {
  await browser?.close();
  await app.close();
  await rm(stateDir, { recursive: true, force: true });
}
