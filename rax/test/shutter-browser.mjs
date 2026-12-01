import assert from 'node:assert/strict';
import { once } from 'node:events';
import { chromium } from 'playwright';
import { PNG } from 'pngjs';
import { createRaxServer } from '../server.mjs';

const server = createRaxServer({ guests: true });
await server.ready;
server.server.listen(0, '127.0.0.1');
await once(server.server, 'listening');
const browser = await chromium.launch({ channel: 'chrome', args: ['--enable-unsafe-webgpu'] });
try {
  for (const gl of [false, true]) {
    const page = await browser.newPage();
    await page.route('**/shutter-test', route => route.fulfill({ contentType: 'text/html', body: '<canvas></canvas>' }));
    await page.goto('http://127.0.0.1:' + server.server.address().port + '/shutter-test');
    await page.evaluate(async gl => {
      const Renderer = gl ? (await import('./lens-host-gl.mjs')).LensScene3DGL : (await import('./lens-host.mjs')).LensScene3D;
      const host = await Renderer.create(document.querySelector('canvas'));
      host.resize(128, 96);
      window.picture = (blur, asleep = false, x = 64) => {
        host.beginFrame();
        const tri = (a, b, c) => host.triangle(...a, 0, ...b, 0, ...c, 0, 200, 100, 50, 128, 96);
        tri([x-10, 38], [x+10, 38], [x-10, 58]);
        tri([x-10, 58], [x+10, 38], [x+10, 58]);
        host.present({ clear: [0, 0, 0, 1], lens: { sx: 1, sy: 1, wide: 1, lens: 0, fovea: .5,
          over: 2, glaze: 0, dof: 1, mist: 0, blur, asleep } });
        return host.canvas.toDataURL();
      };
    }, gl);
    const frame = async (...args) => {
      const url = await page.evaluate(args => picture(...args), args);
      return PNG.sync.read(Buffer.from(url.split(',')[1], 'base64'));
    };
    // A positive UV lookup makes the subject trail toward negative screen
    // coordinates. No light may leak beyond the opposite, leading silhouette.
    for (const center of [64, 91]) { // second subject crosses the detail inset
      for (const [dx, dy] of [[1, 0], [-1, 0], [0, 1], [0, -1], [1, -1]]) {
        const still = await frame([0, 0], false, center);
        const moving = await frame([dx * 12 / 128, dy * 12 / 96], false, center);
        let behind = 0, ahead = 0;
        for (let y = 0; y < still.height; y++) for (let x = 0; x < still.width; x++) {
          const i = 4 * (y * still.width + x);
          if (still.data[i] > 3 || moving.data[i] <= 3) continue;
          const side = (x + .5 - center) * dx + (y + .5 - 48) * dy;
          if (side < 0) behind += moving.data[i];
          else ahead += moving.data[i];
        }
        assert.ok(behind > 2000 && ahead < behind * .02, JSON.stringify({ gl, center, dx, dy, behind, ahead }));
      }
    }
    const still = await frame([0, 0]), beveled = await frame([0, 0], true);
    let matching = 0, edges = 0;
    for (let i = 0; i < still.data.length; i += 4) {
      if (still.data[i] < 100) continue;
      if (beveled.data[i] === still.data[i]) matching++;
      else edges++;
    }
    assert.ok(matching > 250 && edges > 15, JSON.stringify({ gl, matching, edges }));
    console.log((gl ? 'WebGL 2' : 'WebGPU') + ' passed four pan directions, diagonal, detail boundary and shaded bevel.');
    await page.close();
  }
} finally {
  await browser.close();
  await server.close();
}
