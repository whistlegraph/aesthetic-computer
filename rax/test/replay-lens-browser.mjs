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
    await page.route('**/replay-lens-test', route => route.fulfill({ contentType: 'text/html', body: '<canvas></canvas>' }));
    await page.goto('http://127.0.0.1:' + server.server.address().port + '/replay-lens-test');
    await page.evaluate(async gl => {
      const Renderer = gl ? (await import('./lens-host-gl.mjs')).LensScene3DGL : (await import('./lens-host.mjs')).LensScene3D;
      const host = await Renderer.create(document.querySelector('canvas'));
      host.resize(128, 96);
      window.replayPicture = glaze => {
        const replay = host.replayTarget(), layer = 60;
        const lens = { sx: 1, sy: 1, wide: 1, lens: 0, mist: 0, glaze };
        replay.scene.vertices.set([-.5,.3,0,1,0,0, .5,.3,0,1,0,0, 0,.85,0,1,0,0]);
        replay.scene.triangleCount = 1;
        replay.present({ lens, clear: [0, .2, .9, 1] }, layer);
        host.beginFrame();
        const quad = [[-1,1], [1,1], [1,-1], [-1,-1]];
        for (const [i, k] of [0,1,2,0,2,3].entries()) {
          const [x, y] = quad[k];
          host.scene.vertices.set([x, y, 0, 1, 5, 9], i * 6);
          host.scene.uvs.set([(x+1)/2, (1 + (replay.flipY ? y : -y))/2, 1, layer], i * 4);
        }
        host.scene.triangleCount = 2;
        host.present({ lens: { ...lens, glaze: 0 } });
        const png = host.canvas.toDataURL();
        replay.destroy();
        return png;
      };
    }, gl);
    const replay = async glaze => {
      const url = await page.evaluate(value => replayPicture(value), glaze);
      return PNG.sync.read(Buffer.from(url.split(',')[1], 'base64'));
    };
    const raw = await replay(0), graded = await replay(1);
    const pixel = (png, x, y) => png.data.subarray((y * png.width + x) * 4, (y * png.width + x) * 4 + 3);
    assert.deepEqual([...pixel(raw, 64, 23)], [255, 0, 0], 'the red marker stays at the top of the wrist');
    const base = pixel(raw, 64, 60), middle = pixel(graded, 64, 60), corner = pixel(graded, 3, 92);
    assert.ok(base[0] < 2 && base[1] >= 50 && base[2] > 225, 'dark green texels retain the screen mask');
    assert.ok(middle[0] > base[0] + 8 && corner[2] < middle[2] - 20, 'the replay itself has a grade and vignette');
    console.log((gl ? 'WebGL 2' : 'WebGPU') + ' replay texture preserves orientation, grade and vignette.');
    if (!gl) {
      const colors = await page.evaluate(async () => {
        const { demoCamera } = await import('./demo-camera.mjs');
        const canvas = document.createElement('canvas'), render = demoCamera(canvas, 64, 96);
        const shot = { eye: { x: 0, y: 0, z: 1 }, aim: { x: 0, y: 0, z: 0 } };
        const draw = look => {
          render({ models: [], scenery: [], background: [0, .2, .9, 1], actors: [], shot: { ...shot, look } });
          const ctx = canvas.getContext('2d');
          const sample = (x, y) => Array.from(ctx.getImageData(x, y, 1, 1).data);
          return { center: sample(32, 48), corner: sample(1, 1) };
        };
        return [draw({ glaze: 0 }), draw(undefined)];
      });
      assert.deepEqual(colors[0].center, colors[0].corner);
      assert.ok(colors[1].center[0] > 8 && colors[1].corner[2] < colors[1].center[2] - 20,
        'saved frames without recorded settings receive the default lens');
    }
    await page.close();
  }
} finally {
  await browser.close();
  await server.close();
}
