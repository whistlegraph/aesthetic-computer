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
function assertGrade(center, corner) {
  // The same [0, .2, .9] sky through the world grade. GPU rounding
  // and the software replay can differ by one 8-bit step.
  assert.ok([4, 45, 227].every((v, i) => Math.abs(v - center[i]) <= 1), 'graded sky ' + center);
  assert.ok(corner[2] < center[2] - 20, 'the lens darkens the corners');
}
try {
  for (const gl of [false, true]) {
    const page = await browser.newPage();
    // Isolate the lens. A synthetic, unlit grey card must reach the
    // camera at the same level at both distances, before haze and grade.
    await page.route('**/replay-lens-test?lit=0', route => route.fulfill({ contentType: 'text/html', body: '<canvas></canvas>' }));
    await page.goto('http://127.0.0.1:' + server.server.address().port + '/replay-lens-test?lit=0');
    await page.evaluate(async gl => {
      const Renderer = gl ? (await import('./lens-host-gl.mjs')).LensScene3DGL : (await import('./lens-host.mjs')).LensScene3D;
      const host = await Renderer.create(document.querySelector('canvas'));
      host.resize(128, 96);
      const { sunglassView } = await import('./sunglass-lens.mjs');
      const { lensFor } = await import('./sunglasses.mjs');
      const picture={width:24,height:24,rgba:new Uint8Array(24*24*4),version:0};
      const shades=sunglassView(lensFor('rose'),picture,[0,0,1],true);
      window.field = ({ level, time = 1, grain = 0, hud = false, distance = 0, screen = false, firstPerson = true, face, still = false }) => {
        host.beginFrame();
        const v = level / 255;
        const lens = { sx: .75, sy: 1, wide: .6, lens: .8, fovea: .5, over: 2,
          firstPerson, focus: 6, dof: 1, glaze: 1, grain, time, still };
        if (face != null) {
          picture.rgba.fill(face);
          for (let i=3;i<picture.rgba.length;i+=4) picture.rgba[i]=255;
          picture.version++;
          lens.shades=shades;
        }
        if (hud || distance) {
          const color = hud ? [17/255, 101/255, 192/255] : [v, screen ? v+4 : v, v];
          for (const [i, [x, y]] of [[-1,-1], [1,-1], [0,1]].entries()) {
            host.scene.vertices.set([x, y, hud ? -1 : .5, ...color], i * 6);
            if (distance) host.scene.uvs.set([0, 0, 1/distance, -1], i * 4);
          }
          host.scene.triangleCount = 1;
        }
        host.present({ lens, clear: [v,v,v,1], hudRuns: hud ? [0,1] : [] });
        return host.canvas.toDataURL();
      };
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
    const field = async (level, options) => {
      const url = await page.evaluate(args => window.field(args), { level, ...options });
      return PNG.sync.read(Buffer.from(url.split(',')[1], 'base64'));
    };
    const black = await field(0, { grain: .04 }), white = await field(255, { grain: .04 });
    assert.ok(black.data.every((v, i) => v === (i % 4 === 3 ? 255 : 0)), 'black stays black with grain');
    assert.deepEqual([...pixel(white, 64, 48)], [255,255,255]);
    const shadow = await field(16);
    assert.deepEqual(shadow.data, (await field(16, { time: 3 })).data, 'rounding stays still');
    const codes = new Set();
    for (let y = 36; y < 60; y++) for (let x = 48; x < 80; x++) codes.add(pixel(shadow, x, y)[0]);
    assert.deepEqual([...codes].sort(), [11,12], 'subtle shadows use both adjacent levels');
    assert.deepEqual([...pixel(await field(16, { hud: true }), 64, 48)], [17,101,192], 'HUD bypasses the lens');
    const darkFace=await field(135,{face:0}), brightFace=await field(135,{face:255});
    for (const x of [16,112]) {
      assert.ok(pixel(brightFace,x,48)[0]>pixel(darkFace,x,48)[0]+40,'both lenses receive the changed reflection');
    }
    assert.deepEqual(pixel(darkFace,64,48),pixel(brightFace,64,48),'no reflection over the aim point');
    assert.deepEqual([...pixel(await field(135,{face:255,hud:true}),64,48)],[17,101,192],'glasses leave HUD colours intact');
    assert.deepEqual((await field(135,{face:255,firstPerson:false})).data,(await field(135)).data,'a second camera never inherits the glasses');
    const still={face:255,grain:.04,still:true};
    assert.deepEqual((await field(135,still)).data,(await field(135,{...still,time:1.41})).data,'still optics in reduced motion');
    const panel = async options => pixel(await field(132, options), 64, 48);
    const near = await panel({ distance: 3 }), far = await panel({ distance: 22 });
    assert.ok(far[0] < near[0] - 5, 'distance reduces midtone contrast across a room');
    assert.deepEqual(await panel({ distance: 22, firstPerson: false }), near);
    const screen = { distance: 22, screen: true };
    assert.deepEqual(await panel(screen), await panel({ ...screen, firstPerson: false }), 'screen ignores room haze');
    assert.deepEqual([...pixel(raw, 64, 23)], [255, 0, 0], 'the red marker stays at the top of the wrist');
    const base = pixel(raw, 64, 60), middle = pixel(graded, 64, 60), corner = pixel(graded, 3, 92);
    assert.ok(base[0] < 2 && base[1] >= 50 && base[2] > 225, 'dark green texels retain the screen mask');
    assertGrade(middle, corner);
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
      assertGrade(colors[1].center, colors[1].corner);
    }
    await page.close();
  }
} finally {
  await browser.close();
  await server.close();
}
