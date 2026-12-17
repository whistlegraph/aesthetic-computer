import assert from 'node:assert/strict';
import { registerHooks } from 'node:module';
import test from 'node:test';

// Mirror the server's /engine route for a headless software replay.
const engine = registerHooks({ resolve(specifier, context, next) {
  return next(specifier === './engine/scene3d.mjs'
    ? new URL('../../xbox/live/scene3d.mjs', import.meta.url).href : specifier, context);
} });
const { CanvasScene } = await import('../scene-canvas.mjs');
engine.deregister();

function ramp(glaze) {
  // All 256 samples lie inside the clear center of the vignette.
  const data = new Uint8ClampedArray(512 * 4);
  for (let v = 0; v < 256; v++) data.set([v, v, v, 255], (128 + v) * 4);
  const scene = Object.create(CanvasScene.prototype);
  scene.image = { width: 512, height: 1, data };
  scene.depth = new Float32Array(512).fill(1);
  scene.gradeReplay({ glaze, dof: 0, range: { a: 1, b: 1 } }, [0,0,0,1]);
  return Array.from({ length: 256 }, (_, v) => [...data.subarray((128+v)*4, (128+v)*4+3)]);
}

test('the ungraded replay passes every gray level through', () => {
  ramp(0).forEach((color, v) => assert.deepEqual(color, [v,v,v]));
});

test('the print curve preserves black, shadow detail and the white point', () => {
  const colors = ramp(1);
  assert.deepEqual(colors[0], [0,0,0]);
  assert.deepEqual(colors[16], [12,12,13]);
  assert.deepEqual(colors[128], [135,134,134]);
  assert.deepEqual(colors[240], [247,246,246]);
  assert.deepEqual(colors[255], [255,255,255]);
  for (let c = 0; c < 3; c++) {
    const channel = colors.map(rgb => rgb[c]);
    assert.ok(channel[1] > 0);
    assert.ok(channel[252] < 255);
    for (let v = 1; v < 256; v++) {
      const step = channel[v] - channel[v-1];
      assert.ok(step >= 0 && step <= 2, `channel ${c} jumps at level ${v}`);
    }
  }
});
