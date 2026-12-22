import test from 'node:test';
import assert from 'node:assert/strict';
import { readFile } from 'node:fs/promises';
import { HudStrokes, wasmStrokes } from '../hud-strokes.mjs';
import { NEAR } from '../planet.mjs';

const camera = {
  eye: { x:0, y:0, z:0 }, right:[1,0,0], up:[0,1,0], forward:[0,0,1],
  sx:.75, sy:1.25, stretch:.8, ground:0,
};
const rows = [
  [-2,0,-3, 0,0,-1, 0x00ff00], // Both ends behind the eye.
  [0,0,-1, 0,0,2, 0x112233],   // The shared end still needs clipping.
  [0,0,2, 1,.5,2, 0x44aaff],
  [1,.5,2, 0,0,0, 0x112233],
  [0,0,0, -.1,0,1, 0x123456],
  [0,0,NEAR, 0,0,NEAR, 0xffffff],
  [-90,0,40, 90,0,40, 0x123456],
  [120,0,2, 121,0,2, 0xff00ff],
  [-1,-2,2, 8,1,150, 0x002255],
];
function equalBuffers(a, b) {
  assert.equal(a.count, b.count);
  assert.deepEqual(new Uint32Array(a.data.buffer, 0, a.count * 16),
    new Uint32Array(b.data.buffer, 0, b.count * 16));
}

test('fixed Wasm strokes match JS through clipping, changes of camera, memory growth and appended paths', async () => {
  const js = new HudStrokes(), fast = new HudStrokes();
  const bytes = await readFile(new URL('../wasm/strokes.wasm', import.meta.url));
  const project = fast.fixedProjector = await wasmStrokes(bytes);
  const batches = [rows, HudStrokes.chords(rows, .2), HudStrokes.chords(rows, .02),
    Array.from({length:8192}, (_, i) => rows[i % rows.length]), rows];
  for (const lines of batches) {
    for (const view of [camera, { ...camera, lens:.8, shiftX:-.13, shiftY:.2,
      eye:{ x:.3, y:.01, z:-.3 }, right:[.8,0,-.6], forward:[.6,0,.8] }]) {
      for (const target of [js, fast]) {
        target.count = 0;
        target.project(rows, view, 639, 350, 1.5);
      }
      js.project(lines, view, 639, 350);
      if (lines.length < 1024) assert.equal(project(fast, lines, view, 639, 350), true);
      else fast.projectFixed(lines, view, 639, 350);
      equalBuffers(js, fast);
    }
  }
});

test('small, curved, unavailable and failed static batches still produce the JS frame', () => {
  const lines = Array.from({length:1024}, (_, i) => rows[i % rows.length]);
  const fast = new HudStrokes(), js = new HudStrokes();
  let attempts = 0;
  fast.fixedProjector = () => { attempts++; throw Error('unavailable'); };
  for (const [batch, view] of [[rows, camera], [lines, {...camera, planet:1000}], [lines, camera], [lines, camera]]) {
    js.project(batch, view, 640, 360);
    fast.projectFixed(batch, view, 640, 360);
    equalBuffers(js, fast);
  }
  assert.equal(attempts, 1);
});
