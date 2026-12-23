import assert from 'node:assert/strict';
import { registerHooks } from 'node:module';
import test from 'node:test';
import { eyeCones } from '../binocular.mjs';
import { eyePasses } from '../eye-fusion.mjs';
import { sunglassRay, sunglassView } from '../sunglass-lens.mjs';
import { lensFor } from '../sunglasses.mjs';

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

test('software scanlines cover a shared diagonal once in either winding', () => {
  const context = {createImageData: (width, height) =>
    ({width, height, data: new Uint8ClampedArray(width * height * 4)}), putImageData() {}};
  const host = new CanvasScene({getContext: () => context}, {maxTriangles: 2});
  host.resize(8, 8);
  const corners = [[-.75,-.75], [.75,-.75], [.75,.75], [-.75,.75]];
  for (const winding of [1, -1]) for (let start = 0; start < 3; start++) {
    const data = host.scene.vertices;
    let at = 0;
    for (const tri of [[0,1,2], [0,2,3]]) for (let i = 0; i < 3; i++) {
      const [x,y] = corners[tri[(start + i * winding + 3) % 3]];
      data.set([x, y, .25, 3, 0, 0], at); // Red at 42% opacity reveals a double hit.
      at += 6;
    }
    host.scene.triangleCount = 2;
    host.present({clear: [0, .5, 0, 1]});
    for (let i = 0; i < 64; i++) {
      const inside = i % 8 > 0 && i % 8 < 7 && i >= 8 && i < 56;
      assert.deepEqual([...host.image.data.subarray(4*i, 4*i+4)], inside ? [107,74,0,255] : [0,128,0,255]);
      assert.equal(host.depth[i], inside ? .25 : Infinity);
    }
  }
  // The right edge of a three-pixel name stroke runs through a pixel
  // centre. Stepping by thirds must leave that centre to its neighbour.
  host.resize(480, 270);
  host.beginFrame();
  const stroke = [[202.5,111], [199.5,110], [202.5,110]];
  host.scene.vertices.set(stroke.flatMap(([x,y]) => [x/240-1, 1-y/135, -.99, 1, 0, 0]));
  host.scene.triangleCount = 1;
  host.present({clear: [0,0,0,1]});
  assert.equal(host.image.data[4 * (480 * 110 + 201)], 255);
  assert.equal(host.image.data[4 * (480 * 110 + 202)], 0);
});

test('software spans enter and exit a clipped, sloping quad on any triangle edge', () => {
  const context = {createImageData: (width, height) =>
    ({width, height, data: new Uint8ClampedArray(width * height * 4)}), putImageData() {}};
  const host = new CanvasScene({getContext: () => context}, {maxTriangles: 2});
  host.resize(64, 16);
  // Both sloping sides cross pixel centers. Rotate each triangle to make
  // each of its barycentric coordinates take a turn as the final edge.
  const corners = [[-8,1], [44,5], [74,15], [22,11]];
  for (const winding of [1, -1]) for (let start = 0; start < 3; start++) {
    let at = 0;
    for (const tri of [[0,1,2], [0,2,3]]) for (let i = 0; i < 3; i++) {
      const [x,y] = corners[tri[(start + i * winding + 3) % 3]];
      host.scene.vertices.set([x/32-1, 1-y/8, .25, 3, 0, 0], at);
      at += 6;
    }
    host.scene.triangleCount = 2;
    host.present({clear: [0,0,0,1]});
    for (let y = 0; y < 16; y++) for (let x = 0; x < 64; x++) {
      const dx = x + .5 + 8, dy = y + .5 - 1;
      const across = 10*dx - 30*dy, down = 52*dy - 4*dx;
      const inside = across >= 0 && across < 400 && down > 0 && down <= 400;
      assert.equal(host.image.data[4 * (64*y + x)], inside ? 107 : 0);
    }
  }
});

test('a translucent HUD drawn before a cabinet still shows its picture on the software lens', () => {
  const context = {createImageData: (width, height) =>
    ({width, height, data: new Uint8ClampedArray(width * height * 4)}), putImageData() {}};
  const host = new CanvasScene({getContext: () => context}, {maxTriangles: 3});
  host.resize(1, 1);
  host.texture(0,{width:1,height:1,pixels:new Uint8ClampedArray([255,0,0,255])});
  const {vertices,uvs} = host.scene;
  host.scene.triangleCount = 3;
  // Blue wall, 1/8 green tint, then a nearer red textured screen.
  for (const [i,color] of [[.98,0,0,1],[-.9999,4,1,0],[.97,1,5,9]].entries())
    for (const [j,xy] of [[-1,-1],[1,-1],[0,1]].entries()) {
      vertices.set([...xy,...color],18*i+6*j);
      uvs.set([.5,.5,1,0],12*i+4*j);
    }
  host.present({clear:[0,0,0,1]});
  assert.deepEqual([...host.image.data],[223,32,0,255]);
  host.present({clear:[0,0,0,1],worldOnly:true});
  assert.deepEqual([...host.image.data],[255,0,0,255]);
});

test('each temple follows its eye and a steady pair keeps its shape across aspect ratios', () => {
  const scene = Object.create(CanvasScene.prototype);
  const face = {width: 8, height: 8, rgba: Uint8Array.from({length: 8*8*4}, (_, i) => i%4 === 3 ? 255 : i)};
  const shades = sunglassView(lensFor('rose'), face, [0,0,1], true);
  const [left,right] = eyeCones(2);
  const hit = (side,cone) => {
    const result=[];
    sunglassRay(result,side*1.3,.17,side,cone,shades.fit);
    return result;
  };
  assert.deepEqual(hit(-1,left),hit(1,right));
  const [drift,rest] = eyeCones(2,1,[.02,.008]);
  assert.notDeepEqual(hit(-1,drift),hit(-1,left));
  assert.deepEqual(hit(1,rest),hit(1,right));
  // Keep the same pixels per unit of angle. Extra width or height reveals
  // more outside the temples or brow, without changing either lens.
  function draw(width, height) {
    const data = new Uint8ClampedArray(width*height*4).fill(180);
    scene.image = {width, height, data};
    const lens = {sx:180/width,sy:180/height,lens:0,firstPerson:true,shades,still:true};
    scene.fuseEyes(lens,eyePasses(lens));
    return data;
  }
  const reference = draw(400, 200);
  assert.ok(reference[(7*400+200)*4] < 85, 'the brow is visible');
  for (const [width,height] of [[400,640], [400,400], [640,200]]) {
    const data = draw(width, height);
    for (let y = 0; y < 200; y++) {
      const start = 4*((y+(height-200)/2)*width+(width-400)/2);
      assert.deepEqual(data.subarray(start,start+400*4), reference.subarray(y*400*4,(y+1)*400*4));
    }
  }
});

test('software waves reuse only the same projection, including after a resize', () => {
  const make = () => Object.assign(Object.create(CanvasScene.prototype), {
    canvas: {}, context: {createImageData: (width, height) =>
      ({width, height, data: new Uint8ClampedArray(width * height * 4)})},
  });
  const scene = make();
  function picture(target, waves, w, h, depth) {
    target.resize(w, h);
    target.worldNear = new Float32Array(w * h).fill(1 / depth);
    const data = target.image.data;
    for (let i = 0; i < data.length; i++) data[i] = (i * 73 + (i >> 4)) & 255;
    target.warpWorld(waves);
    return data.slice();
  }
  const base = {sx: .8, sy: 1.2, lens: .8, time: 3, unit: 1 / 80,
    radioProject: [0,0,.9,1], radioSource: [1,0,4,5.5], radio: {delay: 1}, bang: [0,0,4,2]};
  const first = picture(scene, base, 80, 60, 4);
  assert.notDeepEqual(first, picture(make(), {...base, radioSource: null, bang: null}, 80, 60, 4));
  for (const change of [
    {radioProject: [0,0,.2,7], radioSource: [-1,1,3,5.5]},
    {lens: .35}, {sx: .6}, {sy: .96}, {radioProject: [.4,0,.6,1]}, {radioProject: [0,.2,.6,1]},
    {warble: [[.1, .2, -.6, 2]], bang: null, radioSource: null},
    {lens: 0}, {},
  ]) {
    const waves = {...base, ...change};
    assert.deepEqual(picture(scene, waves, 80, 60, 3), picture(make(), waves, 80, 60, 3));
  }
  assert.deepEqual(picture(scene, base, 60, 80, 4), picture(make(), base, 60, 80, 4));
  assert.deepEqual(picture(scene, base, 80, 60, 4), first);
  for (const sign of [-1, 1]) {
    const source = [2 * sign, -2 * sign, 4, 1.5];
    for (const field of [{radioSource: source, bang: null}, {radioSource: null, bang: source}]) {
      const waves = {...base, ...field, radioProject: [.23,-.28,.9,1]};
      // A zero-amplitude ring forces the full-screen scan.
      const full = {...waves, warble: [[0,0,.2,0]]};
      assert.deepEqual(picture(scene, waves, 81, 63, 4), picture(make(), full, 81, 63, 4));
    }
  }
});
