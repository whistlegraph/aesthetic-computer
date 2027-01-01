import test from 'node:test';
import assert from 'node:assert/strict';
import { lensScales, farShare, FAR_PIXELS, WORLD_SCALES, SCREEN_TIERS, screenDetail, screenSeen, screenRows, carryPixels } from '../screen-lod.mjs';
import { clearOfCar, inCar, CAR, CAR_Z, CAR_WALL } from '../elevator.mjs';

test('screen supersampling leaves the wide image on its own grid', () => {
  const canvas = {width:960, height:600};
  const lens = {baseWidth:960, worldScale:.5, fovea:.75};
  const focus = {...lens, readingDisplay:true};
  assert.deepEqual(lensScales(lens, canvas).sizes, [.25, .375]);
  assert.deepEqual(lensScales(focus, canvas).sizes, [.25, 1.5]);
  assert.deepEqual(lensScales(focus, {width:1920,height:1200}).sizes, [.125, 2560/1920]);
  assert.deepEqual(lensScales({...focus, fovea:0}, canvas).sizes, [.5, 1/960]);
  assert.deepEqual(lensScales({...focus, aa:3}, canvas).sizes, [.75, 2560/960]);
  assert.equal(lensScales({...focus, aa:3}, {width:2560,height:1600}).sizes[1], 2.25);
});

test('a focused iPhone screen sheds extra samples without reducing its output grid', () => {
  const canvas = {width:195, height:332};
  const focus = {readingDisplay:true, fovea:.99};
  const sizes = opts => lensScales({...focus, ...opts}, canvas).sizes;
  const middle = WORLD_SCALES.map(worldScale => {
    const phone = {iphoneDisplay:true, worldScale};
    const [far, detail] = sizes(phone);
    assert.equal(far, sizes({worldScale})[0]);
    assert.ok(detail >= focus.fovea);
    assert.deepEqual(sizes({...phone, aa:2}), sizes({worldScale, aa:2}));
    return [Math.round(canvas.width * detail), Math.round(canvas.height * detail)];
  });
  assert.deepEqual(middle, [[386,657], [328,559], [278,473], [232,394], [193,329]]);
  assert.deepEqual(sizes({iphoneDisplay:true}), sizes({}));
});

test('the play lens buys detail in the core only and sheds it under load', () => {
  const canvas = {width:960,height:540};
  const lens = {baseWidth:640,wide:.625,over:1.6,fovea:.36,smooth:true};
  const base = lensScales(lens,canvas);
  const sharp = lensScales({...lens,core:true},canvas);
  assert.equal(sharp.sizes[0],base.sizes[0]);
  assert.ok(Math.abs(sharp.sizes[1]*lens.wide/lens.fovea - 1.8) < 1e-6);
  let prior = sharp.sizes[1];
  for (const qualityLevel of [1,2,3,4]) {
    const scale = lensScales({...lens,core:true,qualityLevel,worldScale:1-qualityLevel*.1},canvas);
    assert.ok(scale.sizes[1]<prior);
    prior = scale.sizes[1];
  }
  for (const option of [{fovea:0},{bokeh:.02},{daylight:true},{blueprint:true},{readingDisplay:true},{aa:2}]) {
    assert.deepEqual(lensScales({...lens,core:true,...option},canvas).sizes,lensScales({...lens,...option},canvas).sizes);
  }
  const large = lensScales({...lens,core:true},{width:3840,height:2160});
  assert.ok(large.sizes[1]*3840<=2048 && large.sizes[1]*2160<=1280);
});

test('the two lowest play settings keep the pixel budget and narrow the center', () => {
  const canvas = {width:1120, height:700};
  const lens = {baseWidth:1120, over:1.5, smooth:true, fovea:.36, core:true};
  for (const [qualityLevel, worldScale] of WORLD_SCALES.entries()) {
    const input = {...lens, qualityLevel, worldScale};
    const play = lensScales(input, canvas);
    assert.equal(play.fovea, [.36, .36, .36, .24, .20][qualityLevel]);
    if (qualityLevel < 3) continue;
    assert.deepEqual(play.sizes, lensScales({...input, core:false}, canvas).sizes);
    for (const option of [{fovea:.5}, {readingDisplay:true}, {bokeh:.02},
      {daylight:true}, {blueprint:true}, {aa:2}, {core:false}]) {
      assert.equal(lensScales({...input, ...option}, canvas).fovea, option.fovea ?? lens.fovea);
    }
  }
});

test('a screen sharpens and speeds up as the eye walks up to it', () => {
  const walk = [60, 30, 15, 6, 2, 1].map((d) => screenDetail(d));
  for (let i = 1; i < walk.length; i++) {
    assert.ok(walk[i].cols > walk[i - 1].cols, 'finer grid nearer');
    assert.ok(walk[i].hz >= walk[i - 1].hz, 'never slower nearer');
  }
  assert.deepEqual(walk[0], { cols: 16, hz: 2 });
  assert.deepEqual(walk.at(-2), { cols: 192, hz: 20 });
  assert.deepEqual(walk.at(-1), { cols: 256, hz: 20 });
  for (const t of SCREEN_TIERS) assert.equal(screenRows(t.cols) * 16, t.cols * 9, 'every grid is 16:9');
});

test('a grid is held a little past its edge, so a boundary does not flicker', () => {
  assert.equal(screenDetail(10.5).cols, 64);
  assert.equal(screenDetail(10.5, { cols: 128 }).cols, 128, 'walking away keeps the finer grid');
  assert.equal(screenDetail(13, { cols: 128 }).cols, 64, 'and lets it go further out');
  assert.equal(screenDetail(9.5, { cols: 64 }).cols, 128, 'walking up sharpens at the edge itself');
});

test('a screen out of sight computes nothing and keeps the grid it has', () => {
  assert.deepEqual(screenDetail(2, { cols: 64, seen: false }), { cols: 64, hz: 0 });
  assert.deepEqual(screenDetail(30, { seen: false }), { cols: 16, hz: 0 });
  const eye = { x: 0, z: 0 }, north = { x: 0, z: 1 };
  assert.ok(screenSeen(eye, north, { x: 0, z: 12 }));
  assert.ok(!screenSeen(eye, north, { x: 0, z: -12 }), 'behind the eye');
  assert.ok(screenSeen(eye, north, { x: 0, z: -2 }), 'a screen at your back within reach still counts');
});

test('a coarse picture carries into a finer grid', () => {
  const from = new Uint8ClampedArray([255, 0, 0, 255, 0, 0, 255, 255]); // red, blue: 2x1
  const to = carryPixels(from, 2, 1, new Uint8ClampedArray(4 * 4 * 2), 4, 2);
  for (const j of [0, 1]) {
    assert.deepEqual([...to.slice((j * 4 + 1) * 4, (j * 4 + 1) * 4 + 3)], [255, 0, 0]);
    assert.deepEqual([...to.slice((j * 4 + 2) * 4, (j * 4 + 2) * 4 + 3)], [0, 0, 255]);
  }
});

test('no screen stands on the car, in its shaft or across its door', () => {
  const reach = CAR + CAR_WALL + 2; // half a screen's width
  for (let x = -7; x <= 7; x += 0.5)
    for (let z = -7; z <= 7; z += 0.5) {
      const at = clearOfCar(x, z);
      assert.ok(!inCar({ x: at.x, z: at.z, y: 0 }), `(${x}, ${z}) lands in the car`);
      const beside = Math.abs(at.x) >= reach, before = at.z <= CAR_Z - CAR - CAR_WALL - 2;
      assert.ok(beside || before, `(${x}, ${z}) → (${at.x}, ${at.z}) overlaps the car`);
    }
  assert.deepEqual(clearOfCar(-5, -3), { x: -5, z: -3 }, 'open floor is left alone');
  assert.equal(clearOfCar(0, CAR_Z).z < CAR_Z - CAR - 2, true, 'from inside the car, back from its door');
});

test('with room on the card the wide picture is drawn finer, inside a budget', () => {
  const lens = {fovea:.36, core:true, baseWidth:467};
  const window = {width:467, height:544}, whole = {width:939, height:588};
  assert.equal(lensScales(lens, window).sizes[0], .5);
  assert.equal(lensScales({...lens, sharp:true}, window).sizes[0], 1, 'a window takes the whole grid');
  const full = lensScales({...lens, sharp:true, baseWidth:939}, whole).sizes[0];
  assert.ok(full > .5 && full < 1);
  assert.ok(full * 939 * full * 588 <= FAR_PIXELS * 1.01);
  // The middle is the same picture either way.
  assert.equal(lensScales({...lens, sharp:true}, window).sizes[1], lensScales(lens, window).sizes[1]);
  // A world already drawn finer than the grid, a phone and a screen being read keep the half.
  for (const option of [{smooth:true}, {iphoneDisplay:true}, {readingDisplay:true}])
    assert.equal(farShare({...lens, sharp:true, ...option}, 467, 544), .5);
  // A zoom's finer picture stays inside the same budget.
  const zoomed = farShare({...lens, sharp:true, over:2}, 467, 544) * 2;
  assert.ok(zoomed >= 1 && zoomed * 467 * zoomed * 544 <= FAR_PIXELS * 1.01);
  // The scales still make it smaller.
  assert.equal(lensScales({...lens, sharp:true, worldScale:.6}, window).sizes[0], .6);
});

test('a native world is drawn whole a screen pixel, inside its budget, and at half past the first step', () => {
  const lens = { native: true, sharp: true, smooth: true, core: true, fovea: .36, over: 1, aa: 1, worldScale: 1, baseWidth: 2400 };
  assert.equal(farShare(lens, 2400, 1500), 1);
  assert.ok(Math.abs(farShare(lens, 3840, 2160) - Math.sqrt(2560 * 1600 / (3840 * 2160))) < 1e-9);
  assert.equal(farShare({ ...lens, sharp: false }, 2400, 1500), .5);
  assert.deepEqual(lensScales(lens, { width: 2400, height: 1500 }).sizes, [1, .36]);
});
