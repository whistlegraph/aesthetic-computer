import test from 'node:test';
import assert from 'node:assert/strict';
import { mimeWheel } from "../public/aesthetic.computer/lib/mime-wheel.mjs";

async function reel(t, count = 20, deferPosters = false, objectSource = null, deferJumps = false) {
  let now = 0;
  t.mock.timers.enable({apis: ['setTimeout']});
  t.mock.method(performance, 'now', () => now);
  t.mock.method(Date, 'now', () => now);
  const posters = [];
  let releasePosters;
  const posterGate = new Promise(resolve => { releasePosters = resolve; });
  t.mock.method(globalThis, 'fetch', async url => String(url).startsWith('/api/mime')
    ? {ok: true, json: async () => ({hasMore: false, recent: Array.from({length: count}, (_, i) => ({
      code: `kidlisp_${i}`, media: {kind: 'kidlisp', code: `c${i}`},
    }))})}
    : {ok: true, blob: async () => ({})});
  t.mock.method(globalThis, 'createImageBitmap', async () => {
    if (deferPosters) await posterGate;
    const bitmap = {width: 32, height: 100, closed: false, close() { this.closed = true; }};
    posters.push(bitmap);
    return bitmap;
  });
  const m = await import(`../public/aesthetic.computer/lib/mime-reel.mjs?test=${Math.random()}`);
  const jumps = [], warmed = [], callbacks = [];
  const turns = [], tension = [];
  const buffers = [];
  m.start({
    send({content}) {
      if (content.type === "mime:sheet:turn") turns.push(content.direction);
      if (content.type === "mime:sheet:tension") tension.push(content.step);
    },
    needsPaint() {},
    preload: async address => { warmed.push(address); return objectSource; },
    jump(address, ready) { jumps.push(address); callbacks.push(ready); if (!deferJumps || jumps.length === 1) ready(); },
    createPreview(width, height) {
      const screen = {width, height, pixels: new Uint8ClampedArray(width * height * 4)};
      buffers.push(screen);
      const api = {screen, ink: () => api, write: () => api, box: () => api, paste: () => api};
      return draw => { draw(api); return screen; };
    },
  });
  const flush = () => new Promise(resolve => setImmediate(resolve));
  await flush();
  const writes = [];
  const overlays = {};
  const $ = {screen: {width: 32, height: 100, pixels: new Uint8ClampedArray(32 * 100 * 4)},
    ink() { return this; }, write(text, position) { writes.push({text, ...position}); return this; }};
  const loaded = (finish = true) => { m.loadStarted(); m.hold(true, $.screen); if (finish) { now += 200; if (m.busy()) m.draw($, overlays); m.hold(true, $.screen); } };
  m.draw($); loaded(); writes.length = 0;
  const step = (ms = 16) => { now += ms; t.mock.timers.tick(ms); if (m.busy()) m.draw($, overlays); };
  const settle = () => { for (let i = 0; i < 60; i++) step(); };
  return {m, jumps, turns, tension, buffers, callbacks, warmed, posters, loaded, step, settle, flush, $, overlays, writes, releasePosters};
}

// Node may not expose this browser API.
if (!globalThis.createImageBitmap) globalThis.createImageBitmap = async () => {};

test('neighbors are warmed before the next swipe and decoded posters stay bounded', async t => {
  const r = await reel(t);
  assert.deepEqual(r.warmed, ['$c1', '$c2', '$c3', '$c4']);
  for (let i = 0; i < 12; i++) {
    r.m.key({name: 'keyboard:down', key: 'PageDown'});
    r.settle(); r.loaded(); await r.flush();
  }
  assert.equal(r.jumps.length, 13);
  assert.ok(r.posters.filter(p => !p.closed).length <= 6);
  assert.ok(r.posters.some(p => p.closed));
  assert.equal(new Set(r.warmed).size, r.warmed.length);
});

test('an uneven wheel stream stays reversible beyond halfway and settles only on release', async t => {
  const r = await reel(t);
  r.$.screen.pixels.fill(100);
  r.m.scroll({y: 65});
  r.step(16); r.step(3000); r.step(3000);
  assert.deepEqual(r.jumps, ['$c0']);
  assert.equal(r.$.screen.pixels[4 * (34 * 32 + 16)], 100);
  assert.equal(r.$.screen.pixels[4 * (35 * 32 + 16)], 23);
  assert.equal(r.$.screen.pixels[4 * 35 * 32], 255, 'edge stitch follows the seam');
  for (const dy of [40, 100, 3, 11, -8, 9]) {
    r.step(75);
    r.m.scroll({y: dy});
  }
  assert.deepEqual(r.jumps, ['$c0']);
  r.m.scroll({y: -65}); // Reverse immediately even after pushing beyond the end.
  r.step(32);
  assert.equal(r.$.screen.pixels[4 * (64 * 32 + 16)], 100);
  r.m.scroll({end: true}); r.settle();
  assert.deepEqual(r.jumps, ['$c0']);
  assert.equal(r.m.busy(), false);
  assert.ok(r.tension.includes(16));
  assert.equal(r.tension.at(-1), 0);
  assert.deepEqual(r.turns, []);
});

test('drag audio follows input and releases even when no frame painted between events', async t => {
  const r = await reel(t);
  r.m.scroll({y: 25});
  assert.deepEqual(r.tension, [4]);
  r.m.scroll({y: 1}); // Still in the same pitch step.
  r.m.scroll({end: true});
  assert.deepEqual(r.tension, [4, 0]);
});

test('one unmarked momentum tail can turn at most one card, including during a slow load', async t => {
  const r = await reel(t);
  for (const dy of [18, 36, 48, 22, 11, 3, 16, 7, 1, -2, 3]) {
    r.m.scroll({y: dy});
    r.step(72);
  }
  assert.deepEqual(r.jumps, ['$c0']);
  r.m.scroll({end: true}); r.settle();
  assert.deepEqual(r.jumps, ['$c0', '$c1']);
  r.m.scroll({y: 58});
  r.m.scroll({end: true}); r.settle();
  assert.deepEqual(r.jumps, ['$c0', '$c1', '$c2']);
});

test('cancellation springs back and subsequent release chooses the nearest card', async t => {
  const r = await reel(t);
  r.m.scroll({y: 82});
  r.step(2000);
  r.m.scroll({end: true, cancel: true});
  r.settle();
  assert.deepEqual(r.jumps, ['$c0']);
  r.m.scroll({y: 63});
  r.step();
  r.m.scroll({end: true}); r.settle();
  assert.deepEqual(r.jumps, ['$c0', '$c1']);
  assert.deepEqual(r.turns, [1]);
  r.m.scroll({y: -68});
  r.m.scroll({end: true}); r.settle();
  assert.deepEqual(r.jumps, ['$c0', '$c1', '$c0']);
});

test('a short drag cancels and a subsequent flick advances', async t => {
  const r = await reel(t);
  const pen = (name, y) => r.m.pen({name, x: 10, y, isPrimary: true}, () => {});
  pen('touch', 80); r.step(100); pen('draw', 60); r.step(200); pen('lift', 60);
  r.settle();
  assert.equal(r.jumps.length, 1);
  pen('touch', 80); r.step(16); pen('draw', 60); r.step(16); pen('lift', 60);
  r.settle();
  assert.deepEqual(r.jumps, ['$c0', '$c1']);
});


test('the HUD travels with its card, without stationary overlays or duplicate captions', async t => {
  const r = await reel(t);
  const rgba = [230, 90, 40, 255];
  r.$.screen.pixels.fill(0);
  const img = {width: 1, height: 1, pixels: new Uint8ClampedArray(rgba)};
  Object.assign(r.overlays, {label: {x: 2, y: 40, img}, qrOverlay: {x: 24, y: 90, img}, loading: true});
  r.m.pen({name: 'touch', x: 10, y: 80, isPrimary: true}, () => {});
  r.m.pen({name: 'draw', x: 10, y: 60, isPrimary: true}, () => {});
  r.step();
  const pixel = (x, y) => Array.from(r.$.screen.pixels.slice((y * 32 + x) * 4, (y * 32 + x + 1) * 4));
  assert.deepEqual(pixel(2, 20), rgba);
  assert.deepEqual(pixel(24, 70), rgba);
  assert.deepEqual(pixel(2, 40), [0, 0, 0, 0]);
  assert.deepEqual(r.overlays, {loading: true});
  assert.deepEqual(Array.from(img.pixels), rgba);
  assert.deepEqual(r.writes, [], 'neither captured HUD nor offscreen neighbor needs an extra caption');
  r.step(200);
  r.m.pen({name: 'lift', x: 10, y: 60, isPrimary: true}, () => {});
  r.settle();
  assert.equal(r.m.hold(true, r.$.screen), false);
  assert.ok(r.$.screen.pixels.every(value => value === 0), 'cancel restores piece pixels without baked-in HUD');
});

test('a poster arriving during a swipe cannot replace its preview at the loading handoff', async t => {
  const original = globalThis.OffscreenCanvas;
  globalThis.OffscreenCanvas = class {
    constructor(w, h) { this.w = w; this.h = h; }
    getContext() { return {drawImage() {}, getImageData: () => ({data: new Uint8ClampedArray(this.w * this.h * 4).fill(200)})}; }
  };
  t.after(() => { if (original) globalThis.OffscreenCanvas = original; else delete globalThis.OffscreenCanvas; });
  const r = await reel(t, 3, true);
  r.m.pen({name: 'touch', x: 10, y: 80, isPrimary: true}, () => {});
  r.m.pen({name: 'draw', x: 10, y: 20, isPrimary: true}, () => {});
  r.step();
  const pixel = () => Array.from(r.$.screen.pixels.slice(-4));
  assert.deepEqual(pixel(), [23, 21, 38, 255]);
  r.releasePosters(); await r.flush();
  assert.ok(r.posters.length > 0);
  r.step();
  assert.deepEqual(pixel(), [23, 21, 38, 255]);
  r.m.pen({name: 'lift', x: 10, y: 20, isPrimary: true}, () => {});
  r.settle();
  assert.deepEqual(r.jumps, ['$c0', '$c1']);
  assert.deepEqual(pixel(), [23, 21, 38, 255]);
});


test('the preview blends into the live frame and its HUD, then restores clean piece pixels', async t => {
  const r = await reel(t);
  r.m.key({name: 'keyboard:down', key: 'PageDown'}); r.settle();
  r.m.loadStarted();
  assert.equal(r.m.hold(true, r.$.screen), false);
  r.$.screen.pixels.fill(100);
  const img = {width: 1, height: 1, pixels: new Uint8ClampedArray([240, 240, 240, 255])};
  r.overlays.label = {x: 0, y: 0, img};
  r.step(0);
  assert.deepEqual(Array.from(r.$.screen.pixels.slice(0, 4)), [23, 21, 38, 255]);
  assert.equal(r.overlays.label, undefined);
  r.m.hold(true, r.$.screen);
  assert.equal(r.$.screen.pixels[0], 100);
  r.overlays.label = {x: 0, y: 0, img};
  r.step(90);
  assert.ok(r.$.screen.pixels[0] > 23 && r.$.screen.pixels[0] < 240);
  r.m.hold(true, r.$.screen);
  r.overlays.label = {x: 0, y: 0, img};
  r.step(90);
  assert.deepEqual(Array.from(r.$.screen.pixels.slice(0, 4)), [240, 240, 240, 255]);
  assert.equal(r.m.busy(), false);
  r.m.hold(true, r.$.screen);
  assert.ok(r.$.screen.pixels.every(value => value === 100));
});


test('a prepared model animates during the swipe and the same instance survives activation', async t => {
  const source = '(ink 255 90 150) (slab -.2 0 -.1 .2 3 .1)';
  const r = await reel(t, 5, false, source);
  const next = r.m.objectPiece(source, '$c1');
  const paint = next.paint;
  let renders = 0;
  next.paint = api => { renders++; paint(api); };

  r.m.pen({name: 'touch', x: 10, y: 90, isPrimary: true}, () => {});
  r.m.pen({name: 'draw', x: 10, y: 30, isPrimary: true}, () => {});
  r.step();
  assert.equal(renders, 1);
  const a = new Uint8ClampedArray(r.$.screen.pixels);
  for (let i=0;i<12;i++) r.step();
  assert.ok(renders >= 12, 'incoming model keeps painting while the swipe is held');
  assert.equal(r.buffers.length, 1, 'all incoming frames share one native buffer');
  assert.notDeepEqual(r.$.screen.pixels, a, 'incoming rendered pose changes');
  r.m.pen({name: 'lift', x: 10, y: 30, isPrimary: true}, () => {});
  r.settle();
  const before = renders;
  r.step();r.step();
  assert.ok(renders > before, 'incoming model also animates while disk activates it');
  assert.equal(r.m.objectPiece(source, '$c1'), next, 'activation preserves the animation instance');
  r.loaded();
  assert.equal(r.jumps.at(-1), '$c1');
});


test('only the two visible models paint when leaving the middle of the reel', async t => {
  const source = '(ink 255 90 150) (slab -.2 0 -.1 .2 3 .1)';
  const r = await reel(t, 5, false, source);
  r.m.key({ name: 'keyboard:down', key: 'PageDown' });
  r.settle();
  r.loaded();
  r.m.objectPiece(source, '$c0').paint = () => assert.fail('hidden previous card painted');
  const before = r.buffers.length;
  r.m.scroll({y: 55});
  r.step();
  r.step();
  assert.equal(r.buffers.length - before, 2);
});

test('catching a forward glide preserves the seam and supersedes the pending load', async t => {
  const r = await reel(t, 5, false, null, true);
  r.$.screen.pixels.fill(100);
  r.m.scroll({y: 60});
  r.step(16);
  r.m.scroll({end: true});
  r.step(16);
  const seam = () => {
    for (let y = 0; y < 100; y++) if (r.$.screen.pixels[4 * (32 * y + 16)] !== 100) return y;
    return 100;
  };
  const previous = seam();
  assert.ok(previous > 0 && previous < 40);
  r.m.scroll({y: 4});
  r.step();
  assert.equal(seam(), previous - 4);
  r.m.scroll({y: 90});
  r.m.scroll({end: true}); r.settle();
  assert.deepEqual(r.jumps, ['$c0', '$c1', '$c2']);
  assert.equal(r.callbacks[1](), false);
  assert.equal(r.callbacks[2](), true);
});

test('rapid swipes advance live cards during loading and cancel obsolete queued jumps', async t => {
  const source = '(ink 255 90 150) (slab -.2 0 -.1 .2 3 .1)';
  const r = await reel(t, 8, false, source, true);

  const pen = (name, y) => r.m.pen({name, x: 10, y, isPrimary: true}, () => assert.fail('loading card input reached old piece'));
  pen('touch',90);pen('draw',25);r.step();pen('lift',25);r.step();
  // Second finger lands before the first slide has finished settling.
  pen('touch',90);pen('draw',25);r.step();pen('lift',25);r.settle();
  assert.deepEqual(r.jumps, ['$c0','$c1','$c2']);
  assert.equal(r.callbacks[1](), false, 'superseded jump cannot activate its card');
  assert.equal(r.callbacks[2](), true);
  r.m.loadStarted();
  // Third swipe begins while disk is still booting the second target.
  pen('touch',90);pen('draw',25);r.step();pen('lift',25);r.settle();
  assert.equal(r.jumps.at(-1),'$c3');
  assert.equal(r.callbacks[3](),true);
  r.loaded();
  assert.equal(r.m.busy(),false);
});

test('a slow earlier load cannot reveal the wrong model after a faster swipe', async t => {
  const source = '(ink 255 90 150) (slab -.2 0 -.1 .2 3 .1)';
  const r = await reel(t, 8, false, source, true);

  r.m.key({name:'keyboard:down',key:'PageDown'});r.settle();
  assert.equal(r.callbacks[1](),true);
  r.m.key({name:'keyboard:down',key:'PageDown'});r.settle();
  r.m.loadStarted(); // Previous module finishes fetching after we've moved on.
  assert.equal(r.m.hold(true,r.$.screen),true,'old native paint must remain hidden');
  assert.equal(r.callbacks[2](),true);
  r.loaded();
  assert.equal(r.m.busy(),false);
  assert.equal(r.jumps.at(-1),'$c2');
});


test('cold previews also accept consecutive swipes instead of eating the next gesture', async t => {
  const r = await reel(t, 8, false, null, true);
  const pen = (name,y) => r.m.pen({name,x:10,y,isPrimary:true},()=>assert.fail('cold preview dispatched piece input'));
  for(let i=0;i<4;i++) {
    pen('touch',90);pen('draw',25);r.step();pen('lift',25);r.step();
  }
  r.settle();
  assert.deepEqual(r.jumps,['$c0','$c1','$c2','$c3','$c4']);
  for(let i=1;i<4;i++) assert.equal(r.callbacks[i](),false);
  assert.equal(r.callbacks[4](),true);r.loaded();
  assert.equal(r.m.busy(),false);
});

test('queued movement wins over the hold timer after a slow frame', async t => {
  const r=await reel(t);
  let handed=0;
  const dispatch=()=>handed++;
  r.m.pen({name:'touch',x:10,y:90,isPrimary:true},dispatch);
  r.step(250);
  const move={name:'draw',x:10,y:25,isPrimary:true};
  r.m.tick(dispatch,[move]);
  assert.equal(handed,0);
  r.m.pen(move,dispatch);r.step();
  r.m.pen({name:'lift',x:10,y:25,isPrimary:true},dispatch);r.settle();
  assert.equal(r.jumps.at(-1),'$c1');
  assert.equal(handed,0);
});

test("a pad's stick peeks and springs back, turns a card past halfway, and held goes on to the next", async t => {
  const r = await reel(t);
  for (let i = 0; i < 10; i++) { r.m.stick({dy: 0.03}); r.step(); } // 30% of the screen
  r.m.stick({end: true}); r.settle();
  assert.deepEqual(r.jumps, ['$c0'], 'short of halfway falls back');
  assert.equal(r.m.busy(), false);
  for (let i = 0; i < 200 && r.jumps.length < 3; i++) {
    const before = r.jumps.length;
    r.m.stick({dy: 0.04}); r.step();
    if (r.jumps.length > before) r.loaded(false);
  }
  assert.deepEqual(r.jumps, ['$c0', '$c1', '$c2'], 'a held stick keeps turning cards');
  r.m.stick({end: true}); r.settle();
  assert.deepEqual(r.jumps, ['$c0', '$c1', '$c2'], 'and rests where it stopped');
});

test('the stick can reverse past halfway before release', async t => {
  const r = await reel(t);
  for (let i = 0; i < 16; i++) { r.m.stick({dy: 0.04}); r.step(); }
  for (let i = 0; i < 10; i++) { r.m.stick({dy: -0.03}); r.step(); }
  r.m.stick({end: true}); r.settle();
  assert.deepEqual(r.jumps, ['$c0']);
  for (let i = 0; i < 16; i++) { r.m.stick({dy: 0.04}); r.step(); }
  r.m.stick({end: true}); r.settle();
  assert.deepEqual(r.jumps, ['$c0', '$c1']);
});

test('a WebGPU frame receives one full-size preview for its compositor fade', async t => {
  const r = await reel(t);
  r.m.key({name: 'keyboard:down', key: 'PageDown'}); r.settle();
  r.m.loadStarted(); r.m.hold(true, r.$.screen);
  r.$.gpuFrame = {sent: true};
  r.step(0);
  const preview = r.overlays.reelGpuReveal;
  assert.equal(preview.opacity, 1);
  assert.equal(preview.pixels.length, r.$.screen.width * r.$.screen.height * 4);
  r.step(90);
  assert.deepEqual(r.overlays.reelGpuReveal, {opacity: 0.5});
  r.step(90);
  assert.deepEqual(r.overlays.reelGpuReveal, {opacity: 0});
});

test('a second flick during settling takes the whole incoming card', async t => {
  const r = await reel(t);
  r.$.screen.pixels.fill(197);
  const pen = (name, y) => r.m.pen({name, x: 10, y, isPrimary: true}, () => {});
  pen('touch', 90); pen('draw', 30); r.step(); pen('lift', 30); r.step();
  assert.equal(r.$.screen.pixels[0], 197, 'some of the outgoing card is still on screen');
  pen('touch', 90); pen('draw', 78); r.step();
  assert.equal(r.jumps.at(-1), '$c1');
  assert.deepEqual(Array.from(r.$.screen.pixels.slice(0, 4)), [23,21,38,255]);
});

// lib/mime-wheel.mjs: the wheel as travel, with no page to scroll.
function rig(t) {
  t.mock.timers.enable({ apis: ["setTimeout"] });
  const keptListen = globalThis.addEventListener, keptHeight = globalThis.innerHeight;
  t.after(() => { globalThis.addEventListener = keptListen; globalThis.innerHeight = keptHeight; });
  const on = {}, log = [];
  globalThis.innerHeight = 800;
  globalThis.addEventListener = (type, f) => { on[type] = f; };
  // No document here: the module must not touch the page at all.
  const enable = mimeWheel(px => log.push(px), cancel => log.push(cancel ? "cancel" : "end"));
  const wheel = o => on.wheel({ deltaX: 0, deltaY: 0, deltaMode: 0, ...o });
  return { on, log, enable, wheel, wait: ms => t.mock.timers.tick(ms) };
}

test("deltas are travel, and a silence ends the gesture once", t => {
  const { log, enable, wheel, wait } = rig(t);
  wheel({ deltaY: 5 });
  assert.deepEqual(log, [], "off until enabled");
  enable(true);
  wheel({ deltaY: 32 }); wait(100); wheel({ deltaY: 42 }); wait(100);
  assert.deepEqual(log, [32, 42]);
  wait(100);
  assert.deepEqual(log, [32, 42, "end"]);
  wait(1000);
  assert.equal(log.length, 3);
});

test("lines and pages become pixels", t => {
  const { log, enable, wheel } = rig(t);
  enable(true);
  wheel({ deltaY: 3, deltaMode: 1 }); wheel({ deltaY: -1, deltaMode: 2 });
  assert.deepEqual(log, [48, -800]);
  enable(false);
});

test("pinch and sideways scrolls belong to someone else", t => {
  const { log, enable, wheel, wait } = rig(t);
  enable(true);
  wheel({ deltaY: 9, ctrlKey: true }); wheel({ deltaX: 20, deltaY: 3 }); wait(500);
  assert.deepEqual(log, []);
});

test("the coast after a lift ends the gesture and moves nothing", t => {
  const { log, enable, wheel, wait } = rig(t);
  enable(true);
  wheel({ deltaY: 10 }); wheel({ deltaY: 8, momentum: true }); wheel({ deltaY: 6, momentum: true }); wait(500);
  assert.deepEqual(log, [10, "end"]);
});

test("switching off or leaving the page cancels a held gesture, never an idle one", t => {
  const { on, log, enable, wheel, wait } = rig(t);
  enable(true);
  on.pagehide();
  wheel({ deltaY: 10 }); enable(false); wait(500);
  enable(true); wheel({ deltaY: 4 }); on.pagehide(); wait(500);
  assert.deepEqual(log, [10, "cancel", 4, "cancel"]);
});
