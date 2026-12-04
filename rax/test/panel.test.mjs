import test from 'node:test';
import assert from 'node:assert/strict';
import { panelHit, painter, pointerEvent, createPanels, textWidth, PANEL_REACH } from '../panel.mjs';
import * as keypad from '../pieces/keypad.mjs';
import { CAR_PAD, CAR, CAR_Z, inCar } from '../elevator.mjs';

const pad = { x: 0, y: 1.5, z: 5, yaw: 0, w: 0.6, h: 0.9, cols: 64, rows: 96 };
const north = { x: 0, y: 0, z: 1 };

test('the aim meets a panel in its own pixels: x from its left as it is read, y from its top', () => {
  const eye = { x: 0, y: 1.5, z: 3 };
  const mid = panelHit(pad, eye, north);
  assert.ok(Math.abs(mid.t - 2) < 1e-9);
  assert.deepEqual([mid.x, mid.y], [32, 48]);
  // Facing north, +x is on the left: the top left pixel is up and to +x.
  const corner = panelHit(pad, { x: 0.3 - 0.001, y: 1.95 - 0.001, z: 3 }, north);
  assert.deepEqual([Math.floor(corner.x), Math.floor(corner.y)], [0, 0]);
  const far = panelHit(pad, { x: -0.3 + 0.001, y: 1.05 + 0.001, z: 3 }, north);
  assert.deepEqual([Math.floor(far.x), Math.floor(far.y)], [63, 95]);
});

test('a panel is not met past its edge, from behind, looking away, or out of reach', () => {
  assert.equal(panelHit(pad, { x: 0.31, y: 1.5, z: 3 }, north), null);
  assert.equal(panelHit(pad, { x: 0, y: 2, z: 3 }, north), null);
  assert.equal(panelHit(pad, { x: 0, y: 1.5, z: 6 }, { x: 0, y: 0, z: -1 }), null, 'from behind');
  assert.equal(panelHit(pad, { x: 0, y: 1.5, z: 3 }, { x: 0, y: 0, z: -1 }), null, 'looking away');
  assert.equal(panelHit(pad, { x: 0, y: 1.5, z: 1 }, north, PANEL_REACH), null, 'four metres off');
  assert.ok(panelHit(pad, { x: 0, y: 1.5, z: 2.5 }, north, PANEL_REACH));
});

test('a panel turned by its yaw is met as the view draws it', () => {
  // The view turns a point (lx, lz) to (lx cos + lz sin, -lx sin + lz cos):
  // at 90 degrees the face (local -z) looks west and local +x lies to the south.
  const turned = { ...pad, x: 5, z: 0, yaw: 90 };
  const hit = panelHit(turned, { x: 3, y: 1.5, z: 0.1 }, { x: 1, y: 0, z: 0 });
  assert.ok(Math.abs(hit.t - 2) < 1e-9);
  assert.ok(hit.x > 32, 'north of the middle is the right half of the face');
  assert.equal(panelHit(turned, { x: 7, y: 1.5, z: 0 }, { x: -1, y: 0, z: 0 }), null);
});

test('a piece draws with wipe, ink, box, line and write', () => {
  const g = painter(16, 12), at = (x, y) => [...g.screen.pixels.slice((y * 16 + x) * 4, (y * 16 + x) * 4 + 3)];
  g.wipe(10, 20, 30);
  assert.deepEqual(at(15, 11), [10, 20, 30]);
  g.ink('red').box(2, 2, 3, 3);
  assert.deepEqual([at(2, 2), at(4, 4), at(5, 5)], [[255, 0, 0], [255, 0, 0], [10, 20, 30]]);
  g.ink(255).box(8, 2, 4, 4, 'outline');
  assert.deepEqual([at(8, 2), at(11, 5), at(9, 3)], [[255, 255, 255], [255, 255, 255], [10, 20, 30]]);
  g.ink([0, 255, 0]).line(0, 11, 15, 11);
  assert.deepEqual([at(0, 11), at(15, 11)], [[0, 255, 0], [0, 255, 0]]);
  // "1" in MatrixChunky8 is three wide: its second row is two pixels, the left two.
  g.wipe(0).ink('#ffffff').write('1', { x: 1, y: 0 });
  assert.deepEqual([at(2, 0), at(1, 1), at(2, 1), at(3, 1)], [[255, 255, 255], [255, 255, 255], [255, 255, 255], [0, 0, 0]]);
  assert.equal(textWidth('10'), 7);
  assert.equal(textWidth('10', 2), 14);
  g.box(-5, -5, 100, 100); // off the edges: nothing thrown
});

test('a colour with an alpha is laid over what is there, and a wipe replaces it', () => {
  const g = painter(4, 4), at = (x, y, p = g.screen) => [...p.pixels.slice((y * p.width + x) * 4, (y * p.width + x) * 4 + 4)];
  g.wipe(0).ink(255, 255, 255, 128).box(0, 0, 2, 2);
  assert.deepEqual(at(0, 0), [128, 128, 128, 255], 'half white over black');
  assert.deepEqual(at(2, 2), [0, 0, 0, 255]);
  g.ink(200, 64).plot(3, 3); // (a grey and its alpha)
  assert.deepEqual(at(3, 3), [50, 50, 50, 255]);
  g.ink('red', 0).box(0, 0, 4, 4);
  assert.deepEqual(at(0, 0), [128, 128, 128, 255], 'nothing of a clear colour');
  g.wipe(10, 20, 30, 0);
  assert.deepEqual(at(1, 1), [10, 20, 30, 0], 'a wipe is the colour, its alpha too');
  g.wipe(0).ink(255, 128).box(0, 0, 4, 4, 'outline');
  assert.deepEqual([at(0, 0), at(3, 3), at(1, 1)], [[128, 128, 128, 255], [128, 128, 128, 255], [0, 0, 0, 255]], 'an outline\'s corners are laid once');
});

test('a painting is a buffer of its own, pasted over the screen where it is not clear', () => {
  const g = painter(8, 8), at = (x, y, p = g.screen) => [...p.pixels.slice((y * p.width + x) * 4, (y * p.width + x) * 4 + 4)];
  g.wipe(0, 0, 255);
  const stamp = g.painting(2, 2, (p) => { p.ink('red').plot(0, 0); p.ink(0, 255, 0, 128).plot(1, 1); });
  assert.deepEqual([stamp.width, stamp.height, stamp.pixels.length], [2, 2, 16]);
  assert.deepEqual([at(0, 0, stamp), at(1, 0, stamp)], [[255, 0, 0, 255], [0, 0, 0, 0]], 'clear where nothing was drawn');
  assert.deepEqual(at(0, 0), [0, 0, 255, 255], 'painting one leaves the screen alone');
  g.paste(stamp, 1, 1);
  assert.deepEqual([at(1, 1), at(2, 1), at(2, 2)], [[255, 0, 0, 255], [0, 0, 255, 255], [0, 128, 127, 255]]);
  g.wipe(0).paste(stamp, 4, 4, 2); // twice the size, nearest pixel
  assert.deepEqual([at(4, 4), at(5, 5), at(6, 4), at(3, 4)], [[255, 0, 0, 255], [255, 0, 0, 255], [0, 0, 0, 255], [0, 0, 0, 255]]);
  g.wipe(0).paste(stamp, 0, 0, { width: 8, height: 4 }); // stretched to a size
  assert.deepEqual([at(3, 1), at(4, 1), at(0, 2)], [[255, 0, 0, 255], [0, 0, 0, 255], [0, 0, 0, 255]]);
  g.paste(stamp, -1, 7).paste(stamp, 7, -1, 3).paste(null, 0, 0); // off the edges, or nothing: nothing thrown
});

test('page turns the drawing to a painting and back; write heeds a background and no more of AC\'s arguments', () => {
  const g = painter(12, 10), at = (x, y, p = g.screen) => [...p.pixels.slice((y * p.width + x) * 4, (y * p.width + x) * 4 + 3)];
  g.wipe(0);
  const side = g.painting(6, 8);
  g.page(side).wipe(9).ink('white').write('1', { center: 'x' });
  assert.deepEqual(at(0, 0), [0, 0, 0], 'the screen was not drawn on');
  assert.deepEqual([at(0, 0, side), at(2, 0, side)], [[9, 9, 9], [255, 255, 255]], 'centred on the painting, not the screen');
  g.page(g.screen).ink('white').write('1', { x: 1, y: 0 }, [0, 0, 200], undefined, false, 'unifont');
  assert.deepEqual([at(2, 0), at(1, 0), at(4, 0)], [[255, 255, 255], [0, 0, 200], [0, 0, 0]], 'the letter, its background under it, and no further');
  assert.equal(g.text.width('10', { name: 'font_1' }), 7, 'a typeface where a size is taken is the one face');
  assert.equal(g.text.width('10', 2), 14);
  assert.equal(g.layer(2), g);
});

test('scroll moves the picture over and wraps it round', () => {
  const g = painter(4, 3), at = (x, y) => [...g.screen.pixels.slice((y * 4 + x) * 4, (y * 4 + x) * 4 + 3)];
  g.wipe(0).ink('red').plot(3, 0);
  g.scroll(2, 1);
  assert.deepEqual([at(1, 1), at(3, 0)], [[255, 0, 0], [0, 0, 0]]);
  g.scroll(-1, -1);
  assert.deepEqual(at(0, 0), [255, 0, 0]);
});

test('a panel\'s piece is handed the api whole, and its frames counted', () => {
  const seen = [], piece = { sim: ($) => seen.push(['sim', $.simCount, $.api === $]), paint: ($) => seen.push(['paint', $.paintCount]), act: ($) => seen.push(['act', $.api.screen === $.screen]) };
  const panels = createPanels(), p = panels.mount({ id: 'p', piece, ...pad });
  panels.frame(0); panels.frame(16);
  p.act('touch', 1, 1);
  assert.deepEqual(seen, [['sim', 0, true], ['paint', 0], ['sim', 1, true], ['paint', 1], ['act', true]]);
});

test('a pointer event answers is() as an AC event does', () => {
  const e = pointerEvent('touch', 3, 4);
  assert.ok(e.is('touch') && !e.is('lift') && !e.is('tou'));
  assert.deepEqual([e.x, e.y], [3, 4]);
  assert.ok(pointerEvent('touch:1', 0, 0).is('touch'));
});

// A car as the page gives one to the keypad.
const fakeCar = (state = {}) => {
  const car = { text: '', went: [], here: 0, mine: 7, ...state };
  return Object.assign(car, {
    typed: () => car.text, key: (d) => { car.text = (car.text + d).slice(-4); }, clear: () => { car.text = ''; },
    go: (to) => { car.went.push(to); car.text = ''; }, floor: () => car.here, home: () => car.mine, moving: () => false,
  });
};
const middle = (label) => { const k = keypad.KEYS.find((q) => q.label === label); return [k.x + k.w / 2, k.y + k.h / 2]; };
const press = (car, label) => {
  for (const name of ['move', 'touch', 'lift']) keypad.act({ event: pointerEvent(name, ...middle(label)), car });
};

test('the keypad rides up a floor and down a floor', () => {
  const car = fakeCar();
  keypad.boot();
  press(car, 'up'); press(car, 'down'); press(car, 'up');
  assert.deepEqual(car.went, ['up', 'down', 'up']);
});

test('a key is pressed only when the lift is on the key the touch began on', () => {
  const car = fakeCar();
  keypad.boot();
  keypad.act({ event: pointerEvent('touch', ...middle('up')), car });
  keypad.act({ event: pointerEvent('draw', ...middle('down')), car });
  keypad.act({ event: pointerEvent('lift', ...middle('down')), car });
  keypad.act({ event: pointerEvent('touch', ...middle('up')), car });
  keypad.act({ event: pointerEvent('lift', -1, -1), car });
  assert.deepEqual(car.went, []);
  assert.equal(keypad.keyAt(0, 0), null);
  assert.equal(new Set(keypad.KEYS.map((k) => keypad.keyAt(k.x, k.y))).size, keypad.KEYS.length, 'no key lies over another');
});

test('holding an arrow repeats until release, with no extra floor on lift', () => {
  const car = fakeCar(), start = performance.now();
  keypad.boot();
  keypad.act({ event: pointerEvent('touch', ...middle('down')), car });
  keypad.sim({ car }, start + 420);
  keypad.sim({ car }, start + 480);
  keypad.sim({ car }, start + 580);
  keypad.act({ event: pointerEvent('lift', ...middle('down')), car });
  keypad.sim({ car }, start + 1000);
  assert.deepEqual(car.went, ['down', 'down']);
});

test('the keypad shows what is dialled, and the floor when nothing is', () => {
  const car = fakeCar({ here: 3 }), g = painter(64, 96);
  keypad.boot();
  keypad.paint({ ...g, car });
  const floor = g.screen.pixels.slice();
  car.text = '12';
  keypad.paint({ ...g, car });
  assert.ok(floor.some((v, k) => v !== g.screen.pixels[k]), 'the readout changed');
});

test('the virtual mouse: move, touch, draw and lift go to the panel under the aim', () => {
  const heard = [], piece = { act: ({ event: e }) => heard.push(`${e.name} ${e.x},${e.y}`), paint: ({ wipe }) => wipe(0) };
  const panels = createPanels(), p = panels.mount({ id: 'p', piece, ...pad });
  const eye = { x: 0, y: 1.5, z: 3 };
  panels.point(panels.aim(eye, north));
  assert.equal(panels.hot.panel, p);
  assert.deepEqual(p.cursor, { x: 32, y: 48, down: false });
  assert.ok(panels.press());
  panels.point(panels.aim({ ...eye, x: 0.1 }, north));
  panels.release();
  assert.equal(p.cursor.down, false);
  // Off the edge: the piece hears the mouse leave, and the cursor is gone.
  panels.point(panels.aim({ ...eye, x: 2 }, north));
  assert.deepEqual(heard, ['move 32,48', 'touch 32,48', 'draw 21,48', 'lift 21,48', 'move -1,-1']);
  assert.equal(p.cursor, null);
  assert.equal(panels.hot, null);
  assert.equal(panels.press(), false, 'nothing under the aim: nothing pressed');
});

test('a press dragged off a panel is let go in the open; a tap lifts by itself', () => {
  const heard = [], piece = { act: ({ event: e }) => heard.push(`${e.name} ${e.x},${e.y}`) };
  const panels = createPanels();
  panels.mount({ id: 'p', piece, ...pad });
  const eye = { x: 0, y: 1.5, z: 3 };
  panels.point(panels.aim(eye, north));
  panels.press();
  panels.point(null);
  assert.deepEqual(heard.slice(-2), ['lift -1,-1', 'move -1,-1']);
  heard.length = 0;
  panels.point(panels.aim(eye, north));
  assert.ok(panels.tap(1000));
  panels.frame(1050);
  assert.deepEqual(heard, ['move 32,48', 'touch 32,48']);
  panels.frame(1200);
  assert.deepEqual(heard.slice(-1), ['lift 32,48']);
});

test('a finger presses where it lands and the crosshair waits for it', () => {
  const heard = [], piece = { act: ({ event: e }) => heard.push(`${e.name} ${e.x},${e.y}`) };
  const panels = createPanels();
  panels.mount({ id: 'p', piece, ...pad });
  const eye = { x: 0, y: 1.5, z: 3 };
  assert.ok(panels.pressAt(panels.aim({ ...eye, x: 0.1 }, north)));
  panels.point(panels.aim(eye, north)); // the crosshair, elsewhere on the panel
  panels.release();
  assert.deepEqual(heard, ['move 21,48', 'touch 21,48', 'lift 21,48', 'move -1,-1']);
  assert.equal(panels.pressAt(null), false);
});

test('a panel counts a frame only when its picture changes; a hidden one is not aimed at', () => {
  let n = 0;
  const panels = createPanels(), p = panels.mount({ id: 'p', piece: { paint: ({ wipe }) => wipe(n) }, ...pad });
  panels.frame(0); panels.frame(16);
  assert.equal(p.frame, 1);
  n = 9;
  panels.frame(32);
  assert.equal(p.frame, 2);
  p.hidden = true;
  assert.equal(panels.aim({ x: 0, y: 1.5, z: 3 }, north), null);
});

test('the car\'s pad is on its back wall, facing the door, in reach of anyone in the car', () => {
  assert.ok(CAR_PAD.z < CAR_Z + CAR && CAR_PAD.z > CAR_Z + CAR - 0.1, 'just inside the back wall');
  assert.ok(CAR_PAD.z + 0.004 + CAR_PAD.deep < CAR_Z + CAR + 0.06, 'its slab stops short of the mullion');
  assert.ok(CAR_PAD.y - CAR_PAD.h / 2 > 0.6 && CAR_PAD.y + CAR_PAD.h / 2 < 2.8, 'between the sill and the rail');
  assert.equal(CAR_PAD.cols / CAR_PAD.rows, CAR_PAD.w / CAR_PAD.h, 'square pixels');
  // From just inside the door, at eye height, looking at its middle.
  const eye = { x: 0, y: 1.6, z: CAR_Z - CAR + 0.3 };
  assert.ok(inCar({ ...eye, y: 0 }));
  const to = { x: 0, y: CAR_PAD.y - eye.y, z: CAR_PAD.z - eye.z }, l = Math.hypot(to.y, to.z);
  const hit = panelHit(CAR_PAD, eye, { x: 0, y: to.y / l, z: to.z / l }, PANEL_REACH);
  assert.ok(hit && Math.abs(hit.x - 32) < 1e-6 && Math.abs(hit.y - 48) < 1e-6);
});

test('two local fingers have independent held state and drag deltas', () => {
  const events = [];
  const panel = createPanels().mount({ id: 'keys', ...pad, piece: { act({ event, pens }) {
    events.push([event.pointer, event.delta, pens().map(p => p.pointer)]);
  } } });
  panel.act('touch', 3, 5, 'touch', 1);
  panel.act('touch', 10, 15, 'touch', 2);
  panel.act('draw', 4, 7, 'touch', 1);
  panel.act('lift', 4, 7, 'touch', 1);
  assert.equal(panel.pen.down, true);
  panel.act('draw', 7, 11, 'touch', 2);
  assert.deepEqual(events[2], [1, { x: 1, y: 2 }, [1, 2]]);
  assert.deepEqual(events.at(-1), [2, { x: -3, y: -4 }, [2]]);
  panel.act('lift', 7, 11, 'touch', 2);
  assert.equal(panel.pen.down, false);
});

test('a panel leant back like a lectern is met on its tilted face, pixel for pixel', () => {
  const panel = { x: 2, y: 1, z: -1, yaw: 0, pitch: 35, w: 0.6, h: 0.8, cols: 60, rows: 80 };
  const p = 35 * Math.PI / 180;
  // A spot on the face: a quarter of the way up its (tilted) height and a sixth to the reader's right.
  const up = 0.2, right = -0.1; // (the face's x runs from its right edge as read: panelHit's w/2 - x)
  const spot = { x: panel.x + right, y: panel.y + up * Math.cos(p), z: panel.z + up * Math.sin(p) };
  const eye = { x: 2.3, y: 1.7, z: -1.9 };
  const d = { x: spot.x - eye.x, y: spot.y - eye.y, z: spot.z - eye.z }, n = Math.hypot(d.x, d.y, d.z);
  const hit = panelHit(panel, eye, { x: d.x / n, y: d.y / n, z: d.z / n });
  assert.ok(hit, 'the tilted face is hit');
  assert.ok(Math.abs(hit.x - ((0.3 - right) / 0.6) * 60) < 1e-6);
  assert.ok(Math.abs(hit.y - ((0.4 - up) / 0.8) * 80) < 1e-6);
  // From behind and below its back, it is not.
  assert.equal(panelHit(panel, { x: 2, y: 0.5, z: 0 }, { x: 0, y: 0.3, z: -0.95 }), null);
});
