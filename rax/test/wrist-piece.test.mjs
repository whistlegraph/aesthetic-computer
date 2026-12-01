// 🧩 The wrist's menu as a piece painted on the face (wrist.mjs wristPiece).
import test from 'node:test';
import assert from 'node:assert/strict';
import { wristPiece, wristPointer, wristPiecePixels, wristDetail, WRIST_MENU_COLS, WRIST_EVENTS } from '../wrist.mjs';
import { SCREEN_TIERS, screenRows } from '../screen-lod.mjs';

const TABS = [{ id: 'replay', label: 'replay' }, { id: 'scores', label: 'scores' }, { id: 'game', label: 'game' }];
const made = (items = TABS, tab = 'scores') => {
  const pressed = [];
  const piece = wristPiece({ press: (id) => pressed.push(id) });
  piece.set({ items, tab });
  piece.boot();
  return { piece, pressed };
};
const middle = (b) => ({ x: (b.x0 + b.x1) / 2, y: (b.y0 + b.y1) / 2 });
const click = (piece, at) => { wristPointer(piece, 'move', at); wristPointer(piece, 'touch', at); wristPointer(piece, 'lift', at); };

test('each tab is found under the pointer, and a press on it reports its id', () => {
  const { piece, pressed } = made();
  for (const b of piece.buttons) {
    wristPointer(piece, 'move', middle(b));
    assert.deepEqual(piece.buttons.filter((o) => o.over).map((o) => o.id), [b.id], `${b.id} is the one under the pointer`);
    click(piece, middle(b));
  }
  assert.deepEqual(pressed, ['replay', 'scores', 'game']);
});

test('a press off the tabs, or begun on one and let go on another, reports nothing', () => {
  const { piece, pressed } = made();
  click(piece, { x: 0, y: 0.5 });
  click(piece, null);
  const [a, b] = piece.buttons;
  wristPointer(piece, 'touch', middle(a));
  wristPointer(piece, 'lift', middle(b));
  assert.deepEqual(pressed, []);
});

test('the open tab is marked; while a tape plays the menu is back alone', () => {
  const { piece, pressed } = made();
  assert.deepEqual(piece.buttons.filter((b) => b.on).map((b) => b.id), ['scores']);
  piece.set({ items: [{ id: 'back', label: 'back' }], tab: null });
  assert.equal(piece.buttons.length, 1);
  click(piece, middle(piece.buttons[0]));
  assert.deepEqual(pressed, ['back']);
});

test('the pointer is heard the same on any grid', () => {
  const { piece, pressed } = made();
  const b = piece.buttons[2], at = middle(b);
  for (const screen of [{ width: 64, height: 36 }, WRIST_EVENTS, { width: 192, height: 108 }]) click(piece, at), wristPointer(piece, 'touch', at, screen), wristPointer(piece, 'lift', at, screen);
  assert.deepEqual(pressed, Array(6).fill('game'));
});

test('it paints without throwing on every grid the wrist has, each tab and with nothing to show', () => {
  const cols = [...new Set([...SCREEN_TIERS.map((t) => t.cols), ...[6, 1, 0.5, 0.2, 0.08, 0.03].map((d) => wristDetail(d).cols)])];
  const scores = [{ name: '@someone-with-a-long-handle', k: 12, d: 3, color: 0xff00ff }, { name: 'guest', k: 0, d: 9, own: true }];
  const face = { kind: 'tape', dots: [{ x: 0, y: 0, big: true }, { x: 0.9, y: -0.9, ink: 0xff3b3b }], progress: 0.4 };
  for (const tab of ['replay', 'scores', 'game', null]) for (const c of cols) {
    const { piece } = made(tab ? TABS : [{ id: 'back', label: 'back' }], tab);
    piece.set({ scores: tab === 'scores' ? scores : null, face, time: { h: 9, m: 5 } });
    wristPointer(piece, 'move', { x: 0.99, y: -0.99 });
    const { rows, pixels } = wristPiecePixels(piece, c);
    assert.equal(rows, screenRows(c));
    assert.equal(pixels.length, c * rows * 4);
    for (let k = 3; k < pixels.length; k += 4) assert.equal(pixels[k], 255, `every pixel is lit (${tab} on ${c})`);
  }
});

test('the tabs and the open one are drawn on the face where they are hit', () => {
  const { piece } = made();
  const cols = WRIST_MENU_COLS, { rows, pixels } = wristPiecePixels(piece, cols);
  const at = ({ x, y }) => { const i = Math.floor(((x + 1) / 2) * cols), j = Math.floor(((1 - y) / 2) * rows), k = (j * cols + i) * 4; return [pixels[k], pixels[k + 1], pixels[k + 2]]; };
  const [replay, scores] = piece.buttons;
  assert.deepEqual(at({ x: replay.x0 + 0.01, y: replay.y0 + 0.02 }), [0x19, 0x29, 0x39], 'a tab is its plate');
  assert.deepEqual(at({ x: scores.x0 + 0.01, y: scores.y0 + 0.02 }), [0x28, 0x49, 0x55], 'the open tab is the brighter blue');
  wristPointer(piece, 'move', middle(replay));
  const lit = wristPiecePixels(piece, cols).pixels, k = (Math.floor(((1 - (replay.y0 + 0.02)) / 2) * rows) * cols + Math.floor(((replay.x1 - 0.01 + 1) / 2) * cols)) * 4;
  assert.deepEqual([lit[k], lit[k + 1], lit[k + 2]], [0xff, 0xff, 0xff], 'the hovered control has a white lower edge');
});

test('its picture is said to change when the pointer, the tab or the scores do', () => {
  const { piece } = made();
  const a = piece.sig();
  wristPointer(piece, 'move', { x: 0.3, y: 0.1 });
  const b = piece.sig();
  piece.set({ tab: 'game' });
  const c = piece.sig();
  piece.set({ scores: [{ name: 'x', k: 1, d: 0 }] });
  assert.equal(new Set([a, b, c, piece.sig()]).size, 4);
});

test('analog pressure fills the white hotspot inside the four cyan cursor arms', async () => {
  const { wristCrosshair } = await import('../wrist.mjs');
  const fills = [0, 0.5, 1].map(v => {
    const cells = [];
    wristCrosshair(v, (x, y, w, h, color) => {
      for (let dy = 0; dy < h; dy++) for (let dx = 0; dx < w; dx++) cells.push([x + dx, y + dy, color]);
    });
    return cells;
  });
  assert.deepEqual(fills[0].map(p => p.slice(0, 2)), fills[2].map(p => p.slice(0, 2)));
  const count = cells => cells.filter(p => p[2] === 0x22dcbc).length;
  assert.ok(count(fills[0]) === 0 && count(fills[1]) > 0 && count(fills[2]) > count(fills[1]));
  const inkAt = (x, y) => fills[0].findLast(p => p[0] === x && p[1] === y)?.[2];
  assert.equal(inkAt(0, 0), 0xffffff);
  for (const [x, y] of [[0, -5], [5, 0], [0, 5], [-5, 0]]) assert.equal(inkAt(x, y), 0x00ffff);
});

test('a history row dispatches its own restore action', () => {
  const { piece, pressed } = made();
  const row = { id: 'restore:abc', label: '$abc', x0: -0.9, x1: 0.9, y0: 0.4, y1: 0.8 };
  piece.set({ tab: 'history', rows: [row] }); click(piece, middle(row));
  assert.deepEqual(pressed, ['restore:abc']);
});

test('the raised wrist stays centered in the viewport and magnifies about its pointer', async () => {
  const { WRIST, raisedWrist } = await import('../wrist.mjs');
  const eye = { x: 0, y: 1.7, z: 0 }, cursor = { x: 0.35, y: -0.2 };
  for (const [sx, sy] of [[0.7, 1.1], [1.1, 0.5], [0.45, 1.1]]) {
    const args = [eye, [0, 0, 1], [1, 0, 0], [0, 1, 0], sx, sy];
    const normal = raisedWrist(...args), enlarged = raisedWrist(...args, 1.6, cursor);
    const left = (normal.center[0] - normal.scale * WRIST.w / 2) * sx / normal.center[2];
    const top = (normal.center[1] - eye.y + normal.scale * WRIST.h / 2) * sy / normal.center[2];
    assert.equal(normal.center[0], eye.x);
    assert.equal(normal.center[1], eye.y);
    const maxWidth = sx > sy ? 0.9 : 0.86;
    assert.ok(-left <= maxWidth + 1e-9 && top <= 0.7 + 1e-9);
    assert.ok(Math.abs(-left - maxWidth) < 1e-9 || Math.abs(top - 0.7) < 1e-9);
    for (const [i, d, c] of [[0, WRIST.w, cursor.x], [1, WRIST.h, cursor.y]]) {
      const pixel = p => p.center[i] + d * p.scale * c / 2;
      assert.ok(Math.abs(pixel(normal) - pixel(enlarged)) < 1e-9);
    }
  }
});

test('hover sounds once on entry and again after leaving a control', () => {
  const notes = [];
  const piece = wristPiece({ hover: slot => notes.push(slot) });
  piece.set({ items: TABS });
  const [first, second] = piece.buttons;
  for (const point of [middle(first), middle(first), middle(second), null, middle(second)]) {
    wristPointer(piece, 'move', point);
  }
  assert.deepEqual(notes, [0, 1, 1]);
});

test('the local replay keeps sampled frames while the next life records', async () => {
  const { wristFilm, wristFilmAt } = await import('../wrist.mjs');
  let copies = 0, lastCrop;
  const film = wristFilm(() => ({ getContext: () => ({ drawImage(source, ...rects) { copies++; lastCrop = rects; } }) }));
  const src = { width: 1920, height: 1080 };
  for (let i = 0; i < 250; i++) film.record(src, i, i * 1000 / 60);
  film.record(src, 250, 249 * 1000 / 60 + 1);
  const clip = film.take();
  assert.equal(copies, 250);
  assert.equal(clip.length, 210);
  assert.equal(wristFilmAt(clip, 39), null);
  assert.equal(wristFilmAt(clip, 55.5), clip[15]);
  assert.deepEqual([clip[0].width, clip[0].height], [99, 176]);
  assert.equal(lastCrop[2] / lastCrop[3], 9 / 16);
  assert.equal(lastCrop[0] + lastCrop[2] / 2, src.width / 2);
  assert.equal(new Set(clip.map(f => f.canvas)).size, 14);
  for (let i = 0; i < 220; i++) film.record(src, 250+i, (250+i) * 1000 / 60);
  assert.equal(clip[15].tick, 55);
  film.clear();
  assert.deepEqual(film.take(), []);
});
