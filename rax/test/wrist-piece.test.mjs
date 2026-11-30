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
  assert.deepEqual(at({ x: replay.x0 + 0.01, y: replay.y0 + 0.02 }), [0x24, 0x36, 0x5a], 'a tab is its plate');
  assert.deepEqual(at({ x: scores.x0 + 0.01, y: scores.y0 + 0.02 }), [0x3f, 0x6f, 0xd8], 'the open tab is the brighter blue');
  wristPointer(piece, 'move', middle(replay));
  const lit = wristPiecePixels(piece, cols).pixels, k = (Math.floor(((1 - (replay.y0 + 0.02)) / 2) * rows) * cols + Math.floor(((replay.x1 - 0.01 + 1) / 2) * cols)) * 4;
  assert.deepEqual([lit[k], lit[k + 1], lit[k + 2]], [0xff, 0xe0, 0x66], 'under the pointer it is yellow');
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

test('analog fill preserves the cursor outline and a history row dispatches its own restore action', async () => {
  const { wristArrow } = await import('../wrist.mjs');
  const fills = [0, 0.5, 1].map(v => {
    const cells = [];
    wristArrow(v, (x, y, color) => cells.push([x, y, color]));
    return cells;
  });
  assert.deepEqual(fills[0].map(p => p.slice(0, 2)), fills[2].map(p => p.slice(0, 2)));
  const count = cells => cells.filter(p => p[2] === 0x22dcbc).length;
  assert.ok(count(fills[0]) === 0 && count(fills[1]) > 0 && count(fills[2]) > count(fills[1]));
  const { piece, pressed } = made();
  const row = { id: 'restore:abc', label: '$abc', x0: -0.9, x1: 0.9, y0: 0.4, y1: 0.8 };
  piece.set({ tab: 'history', rows: [row] }); click(piece, middle(row));
  assert.deepEqual(pressed, ['restore:abc']);
});

test('the wrist map draws the collision boundary and warns when velocity carries the wearer across it', async () => {
  const { wristMap } = await import('../wrist.mjs');
  const { piece } = made([{ id: 'map', label: 'map' }], 'map');
  const roof = { xMax: 14, zMax: 14 };
  const body = { x: 9, z: 9, vx: 4, vz: 4, yaw: 45 };
  const square = wristMap(body, roof, 14), circle = wristMap(body, { ...roof, round: 14 }, 14);
  assert.deepEqual([square.status, square.edge], ['to edge', 5]);
  assert.deepEqual([circle.status, circle.edge], ['edge ahead', 1.3]);
  assert.equal(wristMap({ ...body, x: 15 }, roof, 14).status, 'past edge');
  assert.equal(wristMap(body, null, 14).edge, null);
  piece.set({ map: square });
  const sig = piece.sig(), squarePixels = wristPiecePixels(piece, 128).pixels;
  piece.set({ map: circle });
  assert.notEqual(piece.sig(), sig);
  assert.notDeepEqual(wristPiecePixels(piece, 128).pixels, squarePixels);
});
