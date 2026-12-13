// 🧭 The top and the foot of the screen (hud-strips.mjs), which rax's view and uni's cockpit both stand their HUD by.
import test from 'node:test';
import assert from 'node:assert/strict';
import { ROW, placeSpans, topLeft, footRows } from '../hud-strips.mjs';

test('a place is x,y,z in its axes\' colours with dim commas, to a tenth, or whole on a tall screen', () => {
  const inks = { x: 'red', y: 'green', z: 'blue' };
  assert.deepEqual(placeSpans({ x: 1.26, y: -3, z: 10.04 }, inks, 'dim'), [
    { text: '1.3', color: 'red', gap: 0 }, { text: ',', color: 'dim', gap: 0 },
    { text: '-3.0', color: 'green', gap: 0 }, { text: ',', color: 'dim', gap: 0 },
    { text: '10.0', color: 'blue', gap: 0 }]);
  assert.deepEqual(placeSpans({ x: 1.26, y: -3, z: 10.6 }, inks, 'dim', true).map((s) => s.text), ['1', ',', '-3', ',', '11']);
});

test('the hint follows the place on its row when there is room, and goes under it when there is not', () => {
  const beside = topLeft({ width: 320, height: 240, safeX: 4, safeY: 4, label: { wide: 90, small: 60 }, hint: 80 });
  assert.equal(beside.sameLine, true);
  assert.equal(beside.rows, 1);
  assert.deepEqual(beside.label, { x: 4, y: 4 });
  assert.deepEqual(beside.hint, { x: 4 + 90 + 4, y: 4 });
  assert.deepEqual(beside.rect, { x: 4, y: 4, w: 90 + 4 + 80, h: ROW });
  // (a tall, narrow screen keeps the full type and wraps the hint three clear pixels under it)
  const under = topLeft({ width: 150, height: 300, safeX: 4, safeY: 4, label: { wide: 90, small: 60 }, hint: 80 });
  assert.equal(under.sameLine, false);
  assert.equal(under.compact, false);
  assert.deepEqual(under.hint, { x: 4, y: 4 + ROW + 3 });
  assert.deepEqual(under.rect, { x: 4, y: 4, w: 90, h: 2 * ROW + 3 });
  assert.equal(under.rows, 2.3);
});

test('a wide screen with no room takes the small type; a clock in the way sends the place under it', () => {
  const small = topLeft({ width: 100, height: 80, safeX: 4, safeY: 4, label: { wide: 120, small: 70 } });
  assert.equal(small.compact, true);
  assert.equal(small.labelW, 70);
  assert.equal(small.hint, null);
  const clock = { x: 60, h: 16 };
  const under = topLeft({ width: 200, height: 100, safeX: 4, safeY: 4, label: { wide: 120, small: 70 }, hint: 40, clock });
  assert.deepEqual(under.label, { x: 4, y: 4 + 16 + 2 });
  assert.equal(under.sameLine, true, 'under the clock the whole width is free');
  assert.equal(under.rows, (ROW + 18) / ROW);
});

test('a finger gets a corner at least `press` across and down, measured from the screen\'s corner', () => {
  const at = topLeft({ unit: 2, width: 640, height: 480, safeX: 8, safeY: 8, label: { wide: 60, small: 40 }, hint: 0, press: 88 });
  assert.deepEqual(at.rect, { x: 8, y: 8, w: 80, h: 80 });
});

test('the foot\'s rows stand in the bottom right, the last lowest, closer together on a short screen', () => {
  const tall = footRows({ width: 320, height: 240, safeX: 4, safeY: 4, wide: 100, count: 3 });
  assert.equal(tall.step, 14);
  assert.deepEqual(tall.box, { x: 320 - 4 - 102, y: 240 - 4 - 42 - 6, w: 102, h: 42 });
  assert.deepEqual([0, 1, 2].map(tall.up), [28, 14, 0]);
  const short = footRows({ unit: 2, width: 640, height: 400, safeX: 8, safeY: 8, wide: 100, count: 1 });
  assert.equal(short.step, 22);
  assert.deepEqual(short.box, { x: 640 - 8 - 104, y: 400 - 8 - 22 - 12, w: 104, h: 22 });
});

// What view.mjs worked out in place before the strips were shared: the corner must stand where it stood.
function cornerBefore({ unit, W, H, safeX, safeY, normalW, smallW, hintW, clockBox, seats, touch, pixel }) {
  const available = (clockBox?.x ?? W - safeX) - safeX - 2 * unit;
  const compact = !!seats || (H <= W && normalW > available);
  const labelW = compact ? smallW : normalW;
  const belowClock = labelW > available && clockBox ? clockBox.h + 2 * unit : 0;
  const hintOffset = labelW ? labelW + 4 * unit : 0;
  const sameLine = hintOffset + hintW <= (belowClock ? W - 2 * safeX : available);
  const wrapGap = hintW && !sameLine ? 3 * unit : 0;
  const h = (hintW && !sameLine ? 2 : 1) * 10 * unit + wrapGap;
  const buttonW = sameLine && hintW ? hintOffset + hintW : Math.max(labelW, hintW);
  const left = -W / 2 + safeX, y = H / 2 - safeY - 2 * unit, top = y - belowClock;
  return { compact, labelW, rows: (h + belowClock) / (10 * unit),
    rect: { x: safeX, y: safeY + belowClock, w: touch ? Math.max(buttonW, 44 * pixel - safeX) : buttonW, h: touch ? Math.max(h, 44 * pixel - safeY) : h },
    labelAt: [left + labelW / 2, top],
    hintAt: hintW ? [left + (sameLine ? hintOffset : 0) + hintW / 2, sameLine ? top : top - 10 * unit - wrapGap] : null };
}

test('rax\'s corner stands exactly where view.mjs put it before, on any screen', () => {
  let seed = 7;
  const rand = (n) => (seed = (Math.imul(1664525, seed) + 1013904223) >>> 0) % n;
  for (let i = 0; i < 4000; i++) {
    const unit = 1 + rand(3), W = (120 + rand(900)) * unit, H = (100 + rand(700)) * unit, safeX = (4 + rand(20)) * unit, safeY = (4 + rand(20)) * unit;
    const normalW = rand(4) ? (20 + rand(200)) * unit : 0, smallW = Math.round(normalW * 0.7), hintW = rand(3) ? (30 + rand(120)) * unit : 0;
    const clockBox = rand(2) ? { x: W - safeX - (20 + rand(80)) * unit, h: (8 + rand(20)) * unit } : null;
    const seats = !rand(4), touch = !rand(3), pixel = unit;
    const was = cornerBefore({ unit, W, H, safeX, safeY, normalW, smallW, hintW, clockBox, seats, touch, pixel });
    const now = topLeft({ unit, width: W, height: H, safeX, safeY, label: { wide: normalW, small: smallW }, hint: hintW, clock: clockBox, compact: seats, press: touch ? 44 * pixel : 0 });
    const across = (at, w) => at.x - W / 2 + w / 2, down = (at) => H / 2 - at.y - 2 * unit; // (as view.mjs turns them to its own space)
    assert.deepEqual({ compact: now.compact, labelW: now.labelW, rows: now.rows, rect: now.rect,
      labelAt: [across(now.label, now.labelW), down(now.label)], hintAt: now.hint ? [across(now.hint, hintW), down(now.hint)] : null }, was, `case ${i}`);
  }
});

test('rax\'s foot rows stand exactly where view.mjs put them before', () => {
  for (const [unit, W, H, safeX, safeY, wide, n] of [[1, 320, 200, 4, 4, 88, 3], [2, 1280, 720, 8, 12, 301, 1], [3, 900, 2000, 30, 44, 250, 5]]) {
    const rowStep = (H < 240 * unit ? 11 : 14) * unit, h = rowStep * n, lift = 6 * unit, w = wide + 2 * unit;
    const foot = footRows({ unit, width: W, height: H, safeX, safeY, wide, count: n });
    assert.deepEqual(foot.box, { x: W - safeX - w, y: H - safeY - h - lift, w, h });
    for (let i = 0; i < n; i++) assert.equal(foot.up(i), (n - 1 - i) * rowStep);
  }
});
