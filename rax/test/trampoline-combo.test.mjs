import test from 'node:test';
import assert from 'node:assert/strict';
import { bounceCounter, bounceEquations, bounceMath, bounceSpan, LEVELS } from '../trampoline-combo.mjs';
import { COUNT_MAX } from '../trick-calls.mjs';

// Work an expression out independently of the module that wrote it.
const SUP = '⁰¹²³⁴⁵⁶⁷⁸⁹';
const fact = k => (k < 2 ? 1 : k * fact(k - 1));
function value(line) {
  assert.match(line, /^[\d+−×÷√∛Σ/!⁰¹²³⁴⁵⁶⁷⁸⁹]+$/u, line);
  const sigma = /^Σ(\d+)$/u.exec(line);
  if (sigma) return Number(sigma[1]) * (Number(sigma[1]) + 1) / 2;
  const js = line
    .replace(/[⁰¹²³⁴⁵⁶⁷⁸⁹]+/gu, digits => '**' + [...digits].map(d => SUP.indexOf(d)).join(''))
    .replace(/√(\d+)/gu, 'Math.sqrt($1)').replace(/∛(\d+)/gu, 'Math.round(Math.cbrt($1))')
    .replace(/(\d+)!/g, 'fact($1)')
    .replaceAll('×', '*').replaceAll('÷', '/').replaceAll('−', '-');
  return new Function('fact', 'return ' + js)(fact);
}

test('both sides of the live count evaluate to the rebound, by two different styles of math', () => {
  assert.equal(bounceEquations(0), null);
  assert.equal(bounceEquations(COUNT_MAX + 1), null);
  const seen = new Set();
  let before = '';
  for (let n = 1; n <= COUNT_MAX; n++) {
    const math = bounceMath(n), [left, right] = bounceEquations(n);
    assert.notEqual(left, right);
    assert.notEqual(math[0][0], math[1][0], n + ' uses one style twice');
    assert.equal(value(left), n, left);
    assert.equal(value(right), n, right);
    assert.ok(bounceSpan(left) <= 35 && bounceSpan(right) <= 35);
    assert.notEqual(math.map(way => way[0]).join(), before, n + ' repeats the count before it');
    before = math.map(way => way[0]).join();
    for (const [style] of math) {
      seen.add(style);
      assert.ok(n >= LEVELS[style], style + ' shows too early, at ' + n);
    }
    // A cramped HUD still gets two short expressions, or none.
    for (let room = 3; room < 35; room += 4) {
      const short = bounceEquations(n, room);
      if (!short) continue;
      assert.notEqual(short[0], short[1]);
      for (const line of short) assert.ok(bounceSpan(line) <= room && value(line) === n, line);
    }
  }
  assert.deepEqual([...seen].sort(), Object.keys(LEVELS).sort());
  // A cell is four pixels in the small face. Stacked and bounded notation takes less room than its text.
  assert.equal(bounceSpan('3×4'), 11);
  assert.equal(bounceSpan('152/4'), 11);
  assert.equal(bounceSpan('Σ12'), 11);
  // The very first bounces are already worked out, and every style is met by the fourth.
  assert.deepEqual(bounceEquations(1), ['0+1', '2⁰']);
  assert.deepEqual(bounceEquations(3), ['15÷5', 'Σ2']);
  assert.deepEqual(bounceEquations(4), ['16/4', '2²']);
  assert.ok(Object.values(LEVELS).every(level => level <= 4));
  // The rare exact ones take the right side, and a factorial is written out beside itself.
  assert.equal(bounceEquations(9)[1], '3²');
  assert.equal(bounceEquations(27)[1], '3³');
  assert.equal(bounceEquations(32)[1], '2⁵');
  assert.equal(bounceEquations(13)[1], '5+8');
  assert.equal(bounceEquations(10)[1], '1+2+3+4');
  assert.equal(bounceEquations(28)[1], 'Σ7');
  assert.deepEqual(bounceEquations(2), ['2×1', '2!']);
  assert.deepEqual(bounceEquations(6), ['3×2×1', '3!']);
  assert.deepEqual(bounceEquations(24), ['4×3×2×1', '4!']);
  assert.deepEqual(bounceEquations(120), ['5×4×3×2×1', '5!']);
  assert.equal(bounceEquations(120, 27)[1], '5!');
});

function frame(counter, phase, progress, still = false) {
  const boxes = [];
  counter.draw((x, y, z, w, h, color) => {
    boxes.push({ x: counter.W / 2 - x - w, y: counter.H / 2 - y - h, z, w, h, color });
  }, { phase, progress }, still);
  return boxes;
}

function sideFrame(counter, side, phase, progress, still = false) {
  const boxes = [];
  side.draw((x, y, z, w, h, color) => {
    assert.ok(Number.isInteger(color), side.line + ' draws without a colour');
    boxes.push({ x: counter.W / 2 - x - w, y: counter.H / 2 - y - h, z, w, h, color });
  }, { phase, progress }, still);
  return boxes;
}

test('each expression is colour coded by its style and moves with the bounce', () => {
  const entrances = new Set();
  for (const n of [8, 12, 17, 24, 28, 33, 42, 64, 125, 720]) {
    const counter = bounceCounter(n, 640, 360, 4);
    assert.equal(counter.sides.length, 2);
    const palettes = counter.sides.map(side => {
      const still = sideFrame(counter, side, 'rise', 0, true);
      assert.deepEqual(sideFrame(counter, side, 'compress', .9, true), still);
      assert.deepEqual(sideFrame(counter, side, 'fall', .4, true), still);
      // It writes itself out, lands in a flash, glints on the way down and sinks with the mat.
      assert.ok(sideFrame(counter, side, 'rise', .01).length < still.length);
      assert.notDeepEqual(sideFrame(counter, side, 'rise', .3), still);
      assert.notDeepEqual(sideFrame(counter, side, 'fall', .5), still);
      assert.notDeepEqual(sideFrame(counter, side, 'compress', 1), still);
      assert.deepEqual(sideFrame(counter, side, 'rise', 1), still);
      const b = side.bounds;
      for (const {x,y,w,h} of still) assert.ok(x >= b.x && x+w <= b.x+b.w + 1 && y+h <= b.y+b.h + 20);
      entrances.add(side.style);
      assert.notEqual(JSON.stringify(sideFrame(counter, side, 'rise', .12)), JSON.stringify(sideFrame(counter, side, 'rise', .2)));
      return [...new Set(still.map(box => box.color))].sort().join();
    });
    // The outline, the equals sign, an operator and at least one number.
    for (const inks of palettes) assert.ok(inks.split(',').length >= 3, inks);
    assert.notEqual(palettes[0], palettes[1], n + ' shows two styles in one palette');
  }
  assert.ok(entrances.size >= 8);
});

test('beads count the quantity out wherever there is room', () => {
  // [count, side, beads in all, of which ghosts]
  const sample = [[1, 0, 1, 0], [3, 1, 3, 0], [5, 0, 9, 4], [28, 1, 28, 0], [36, 1, 36, 0],
    // The work of a factorial, and what is left over or missing from one.
    [6, 0, 6, 0], [24, 1, 24, 0], [120, 1, 120, 0], [26, 1, 26, 0], [19, 0, 24, 5]];
  for (const [n, i, all, ghosts] of sample) {
    const counter = bounceCounter(n, 640, 360, 4), side = counter.sides[i];
    assert.equal(side.beads, all, side.line);
    const plain = sideFrame(counter, side, 'rise', 0, true).filter(box => box.w === box.h && box.z === 0);
    const dim = plain.filter(box => box.color === 0x6a5a9c).length;
    assert.equal(dim, ghosts, side.line);
    // They drop in during the rise and the ghosts blink on the way down.
    const count = (phase, t) => sideFrame(counter, side, phase, t).length;
    assert.ok(count('rise', .02) < count('rise', 1) && count('rise', .4) <= count('rise', 1));
    if (ghosts) assert.ok(count('fall', .2) < count('fall', .05));
  }
  // A quantity too large to count, or a HUD too narrow, shows the expression alone.
  assert.ok(bounceCounter(999, 640, 360, 4).sides.every(side => !side.beads));
  assert.ok(bounceCounter(28, 120, 70, 4).sides.every(side => !side.beads));
});

test('the count changes typeface as the streak climbs', () => {
  const seen = new Map();
  for (let n = 1; n <= 10; n++) {
    const counter = bounceCounter(n, 400, 240, 4);
    assert.equal(counter.face, bounceCounter(n + 10, 400, 240, 4).face);
    assert.equal(counter.face, Math.floor((n - 1) / 2));
    seen.set(counter.face, frame(bounceCounter(8, 400, 240, 4), 'rise', 0, true));
  }
  assert.equal(seen.size, 5);
  // The same digit is drawn differently in each: compare 8 in every face.
  const shapes = [15, 17, 19, 21, 23].map(n => JSON.stringify(frame(bounceCounter(n, 400, 240, 4), 'rise', 0, true).map(b => [b.w, b.h])));
  assert.equal(new Set(shapes).size, 5);
});

test('the digits grow and react to the mat, while reduced motion holds the full face', () => {
  let height = 0;
  for (const n of [1, 3, 5, 8]) {
    const counter = bounceCounter(n, 400, 240, 4);
    const still = frame(counter, 'rise', 0, true);
    const h = Math.max(...still.map(b => b.y + b.h)) - Math.min(...still.map(b => b.y));
    assert.ok(h > height && h > 10);
    height = h;
    assert.ok(new Set(still.map(b => b.color)).size >= 5);
    assert.deepEqual(frame(counter, 'compress', .9, true), still);
    assert.deepEqual(frame(counter, 'fall', .3, true), still);
    assert.notDeepEqual(frame(counter, 'rise', .15), still);
    assert.notDeepEqual(frame(counter, 'compress', .9), still);
  }
});

test('the full animation fits its reserved pixels and the equations flank the count', () => {
  for (const [W,H] of [[400,240], [180,320], [321,181], [640,360], [120,70]]) {
    for (const n of [1, 4, 5, 8, 11, 12, 26, 99, 125, 999]) {
      const counter = bounceCounter(n, W, H, 4), b = counter.bounds;
      assert.ok(b.x >= 4 && b.x + b.w <= W - 4 && b.y >= 4 && b.y + b.h < H / 2);
      for (const [phase,t] of [['rise',0], ['rise',.23], ['rise',.6], ['fall',.5], ['compress',1]]) {
        for (const {x,y,w,h} of frame(counter, phase, t)) {
          assert.ok([x,y,w,h].every(Number.isInteger) && w > 0 && h > 0);
          assert.ok(x >= b.x && x+w <= b.x+b.w && y >= b.y && y+h <= b.y+b.h);
        }
      }
      assert.equal(counter.sides.length, 2);
      for (const [i, side] of counter.sides.entries()) {
        for (const [phase,t] of [['rise',0], ['rise',.1], ['rise',.23], ['rise',.6], ['fall',.5], ['compress',1]]) {
          const boxes = sideFrame(counter, side, phase, t);
          assert.ok(boxes.length, 'an expression never blinks out');
          for (const {x,y,w,h} of boxes) {
            assert.ok([x,y,w,h].every(Number.isInteger) && w > 0 && h > 0);
            assert.ok(i ? x >= b.x+b.w+2 && x+w <= W-4 : x >= 4 && x+w <= b.x-2);
            assert.ok(y >= 0 && y+h < H / 2);
          }
        }
      }
    }
  }
  const narrow = bounceCounter(12, 80, 144, 4);
  assert.equal(narrow.sides.length, 0);
  assert.ok(frame(narrow, 'rise', .4).length);
});
