import test from 'node:test';
import assert from 'node:assert/strict';
import { bounceCounter, bounceEquations } from '../trampoline-combo.mjs';
import { COUNT_MAX } from '../trick-calls.mjs';

test('both sides of the live count evaluate to the rebound, including primes and powers', () => {
  for (let n = 1; n < 5; n++) assert.equal(bounceEquations(n), null);
  const ops = { '+': (a,b) => a+b, '−': (a,b) => a-b, '×': (a,b) => a*b, '÷': (a,b) => a/b };
  const value = line => {
    const parts = /^(\d+)([²³])?(?:([+−×÷])(\d+))?$/.exec(line);
    assert.ok(parts, line);
    const [,base,power,op,right] = parts;
    const left = Number(base) ** (power === '²' ? 2 : power === '³' ? 3 : 1);
    return op ? ops[op](left, Number(right)) : left;
  };
  for (let n = 5; n <= COUNT_MAX; n++) {
    const [left, right] = bounceEquations(n);
    assert.notEqual(left, right);
    assert.equal(value(left), n, left);
    assert.equal(value(right), n, right);
  }
  assert.deepEqual(bounceEquations(12), ['3×4', '4²−4']);
});

function frame(counter, phase, progress, still = false) {
  const boxes = [];
  counter.draw((x, y, z, w, h, color) => {
    boxes.push({ x: counter.W / 2 - x - w, y: counter.H / 2 - y - h, z, w, h, color });
  }, { phase, progress }, still);
  return boxes;
}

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
      assert.equal(counter.sides.length, n < 5 ? 0 : 2);
      for (const [i, side] of counter.sides.entries()) {
        for (let k = 0; k < side.length; k += 6) {
          const x = W / 2 - side[k];
          assert.ok(i ? x >= b.x+b.w+2 && x <= W-4 : x >= 4 && x <= b.x-2);
        }
      }
    }
  }
  const narrow = bounceCounter(12, 80, 144, 4);
  assert.equal(narrow.sides.length, 0);
  assert.ok(frame(narrow, 'rise', .4).length);
});
