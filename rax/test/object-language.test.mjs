import test from 'node:test';
import assert from 'node:assert/strict';
import {
  parseSource,
  sourceFrame,
  OBJECT_FORMAT,
} from '../object-language.mjs';
import { geometry, objectBoxes } from '../objects.mjs';
import { partialGeometry } from '../build-progress.mjs';
import { move, spawn } from '../world.mjs';

const butterfly = `; Butterfly
(ink pink)
(move (sin time) 2 0
 (rotate z (* .6 (sin (* time 12))) (slab 0 0 -.3 1 .02 .3))
 (rotate z (* -.6 (sin (* time 12))) (slab -1 0 -.3 0 .02 .3))
 (ink black) (orb 0 0 0 .12 6))`;

test('shared compiler retains shapes, bounds their animation and preserves thin wings', () => {
  const g = parseSource(butterfly);
  assert.equal(g.format, OBJECT_FORMAT);
  assert.equal(g.animated, true);
  assert.equal(g.boxes.length, 3);
  const a = Array.from(sourceFrame(g, 0).vertices),
    b = Array.from(sourceFrame(g, 0.15).vertices);
  assert.notDeepEqual(a, b);
  assert.deepEqual(Array.from(sourceFrame(g, 0).vertices), a);
  assert.ok(a.length / 18 <= 512);
  const objects = [{ id: 'a', x: 3, z: 4, geometry: g }];
  assert.notDeepEqual(objectBoxes(objects, 0), objectBoxes(objects, 0.15));
  for (let time = 0; time < 10; time += 0.037) {
    const { vertices } = sourceFrame(g, time);
    for (let i = 0; i < vertices.length; i += 6) {
      assert.ok(vertices[i] >= -6 && vertices[i] <= 6);
      assert.ok(vertices[i + 1] >= 0 && vertices[i + 1] <= 10);
      assert.ok(vertices[i + 2] >= -6 && vertices[i + 2] <= 6);
      assert.ok(
        g.boxes.some(
          (b) =>
            Math.abs(vertices[i] - b.x) <= b.w / 2 + 1e-6 &&
            Math.abs(vertices[i + 1] - b.y) <= b.h / 2 + 1e-6 &&
            Math.abs(vertices[i + 2] - b.z) <= b.d / 2 + 1e-6,
        ),
      );
    }
  }
  assert.deepEqual(
    geometry({ ...g, boxes: [], animated: false }),
    g,
    'derive metadata from source, not client claims',
  );
});

test('repeated slabs retain separate stair collisions', () => {
  const g = parseSource(
    '; Stairs\n(ink gray) (repeat 6 i (move 0 0 (* i .5) (scale 1 (+ 1 i) 1 (slab -1 0 0 1 .25 .5))))',
  );
  assert.equal(g.animated, false);
  assert.equal(sourceFrame(g).boxes.length, 6);
  assert.deepEqual(
    sourceFrame(g).boxes.map((b) => b.h),
    [0.25, 0.5, 0.75, 1, 1.25, 1.5],
  );
  let player = { ...spawn(0), x: 0, z: -1 };
  let highest = player.y;
  for (let i = 0; i < 75; i++) {
    player = move(
      player,
      { fwd: 1, right: 0, yaw: 0, pitch: 0, buttons: 0 },
      [{ x: 0, z: 0, geometry: g }],
      i / 60,
    );
    highest = Math.max(highest, player.y);
  }
  assert.ok(highest > 3, 'player climbs compiled stairs');
});

test('admission rejects excessive work and unbounded motion before compiling', () => {
  for (const source of [
    '(repeat 100000 i (orb 0 1 0 .5))',
    '(repeat 16 i (repeat 16 j (orb 0 1 0 .5)))',
    '(move time 1 0 (orb 0 0 0 .1))',
    '(orb 0 1 0 (/ 1 0))',
    '(eval "arbitrary code")',
    '('.repeat(14) + 'orb 0 1 0 .1' + ')'.repeat(14),
    '(let a (sin time))' +
      Array.from(
        { length: 13 },
        (_, i) =>
          `(let a${i} (+ ${i ? 'a' + (i - 1) : 'a'} ${i ? 'a' + (i - 1) : 'a'}))`,
      ).join('') +
      '(move a12 1 0 (orb 0 0 0 .1))',
  ])
    assert.throws(() => parseSource(source), source);
});

test('a program that leaves its volume is fitted, not refused', () => {
  const g = parseSource('(move 0 1 0 (rotate z time (slab 0 0 0 3 .1 1)))');
  for (let t = 0; t < 7; t += 0.1)
    for (let v = sourceFrame(g, t).vertices, i = 1; i < v.length; i += 6)
      assert.ok(v[i] >= -0.001, 'lifted clear of the floor');
  const big = parseSource('; Giant\n(slab -20 0 -1 20 30 1)');
  assert.ok(big.boxes.every((b) => b.w <= 12 && b.y + b.h / 2 <= 10));
});

test('progress closes only complete forms through bounded admission', () => {
  const p = partialGeometry(
    '; Butterfly\n(ink pink)\n(move (sin time) 2 0 (slab 0 0 -.3 1 .02 .3)\n (rotate z',
  );
  assert.equal(p.boxes.length, 1);
  assert.equal(p.animated, true);
  assert.equal(partialGeometry('(repeat 999999 i (slab 0 0 0 1 1 1)'), null);
  assert.equal(partialGeometry('(slab 0 0'), null);
});

test('legacy versions still render and accept thin parts', () => {
  const g = geometry({
    name: 'Wing',
    boxes: [{ x: 0, y: 1, z: 0, w: 1, h: 0.02, d: 0.5 }],
  });
  assert.equal(g.boxes[0].h, 0.02);
  assert.equal(objectBoxes([{ x: 0, z: 0, geometry: g }]).length, 1);
});

test('the AC object viewer ships the same compiler as the game', async () => {
  const { readFile } = await import('node:fs/promises');
  const at = (p) => readFile(new URL(p, import.meta.url), 'utf8');
  assert.equal(
    await at('../../system/public/aesthetic.computer/lib/object/object-language.mjs'),
    await at('../object-language.mjs'),
    'copy rax/object-language.mjs into system/public/aesthetic.computer/lib/object/',
  );
  assert.equal(
    await at('../../system/public/aesthetic.computer/lib/object/object-compiler.mjs'),
    await at('../../xbox/live/object-lisp.mjs'),
    'copy xbox/live/object-lisp.mjs into system/public/aesthetic.computer/lib/object/object-compiler.mjs',
  );
});

test('objects can carry oscillators that follow time', async () => {
  const { sourceTones } = await import('../object-language.mjs');
  const g = parseSource('; Hum\n(orb 0 1 0 .5) (move 0 2 0 (tone (+ 220 (* 40 (sin time))) triangle .4))');
  const [t] = sourceTones(g);
  assert.equal(t.wave, 'triangle');
  assert.equal(t.volume, 0.4);
  assert.deepEqual(t.at, [0, 2, 0]);
  assert.equal(Math.round(t.frequency(Math.PI / 2)), 260);
  assert.throws(() => parseSource('(orb 0 1 0 .5) (tone 5000)'), /20..4000/);
  assert.throws(() => parseSource('(orb 0 1 0 .5) (tone 220 kazoo)'), /wave/);
});

test('tones keep time on a shared 120 BPM beat', async () => {
  const { sourceTones, beatAt } = await import('../object-language.mjs');
  assert.equal(beatAt(60000), 120);
  const g = parseSource('; Bell\n(orb 0 1 0 .4) (tone (pick (floor beat) 523 659 784) sine (* .5 (pulse beat)))');
  const [t] = sourceTones(g);
  assert.deepEqual([0, 1, 2, 3].map((b) => t.frequency(0, b)), [523, 659, 784, 523]);
  assert.equal(t.gain(0, 4), 0.5);
  assert.ok(t.gain(0, 4.5) < 0.05, 'a strike decays within the beat');
  assert.throws(() => parseSource('(move (pulse time) 0 0 (orb 0 1 0 .4))'), /tones only/);
});

test('text letters a sign as one shape', () => {
  const g = parseSource(
    '; Sign\n(ink 222 196 150)\n(slab -2 1.4 -.05 2 2.75 .05)\n(ink black)\n(move 0 2.14 -.06 (text "Prutti er" .36))\n(move 0 1.62 -.06 (text "MORSOM" .36))',
  );
  // One collision box and one retained part per line, however many letters.
  assert.equal(g.boxes.length, 3);
  const frame = sourceFrame(g, 0);
  assert.equal(frame.boxes.length, 3);
  assert.ok(Math.abs(g.boxes[1].h - 0.36) < 1e-9 && g.boxes[1].w < 4);
  assert.ok(frame.vertices.length / 18 < 512);
  assert.equal(parseSource('; A\n(text "blåbærgrød")').boxes.length, 1);
  assert.throws(() => parseSource('; A\n(text hello)'), /double quotes/);
  assert.throws(() => parseSource('; A\n(text "héllo")'), /cannot letter/);
  assert.throws(() => parseSource('; A\n(text "HI" (sin time))'), /constant/);
});

test('a fade paints a gradient: each corner its own colour, from the first at the bottom to the second at the top', () => {
  const corners = (source) => {
    const v = sourceFrame(parseSource(source), 0).vertices, out = [];
    for (let i = 0; i < v.length; i += 6) out.push({ x: v[i], y: v[i + 1], z: v[i + 2], r: v[i + 3], g: v[i + 4], b: v[i + 5] });
    return out;
  };
  // A wall: red at its foot, blue at its head. (A face's light dims all three channels alike.)
  const wall = corners('; Wall\n(fade 255 0 0 0 0 255) (slab -1 0 0 1 2 .2)');
  assert.equal(wall.length, 36);
  for (const c of wall) {
    assert.ok(c.g === 0 && (c.y === 0 ? c.r > 0.7 && c.b === 0 : c.b > 0.7 && c.r === 0), JSON.stringify(c));
  }
  // The same number of triangles as a flat ink: a gradient adds none.
  assert.equal(corners('; Wall\n(ink red) (slab -1 0 0 1 2 .2)').length, wall.length);
  // By name, along x, across two shapes: one run over both, halfway where they meet.
  const pair = corners('; Pair\n(fade white black x) (slab -2 0 0 0 1 1) (slab 0 0 0 2 1 1)');
  const top = (x) => pair.filter((c) => c.x === x && c.y === 1 && c.z === 0).map((c) => c.r);
  const [west, mid, east] = [top(-2), top(0), top(2)].map((seen) => Math.max(...seen));
  assert.ok(west > mid && mid > east && east === 0, `${west} > ${mid} > ${east}`);
  assert.ok(Math.abs(mid - west / 2) < 0.02, 'the seam is the middle of the run');
  // An ink after it is flat again, and a fade on a moving part goes with the part.
  const mixed = corners('; Mixed\n(fade yellow blue) (move 0 (sin time) 0 (slab 0 0 0 1 1 1)) (ink green) (slab 2 0 0 3 1 1)');
  assert.ok(mixed.filter((c) => c.x >= 2).every((c) => c.r > 0 && c.r < 0.16 && c.g > c.b));
  const later = (() => { const v = sourceFrame(parseSource('; Mixed\n(fade yellow blue) (move 0 (sin time) 0 (slab 0 0 0 1 1 1)) (ink green) (slab 2 0 0 3 1 1)'), 1).vertices; return Array.from(v); })();
  const lowest = Math.min(...later.filter((_, i) => i % 6 === 1 && later[i - 1] <= 1));
  for (let i = 0; i < later.length; i += 6) if (later[i] <= 1 && later[i + 1] === lowest) assert.ok(later[i + 5] === 0 && later[i + 3] > 0.7, 'still yellow at its own foot, wherever it has got to');
  assert.throws(() => parseSource('; Bad\n(fade red) (slab 0 0 0 1 1 1)'), /two colours/);
  assert.throws(() => parseSource('; Bad\n(fade 0 0 300 red) (slab 0 0 0 1 1 1)'), /two colours/);
});

import { sourceGeometry as geometryOf, sourceFrame as frameOf, sourceStates as statesOf } from '../object-language.mjs';
const pi = Math.PI;

test('a chain draws each link inside the one before, so a turn at one joint carries the rest', () => {
  const tail = (turn) => geometryOf({ name: 'Tail', source: `; Tail\n(move 0 2 0 (chain 4 k (rotate y ${turn} (capsule 0 0 0 0 0 -1 .2 6) (move 0 0 -1 next))))` });
  const tip = (shape) => { const v = frameOf(shape, 0).vertices; let far = -Infinity, at = null; for (let i = 0; i < v.length; i += 6) { const d = Math.hypot(v[i], v[i + 2]); if (d > far) { far = d; at = [v[i], v[i + 2]]; } } return { far, at }; };
  // Four links of a metre, straight: the end is four metres off. (Twenty-four triangles: twelve a rod.)
  const straight = tail(0);
  assert.equal(frameOf(straight, 0).vertices.length / 18, 48);
  assert.ok(Math.abs(tip(straight).far - 4) < .11);
  // A quarter turn at every joint closes the chain into a square: its end is back near its root.
  assert.ok(tip(tail(pi / 2)).far < 1.6);
  // The index is the link's number, as in a repeat.
  const fan = tail('(* .1 k)'), even = tail(.15);
  assert.notDeepEqual(Array.from(frameOf(fan, 0).vertices), Array.from(frameOf(even, 0).vertices));
  for (const [source, why] of [
    ['(chain 4 k (orb 0 1 0 .2))', /next once/],
    ['(chain 4 k (move 0 1 0 next next))', /next once/],
    ['(chain 17 k (move 0 .1 0 (orb 0 0 0 .1) next))', /count from 1 to 16/],
    ['(chain 2 next (move 0 1 0 (orb 0 0 0 .1) next))', /new chain index name/],
  ]) assert.throws(() => geometryOf({ name: 'Bad', source: '; Bad\n' + source }), why, source);
});

test('a creature can be told where to look and how near its temper is to going', () => {
  const shape = geometryOf({ name: 'Head', source: '; Head\n(move 0 1 0 (rotate y look (orb 0 0 1 .2)) (move temper voice 0 (orb 0 1 0 .2)))' });
  assert.deepEqual(statesOf(shape), ['look', 'temper', 'voice']);
  const at = (state) => Array.from(frameOf(shape, 0, true, undefined, state).vertices);
  assert.notDeepEqual(at({ look: 1, temper: 0 }), at({ look: 0, temper: 0 }));
  assert.notDeepEqual(at({ look: 0, temper: 1 }), at({ look: 0, temper: 0 }));
  assert.notDeepEqual(at({ look: 0, temper: 0, voice: 1 }), at({ look: 0, temper: 0 }));
  // (The shared compiler's own words for them are not rax's.)
  for (const word of ['heading', 'lean', 'pitch']) assert.throws(() => geometryOf({ name: 'Bad', source: `; Bad\n(move ${word} 1 0 (orb 0 0 0 .2))` }));
});
