// 🛹 The skateboard (skateboard.mjs): X pushes in strokes, the stick carves toward
// a camera-relative heading, B in the air kickflips, and the bowl is pumped.
import assert from 'node:assert/strict';
import test from 'node:test';
import { CFG, move, spawn, STAGE_HALF, slabOf } from '../world.mjs';
import { SKATE } from '../skateboard.mjs';
import { command } from '../net.mjs';
import { trickHints } from '../trick-hud.mjs';
import { skateParts, poseSkateboard } from '../skateboard-model.mjs';

let seq = 0;
const advance = (p, cmd = {}, fixed = [], half = 180, boarding) =>
  move(p, { seq: ++seq, yaw: 80, pitch: 42, fwd: 0, right: 0, buttons: 0, ...cmd }, [], 0, fixed, false, null, half, boarding);
const mount = (x = 0, z = 0, yaw = 0, fixed = [], half = 180) =>
  advance({ ...spawn(0), x: 0, y: CFG.eyeHeight, z: 0, yaw: 0, pitch: 0 }, { bike: true }, fixed, half,
    ['skateboard-1', x, CFG.eyeHeight, z, yaw, -1, -1]);
const run = (p, n, cmd = {}, ...rest) => { for (let i = 0; i < n; i++) p = advance(p, typeof cmd === 'function' ? cmd(i, p) : cmd, ...rest); return p; };

test('X is a push: speed comes in a stroke, a late press is kept for the next, none in the air', () => {
  let p = mount();
  assert.equal(p.monowheel.type, 'skateboard');
  p = run(p, 30, { yaw: 0 });
  assert.equal(p.monowheel.speed, 0, 'the stick alone does not drive the board');
  p = advance(p, { push: true, yaw: 0 });
  assert.ok(p.monowheel.stroke > 0 && p.monowheel.speed === 0, 'the foot is on its way down');
  p = run(p, Math.ceil(SKATE.kickAt * SKATE.stroke * 60) + 1, { yaw: 0 });
  assert.ok(Math.abs(p.monowheel.speed - SKATE.kick) < .1, `one push is a kick (${p.monowheel.speed})`);
  p = advance(p, { push: true, yaw: 0 }); // early in the stroke: ignored
  p = run(p, 10, { yaw: 0 });
  p = advance(p, { push: true, yaw: 0 }); // late: queued
  assert.ok(p.monowheel.queued);
  p = run(p, 30, { yaw: 0 });
  assert.ok(p.monowheel.speed > SKATE.kick * 1.7, `the queued push went (${p.monowheel.speed})`);
  const rolling = run(p, 120, { yaw: 0 });
  assert.ok(rolling.monowheel.speed > p.monowheel.speed * .7, 'it rolls on, friction is low');
  let air = advance(rolling, { buttons: 1, yaw: 0 });
  assert.ok(!air.onGround);
  air = advance(air, { push: true, yaw: 0 });
  assert.ok(!air.monowheel.stroke, 'no push in the air');
});

test('the stick carves toward where it points on screen, tighter when slow', () => {
  const turned = (speed) => {
    let p = mount(0, 0, 90);
    p = run(p, 120, (i) => ({ push: i % 30 === 0 && i < 30 * speed, yaw: 90 }));
    const start = p.yaw;
    // Camera looking at 0°: the stick pushed up means "toward 0°", whatever way the board points.
    p = run(p, 12, { fwd: 1, yaw: 0 });
    return { turn: start - p.yaw, lean: p.monowheel.lean };
  };
  const slow = turned(1), fast = turned(4);
  assert.ok(slow.turn > 0 && fast.turn > 0, 'both turn toward the camera\'s heading');
  assert.ok(slow.turn > fast.turn * 1.5, `the slower carve is tighter (${slow.turn} vs ${fast.turn})`);
  assert.ok(Math.abs(fast.lean) > .2, 'the deck leans into a fast carve');
  // Held, it settles on the heading.
  let p = run(mount(0, 0, 90), 60, (i) => ({ push: i === 0, yaw: 90 }));
  p = run(p, 120, { fwd: 1, yaw: 200 });
  assert.ok(Math.abs(((p.yaw - 200 + 540) % 360) - 180) < 2, `it ends up rolling where the stick points (${p.yaw})`);
  // Pointed back against a fast roll it powerslides to a stop.
  let q = run(mount(0, 0, 90), 120, (i) => ({ push: i % 30 === 0, yaw: 90 }));
  const before = q.monowheel.speed;
  q = advance(q, { fwd: -1, yaw: 90 });
  assert.ok(q.monowheel.braking && q.monowheel.speed < before);
});

test('B in the air turns the board over once: landed round it is a kickflip, caught half way a bail', () => {
  const rolling = run(mount(), 90, (i) => ({ push: i % 30 === 0, yaw: 0 }));
  assert.ok(!advance(rolling, { flip: true, yaw: 0 }).monowheel.flip, 'not on the ground');
  let p = advance(rolling, { buttons: 1, yaw: 0 });
  p = advance(p, { flip: true, yaw: 0 });
  assert.ok(p.monowheel.flip > 0);
  let award = null;
  for (let i = 0; i < 120 && !p.onGround; i++) { p = advance(p, { yaw: 0 }); award ||= p.bikeAward; }
  assert.equal(award?.name, 'kickflip');
  assert.ok(!p.monowheel.flip && !p.monowheel.bail);
  // Late: the flip is caught under half way round at touchdown.
  const speed = rolling.monowheel.speed;
  p = advance(rolling, { buttons: 1, yaw: 0 });
  while (!p.onGround) {
    const next = advance(p, { yaw: 0 });
    if (next.onGround) { p = advance(p, { flip: true, yaw: 0 }); break; }
    p = next;
  }
  for (let i = 0; i < 10 && !p.onGround; i++) p = advance(p, { yaw: 0 });
  assert.ok(p.monowheel.bail > 0 && Math.abs(p.monowheel.speed) < speed * .5, 'a bail loses most of the speed');
  assert.ok(!advance(p, { push: true, yaw: 0 }).monowheel.stroke, 'and the foot cannot push at once');
});

test('the bowl is ridden on pushes and pumps: chord airs, the same on both peers, and the stick carves off the line', () => {
  const slab = { ...slabOf(STAGE_HALF), round: STAGE_HALF };
  let live = mount(6, 2, 90, [slab], STAGE_HALF), predicted = JSON.parse(JSON.stringify(live));
  let airs = 0, apex = 0, off = false;
  for (let i = 0; i < 420; i++) {
    const before = live, cmd = { push: i < 120 && i % 30 === 0, fwd: 1, yaw: live.monowheel.pipe?.yaw ?? 90 };
    live = advance(live, cmd, [slab], STAGE_HALF);
    predicted = advance(predicted, cmd, [slab], STAGE_HALF);
    if (i === 200) predicted = JSON.parse(JSON.stringify(live));
    assert.deepEqual(live, predicted);
    if (live.monowheel.pipe?.air && !before.monowheel.pipe?.air) airs++;
    apex = Math.max(apex, live.y - CFG.eyeHeight);
    if (!off && airs === 2 && live.onGround && live.monowheel.pipe && !live.monowheel.pipe.air && Math.abs(live.x) < 6) {
      const out = advance(live, { fwd: 0, right: 1, yaw: live.monowheel.pipe.yaw }, [slab], STAGE_HALF);
      assert.ok(!out.monowheel.pipe && out.monowheel.escape > .8, 'steering across the line lets it go');
      off = true;
    }
  }
  assert.ok(airs >= 2, `${airs} airs`);
  assert.ok(apex > 3.4, `over the lip (${apex})`);
  assert.ok(off);
});

test('push and flip cross the wire as presses; the hints say X and B', () => {
  const c = command({ seq: 1, fwd: 0, right: 0, yaw: 0, pitch: 0, push: true, flip: true });
  assert.ok(c.push && c.flip);
  assert.ok(!('push' in command({ seq: 1, fwd: 0, right: 0, yaw: 0, pitch: 0, push: 1 })));
  const p = { ...spawn(0), alive: true, bike: true, onGround: true, monowheel: { type: 'skateboard', speed: 0 } };
  assert.deepEqual(trickHints(p, 'pad'), ['[X] push']);
  assert.deepEqual(trickHints(p, 'keys'), ['{x} push']);
  assert.deepEqual(trickHints({ ...p, onGround: false }, 'pad'), ['[B] kickflip']);
  assert.deepEqual(trickHints({ ...p, onGround: false }, 'keys'), ['{c} kickflip']);
});

test('the model: built once, a deck, two trucks and four wheels posed without new meshes', () => {
  const a = skateParts(), b = skateParts();
  assert.equal(a, b);
  const drawn = [];
  poseSkateboard((mesh, x, y, z) => drawn.push([mesh, x, y, z]), 0, 0, 0, 0, 0, { type: 'skateboard', flip: .5 });
  assert.equal(drawn.length, 7);
  assert.equal(drawn.filter(([m]) => m === a.wheel).length, 4);
  // Half way through a flip the wheels are up over the deck.
  assert.ok(drawn.filter(([m]) => m === a.wheel).every(([, , y]) => y > .2));
});
