import assert from 'node:assert/strict';
import test from 'node:test';
import { CFG, move, spawn, STAGE_HALF, slabOf } from '../world.mjs';
import { bowlHeight } from '../skate-bowl.mjs';
import { SKATE, landingCameraYaw, skateCamera, skateLand } from '../skateboard.mjs';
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

test('held forward pushes in strokes, release coasts, and older push commands still work', () => {
  let p = mount();
  assert.equal(p.monowheel.type, 'skateboard');
  const still = run(p, 60, { fwd: .2 });
  assert.equal(still.monowheel.speed, 0);
  const cruise = run(p, 180, { fwd: 1 });
  assert.ok(cruise.monowheel.speed >= SKATE.cruiseSpeed - .8);
  assert.ok(cruise.monowheel.speed < SKATE.cruiseSpeed + SKATE.kick);
  const coast = run(cruise, 120);
  assert.ok(coast.monowheel.speed < cruise.monowheel.speed && coast.monowheel.speed > 4);
  assert.equal(run(mount(), 60, { fwd: 1, duck: true }).monowheel.speed, 0);
  p = advance(p, { push: true, yaw: 0 });
  assert.ok(p.monowheel.stroke > 0 && p.monowheel.speed === 0, 'the foot is on its way down');
  p = run(p, Math.ceil(SKATE.kickAt * SKATE.stroke * 60) + 1, { yaw: 0 });
  assert.ok(Math.abs(p.monowheel.speed - SKATE.kick) < .1, `one push is a kick (${p.monowheel.speed})`);
  const slow = run(mount(), 60, (i) => ({ push: i % 30 === 0, yaw: 0 })).monowheel.speed;
  const fast = run(mount(), 60, (i) => ({ push: i % 5 === 0, yaw: 0 })).monowheel.speed;
  assert.ok(fast > slow * 2.5 && fast > 10, `tapping fast gains loads (${fast} against ${slow})`);
  const rolling = run(p, 120, { yaw: 0 });
  assert.ok(rolling.monowheel.speed > p.monowheel.speed * .7, 'it rolls on, friction is low');
  let air = advance(rolling, { buttons: 1, yaw: 0 });
  assert.ok(!air.onGround);
  air = advance(air, { push: true, yaw: 0 });
  assert.ok(!air.monowheel.stroke, 'no push in the air');
});
test('the stick tilts the board: across it leans and carves, tighter when slow; back drags the tail', () => {
  const turned = (speed) => {
    let p = mount(0, 0, 90);
    p = run(p, 120, (i) => ({ push: i % 30 === 0 && i < 30 * speed, yaw: 90 }));
    const start = p.yaw;
    p = run(p, 12, { right: -1, yaw: 0 }); // (the camera's heading does not matter now)
    return { turn: p.yaw - start, lean: p.monowheel.lean };
  };
  const slow = turned(1), fast = turned(4);
  assert.ok(slow.turn > 0 && fast.turn > 0, 'leaning left turns it left');
  assert.ok(slow.turn > fast.turn * 1.3, `the slower carve is tighter (${slow.turn} vs ${fast.turn})`);
  assert.ok(fast.lean < -.2, 'the deck leans into the carve');
  let q = run(mount(0, 0, 90), 120, (i) => ({ push: i % 30 === 0, yaw: 90 }));
  const before = q.monowheel.speed;
  q = advance(q, { fwd: -1, yaw: 90 });
  assert.ok(q.monowheel.braking && q.monowheel.speed < before);
});

test('B held crouches, and an ollie from the crouch goes higher', () => {
  const peak = (duck) => {
    let p = run(mount(), 30, (i) => ({ push: i % 10 === 0, duck, yaw: 0 }));
    assert.equal(!!p.monowheel.crouched, duck);
    p = advance(p, { buttons: 1, duck, yaw: 0 });
    let top = p.y;
    for (let i = 0; i < 120 && (i < 3 || !p.onGround); i++) { p = advance(p, { yaw: 0 }); top = Math.max(top, p.y); }
    return top;
  };
  assert.ok(peak(true) > peak(false) + .2);
});
test('the stick flicked in the air is a trick: left kickflip, right heelflip, back shove-it, forward 360 flip; caught half way, a bail', () => {
  const rolling = run(mount(), 90, (i) => ({ push: i % 30 === 0, yaw: 0 }));
  assert.ok(!advance(rolling, { right: -1, yaw: 0 }).monowheel.flip, 'not on the ground');
  for (const [stick, name] of [[{ right: -1 }, 'kickflip'], [{ right: 1 }, 'heelflip'], [{ fwd: -1 }, '360 shove-it'], [{ fwd: 1 }, '360 flip']]) {
    let p = advance(rolling, { buttons: 1, yaw: 0 });
    p = advance(p, { ...stick, yaw: 0 });
    assert.ok(p.monowheel.flip > 0, name);
    let award = null;
    for (let i = 0; i < 120 && !p.onGround; i++) { p = advance(p, { yaw: 0 }); award ||= p.bikeAward; }
    assert.equal(award?.name, name);
    assert.ok(!p.monowheel.flip && !p.monowheel.bail);
  }
  let p = advance(rolling, { buttons: 1, yaw: 0 });
  p = advance(p, { flip: true, yaw: 0 });
  assert.equal(p.monowheel.trick, 'left', 'C on the keys is a kickflip');
  const speed = rolling.monowheel.speed;
  p = advance(rolling, { buttons: 1, yaw: 0 });
  while (!p.onGround) {
    const next = advance(p, { yaw: 0 });
    if (next.onGround) { p = advance(p, { right: -1, yaw: 0 }); break; }
    p = next;
  }
  for (let i = 0; i < 10 && !p.onGround; i++) p = advance(p, { yaw: 0 });
  assert.ok(p.monowheel.bail > 0 && Math.abs(p.monowheel.speed) < speed * .5, 'a bail loses most of the speed');
  assert.ok(!advance(p, { push: true, yaw: 0 }).monowheel.stroke, 'and the foot cannot push at once');
});
test('the bowl, Tony Hawk style: off the lip the board is locked, comes back in round the rim, the same on both peers; A in the air lets go', () => {
  const slab = { ...slabOf(STAGE_HALF), round: STAGE_HALF };
  let live = mount(0, -4, 25, [slab], STAGE_HALF), predicted = JSON.parse(JSON.stringify(live));
  let airs = 0, apex = 0, angles = [];
  for (let i = 0; i < 600 && airs < 3; i++) {
    const before = live, cmd = { push: i < 40 && i % 5 === 0, yaw: 0 };
    live = advance(live, cmd, [slab], STAGE_HALF);
    predicted = advance(predicted, cmd, [slab], STAGE_HALF);
    if (i === 200) predicted = JSON.parse(JSON.stringify(live));
    assert.deepEqual(live, predicted);
    if (live.monowheel.pipe && !before.monowheel.pipe) { airs++; angles.push(Math.atan2(live.x, live.z)); }
    apex = Math.max(apex, live.y - CFG.eyeHeight);
    assert.ok(Math.hypot(live.x, live.z) < STAGE_HALF, 'locked: never out over the edge');
  }
  assert.ok(airs >= 2, `${airs} airs`);
  assert.ok(apex > bowlHeight(STAGE_HALF, 0, STAGE_HALF), `over the lip (${apex})`);
  // A fresh A in the air: the held speed comes back and it flies on out.
  let p = mount(0, -4, 25, [slab], STAGE_HALF);
  for (let i = 0; i < 300 && !p.monowheel.pipe; i++) p = advance(p, { push: i < 40 && i % 5 === 0, yaw: 0 }, [slab], STAGE_HALF);
  assert.ok(p.monowheel.pipe);
  p = advance(p, { yaw: 0 }, [slab], STAGE_HALF);
  p = advance(p, { buttons: 1, yaw: 0 }, [slab], STAGE_HALF);
  assert.ok(!p.monowheel.pipe);
  for (let i = 0; i < 60; i++) p = advance(p, { yaw: 0 }, [slab], STAGE_HALF);
  assert.ok(Math.hypot(p.x, p.z) > STAGE_HALF, 'out over the edge');
});
test('holding forward brings the rider around during the air before contact', () => {
  const slab = { ...slabOf(STAGE_HALF), round: STAGE_HALF };
  let p = mount(2.2, 1.6, 0, [slab], STAGE_HALF), launch, apex, finalAir;
  const arc = (a, b) => Math.abs(((a - b + 540) % 360) - 180);
  for (let i = 0; i < 300; i++) {
    const before = p;
    p = advance(p, { fwd: 1 }, [slab], STAGE_HALF);
    if (p.monowheel.pipe) {
      launch ??= p;
      if (!apex || p.y > apex.y) apex = p;
      assert.ok(arc(before.yaw, p.yaw) < 15);
      finalAir = p;
    } else if (launch) break;
  }
  assert.ok(launch && apex && finalAir && p.onGround);
  assert.ok(arc(launch.yaw, apex.yaw) > 45);
  assert.ok(arc(finalAir.yaw, p.yaw) < 6, 'already facing the landing');
  assert.ok(launch.monowheel.slope > 0 && finalAir.monowheel.slope < 0);
});

test('push and flip cross the wire as presses; the hints show forward, tricks and the bowl', () => {
  const c = command({ seq: 1, fwd: 0, right: 0, yaw: 0, pitch: 0, push: true, flip: true });
  assert.ok(c.push && c.flip);
  assert.ok(!('push' in command({ seq: 1, fwd: 0, right: 0, yaw: 0, pitch: 0, push: 1 })));
  const p = { ...spawn(0), alive: true, bike: true, onGround: true, monowheel: { type: 'skateboard', speed: 0 } };
  assert.deepEqual(trickHints(p, 'pad'), ['[LS] forward to skate']);
  assert.deepEqual(trickHints(p, 'keys'), ['{w} forward to skate']);
  assert.deepEqual(trickHints({ ...p, onGround: false }, 'pad'), ['flick [LS]: tricks']);
  assert.deepEqual(trickHints({ ...p, onGround: false, monowheel: { ...p.monowheel, pipe: { air: 5 } } }, 'pad'), ['locked to the bowl · [A] break free']);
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

test('the air camera follows the landing tangent, takes a short arc, and holds on vertical airs', () => {
  const rider = { x: 0, z: 10, vx: 0, vz: 0, monowheel: { pipe: { out: 5, along: 0 } } };
  assert.ok(landingCameraYaw(rider, 170, .05) > 170);
  assert.ok(landingCameraYaw(rider, 170, .05) < 180);
  delete rider.monowheel.pipe;
  assert.equal(landingCameraYaw(rider, 72, .05), 72);
  rider.vz = 5;
  assert.ok(landingCameraYaw(rider, 355, .05) > 355);
});

test('the stick flicked up from the middle kicks each time, with no top but a kick that fades; kicked as fast as a foot can it holds near 80 mph', () => {
  const flicks = (ticks, every) => run(mount(), ticks, (i) => ({ fwd: i % every < every / 2 ? 1 : 0, yaw: 0 })).monowheel.speed;
  const held = run(mount(), 240, { fwd: 1, yaw: 0 }).monowheel.speed;
  const some = flicks(240, 16);
  assert.ok(some > held + 3, `flicking gains on holding (${some} against ${held})`);
  const flat = run(mount(0, 0, 0, [], 5000), 60 * 30, (i) => ({ push: i % 8 === 0, yaw: 0 }), [], 5000).monowheel.speed * 2.236936292;
  assert.ok(flat > 70 && flat < 95, `a long flat run of fast kicks is highway speed (${flat} mph)`);
});

test('the camera comes round behind the way the board goes, holds on the way up a pipe and turns to the landing on the way down', () => {
  const rolling = { x: 0, z: 0, vx: 6, vz: 0, vy: 0, onGround: true, monowheel: { speed: 6, slope: 0 } };
  let cam = { yaw: 0, pitch: 0 };
  for (let i = 0; i < 120; i++) cam = skateCamera(rolling, cam.yaw, cam.pitch, 1 / 60);
  assert.ok(Math.abs(cam.yaw - 90) < 3 && cam.pitch < -5, `behind the travel, looking a little down (${cam.yaw}, ${cam.pitch})`);
  const air = { x: 0, z: 10, vx: 0, vz: 0, vy: 5, onGround: false, monowheel: { pipe: { out: 5, along: 0 } } };
  assert.equal(skateCamera(air, 0, 0, .05).yaw, 0, 'behind the rider while rising: looking out from the bowl');
  assert.ok(skateCamera(air, 90, 0, .05).yaw < 90, 'and comes round to there from the side');
  assert.ok(skateCamera(air, 0, 0, .05).pitch > 0, 'and looks up after the rider');
  assert.ok(skateCamera({ ...air, vy: -5 }, 170, 0, .05).yaw > 170, 'turns to the landing while falling');
});

test('a bailed trick at speed is a hard landing for the room to count', () => {
  const before = { vx: 20, vy: -3, vz: 0, onGround: false };
  const next = { vx: 20, vz: 0, onGround: true, monowheel: { type: 'skateboard', speed: 20, flip: .4, flips: 0, trick: 'left' } };
  skateLand(before, next);
  assert.ok(next.landingHit?.mph > 40 && next.monowheel.bail > 0);
});
