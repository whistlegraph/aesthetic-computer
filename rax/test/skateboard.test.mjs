import assert from 'node:assert/strict';
import test from 'node:test';
import { CFG, move, spawn, STAGE_HALF, slabOf } from '../world.mjs';
import { bowlHeight } from '../skate-bowl.mjs';
import { SKATE, ollieGesture, landingCameraYaw, skateCamera, skateLand, skateSteps } from '../skateboard.mjs';
import { walkBoxes, WALK } from '../bowl-walk.mjs';
import { command } from '../net.mjs';
import { trickHints } from '../trick-hud.mjs';
import { boardSource, SKATE_PAINTING } from '../board-models.mjs';
import { parseSource, sourceFrame } from '../object-language.mjs';
import { objectSkin, skinOf, SKIN_FLOATS } from '../skin.mjs';
import { keyOf } from '../textures.mjs';
import { skateParts, poseSkateboard } from '../skateboard-model.mjs';

let seq = 0;
const advance = (p, cmd = {}, fixed = [], half = 180, boarding) =>
  move(p, { seq: ++seq, yaw: 80, pitch: 42, fwd: 0, right: 0, buttons: 0, ...cmd }, [], 0, fixed, false, null, half, boarding);
const mount = (x = 0, z = 0, yaw = 0, fixed = [], half = 180) =>
  advance({ ...spawn(0), x: 0, y: CFG.eyeHeight, z: 0, yaw: 0, pitch: 0 }, { bike: true, yaw }, fixed, half,
    ['skateboard-1', x, CFG.eyeHeight, z, yaw, -1, -1]);
test('mounting either representation points the deck and its first push along the rider’s view', () => {
  const parked = { id: 'skateboard-1', x: 0, y: CFG.eyeHeight, z: 0, yaw: 270 };
  for (const board of [parked, [parked.id, 0, parked.y, 0, parked.yaw, -1, -1]]) {
    let p = advance(spawn(0), { bike: true, yaw: 90 }, [], 180, board);
    assert.equal(p.yaw, 90);
    for (let i = 0; i < 60; i++) p = advance(p, { fwd: 1, yaw: 90 });
    assert.ok(p.x > 1 && Math.abs(p.z) < .001);
  }
});

const run = (p, n, cmd = {}, ...rest) => { for (let i = 0; i < n; i++) p = advance(p, typeof cmd === 'function' ? cmd(i, p) : cmd, ...rest); return p; };

test('held forward is a throttle to the push top (Oskiewar’s), release coasts, and older push commands still work', () => {
  let p = mount();
  assert.equal(p.monowheel.type, 'skateboard');
  const still = run(p, 60, { fwd: .2 });
  assert.equal(still.monowheel.speed, 0);
  // From a stand: 10 m/s in under half a second, the push top (less its friction) in two; the foot strokes all the while.
  const flat = mount(0, 0, 0, [], 5000), quick = run(flat, 26, { fwd: 1, yaw: 0 }, [], 5000), cruise = run(flat, 120, { fwd: 1, yaw: 0 }, [], 5000);
  assert.ok(quick.monowheel.speed > 10 && run(flat, 8, { fwd: 1, yaw: 0 }, [], 5000).monowheel.stroke > 0, `${quick.monowheel.speed}`);
  assert.ok(cruise.monowheel.speed > SKATE.pushTop - 1.5 && cruise.monowheel.speed <= SKATE.pushTop, `${cruise.monowheel.speed}`);
  assert.ok(Math.abs(run(flat, 240, { fwd: .6, yaw: 0 }, [], 5000).monowheel.speed - SKATE.pushTop * .6) < 1.5, 'the stick part way is part of the top');
  const coast = run(cruise, 120);
  assert.ok(coast.monowheel.speed < cruise.monowheel.speed && coast.monowheel.speed > 4);
  assert.equal(run(mount(), 60, { fwd: 1, duck: true }).monowheel.speed, 0);
  p = advance(p, { push: true, yaw: 0 });
  assert.ok(p.monowheel.stroke > 0 && p.monowheel.speed === 0, 'the foot is on its way down');
  p = run(p, Math.ceil((SKATE.kickAt + SKATE.contact) * SKATE.stroke * 60) + 1, { yaw: 0 });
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
test('back pushes from rest, coasts, brakes through zero and drives in either direction', () => {
  const back = run(mount(), 30, { fwd: -1 });
  assert.ok(back.z < -1 && back.vz < -10 && back.monowheel.speed < -10);
  assert.ok(!back.monowheel.braking && back.yaw === 0);
  const coast = run(back, 10);
  assert.ok(coast.z < back.z && coast.monowheel.speed > back.monowheel.speed);
  for (const sign of [-1, 1]) {
    const start = rolling(3 * sign, 0, 0, 0);
    const held = { fwd: -sign };
    const brake = advance(start, held);
    assert.ok(brake.monowheel.braking && brake.monowheel.speed * sign > 0);
    const reversed = run(brake, 60, held);
    assert.ok(reversed.monowheel.speed * sign < -4 && reversed.vz * sign < -4);
    assert.ok(!reversed.monowheel.braking);
  }
  assert.equal(run(mount(), 30, { fwd: -.2 }).monowheel.speed, 0);
  assert.equal(run(mount(), 30, { fwd: -1, duck: true }).monowheel.speed, 0);
});

test('ollies need a quick back double tap or reversal, never held braking or two forward kicks', () => {
  for (const [a, b] of [[-1, -1], [1, -1], [-1, 1], [1, 1]]) {
    const keys = ollieGesture(), stick = ollieGesture();
    assert.equal(keys.tap(a, 0), false);
    assert.equal(keys.tap(b, 250), a < 0 || b < 0);
    assert.equal(stick.sample(a, 0), false);
    assert.equal(stick.sample(a * .5, 80), false);
    assert.equal(stick.sample(a, 100), false);
    assert.equal(stick.sample(0, 130), false);
    assert.equal(stick.sample(b, 180), a < 0 || b < 0);
    assert.equal(stick.sample(b, 181), false);
  }
  const input = ollieGesture();
  assert.equal(input.sample(-1, 0), false);
  assert.equal(input.sample(1, 251), false);
  assert.equal(input.sample(-1, 300), true);
  input.reset();
  assert.equal(input.sample(-1, 320), false);
  input.reset();
  assert.equal(input.sample(-1, 340), false);
});

test('jumping off keeps the ride velocity, while an ollie carries the deck', () => {
  for (const speed of [-8, 0, 8]) {
    const p = rolling(speed, 0, 0, 0);
    const jump = { bike: true, jumpPressed: true, buttons: 1, yaw: 0 };
    const off = advance(p, jump);
    assert.ok(!off.onGround && !off.monowheel && !off.bike && off.vy > 9);
    assert.ok(Math.abs(off.vz - speed) < .01 && Math.abs(off.vx) < .01);
    const second = advance(off, { buttons: 1, jumpPressed: true, yaw: 0 });
    assert.equal(second.vy, off.vy, 'jumping off a grounded deck leaves the full second jump');
    assert.equal(second.airJump, false);
    const air = advance(p, { buttons: 1, yaw: 0 });
    assert.ok(!air.onGround && air.bike && air.monowheel && air.vy > 0);
    const bail = advance(air, jump);
    assert.ok(!bail.bike && !bail.monowheel && bail.vy < air.vy);
    assert.equal(bail.airJump, undefined, 'bailing during an ollie adds no jump');
  }
});

test('the stick tilts the board: across it leans and carves, tighter when slow; back drags the tail', () => {
  const turned = (speed) => {
    let p = rolling(speed, 0, 0, 90);
    const start = p.yaw;
    p = run(p, 12, { right: -1, yaw: 0 }); // (the camera's heading does not matter now)
    return { turn: p.yaw - start, lean: p.monowheel.lean };
  };
  const slow = turned(8), fast = turned(30), top = turned(SKATE.pushTop);
  assert.ok(slow.turn > 0 && fast.turn > 0, 'leaning left turns it left');
  assert.ok(slow.turn > fast.turn * 1.3, `the slower carve is tighter (${slow.turn} vs ${fast.turn})`);
  assert.ok(fast.lean < -.2, 'the deck leans into the carve');
  assert.ok(Math.abs(top.turn / .2 - 2.4 * 180 / Math.PI) < 8, `at the push top it turns as Oskiewar's does, 2.4 rad/s (${top.turn / .2}°/s)`);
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
  // (The lip is 3.6 m up: 14.2 m/s at the court is what it costs, so the kicks are kept up and the stick pumps.)
  const ride = (i) => ({ push: i < 90 && i % 5 === 0, fwd: i >= 90 ? 1 : 0, yaw: 0 });
  for (let i = 0; i < 900 && airs < 3; i++) {
    const before = live, cmd = ride(i);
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
  for (let i = 0; i < 300 && !p.monowheel.pipe; i++) p = advance(p, ride(i), [slab], STAGE_HALF);
  assert.ok(p.monowheel.pipe);
  p = advance(p, { yaw: 0 }, [slab], STAGE_HALF);
  p = advance(p, { buttons: 1, yaw: 0 }, [slab], STAGE_HALF);
  assert.ok(!p.monowheel.pipe);
  for (let i = 0; i < 60; i++) p = advance(p, { yaw: 0 }, [slab], STAGE_HALF);
  assert.ok(Math.hypot(p.x, p.z) > STAGE_HALF, 'out over the edge');
});
test('holding forward brings the rider around during the air before contact', () => {
  const slab = { ...slabOf(STAGE_HALF), round: STAGE_HALF };
  let p = mount(.4, -9, 0, [slab], STAGE_HALF), launch, apex, finalAir; // (a long run at the far wall, kicking: it goes up forward)
  const arc = (a, b) => Math.abs(((a - b + 540) % 360) - 180);
  for (let i = 0; i < 600; i++) {
    const before = p;
    p = advance(p, { fwd: 1, push: i % 5 === 0 }, [slab], STAGE_HALF);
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
  assert.deepEqual(trickHints(p, 'pad'), []);
  assert.deepEqual(trickHints(p, 'keys'), []);
  assert.deepEqual(trickHints({ ...p, onGround: false }, 'pad'), ['flick [LS]: tricks']);
  assert.deepEqual(trickHints({ ...p, onGround: false, monowheel: { ...p.monowheel, pipe: { air: 5 } } }, 'pad'), ['locked to the bowl · [A] break free']);
  assert.deepEqual(trickHints({ ...p, onGround: false, monowheel: { ...p.monowheel, pipe: { air: 5 } } }, 'keys'), ['locked to the bowl · {space} jump off']);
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

test('the published board and the riding meshes keep the painting on the belly and the metal on hardware', () => {
  const program = boardSource('skateboard');
  const frame = sourceFrame(parseSource(program), 0);
  const legacy = sourceFrame(parseSource(program.replace(/^.*; #surface .*$/gm, '')), 0);
  assert.deepEqual(frame.vertices, legacy.vertices);
  const graphics = [...frame.materials].filter(([, material]) => material === SKATE_PAINTING);
  assert.equal(graphics.length, 1);
  const [start, end] = frame.ranges[graphics[0][0]];
  const ink = keyOf(SKATE_PAINTING), steel = keyOf('fn:metal:64');
  assert.equal(end - start, 36);
  const offset = start / 18 * SKIN_FLOATS;
  assert.deepEqual([...objectSkin(frame).slice(offset, offset + 14)], [ink,0,0,1,0,1,1, ink,0,0,1,1,0,1]);
  const {deck, truck, frontTruck, wheel} = skateParts();
  const keys = mesh => new Set(skinOf(mesh).filter((_, i) => i % SKIN_FLOATS === 0));
  assert.deepEqual(keys(deck), new Set([-1, ink]));
  for (const mesh of [truck, frontTruck, wheel]) assert.deepEqual(keys(mesh), new Set([-1, steel]));
  for (let i = 0; i < deck.length / 18; i++) {
    if (skinOf(deck)[i * SKIN_FLOATS] !== ink) continue;
    for (const corner of [0, 6, 12]) {
      assert.ok(deck[i * 18 + corner + 1] < .002);
      assert.ok(Math.abs(deck[i * 18 + corner + 2]) <= .121);
    }
  }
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
  const flicks = (ticks, every) => run(mount(0, 0, 0, [], 5000), ticks, (i) => ({ fwd: i % every < every / 2 ? 1 : 0, yaw: 0 }), [], 5000).monowheel.speed;
  const held = run(mount(0, 0, 0, [], 5000), 600, { fwd: 1, yaw: 0 }, [], 5000).monowheel.speed;
  const some = flicks(600, 16);
  assert.ok(run(rolling(30, 0, 0, 0), 30, { fwd: 1, yaw: 0 }, [], 5000).monowheel.speed > 28, 'faster than the top already, forward takes nothing away');
  assert.ok(held <= SKATE.pushTop && some > SKATE.pushTop + 3, `holding stops at the push top, flicking goes past it (${some} against ${held})`);
  const flat = run(mount(0, 0, 0, [], 5000), 60 * 30, (i) => ({ push: i % 8 === 0, yaw: 0 }), [], 5000).monowheel.speed * 2.236936292;
  assert.ok(flat > 70 && flat < 95, `a long flat run of fast kicks is highway speed (${flat} mph)`);
});

test('the camera trails rolling travel and handles pipe snapshots without a launch velocity', () => {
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

test('the bowl camera looks into both carves and leaves a radial approach aligned', () => {
  for (const side of [-1, 1]) {
    const p = { x: 0, z: 13, vx: side * 12, vz: 0, onGround: true, monowheel: { h: 1.6, speed: 12 } };
    let cam = { yaw: 180 - side * 90, pitch: -10 };
    for (let i = 0; i < 60; i++) cam = skateCamera(p, cam.yaw, cam.pitch, 1 / 60);
    assert.ok((cam.yaw - (180 - side * 90)) * side > 10 && cam.pitch > -12 && cam.pitch < -6);
    assert.equal(skateCamera({ ...p, vx: 0, vz: 12 }, 0, -10, 1 / 60).yaw, 0);
  }
});

test('the camera follows an ollie across a four-metre gap through the landing', () => {
  const deck = (zMin, zMax) => ({ type: 'box', platform: true, xMin: -3, xMax: 3, zMin, zMax, yMin: 0, yMax: 2 });
  const decks = [deck(-20, 0), deck(4, 20)];
  let p = { ...rolling(22, 0, -.4, 0), y: 2 + CFG.eyeHeight };
  let cam = { yaw: 0, pitch: -10 }, crossed = false, descent = false;
  for (let i = 0; i < 100; i++) {
    p = advance(p, { yaw: 0, buttons: i === 0 ? 1 : 0 }, decks, 5000);
    cam = skateCamera(p, cam.yaw, cam.pitch, 1 / 60);
    assert.ok(Math.abs(cam.yaw) < .001);
    crossed ||= !p.onGround && p.z > 0 && p.z < 4;
    descent ||= !p.onGround && p.vy < -2 && cam.pitch < -15;
    if (p.onGround) break;
  }
  assert.ok(crossed && descent && p.onGround && p.z >= 4, JSON.stringify({ crossed, descent, y: p.y, z: p.z, pitch: cam.pitch }));
  assert.equal(p.y, 2 + CFG.eyeHeight);
});

test('the pipe camera turns at rider height and settles on the return heading before touchdown', () => {
  const distance = (a, b) => Math.abs(((a - b + 540) % 360) - 180);
  for (const hz of [30, 60, 144]) for (const along of [-2, 0, 2]) {
    const bearing = -5 * Math.PI / 180, launchVy = 16;
    const rider = { x: 13.5 * Math.sin(bearing), z: 13.5 * Math.cos(bearing), onGround: false,
      monowheel: { pipe: { out: 5, along, launchVy } } };
    const entry = 355 - Math.atan2(along, 5) * 180 / Math.PI;
    const landing = 175 + Math.atan2(along, 5) * 180 / Math.PI;
    let cam = { yaw: entry, pitch: 6 };
    for (let i = 0; i <= Math.round(hz * 2 * launchVy / CFG.gravity); i++) {
      rider.vy = launchVy - CFG.gravity * i / hz;
      const previous = cam;
      cam = skateCamera(rider, cam.yaw, cam.pitch, 1 / hz);
      assert.ok(distance(cam.yaw, previous.yaw) <= 360 / hz + 1e-6);
      if (i === Math.round(hz * launchVy / CFG.gravity)) {
        assert.ok(distance(cam.yaw, landing) < 65 && cam.pitch > 8 && cam.pitch < 18, 'looking up at the apex');
      }
      if (i === Math.round(hz * 1.5 * launchVy / CFG.gravity)) {
        assert.ok(distance(cam.yaw, landing) < 8 && cam.pitch >= -7 && cam.pitch < 0, 'shallow look down the return');
      }
    }
  }
});

test('a bailed trick at speed is a hard landing for the room to count', () => {
  const before = { vx: 20, vy: -3, vz: 0, onGround: false };
  const next = { vx: 20, vz: 0, onGround: true, monowheel: { type: 'skateboard', speed: 20, flip: .4, flips: 0, trick: 'left' } };
  skateLand(before, next);
  assert.ok(next.landingHit?.mph > 40 && next.monowheel.bail > 0);
});

// ⚖️ The physics, in numbers (2026-12-06, @jeffrey: "i want awesome excellent skate physics! / as good as our bullets").
const MPH = 2.236936292, G = CFG.gravity, H = STAGE_HALF;
const bowl = [{ ...slabOf(H), round: H, shaftInset: .6 }], roof = [...bowl, ...walkBoxes()];
const surface = (r) => bowlHeight(r, 0, H), feet = (p) => p.y - CFG.eyeHeight, out = (p) => Math.hypot(p.x, p.z);
// A board already rolling at `v` along `yaw`, its wheels on whatever is under (x, z), or `up` over it.
const rolling = (v, x, z, yaw, fixed = [], half = 5000, up = 0) => {
  const p = mount(x, z, yaw, fixed, half), a = yaw * Math.PI / 180, ground = fixed.length ? bowlHeight(x, z, H) : 0;
  return { ...p, y: ground + up + CFG.eyeHeight, onGround: !up, vx: Math.sin(a) * v, vz: Math.cos(a) * v, monowheel: { ...p.monowheel, speed: v } };
};
const ride = (p, n, cmd, fixed, half, each) => { for (let i = 0; i < n; i++) { const was = p; p = advance(p, { yaw: 0, ...(typeof cmd === 'function' ? cmd(i, p) : cmd) }, fixed, half); if (each?.(p, was, i)) break; } return p; };
// (The trade of speed for height, in numbers: with the rider's own pump left out.)
const coasting = (t) => { SKATE.auto = false; t.after(() => { SKATE.auto = true; }); };
const wall = (thick = 1) => [{ type: 'box', xMin: -500, xMax: 500, yMin: 0, yMax: 4, zMin: 10, zMax: 10 + thick }];

test('the bank trades speed for height and gives it back: v²/2g up, √(2gh) down, nothing made', (t) => {
  coasting(t);
  assert.equal(SKATE.gravity, G, 'the bank has the gravity the air has');
  // Up: from the foot of the bank at 11 m/s it should stop 2.16 m up (11² / 56), a little less for the friction.
  let top = 0, back = 0;
  ride(rolling(11, 0, 10.2, 0, bowl, H), 300, {}, bowl, H, (p) => { top = Math.max(top, feet(p)); if (p.z < 10.2 && p.monowheel.speed < 0) { back = -p.monowheel.speed; return true; } });
  assert.ok(top > 2.16 * .95 && top <= 2.16, `11 m/s climbs ${top.toFixed(2)} m of 2.16`);
  assert.ok(back > 11 * .95 && back < 11, `and rolls back down fakie at ${back.toFixed(2)} of 11 m/s`);
  // Down: let go at rest 2.47 m up the bank, it is at the court at √(2 × 28 × 2.47) = 11.76 m/s.
  const high = surface(13.2);
  let court = 0, far = 0, most = 0, start = { ...rolling(0, 0, 13.2, 180, bowl, H) };
  ride(start, 60 * 20, {}, bowl, H, (p, was) => {
    if (!court && out(p) < 10.3) court = Math.abs(p.monowheel.speed);
    if (p.z < 0) far = Math.max(far, feet(p));
    most = Math.max(most, feet(p));
  });
  assert.ok(Math.abs(high - 2.47) < .01);
  assert.ok(court > 11.76 * .97 && court <= 11.76, `dropped in from 2.47 m: ${court.toFixed(2)} of 11.76 m/s at the court`);
  // Across 20.6 m of court at about 11 m/s the friction (0.1 + 0.06 v) takes about 1.4 m/s: the far wall is climbed to three quarters.
  assert.ok(far > high * .68 && far < high * .85, `the far wall to ${far.toFixed(2)} of ${high.toFixed(2)} m`);
  assert.ok(most <= high + 1e-6, 'twenty seconds of rolling never took it higher than it was let go');
});

test('the stick forward through a transition pumps: about a metre more of wall each visit, and a pumped board holds a speed', (t) => {
  const peaks = [];
  let side = 1, peak = 0;
  // (The pump alone: forward across the court is the throttle as well, and goes over the lip.)
  const pushTop = SKATE.pushTop;
  t.after(() => { SKATE.pushTop = pushTop; });
  SKATE.pushTop = 0;
  coasting(t);
  ride(rolling(0, 0, 12.5, 180, bowl, H), 900, { fwd: 1 }, bowl, H, (p) => {
    if (Math.sign(p.z) === side) peak = Math.max(peak, feet(p));
    else if (Math.abs(p.z) > 10.3) { peaks.push(peak); side = Math.sign(p.z); peak = 0; }
    return peaks.length > 3;
  });
  assert.ok(Math.abs(peaks[0] - surface(12.5)) < .01);
  for (let k = 1; k < 4; k++) assert.ok(peaks[k] - peaks[k - 1] > .4 && peaks[k] - peaks[k - 1] < 1.3, `visit ${k}: ${peaks.map(n => n.toFixed(2))}`);
  SKATE.pushTop = pushTop;
  let thrown = 0;
  ride(rolling(0, 0, 12.5, 180, bowl, H), 300, { fwd: 1 }, bowl, H, (p) => { thrown = Math.max(thrown, feet(p)); });
  assert.ok(thrown > surface(H) + 1, `with the throttle, forward held throws it over the lip (${thrown.toFixed(2)} m)`);
  // No stick, and no pump of the rider's own: nothing is added.
  let coast = 0;
  ride(rolling(0, 0, 12.5, 180, bowl, H), 900, {}, bowl, H, (p) => { coast = Math.max(coast, p.z < 0 ? feet(p) : 0); });
  assert.ok(coast < surface(12.5));
});

test('let go in the bowl the board pumps itself: up to a metre and a half over the coping, there it stays, and the stick back stops it', (t) => {
  // Dropped in from 1.2 m up the bank, nothing held: each wall is higher than the last, till it is in the air over the lip.
  const tops = [];
  let side = 1, top = 0, p = rolling(0, 0, 12.5, 180, bowl, H);
  p = ride(p, 60 * 60, {}, bowl, H, (n) => {
    if (Math.sign(n.z) === side) top = Math.max(top, feet(n));
    else if (Math.abs(n.z) > 10.3) { tops.push(top); side = Math.sign(n.z); top = 0; }
  });
  const lip = surface(H);
  assert.ok(tops[3] > tops[0] + 1.2, `it climbs with nothing held (${tops.slice(0, 6).map(n => n.toFixed(2))})`);
  const last = tops.slice(-6);
  assert.ok(Math.min(...last) > lip + .4 && Math.max(...last) < lip + SKATE.autoAir + .8, `and holds its air over the ${lip.toFixed(2)} m lip (${last.map(n => n.toFixed(2))})`);
  assert.ok(tops.findIndex(n => n > lip) < 14, `in a dozen walls (${tops.findIndex(n => n > lip)})`);
  // The stick back: a brake, and no pump.
  let low = 0;
  ride(rolling(0, 0, 12.5, 180, bowl, H), 600, { fwd: -1 }, bowl, H, (n) => { low = Math.max(low, n.z < 0 ? feet(n) : 0); });
  assert.ok(low < surface(12.5));
});

test('the lip costs 14.2 m/s at the court; over it the air is what is left, v²/2g, and the speed comes back', (t) => {
  coasting(t);
  const air = (v, yaw = 0) => {
    let apex = 0, airs = 0, back = 0, hit = null;
    ride(rolling(v, 0, 10.2, yaw, roof, H), 400, {}, roof, H, (p, was) => {
      apex = Math.max(apex, feet(p)); hit ||= p.landingHit ?? null;
      if (p.monowheel.pipe && !was.monowheel.pipe) airs++;
      if (airs && !p.monowheel.pipe && out(p) < 10.2) { back = Math.abs(p.monowheel.speed); return true; }
    });
    return { apex, airs, back, hit };
  };
  assert.equal(air(13).airs, 0, '13 m/s does not make the lip');
  assert.ok(air(13).apex < 3.3);
  for (const [v, yaw] of [[16, 0], [18, 0], [18, 35], [22, 0]]) {
    const a = air(v, yaw), ideal = v * v / (2 * G);
    assert.equal(a.airs, 1);
    assert.ok(a.apex > ideal - .6 && a.apex <= ideal, `${v} m/s at ${yaw}°: apex ${a.apex.toFixed(2)} of ${ideal.toFixed(2)} m`);
    assert.ok(a.back > v * .96 && a.back <= v, `and back at the court with ${a.back.toFixed(2)} of ${v} m/s`);
    assert.equal(a.hit, null, 'a pipe landed is clean');
  }
  // The air has a top: 20 m/s upward at the lip, 7.1 m over it.
  const big = air(40);
  assert.ok(Math.abs(big.apex - (surface(H * .965) + SKATE.air ** 2 / (2 * G))) < .2, `capped at ${big.apex.toFixed(2)} m`);
});

test('gravity bends a line across the bank down the fall line; a board stopped side-on on it swings its nose down and rolls', (t) => {
  coasting(t);
  let low = 99;
  const p = ride(rolling(0, 0, 12.5, 90, bowl, H), 180, {}, bowl, H, (q) => { low = Math.min(low, out(q)); });
  assert.ok(low < 10.3, `side-on at 12.5 m it is down on the court within three seconds (${low.toFixed(2)})`);
  // A diagonal run at the wall, no stick: up, round and down again by itself.
  let high = 0, turned = 0;
  const q = ride(rolling(10, 0, 9, 55, bowl, H), 150, {}, bowl, H, (n, was) => { high = Math.max(high, feet(n)); turned += Math.abs(((n.yaw - was.yaw + 540) % 360) - 180); return high > .5 && out(n) < 10.3; });
  assert.ok(high > .8 && high < 1.79, `10 m/s climbs ${high.toFixed(2)} m (under 10²/56 = 1.79)`);
  assert.ok(out(q) < 10.3 && turned > 40, `and is carried round ${turned.toFixed(0)}° back to the court`);
  // The court is flat: nothing turns there.
  assert.equal(ride(rolling(8, 0, 0, 30, bowl, H), 30, { yaw: 30 }, bowl, H).yaw, 30);
});

test('at 100 mph nothing is passed through: the step is taken in parts no longer than .3 m', () => {
  assert.equal(skateSteps({ vx: 0, vz: 17, monowheel: { speed: 17 } }), 1);
  assert.equal(skateSteps({ vx: 0, vz: 30, monowheel: { speed: 30 } }), 2);
  assert.equal(skateSteps({ vx: 0, vz: 45, monowheel: { speed: 45 } }), 3);
  for (const thick of [.09, .3]) for (const v of [30, 45]) for (let k = 0; k < 40; k++) {
    const p = ride(rolling(v, 0, -k * .019, 0, wall(thick)), 60, {}, wall(thick), 5000);
    assert.ok(p.z < 10, `a ${thick} m wall at ${v} m/s from ${k}: z ${p.z.toFixed(2)}`);
  }
  // The walkway's rail, from the deck, straight at it.
  for (let k = 0; k < 20; k++) {
    const p = ride({ ...rolling(45, 0, 14.1 + k * .04, 0, roof, H), y: WALK.y + CFG.eyeHeight }, 30, {}, roof, H);
    assert.ok(out(p) < WALK.railAt && Math.abs(feet(p) - WALK.y) < 1e-6);
  }
});

test('a wall takes what was going into it, and that is what the rider takes; the rest rolls on along the wall', () => {
  const meet = (v, off) => {
    let hit = null, first = null;
    const p = ride(rolling(v, 0, 8, 90 - off, wall()), 240, { yaw: 90 - off }, wall(), 5000, (q) => { if (q.landingHit) hit ||= q.landingHit.mph; if (q.z > 9.59) first ||= q; });
    return { hit, first, p };
  };
  // Head-on at 20 m/s (44.7 mph): all of it.
  let m = meet(20, 90);
  assert.ok(Math.abs(m.hit - 20 * MPH) < 1.5 && m.first.monowheel.speed === 0 && m.first.monowheel.bail > 0, `head-on ${m.hit}`);
  // 30° off the wall at 40 m/s: 40 sin 30° = 20 m/s into it (44.7 mph), 40 cos 30° = 34.6 m/s left, now along the wall.
  m = meet(40, 30);
  assert.ok(Math.abs(m.hit - 20 * MPH) < 3, `the glance ${m.hit.toFixed(1)} mph`);
  assert.ok(Math.abs(m.first.monowheel.speed - 34.6) < 1 && Math.abs(m.first.yaw - 90) < .01, `${m.first.monowheel.speed.toFixed(1)} m/s along it`);
  // 10° off at 20 m/s: 3.5 m/s into it is a scrape. No slam, no bail, 19.7 m/s kept.
  m = meet(20, 10);
  assert.equal(m.hit, null);
  assert.ok(!m.first.monowheel.bail && m.first.monowheel.speed > 18.8 && m.first.monowheel.speed < 19.7, `${m.first.monowheel.speed}`);
  // Under 28 mph nothing is hurt (landing.mjs): 10 m/s head-on is 22 mph, a bail and no more.
  m = meet(10, 90);
  assert.ok(m.hit < 28 && m.first.monowheel.bail > 0);
});

test('landing: square to the travel it rolls on, backward it is fakie, sideways or flat from a height it is a bail by its speed', () => {
  const land = (v, turn, up = .3, fixed = [], half = 5000, x = 0, z = 0, yaw = 0) => {
    let p = rolling(v, x, z, yaw, fixed, half, up), hit = null;
    p = { ...p, yaw: (yaw + turn + 360) % 360 };
    p = ride(p, 240, (i, q) => ({ yaw: q.yaw }), fixed, half, (q) => { hit ||= q.landingHit?.mph ?? null; return q.onGround; });
    return { speed: p.monowheel.speed, bail: !!p.monowheel.bail, hit, p };
  };
  let l = land(20, 0);
  assert.ok(!l.bail && l.hit === null && Math.abs(l.speed - 20) < .2);
  l = land(20, 15); // 20 sin 15° = 5.2 m/s across, inside the 20° it is allowed: 20 cos 15° = 19.3 kept
  assert.ok(!l.bail && Math.abs(l.speed - 19.3) < .2, `15° off: ${l.speed}`);
  l = land(20, 180);
  assert.ok(!l.bail && l.hit === null && Math.abs(l.speed + 20) < .2, `reverted, it rolls on fakie (${l.speed})`);
  assert.ok(land(20, 180).p.vz > 19, 'the way it was going');
  l = land(20, 90); // all 20 m/s across the wheels: 44.7 mph
  assert.ok(l.bail && Math.abs(l.hit - 20 * MPH) < 1 && Math.abs(l.speed) < 1, `sideways at 20 m/s: ${l.hit}`);
  l = land(30, 45); // 30 sin 45° = 21.2 m/s across: 47 mph
  assert.ok(l.bail && Math.abs(l.hit - 21.2 * MPH) < 1.5);
  l = land(5, 40); // slow, it is a pivot: 5 sin 40° = 3.2 m/s is under what the wheels catch
  assert.ok(!l.bail && l.hit === null);
  // Flat ground from a height: √(2 × 28 × h) straight into it. 2 m is 10.6 m/s, ridden out; 5 m is 16.7 m/s (37 mph), a bail.
  l = land(8, 0, 2);
  assert.ok(!l.bail && l.hit === null && Math.abs(l.speed - 8) < .1);
  l = land(8, 0, 5);
  assert.ok(l.bail && Math.abs(l.hit - Math.sqrt(2 * G * 5) * MPH) < 1.5, `5 m to flat: ${l.hit}`);
  // The same 5 m on to the bank, nose down it: the wall takes the fall along itself. No bail, and most of the 16.7 m/s is kept.
  l = land(0, 0, 5, bowl, H, 0, 12.8, 180);
  assert.ok(!l.bail && l.hit === null && l.speed > 16.7 * .8 && l.speed < 16.7, `5 m on to the transition: ${l.speed}`);
  l = land(0, 0, 5, bowl, H, 0, 12.8, 0);
  assert.ok(!l.bail && l.speed < -16.7 * .8, 'tail first down it: fakie');
  l = land(0, 0, 5, bowl, H, 0, 12.8, 90);
  assert.ok(l.bail && l.hit > 28, `side-on to the wall: ${l.hit}`);
});

test('a kick goes in while the foot is down (five steps, not one); a crouch winds the ollie up; back and across is a powerslide; past 56 mph it wobbles unless tucked', () => {
  let p = advance(mount(), { push: true, yaw: 0 }), steps = [];
  for (let i = 0; i < 16; i++) { const was = p.monowheel.speed; p = advance(p, { yaw: 0 }); if (p.monowheel.speed > was) steps.push(p.monowheel.speed - was); }
  assert.ok(steps.length >= 4 && steps.length <= 6 && Math.max(...steps) < .55, `${steps.map(n => n.toFixed(2))}`);
  assert.ok(Math.abs(p.monowheel.speed - SKATE.kick) < .1);
  // The ollie: 7 m/s, and up to 1.6 more for .4 s of crouch. Heights are v² / 56.
  const peak = (ticks) => {
    let q = ride(rolling(6, 0, 0, 0), ticks, { duck: true }, [], 5000), top = 0;
    q = advance(q, { buttons: 1, duck: ticks > 0, yaw: 0 }, [], 5000);
    ride(q, 120, {}, [], 5000, (n) => { top = Math.max(top, feet(n)); return n.onGround; });
    return top;
  };
  const none = peak(0), tap = peak(5), full = peak(40);
  assert.ok(Math.abs(none - 49 / 56) < .08 && Math.abs(full - 8.6 ** 2 / 56) < .1, `${none.toFixed(2)} and ${full.toFixed(2)} m`);
  assert.ok(tap > none + .05 && tap < full - .15, `a tap of B is between (${tap.toFixed(2)})`);
  // Stopping from 15 m/s for one second: the tail dragged is 5 m/s², side-on 14 (and the friction's 1).
  const drag = ride(rolling(15, 0, 0, 0), 60, { fwd: -1 }, [], 5000), slid = ride(rolling(15, 0, 0, 0), 60, { fwd: -1, right: 1 }, [], 5000);
  assert.ok(Math.abs(drag.monowheel.speed - 9.2) < .5 && Math.abs(slid.monowheel.speed - .4) < .6, `${drag.monowheel.speed} and ${slid.monowheel.speed}`);
  assert.equal(ride(rolling(15, 0, 0, 0), 40, { fwd: -1, right: 1 }, [], 5000).yaw, 0, 'side-on it goes on the way it was going');
  assert.equal(advance(rolling(15, 0, 0, 0), { fwd: -1, right: 1, yaw: 0 }, [], 5000).monowheel.slide, 1);
  // Wobble: none at 20 m/s; at 35 m/s (78 mph) the nose swings about .7° each way; tucked, not at all.
  const swing = (v, duck) => { let lo = 0, hi = 0; ride(rolling(v, 0, 0, 0), 60, { duck }, [], 5000, (n) => { const y = ((n.yaw + 540) % 360) - 180; lo = Math.min(lo, y); hi = Math.max(hi, y); }); return hi - lo; };
  assert.equal(swing(20, false), 0);
  assert.equal(swing(35, true), 0);
  assert.ok(swing(35, false) > .8 && swing(35, false) < 2.2, `${swing(35, false)}° end to end`);
  assert.ok(swing(45, false) > swing(35, false) * 1.5);
});

test('the same ride on both peers, at speed, through the walkway and a restored snapshot', () => {
  let live = mount(0, -4, 25, roof, H), twin = JSON.parse(JSON.stringify(live)), fastest = 0, parts = 0;
  for (let i = 0; i < 1500; i++) {
    const cmd = { seq: i, push: i % 5 === 0, fwd: i % 400 < 385 ? 1 : -1, right: Math.sin(i / 37) > .6 ? 1 : Math.sin(i / 53) < -.7 ? -1 : 0,
      buttons: i % 140 === 139 || i % 333 === 5 ? 1 : 0, duck: i % 200 > 170, yaw: 0 };
    parts = Math.max(parts, skateSteps(live));
    live = advance(live, cmd, roof, H); twin = advance(twin, cmd, roof, H);
    if (i % 97 === 0) twin = JSON.parse(JSON.stringify(live));
    assert.deepEqual(live, twin);
    for (const k of ['x', 'y', 'z', 'vx', 'vy', 'vz', 'yaw']) assert.ok(Number.isFinite(live[k]), `${k} at ${i}`);
    assert.ok(Number.isFinite(live.monowheel?.speed ?? 0));
    fastest = Math.max(fastest, Math.abs(live.monowheel?.speed || 0));
    if (!live.bike) break;
  }
  assert.ok(fastest > 18 && parts > 1, `it got fast enough to be stepped in parts (${fastest.toFixed(1)} m/s)`);
});

test('the board lies on the bank: turned over to the ground across it, its middle out along the normal, the feet with it', async () => {
  const { poseSkateboard, deckSpot, surfaceBank, DECK_UP } = await import('../skateboard-model.mjs');
  const drawn = (bank, slope = 0, tip = 0) => { const at = []; poseSkateboard((mesh, x, y, z) => at.push([x, y, z]), 0, 0, 0, 0, slope, { type: 'skateboard' }, bank, tip); return at; };
  const flat = drawn(0);
  assert.deepEqual(flat[0].map((v) => +v.toFixed(6)), [0, DECK_UP, 0], 'on the flat it is as it was');
  assert.equal(surfaceBank(0, 0), 0);
  const grade = 1.2, bank = surfaceBank(0, grade), wall = drawn(bank); // (the ground rises to the board's +x)
  assert.ok(Math.abs(bank - Math.atan(grade)) < 1e-9, 'across a bank and level along it, it is turned over by the bank');
  assert.ok(wall[0][0] < -.05 && wall[0][1] < DECK_UP, 'its middle is out from the wall, not straight up');
  const wheels = wall.filter((_, k) => ![0, 1, 4].includes(k)); // (deck, then per truck: truck, wheel -x, wheel +x)
  for (const [x, y] of wheels) assert.ok(Math.abs(y - x * grade - Math.hypot(1, grade) * flat[2][1]) < 1e-6, 'every wheel is as far off the bank as off the flat');
  const foot = deckSpot(0, 0, 0, 0, 0, bank, 0, 0, .2, .19);
  assert.ok(foot[0] < -.1 && Math.abs(foot[2] - .19) < 1e-9, 'a foot stands out from the wall with it');
  const up = deckSpot(0, 0, 0, 0, .8, 0, 0, 0, 0, .19), down = deckSpot(0, 0, 0, 0, .8, 0, 0, 0, 0, -.19);
  assert.ok(up[1] > .1 && down[1] < -.1, 'nose up a slope, the front foot is the higher');
  const tipped = drawn(0, 0, .2), y = (k) => tipped[k][1];
  assert.ok(Math.abs(y(2) - flat[2][1]) < .01 && y(5) > flat[5][1] + .05, 'weight back: the tail wheels stay down and the nose lifts');
});

test('walk or run onto a free skateboard, keeping momentum and clearing it after dismount', async () => {
  const { steppedOn, clearOfBoards, boardable, mountTarget } = await import('../bike.mjs');
  const row = ['skateboard-1', 2, CFG.eyeHeight, 3, 0, -1, -1];
  const runner = { ...spawn(0), x: 2.2, z: 2.8, y: CFG.eyeHeight, vx: 0, vz: 4, onGround: true };
  assert.equal(steppedOn([row], runner), row);
  const walking = { ...runner, vz: 1 };
  assert.equal(steppedOn([row], walking), row);
  assert.equal(steppedOn([row], { ...runner, vz: 0 }), null);
  assert.equal(boardable([row], walking), null, 'no manual ride action');
  const parked = { id: row[0], x: row[1], y: row[2], z: row[3], rider: -1, lidAt: 5 };
  assert.equal(mountTarget([parked], walking, null, 64), null);
  assert.equal(mountTarget([parked], walking, null, 65), parked);
  assert.equal(mountTarget([parked], { ...walking, x: 3 }, null, 65), null);
  assert.equal(mountTarget([row], walking), row);
  assert.equal(mountTarget([row], walking, () => false), null);
  assert.equal(steppedOn([row], { ...runner, onGround: false }), null);
  assert.equal(steppedOn([row], { ...runner, x: 3.2 }), null, 'beside it is not on it');
  assert.equal(steppedOn([['skateboard-1', 2, CFG.eyeHeight, 3, 0, -1, 12]], runner), null, 'one just let go is left');
  assert.equal(steppedOn([['skateboard-1', 2, CFG.eyeHeight, 3, 0, 1, -1]], runner), null, 'nor one that is ridden');
  assert.equal(steppedOn([['monowheel-1', 2, CFG.eyeHeight, 3, 0, -1, -1]], runner), null, 'only a skateboard');
  assert.equal(clearOfBoards([row], runner), false);
  assert.equal(clearOfBoards([row], { ...runner, x: 4 }), true);
  const on = move(runner, { seq: 1, yaw: 0, pitch: 0, fwd: 1, right: 0, buttons: 0, bike: true }, [], 0, [slabOf(STAGE_HALF)], false, null, STAGE_HALF, row);
  assert.equal(on.monowheel?.type, 'skateboard');
  assert.ok(Math.abs(on.monowheel.speed - 4) < 1e-9, 'it keeps the run');
});

test('standing kickturns load and release the tail and swing the nose about the rear axle', () => {
  for (const side of [-1, 1]) {
    let p = mount(), peak = 0;
    const loads = [];
    for (let i = 0; i < 29; i++) {
      p = advance(p, {right:side});
      loads.push(p.monowheel.tailLoad);
      peak = Math.max(peak, p.monowheel.tailLoad);
      const heading = p.yaw * Math.PI / 180;
      assert.ok(Math.hypot(p.x - SKATE.axle*Math.sin(heading), p.z + SKATE.axle*(1-Math.cos(heading))) < .035);
    }
    assert.ok(peak > .95 && loads[0] < .03 && loads.at(-1) < .03);
    assert.ok(side * ((p.yaw + 540) % 360 - 180) < -55);
    assert.equal(p.monowheel.speed, 0);
    const released = advance(p, {});
    assert.equal(released.yaw, p.yaw);
    assert.equal(released.monowheel.tailLoad, undefined);
  }
});
