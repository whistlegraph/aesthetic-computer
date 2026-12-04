import test from 'node:test';
import assert from 'node:assert/strict';
import { BalloonDispenser, BALLOON_NOZZLE, balloonRadii, rayBalloon } from '../balloons.mjs';
import { Match } from '../match.mjs';
import { HZ, CFG, STAGE, eyeHeightOf, halfOf, slabOf, spawn } from '../world.mjs';

function rig(weather = { wind: 1, from: 270 }) {
  const dispenser = new BalloonDispenser(),
    seats = [],
    events = [];
  let tick = 0;
  function advance(n) {
    for (let i = 0; i < n; i++) {
      tick++;
      dispenser.step(
        tick,
        seats,
        weather,
        (type, fields) => events.push({ type, ...fields }),
        tick / HZ,
      );
    }
  }
  return { dispenser, seats, events, advance };
}

test('a tether pays out from the nozzle and snips exactly once before a new balloon grows', () => {
  const { dispenser, advance, events } = rig();
  advance(180);
  const first = dispenser.balls[0],
    r = first.r;
  advance(175);
  assert(first.tethered && first.r >= r);
  assert(
    Math.abs(
      Math.hypot(first.x, first.y - first.r - BALLOON_NOZZLE.y, first.z - BALLOON_NOZZLE.z) - 2.8,
    ) < 0.03,
  );
  const rope = dispenser.snapshot()[0].rope;
  assert.deepEqual(rope.at(-1), Object.values(BALLOON_NOZZLE));
  for (let i = 1; i < rope.length; i++)
    assert(Math.hypot(...rope[i].map((v, k) => v - rope[i - 1][k])) < 0.38);
  advance(120);
  assert.equal(events.filter((e) => e.type === 'ballooncut' && e.balloon === first.id).length, 1);
  assert(!first.tethered);
  assert.equal(dispenser.balls.length, 2);
  assert(dispenser.balls[1].tethered && dispenser.balls[1].r < first.r);
  assert(first.rope.at(-1).y > BALLOON_NOZZLE.y + 1);
});

test('the same wind replays identically; reversing wind reverses the drift', () => {
  const west = rig({ wind: 7, from: 270 }),
    repeat = rig({ wind: 7, from: 270 }),
    east = rig({ wind: 7, from: 90 });
  for (const r of [west, repeat, east]) r.advance(510);
  assert.deepEqual(west.dispenser.snapshot(), repeat.dispenser.snapshot());
  assert(west.dispenser.balls[0].x > 4 && east.dispenser.balls[0].x < -4);
  for (let i = 0; i < 50; i++) {
    west.advance(90);
    assert(west.dispenser.balls.length <= 5);
    assert(west.dispenser.snapshot().every((b) => b.rope.flat().every(Number.isFinite)));
  }
});

test('a rider can jump to the string, climb both ways, vault to its crown and hop off', () => {
  const { dispenser, seats, advance } = rig();
  advance(300);
  const b = dispenser.balls[0],
    knot = b.rope[5];
  const p = { ...spawn(0), x: knot.x, y: knot.y - 0.15, z: knot.z };
  const s = { player: p };
  seats.push(s);
  const input = (buttons, fwd = 0, right = 0) =>
    dispenser.control(s, p, { buttons, fwd, right, yaw: 0, pitch: 0 }, true);
  assert(input(1));
  assert.equal(p.balloon, b.id);
  const initialGrip = p.balloonGrip;
  for (let i = 0; i < 12; i++) {
    input(0, -1);
    advance(1);
  }
  assert(p.balloonGrip > initialGrip);
  for (let i = 0; i < 90; i++) {
    input(0, 1, 0.4);
    advance(1);
  }
  assert(p.balloonGrip <= 1);
  input(1);
  assert.equal(p.balloonGrip, 0);
  assert(p.balloonVault);
  for (let i = 0; i < 32; i++) {
    input(0);
    advance(1);
  }
  assert(p.onGround && Math.abs(p.y - (b.y + balloonRadii(b).vertical + CFG.eyeHeight)) < 0.001);
  input(1);
  assert.equal(p.balloon, undefined);
  assert(p.vy > b.vy);
});

test('riders load the envelope, body contact pushes it and a pop releases every rider', () => {
  const bare = rig(),
    loaded = rig();
  bare.advance(365);
  loaded.advance(365);
  const b = loaded.dispenser.balls[0];
  for (let i = 0; i < 2; i++)
    loaded.seats.push({ player: { ...spawn(i), balloon: b.id, balloonGrip: 4 } });
  bare.advance(48);
  loaded.advance(48);
  assert(bare.dispenser.balls[0].y > b.y + 0.7);
  const before = b.vx;
  loaded.seats.push({ player: { ...spawn(2), x: b.x - 0.3, y: b.y + 0.3, z: b.z } });
  loaded.advance(1);
  assert(b.vx > before + 0.12);
  loaded.dispenser.pop(
    b,
    loaded.seats,
    420,
    (type, fields) => loaded.events.push({ type, ...fields }),
    2,
  );
  assert(loaded.seats.every((s) => !s.player.balloon && !s.player.balloonGrip));
  const pop = loaded.events.at(-1);
  assert.equal(pop.attacker, 2);
  assert.equal(pop.balloon, b.id);
});

test('swept contact uses the curved envelope including grazing, inside and bounded rays', () => {
  const b = { x: 0, y: 0, z: 0, r: 1 },
    forward = { x: 0, y: 0, z: 1 };
  assert.equal(rayBalloon({ x: 0, y: 0, z: -4 }, forward, b, 4), 3);
  assert.equal(rayBalloon({ x: 1, y: 0, z: -4 }, forward, b, 4), 4);
  assert.equal(rayBalloon({ x: 0, y: 0, z: -4 }, forward, b, 2), Infinity);
  assert.equal(rayBalloon({ x: 0.9, y: 0.9, z: -4 }, forward, b, 5), Infinity);
  assert.equal(rayBalloon({ x: 0, y: 0, z: 0 }, forward, b, 5), 0);
});

test('two rounds in the same tick can pop the same balloon only once; the next id starts small', () => {
  const m = new Match();
  m.now = () => m.tick / HZ * 1000;
  m.half = halfOf(STAGE);
  m.slab = slabOf(m.half);
  m.balloons = new BalloonDispenser();
  for (let i = 0; i < 180; i++) m.step();
  const b = m.balloons.balls[0];
  for (let i = 0; i < 2; i++)
    m.bullets.push({
      x: b.x,
      y: b.y,
      z: b.z - b.r - 0.1,
      vx: 0,
      vy: 0,
      vz: 50,
      owner: 0,
      id: i + 1,
      born: m.tick,
      safeUntil: m.tick + 10,
      bounces: 0,
    });
  m.step();
  assert.equal(m.snapshot().balloons.length, 0);
  assert.equal(m.events.filter((e) => e.type === 'balloonpop').length, 1);
  for (let i = 0; i < HZ / 2; i++) m.step();
  assert.equal(m.balloons.balls.length, 1);
  assert(m.balloons.balls[0].id > b.id && m.balloons.balls[0].r < 0.3);
});

test('crouch plus backward descends from the crown to the rope', () => {
  const { dispenser, seats, advance } = rig();
  advance(370);
  const b = dispenser.balls[0];
  const s = { player: { ...spawn(0), balloon: b.id, balloonGrip: 0 } };
  seats.push(s);
  advance(1);
  const crown = s.player.y;
  dispenser.control(s, s.player, { buttons: 2, fwd: -1, right: 0 }, true);
  assert(s.player.balloonGrip > 0);
  for (let t = 0; t < 50; t++) {
    dispenser.control(s, s.player, { buttons: 0, fwd: -1, right: 0 }, true);
    advance(1);
  }
  assert(s.player.balloonGrip > 1 && s.player.y < crown);
});

test('free envelopes give each other equal and opposite lateral impulses', () => {
  const { dispenser, advance } = rig({ wind: 0 });
  advance(550);
  const [a, b] = dispenser.balls;
  for (const ball of [a, b])
    Object.assign(ball, { born: 1, r: 1.05, tethered: false, y: 8, z: 0, vy: 0, vz: 0 });
  Object.assign(a, { x: -0.8, vx: 1 });
  Object.assign(b, { x: 0.8, vx: -1 });
  advance(1);
  assert(a.vx < 0 && b.vx > 0);
  assert(Math.abs(a.vx + b.vx) < 0.02);
  assert(b.x - a.x >= 2.1);
});

test('a winged crouching rider lands on the curved crown, presses it down, and springs away', () => {
  const { dispenser, seats, advance } = rig({ wind: 0 });
  advance(700);
  const b = dispenser.balls[0], startY = b.y, dx = b.r * 0.45;
  const p = { ...spawn(0), wings: 3, flaps: 3, glide: true, crouchT: 1, vy: -6, x: b.x + dx, z: b.z };
  p.y = b.y + b.r * Math.sqrt(1 - (dx / b.r) ** 2) + eyeHeightOf(p);
  const s = { player: p };
  seats.push(s);
  advance(1);
  assert.equal(p.balloon, b.id);
  assert.equal(p.balloonGrip, 0);
  assert.equal(p.flaps, undefined);
  assert.equal(p.glide, undefined);
  assert.equal(p.wings, 3);
  assert(Math.abs(p.x - b.x - dx) < 0.03);
  advance(68);
  assert(b.y < startY - 0.45, 'the centre descends under one rider');
  assert(b.squash > 0.10);
  const standing = b.squash;
  dispenser.control(s, p, { buttons: 2 }, true);
  advance(32);
  const { horizontal, vertical } = balloonRadii(b);
  assert.equal(p.balloonGrip, 0);
  assert(p.crouchT > 0.99 && b.squash > standing + 0.12);
  assert(Math.abs((p.y - eyeHeightOf(p) - b.y) / vertical - Math.sqrt(1 - ((p.x - b.x) / horizontal) ** 2 - ((p.z - b.z) / horizontal) ** 2)) < 0.001);
  assert(Math.abs(b.rope[0].y - b.y + vertical) < 0.001);
  const jumpFrom = b.y;
  dispenser.control(s, p, { buttons: 1 }, true);
  seats.length = 0;
  let min = b.squash, low = b.y, down = false, up = false;
  for (let i = 0; i < 150; i++) {
    advance(1);
    min = Math.min(min, b.squash);
    low = Math.min(low, b.y);
    if (b.vy < -0.3) down = true;
    if (b.vy > 0.3 && down) up = true;
  }
  assert(down && up && low < jumpFrom && b.y > low + 0.5);
  assert(min < -0.035 && Math.abs(b.squash) < 0.003, 'skin rebounds through neutral and settles');
});

test('an upward head bump transfers momentum into lift and skin compression', () => {
  const { dispenser, seats, advance } = rig({ wind: 0 });
  advance(375);
  const b = dispenser.balls[0], before = b.vy;
  const p = { ...spawn(0), x: b.x + 0.05, y: b.y - b.r - 0.05, z: b.z, vy: 7 };
  const s = { player: p };
  seats.push(s);
  assert.equal(dispenser.control(s, p, { buttons: 1 }, true), false, 'a jump directly under the skin clears the hanging rope');
  advance(1);
  assert(!p.balloon && b.vy > before + 2 && p.vy < 6);
  seats.length = 0;
  advance(7);
  assert(b.squash > 0.1);
});

test('squash keeps the volume and moves the hit silhouette with the visible envelope', () => {
  const b = { x: 0, y: 0, z: 0, r: 1, squash: 0.34 };
  const { horizontal, vertical } = balloonRadii(b);
  assert(Math.abs(horizontal ** 2 * vertical - b.r ** 3) < 1e-10);
  const f = { x: 0, y: 0, z: 1 };
  assert.equal(rayBalloon({ x: 0, y: 0.8, z: -4 }, f, b, 6), Infinity);
  assert(rayBalloon({ x: 1.1, y: 0, z: -4 }, f, b, 6) < 4);
});

test('a free balloon reaches floating height then bobs up and down in still air', () => {
  const { dispenser, advance } = rig({ wind: 0 });
  advance(1400);
  const balloon = dispenser.balls[0];
  const heights = [], speeds = [];
  for (let i = 0; i < 160; i++) {
    advance(1);
    heights.push(balloon.y);
    speeds.push(balloon.vy);
  }
  assert(Math.max(...heights) - Math.min(...heights) > 0.16);
  assert(Math.min(...speeds) < -0.1 && Math.max(...speeds) > 0.1);
});

test('rotors nudge a soft side, a boosted impact pops it, and gaps or warps break the sweep', () => {
  const { dispenser, advance } = rig({wind: 0});
  advance(300);
  const b = dispenser.balls[0], pilot = {};
  Object.assign(b, {x: 0, y: 4, z: 0, vx: 0, vy: 0, vz: 0, squash: 0.28});
  let hits = 0;
  const sample = (x, at, mode = 'boost', y = 4) =>
    dispenser.droneContact(pilot, {x, y, z: 0, at}, mode, () => hits++);
  sample(-4, 0);
  sample(-3, 100);
  sample(-1.5, 800);  // stale previous sample
  assert.equal(hits, 0);
  sample(-50, 900);
  sample(1.5, 1000);  // implausible displacement across the whole range
  assert.equal(hits, 0);
  sample(1.5, 1100, null);  // warp or automatic camera
  sample(1.9, 1200, 'fly');
  sample(1.75, 1300, 'fly');
  sample(1.5, 1400, 'fly');
  assert(b.vx < -0.5 && b.squashSpeed < 0);
  assert.equal(hits, 0);
  sample(-4, 1500);
  sample(-2.8, 1600);
  sample(-1.4, 1700);
  assert.equal(hits, 1);
});
