import assert from 'node:assert/strict';
import test from 'node:test';
import { CFG, DT, HZ, STAGE_HALF, move, slabOf, spawn } from '../world.mjs';
import { gainInk, hopFoot, motionLines, projectHop, trackMotion } from '../hop-preview.mjs';

test('the in-flight preview ends at the same tick and foot position on a raised platform', () => {
  const platform = { platform: true, xMin: -3, xMax: 3, zMin: -3, zMax: 3, yMax: 1 };
  const player = { ...spawn(0), x: 0, z: 0, y: 4, vy: 1, vz: 2, onGround: false };
  const command = { yaw: 0, fwd: 0, right: 1, buttons: 0 };
  const takeoffSpeed = 2, fixed = [platform];
  const path = projectHop(player, command, takeoffSpeed, 100, [], fixed);
  let actual = player, ticks = 0;
  do {
    ticks++;
    actual = move(actual, command, [], (100 + ticks) * DT, fixed);
  } while (!actual.onGround && ticks < HZ);
  assert.equal(path.points.at(-1).step, ticks);
  assert.deepEqual(path.points.at(-1).foot, hopFoot(actual));
  assert.ok(Math.abs(hopFoot(actual)[1] - 1.035) < 1e-6);
  assert.equal(path.landingGain, Math.hypot(actual.vx, actual.vz) - takeoffSpeed);
  assert.equal(gainInk(path.landingGain), 0x65fa80);
  assert.equal(player.onGround, false);
});

test('the arc ends without a landing marker when a fall outlasts the horizon', () => {
  const player = { ...spawn(0), y: 100, onGround: false };
  const path = projectHop(player, {}, 0, 0, [], []);
  assert.equal(path.landingGain, null);
  assert.equal(path.points.at(-1).step, HZ);
});

test('the hop colors separate a loss, near-level speed and a gain', () => {
  assert.deepEqual([-2, -0.05, 0, 0.05, 2].map(gainInk),
    [0xff5151, 0xffaa42, 0xffaa42, 0xffaa42, 0x65fa80]);
});

const rider = () => ({ ...spawn(0), x: 0, y: CFG.eyeHeight, z: 0, yaw: 0, pitch: 0,
  vx: 0, vy: 0, vz: -5, onGround: true, bike: true,
  monowheel: { type: 'skateboard', speed: -5, roll: 0 } });

test('a reversing carve shows the actual future path and keeps both truck axes', () => {
  let p = rider();
  const cmd = { yaw: 0, fwd: -1, right: .4, buttons: 0 };
  const next = move(p, cmd, [], DT);
  const state = trackMotion(null, p, next, cmd, 1, [], []);
  const { points, landingGain } = state.forecast;
  assert.equal(landingGain, null);
  assert.equal(points.at(-1).step, HZ / 2);
  assert.ok(points.at(-1).foot[2] < next.z);
  const lines = motionLines(next, state);
  assert.ok(lines.every(l => l.length === 7 && l.every(Number.isFinite)));
  assert.ok(lines.some(l => l[6] === 0xff79db));
  assert.ok(lines.some(l => l[6] === 0x52d9ff));
  for (let i = 1; i <= 31; i++) p = move(p, cmd, [], i * DT);
  assert.deepEqual(points.at(-1).foot, hopFoot(p));
});

test('both kinds of jump predict touchdown, trace actual flight and clear on switching rides', () => {
  for (const board of [false, true]) {
    const start = rider();
    if (!board) { delete start.monowheel; start.bike = false; }
    const cmd = { yaw: 0, fwd: 0, right: 0, buttons: 1 };
    let p = move(start, cmd, [], DT);
    let flight = trackMotion(null, start, p, cmd, 1, [], []);
    assert.equal(flight.board, board);
    assert.deepEqual(flight.takeoff.foot, hopFoot(start));
    const { landing, points } = flight.forecast;
    assert.ok(landing);
    cmd.buttons = 0;
    for (let i = 2; !p.onGround && i <= HZ; i++) {
      const next = move(p, cmd, [], i * DT);
      flight = trackMotion(flight, p, next, cmd, i, [], []);
      p = next;
    }
    assert.equal(flight.steps, points.at(-1).step + 1);
    assert.equal(flight.forecast, null);
    assert.deepEqual(landing.foot, hopFoot(p));
    assert.deepEqual(flight.trail.at(-1), landing.foot);
    const walking = { ...p, bike: false, monowheel: null, life: p.life + 1 };
    assert.equal(trackMotion(flight, p, walking, cmd, HZ, [], []), null);
  }
});

test('a bank landing ring lies in the tangent plane, not across the wall', () => {
  const fixed = [{ ...slabOf(STAGE_HALF), round: STAGE_HALF }];
  const p = { ...rider(), z: 12, y: 5, vz: 0, onGround: false };
  const forecast = projectHop(p, { yaw: 0, buttons: 0 }, 0, 0, [], fixed, false, null, STAGE_HALF);
  const { foot: [x, y, z], dx, dz } = forecast.landing;
  assert.ok(dz > .3);
  const lines = motionLines(p, { trail: [hopFoot(p)], forecast: { ...forecast, fromStep: 0 }, steps: 0 });
  const ring = lines.filter(l => Math.abs(Math.hypot(l[0]-x, l[1]-y, l[2]-z) - .42) < 1e-6);
  assert.equal(ring.length, 20);
  for (const [a, b, c] of ring) assert.ok(Math.abs(b - y - (a-x)*dx - (c-z)*dz) < 1e-6);
});

test('both overlays interpolate the landing and move the dash between physics ticks', () => {
  for (const board of [false, true]) {
    let p = rider(), flight;
    if (!board) { p.bike = false; delete p.monowheel; }
    for (let i = 1; i <= 5; i++) {
      const cmd = { yaw: 0, buttons: i === 1 ? 1 : 0, right: i > 1 ? 1 : 0 };
      const next = move(p, cmd, [], i * DT);
      flight = trackMotion(flight, p, next, cmd, i, [], []);
      p = next;
    }
    const saved = structuredClone(flight);
    const a = flight.previous.landing.foot, b = flight.forecast.landing.foot;
    assert.notDeepEqual(a, b);
    let lastDash;
    for (const fraction of [0, .5, 1]) {
      const lines = motionLines(p, flight, fraction);
      const dash = lines.find(l => l[6] === 0xffffff);
      assert.ok(dash && lines.every(l => l.every(Number.isFinite)));
      assert.notDeepEqual(dash, lastDash);
      lastDash = dash;
      const normal = lines.find(l => Math.abs(l[4] - l[1] - .48) < 1e-6);
      for (let axis = 0; axis < 3; axis++)
        assert.ok(Math.abs(normal[axis] - (a[axis] + (b[axis] - a[axis]) * fraction / 4)) < 1e-6);
    }
    assert.deepEqual(flight, saved);
  }
});
