import assert from 'node:assert/strict';
import test from 'node:test';
import { LocalPresentation, SnapshotClock, HeadPresentation, predictsMovement } from '../presentation.mjs';
import { DT, HZ, HORIZON, INTERP_TICKS, OVERRUN, WORLD, move, spawn } from '../world.mjs';
import { Match } from '../match.mjs';
import { interpolate, reconcile, tapeFrame, sampleBalloons } from '../net.mjs';

const pose = (x, extra = {}) => ({ ...spawn(0), x, ...extra });
const command = (seq) => ({ seq, fwd: 1, right: 0, yaw: 0, pitch: 0, buttons: 0, fire: false });

test('a remote trick rotates between snapshots without turning the rider’s camera', () => {
  const halfway = (p, q) => interpolate([{tick: 10, players: [pose(0,p)]}, {tick: 14, players: [pose(0,q)]}], 12, 0);
  const spin = halfway({bike: true, yaw: 15, bikeTurn: -350}, {bike: true, yaw: 15, bikeTurn: 0});
  assert.equal(spin.yaw, 15);
  assert.equal(spin.bikeTurn, -355);
  const flip = halfway({footTrick: 'backflip', footFrames: 5}, {footTrick: 'backflip', footFrames: 9});
  assert.equal(flip.footFrames, 7);
});

test('120 Hz presentation moves on every frame between 60 Hz physics steps', () => {
  const view = new LocalPresentation();
  view.reset(pose(0));
  const samples = [];
  for (let tick = 1; tick <= 10; tick++) {
    view.step(pose(tick / 6));
    samples.push(view.sample(0, 1 / 120).x, view.sample(0.5, 1 / 120).x);
  }
  for (let i = 1; i < samples.length; i++)
    assert.ok(Math.abs(samples[i] - samples[i - 1] - 1 / 12) < 1e-12);
});

test('reconciliation keeps the displayed pose continuous without changing authority', () => {
  const view = new LocalPresentation();
  view.reset(pose(0));
  view.step(pose(0.2));
  const before = view.sample(0.6, 0),
    authoritative = pose(0.3);
  view.correct(authoritative);
  assert.ok(Math.abs(view.sample(0.6, 0).x - before.x) < 1e-12);
  assert.equal(authoritative.x, 0.3);
  view.step(authoritative);
  for (let i = 0; i < 120; i++) view.sample(1, 1 / 120);
  assert.ok(Math.abs(view.sample(1, 0).x - 0.3) < 1e-6);
});

test('a stopped prediction tick holds still as the render fraction wraps', () => {
  const view = new LocalPresentation();
  view.reset(pose(0));
  const current = pose(.2);
  view.step(current);
  view.step(current);
  for (const alpha of [.9, 0, .5, .9, 0]) assert.equal(view.sample(alpha, 1/120).x, .2);
});

test('correction decay is independent of refresh rate and resets across lives and teleports', () => {
  function decay(rate) {
    const v = new LocalPresentation();
    v.reset(pose(0));
    v.correct(pose(0.4));
    for (let i = 0; i < rate / 2; i++) v.sample(1, 1 / rate);
    return v.sample(1, 0).x;
  }
  assert.ok(Math.abs(decay(60) - decay(144)) < 1e-12);
  const v = new LocalPresentation();
  v.reset(pose(0));
  v.correct(pose(0.4));
  v.correct(pose(-12, { life: 2 }));
  assert.equal(v.sample(0.2, 0).x, -12);
  v.correct(pose(10));
  assert.equal(v.sample(0.2, 0).x, 10);
  v.correct(pose(9.8, { alive: false }));
  assert.equal(v.sample(0.2, 0).x, 9.8);
});

test('a one-tick correction at the bottom of a fall is eased, not cut: the drawn eye never stops falling', () => {
  // (2026-12-03: at 80 m/s a tick is 1.33 m, over the old one-metre cut, and the cut held the eye still for a frame.)
  const vy = -80, at = (k) => ({ ...spawn(0), y: -60 + vy * DT * k, vy, onGround: false });
  const v = new LocalPresentation();
  v.reset(at(0));
  const drawn = [v.sample(1, DT).y];
  for (let k = 1; k < 20; k++) {
    v.step(at(k));
    if (k === 8) v.correct(at(k - 1)); // the server ran one tick fewer: one tick back up
    drawn.push(v.sample(1, DT).y);
  }
  for (let i = 1; i < drawn.length; i++) assert.ok(drawn[i] < drawn[i - 1] - 0.5, `frame ${i} fell ${(drawn[i - 1] - drawn[i]).toFixed(2)} m`);
  v.correct(at(30)); // a long way at once is still a cut
  assert.equal(v.sample(1, 0).y, at(30).y);
});

test('packet jitter cannot rewind remote playback, and starvation freezes at the latest snapshot', () => {
  const clock = new SnapshotClock();
  clock.receive(20, 0);
  let previous = clock.sample(0);
  for (let frame = 1; frame <= 120; frame++) {
    const now = (frame * 1000) / 120;
    if (frame % 4 === 0) clock.receive(20 + frame / 2, now + (frame % 12 === 0 ? -10 : 0));
    const tick = clock.sample(now);
    assert.ok(tick >= previous);
    assert.ok(tick <= clock.latest);
    assert.ok(tick - previous <= 0.56);
    previous = tick;
  }
  clock.receive(1, 1001);
  assert.ok(clock.latest > 1, 'old snapshots ignored');
  clock.sample(2000);
  assert.equal(clock.sample(2100), clock.latest);
  clock.reset();
  clock.receive(2, 2200);
  assert.equal(clock.sample(2200), -4);
});

test('80 ms RTT with jitter: presentation reduces abrupt motion while simulation still reconciles', () => {
  const match = new Match();
  match.join();
  let player = spawn(0),
    pending = [],
    seq = 0,
    nextClient = 0,
    nextServer = 7,
    nextFrame = 0;
  const view = new LocalPresentation();
  view.reset(player);
  const packets = [],
    raw = [],
    smooth = [];
  let seed = 7;
  const latency = () => {
    seed = (Math.imul(seed, 1664525) + 1013904223) >>> 0;
    return 28 + (seed / 4294967296) * 24;
  };
  for (let ms = 0; ms < 2400; ms++) {
    for (let i = packets.length - 1; i >= 0; i--) {
      const packet = packets[i];
      if (packet.at > ms) continue;
      packets.splice(i, 1);
      if (packet.commands) match.input(0, packet.commands);
      else {
        const result = reconcile(packet.player, pending, packet.ack);
        // Match the real client's rejection of out-of-order snapshots.
        if (packet.tick <= (view.serverTick || 0)) continue;
        view.serverTick = packet.tick;
        player = result.player;
        pending = result.pending;
        view.correct(player);
      }
    }
    if (ms >= nextClient) {
      const c = command(++seq);
      pending.push(c);
      player = move(player, c);
      view.step(player);
      packets.push({ at: ms + latency(), commands: pending.slice(-3) });
      nextClient += 1000 / HZ;
    }
    if (ms >= nextServer) {
      match.step();
      nextServer += 1000 / HZ;
      if (match.tick % 2 === 0)
        packets.push({
          at: ms + latency(),
          player: { ...match.seats[0].player },
          ack: match.seats[0].ack,
          tick: match.tick,
        });
    }
    if (ms >= nextFrame) {
      const p = view.sample((ms - (nextClient - 1000 / HZ)) / 1000 / DT, 1 / 120);
      if (ms > 400) {
        raw.push(player.z);
        smooth.push(p.z);
      }
      nextFrame += 1000 / 120;
    }
  }
  const roughness = (values) => {
    const deltas = values.slice(1).map((p, i) => p - values[i]);
    return deltas.slice(1).reduce((sum, d, i) => sum + Math.abs(d - deltas[i]), 0) / deltas.length;
  };
  assert.ok(roughness(smooth) < roughness(raw) * 0.35, `${roughness(raw)} -> ${roughness(smooth)}`);
  assert.ok(pending.length < 20);
  assert.ok(Math.abs(smooth.at(-1) - player.z) < 0.5);
});

// 🏃 The rubric (README, "Local first"): the body answers its own keys at once
// and the server ends where the client predicted, whatever the link did.
test('commands held back by a three second stall are all run, and the server ends where the client predicted', () => {
  const m = new Match(), seat = m.join();
  let predicted = { ...m.seats[seat].player };
  const cmds = Array.from({ length: 181 }, (_, i) => ({ ...command(i + 1), right: i % 40 < 20 ? 1 : 0, buttons: i % 50 === 0 ? 1 : 0 }));
  for (const [i, c] of cmds.entries()) predicted = move(predicted, c, [], 0, [], false);
  m.input(seat, [cmds[0]]);
  m.step();
  for (let i = 0; i < 180; i++) m.step(); // the link is quiet: the body waits
  assert.ok(180 < HORIZON);
  for (let i = 1; i < cmds.length; i += 12) m.input(seat, cmds.slice(i, i + 12));
  m.step();
  const p = m.seats[seat].player;
  assert.equal(m.seats[seat].ack, 181);
  for (const k of ['x', 'y', 'z']) assert.ok(Math.abs(p[k] - predicted[k]) < 1e-9, `${k} ${p[k]} ${predicted[k]}`);
});

test('snapshots that arrive in clumps play further back, so others glide; a steady link plays close', () => {
  const steady = new SnapshotClock();
  for (let i = 0; i <= 120; i++) steady.receive(i, (i * 1000) / HZ);
  assert.ok(steady.delay - INTERP_TICKS < 0.5);
  const clumped = new SnapshotClock();
  // Twelve ticks at a time, every fifth of a second.
  for (let i = 0; i <= 120; i++) clumped.receive(i, Math.floor(i / 12) * 200);
  assert.ok(clumped.delay >= INTERP_TICKS + 10 && clumped.delay <= INTERP_TICKS + 30);
  let previous = clumped.sample(2000), stopped = 0;
  for (let frame = 1; frame <= 120; frame++) {
    const now = 2000 + (frame * 1000) / 60;
    if (frame % 12 === 0) for (let i = 0; i < 12; i++) clumped.receive(120 + frame - 11 + i, now);
    const tick = clumped.sample(now);
    assert.ok(tick >= previous && tick <= clumped.latest);
    if (frame > 30 && tick === previous) stopped++;
    previous = tick;
  }
  assert.equal(stopped, 0, 'playback never waits for a clump');
});

test('a side with a neighbour has no wall: the body walks on past the line; a closed side stops it', () => {
  const run = (open) => {
    let p = { ...spawn(0), x: 6, z: 0 };
    for (let i = 1; i <= 240; i++) p = move(p, { ...command(i), yaw: 90 }, [], 0, [], false, open);
    return p;
  };
  assert.ok(Math.abs(run(null).x - (WORLD - 0.4)) < 1e-9);
  assert.ok(Math.abs(run(['west']).x - (WORLD - 0.4)) < 1e-9);
  const through = run(['east']);
  assert.ok(Math.abs(through.x - (WORLD - 0.4 + OVERRUN)) < 1e-9);
  // Crossing the line costs no speed.
  let p = { ...spawn(0), x: 6, z: 0 }, slowest = Infinity;
  for (let i = 1; i <= 30; i++) { p = move(p, { ...command(i), yaw: 90 }, [], 0, [], false, ['east']); if (i > 20) slowest = Math.min(slowest, p.vx); }
  assert.ok(p.x > WORLD && slowest > 9);
});

test('a room line preserves the interpolated eye and its pending correction', () => {
  const eye = new LocalPresentation();
  const p = { x: 8, y: 2, z: 3, alive: true, life: 1 };
  eye.reset(p);
  eye.step({ ...p, x: 8.2, y: 2.1 });
  eye.correct({ ...p, x: 8.25, y: 2.1 });
  const before = eye.sample(0.3, 0);
  eye.translate(-16, 0);
  eye.correct({ ...p, x: 8.25 - 16, y: 2.1 });
  const after = eye.sample(0.3, 0);
  assert.ok(Math.abs(after.x + 16 - before.x) < 1e-9);
  assert.equal(after.y, before.y);
  assert.equal(after.z, before.z);
});

test('one bracket serves every recorded seat with the same poses as live interpolation', () => {
  const ticks = [2, 4, 4, 7, 10, 12];
  const log = ticks.map((tick, i) => ({ tick, players: [
    pose(i, { yaw: i % 2 ? 2 : 358, alive: i !== 3, life: i < 4 ? 1 : 2 }),
    i % 3 ? null : pose(-i), null,
  ] }));
  for (let tick = -1; tick <= 14; tick += 0.25) {
    const { snap, next, players } = tapeFrame(log, tick);
    assert.equal(snap, log.findLast(s => s.tick <= tick) || log[0]);
    assert.equal(next, log.find(s => s.tick > tick));
    assert.deepEqual(players, snap.players.map((_, i) => interpolate(log, tick, i)));
  }
  let reads = 0;
  const players = Array(16).fill(null); players[0] = pose(0);
  const long = Array.from({ length: 9000 }, (_, n) => ({ get tick() { reads++; return n * 2; }, players }));
  assert.equal(tapeFrame(long, 2.5).players.length, 16);
  assert.ok(reads < 30, `read ${reads} ticks`);
  assert.equal(tapeFrame([], 0), null);
});

test('a flying head moves between batched room updates as the observer turns', t => {
  const heads = new HeadPresentation(), hz = 120;
  const delta = { raw: [], shown: [] };
  let latest = 0, previous = null, maxError = 0;
  for (let frame = 0; frame < 240; frame++) {
    const now = frame * 1000 / hz, tick = Math.floor(frame / 2);
    // Ordered WebSocket bursts of three server snapshots in one delivery.
    if (frame % 6 === 0) {
      for (let n = latest || 0; n <= tick; n++) {
        heads.receive([['head-1', n / 10, 1, 10, (355 + n * 3) % 360]], n, now);
      }
      latest = tick;
    }
    const cameraYaw = frame % 40 < 20 ? frame * 3 : -frame * 3;
    const viewAngle = x => Math.atan2(x, 10) - cameraYaw * Math.PI / 180;
    const x = heads.sample(now)[0][1];
    const ideal = viewAngle(frame / 20);
    const error = { raw: viewAngle(latest / 10) - ideal, shown: viewAngle(x) - ideal };
    if (frame > 25) {
      for (const key of ['raw', 'shown']) delta[key].push(Math.abs(error[key] - previous[key]));
      maxError = Math.max(maxError, Math.abs(x - frame / 20));
    }
    previous = error;
  }
  const sum = ds => ds.reduce((s, v) => s + v, 0);
  const ratio = sum(delta.shown) / sum(delta.raw);
  t.diagnostic(`variation in aiming angle error under 50 ms bursts: ${(ratio * 100).toFixed(1)}% of raw snapshots; maximum positional error ${maxError.toFixed(3)} m`);
  assert.ok(ratio < .55 && maxError < .25);
});

test('heads turn across zero, coast briefly through silence and immediately reflect authoritative cuts', () => {
  const heads = new HeadPresentation();
  const row = (x, angle, stage = 0) => Object.freeze(['head-1', x, 2, 3, angle, 'molar', stage, .1]);
  heads.receive([row(0, 359)], 4, 0);
  heads.receive([row(.1, 1)], 5, 1000 / HZ);
  const time = 1000 / HZ;
  const pose = heads.sample(time)[0];
  assert.ok(Math.abs(Math.sin(pose[4] * Math.PI / 180)) < .025, 'shortest yaw arc');
  assert.equal(pose[1], 0, 'packet arrival is continuous');
  const settled = [...heads.sample(1000)[0]];
  assert.ok(Math.abs(settled[1] - .3) < 1e-9);
  assert.ok(Math.abs(settled[4] - 5) < 1e-8);
  heads.receive([row(30, 180, 1)], 20, 1001);
  assert.deepEqual(heads.sample(1001)[0], row(30, 180, 1));
  heads.receive([row(5, 180)], 19, 1002);
  assert.equal(heads.sample(1002)[0][1], 30);
  heads.receive([], 21, 1004);
  assert.equal(heads.sample(1004).length, 0);
  heads.reset();
  heads.receive([row(-20, 5)], 1, 1005);
  assert.deepEqual(heads.sample(1005)[0], row(-20, 5));
});


test('a second player joining and leaving preserves the first player’s fractional movement', () => {
  const match = new Match(), seat = match.join(), body = new LocalPresentation();
  body.reset(match.snapshot().players[seat]);
  for (let i = 1; i <= 12; i++) {
    match.input(seat, [{ ...command(i), yaw: i * 4 }]);
    match.step();
    body.step(match.snapshot().players[seat]);
  }
  const before = body.sample(.4, 0), previous = match.phase;
  const guest = match.join(), joined = match.phase;
  body.correct(match.snapshot().players[seat], predictsMovement(previous) !== predictsMovement(joined));
  assert.deepEqual(body.sample(.4, 0), before);
  match.leave(guest);
  body.correct(match.snapshot().players[seat], predictsMovement(joined) !== predictsMovement(match.phase));
  assert.deepEqual(body.sample(.4, 0), before);
  assert.equal(predictsMovement('countdown'), false);
  assert.equal(predictsMovement('finished'), false);
});

test('a winding-up enemy immediately occupies its authoritative contact point and stays there through a packet gap', () => {
  const h = new HeadPresentation();
  h.receive([['h', 0, 1, 0, 0]], 1, 0);
  h.receive([['h', .16, 1, 0, 0]], 2, 18);
  h.receive([['h', .3, 1, 0, 0, 'head', 0, 1, 0]], 3, 40);
  assert.equal(h.sample(40)[0][1], .3);
  assert.equal(h.sample(180)[0][1], .3);
  assert.equal(h.sample(180)[0][8], 0);
});

test('the balloon skin and rope interpolate together without bringing back popped balloons', () => {
  const old = { id: 1, x: 2, y: 5, z: 0, r: 1, rope: [[2, 4, 0]] };
  const next = { ...old, y: 3, squash: .4, rope: [[2, 2.4, 0]] };
  const popped = { ...old, id: 2 };
  const history = [
    { tick: 10, balloons: [old, popped] },
    { tick: 14, balloons: [next, popped] },
    { tick: 18, balloons: [next] },
  ];
  const halfway = sampleBalloons(history, 12);
  assert.equal(halfway.length, 1);
  assert.equal(halfway[0].y, 4);
  assert.equal(halfway[0].squash, .2);
  assert.deepEqual(halfway[0].rope, [[2, 3.2, 0]]);
  assert.deepEqual(sampleBalloons([...history, { tick: 22, balloons: [] }], 12), []);
});
