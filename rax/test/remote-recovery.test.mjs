import assert from 'node:assert/strict';
import test from 'node:test';
import { BodyTracks, bodyRows, interpolate } from '../net.mjs';
import { AHEAD_TICKS, RemoteEase, SeatClocks } from '../presentation.mjs';
import { HZ } from '../world.mjs';

const dt = 1000 / HZ;
const pose = (step, extra) => ({
  life: 1, alive: true, x: step / 6, y: 1.7, z: 0, vx: 10, vy: 0, vz: 0, yaw: 0, pitch: 0, ...extra,
});
const snap = (tick, step, extra) => ({tick, moves: [step], players: [pose(step, extra)]});

function viewer() {
  const tracks = new BodyTracks(), clocks = new SeatClocks(), ease = new RemoteEase();
  const hear = (s, ms, fast = false) => {
    if (fast) {
      for (const [seat, step] of tracks.datagram(s.tick, bodyRows(s), -1))
        clocks.hear(seat, step, ms, tracks.track(seat).at(-1).players[seat]);
    } else {
      tracks.snapshot(s, -1);
      clocks.receive(s.moves, s.players, ms);
    }
  };
  const draw = (ms, seconds = 1 / HZ) => {
    const {tick, ahead} = clocks.sample(0, ms);
    assert.ok(ahead >= 0 && ahead <= AHEAD_TICKS);
    const p = interpolate(tracks.track(0), tick, 0, ahead, true);
    return ease.sample(0, p, ahead > 0, seconds);
  };
  return {hear, draw};
}

test('a partial reply to a predicted walk cannot rewind it on either lane', () => {
  for (const fast of [false, true]) {
    const v = viewer();
    let before;
    for (let i = 0; i <= 74; i++) {
      v.hear(snap(i, Math.min(60, i)), i * dt);
      before = v.draw(i * dt);
    }
    v.hear(snap(75, 62), 75 * dt, fast);
    if (fast) v.hear(snap(74, 60), 75 * dt + 1);
    const after = v.draw(75 * dt + 2);
    assert.ok(after.x > before.x && after.x - before.x <= .21);
  }
});

test('recovery allows one forward step but cannot move a stopped player forward', () => {
  const view = new RemoteEase();
  view.sample(0, pose(10), true, 1 / HZ);
  assert.equal(view.sample(0, pose(11), false, 1 / HZ).x, 11 / 6);
  view.sample(0, pose(11), true, 1 / HZ);
  assert.equal(view.sample(0, pose(12, {vx:0}), false, 1 / HZ).x, 11 / 6);
  assert.equal(view.sample(0, pose(0, { life:2 }), false, 1 / HZ).x, 0);
  assert.equal(view.sample(0, null, false, 1 / HZ), null);
});

test('same-step snapshots cannot evict the end of a predicted walk', () => {
  const v = viewer();
  let before;
  for (let i = 0; i <= 165; i++) {
    v.hear(snap(i, Math.min(60, i)), i * dt);
    const p = v.draw(i * dt);
    if (before) assert.ok(p.x >= before.x - 1e-8, 'hold at the extrapolation limit');
    before = p;
  }
  assert.equal(before.x, 10 + AHEAD_TICKS / 6);
});

test('a large batch keeps the speed cap and never carries a body across a new life or death', () => {
  const last = snap(40, 33, {vx:40});
  const project = (extra) => interpolate([snap(39, 20), snap(40, 33, extra)], 33, 0, 5, true);
  const x = last.players[0].x;
  assert.equal(project({vx:40}).x, x + 1);
  for (const extra of [{vx:0}, {vx:NaN}, {alive:false}, {life:2}]) assert.equal(project(extra).x, x);
  assert.equal(interpolate([snap(30, 20),last],40,0,5).x, x, 'keep the world tick path unchanged');
});

test('a delayed stop, turn or reversal cancels the old direction on a partial reply', () => {
  for (const [vx, vz] of [[0,0], [0,10], [-10,0]]) {
    const v=viewer();
    let last, worst=0;
    for (let i=0;i<200;i++) {
      const step = i <= 60 ? i : i <= 75 ? 60 : i < 81 ? i - 15 : i;
      const change = step > 60 ? {vx, vz, x:10+(step-60)*vx/HZ, z:(step-60)*vz/HZ} : {};
      v.hear(snap(i,step,change),i*dt);
      const p = v.draw(i*dt);
      if (last) worst = Math.max(worst,Math.hypot(p.x-last.x,p.z-last.z));
      last = p;
    }
    assert.ok(worst < .45, 'largest step '+worst);
  }
});

test('playback cannot add vertical motion, smooth a teleport, or change the input snapshots', () => {
  const view = new RemoteEase();
  view.sample(0, pose(1), true, 1 / HZ);
  const p=Object.freeze(pose(90,{y:8}));
  assert.deepEqual(view.sample(0,p,false,1/HZ),p);
  const log=[snap(8,1),snap(9,15,{y:4,vy:6})];
  const before=structuredClone(log);
  assert.equal(interpolate(log,15,0,6,true).y,4);
  assert.deepEqual(log,before);
});

test('a rider above the projection speed repays only the distance shown, even at 144 Hz', () => {
  const rate = 144, speed = 18, stride = speed / rate;
  for (const fast of [false, true]) {
    const v = viewer();
    let i = 0, previous, peak = 0;
    for (let frame = 0; frame < 3 * rate; frame++) {
      const at = frame * 1000 / rate;
      while (i * dt <= at + 1e-8) {
        // Hold sixteen ticks, then release only three steps at a time.
        const step = i <= 60 ? i : i <= 76 ? 60 : i <= 80 ? 60 + 3 * (i - 76) : i;
        v.hear(snap(i, step, {vx: speed, x: step * speed / HZ}), i * dt, fast && i >= 77);
        i++;
      }
      const p = v.draw(at, 1 / rate);
      if (frame > rate) {
        assert.ok(p.x >= previous, 'riding forward after a partial reply');
        peak = Math.max(peak, p.x - previous);
      }
      previous = p.x;
    }
    assert.ok(peak >= .9 * stride && peak < 1.25 * stride, 'largest step ' + peak);
  }
});
