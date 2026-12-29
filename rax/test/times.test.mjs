import { test } from 'node:test';
import assert from 'node:assert/strict';
import { CFG, HZ, spawn } from '../world.mjs';
import { COURT, FLIGHT, arrive, answers, centre, enter, find, fly, flight, floorOf, joined, land, landing, leave, level, onStart, operator, padAt, pads, fresh, settle, sum } from '../times.mjs';

const still = { fwd: 0, right: 0 };
const body = (seed = 7) => arrive(spawn(0), seed);
// Fly until `done`, steering by `cmd(p)`. → the body, and how many ticks it took
function until(p, done, cmd = () => still, most = 60 * HZ) {
  for (let i = 0; i < most; i++) {
    p = fly(p, cmd(p));
    if (done(p)) return [p, i + 1];
  }
  assert.fail('never got there: ' + JSON.stringify(p.times));
}
const to = pad => p => ({ ...still, to: (({ x, z }) => [x, z])(pad(p)) });
const rightPad = p => padAt(p.times.n, p.times.ask.right);
const wrongPad = p => padAt(p.times.n, p.times.ask.right % p.times.ask.answers.length + 1);
const said = (kind, calls) => p => p.times.said?.kind === kind && p.times.calls > calls;
const off = p => !p.times.press && p.times.fall == null;

test('the tower winds up round the middle, six tramps to a turn, and none touches its neighbour', () => {
  assert.equal(COURT.length, COURT.floors * COURT.each);
  for (let id = 0; id < COURT.length; id++) {
    const a = centre(id), b = centre(id + 1);
    assert.ok(Math.hypot(a.x - b.x, a.z - b.z) > 2 * COURT.net + 1, `tramps ${id} and ${id + 1} overlap`);
    assert.equal(b.y - a.y, COURT.rise);
    assert.ok(Math.abs(Math.hypot(a.x, a.z) - COURT.apart) < 1e-9);
  }
  assert.deepEqual(find(centre(0).x, centre(0).z, level(0)), [0, 0]);
  assert.deepEqual(find(centre(7).x, centre(7).z, level(7) + 20), [7, 0], 'from well above, the tramp below is the one');
  for (const id of [0, 1, 2, 3, 30, 72]) for (let pad = 1; pad <= pads(id); pad++) {
    const at = padAt(id, pad);
    assert.deepEqual(find(at.x, at.z, level(id)), [id, pad]);
    assert.ok(Math.hypot(at.x - centre(id).x, at.z - centre(id).z) + COURT.pad < COURT.net, 'a pad lies on its own net');
  }
  assert.equal(find(0, 0, 3), null, 'the maypole stands in the open middle');
  assert.equal(floorOf(1), 1); assert.equal(floorOf(6), 1); assert.equal(floorOf(7), 2); assert.equal(floorOf(72), 12);
});

test('a sum is from its floor\'s table and its answers are all different, one of them right', () => {
  let n = 0;
  const random = () => (n = (n * 9301 + 49297) % 233280) / 233280;
  for (let floor = 1; floor <= 12; floor++) for (let step = 1; step <= 6; step++) for (let i = 0; i < 20; i++) {
    const q = sum(floor, step, random), [a, b] = q.line.split('×').map(Number);
    assert.equal(a * b, q.n);
    assert.ok(a === floor || b === floor);
    const { answers: list, right } = answers(q.n, 3, random, floor);
    assert.equal(list.length, 3);
    assert.equal(new Set(list).size, 3);
    assert.equal(list[right - 1], q.n);
    assert.ok(list.every(v => v > 0));
  }
});

test('the start counts bounces, each a little higher, and its pad sets off up the tower', () => {
  let p = body(), calls = 0, ticks;
  for (let count = 1; count <= 3; count++) {
    [p] = until(p, said('count', calls));
    assert.equal(p.times.count, count);
    assert.equal(p.times.launch, FLIGHT.first + FLIGHT.idle * count);
    calls = p.times.calls;
    const into = p.times.press.ticks;
    [p, ticks] = until(p, off);
    assert.equal(ticks, FLIGHT.press - into, 'the cloth lets go in its own time');
    assert.ok(p.vy > 0);
  }
  [p] = until(p, said('go', calls), to(() => padAt(0, 1)));
  assert.equal(p.times.n, 1);
  assert.equal(p.times.count, 0);
  assert.equal(p.times.ask.answers.length, 2, 'two answers to begin with');
  assert.match(p.times.ask.line, /^(\d+×1|1×\d+)$/);
});

test('a right answer throws the body to the next tramp, all the way up the tower', () => {
  let p = body(3), calls = 0;
  [p] = until(p, said('go', calls), to(() => padAt(0, 1)));
  for (let id = 1; id <= COURT.length; id++) {
    assert.equal(p.times.n, id);
    calls = p.times.calls;
    const from = p.times.press.id;
    [p] = until(p, p => p.times.calls > calls, to(rightPad));
    assert.equal(p.times.said.kind, id === COURT.length ? 'finish' : 'right', `tramp ${id} from ${from}: ${JSON.stringify(p.times.said)}`);
    assert.equal(p.times.press.id, id);
    assert.equal(p.times.streak, id);
    if (id > 2 && id < COURT.length) assert.equal(p.times.ask.answers.length, 3);
  }
  assert.equal(p.times.n, 0);
  assert.equal(p.times.best, COURT.length);
  // From the top it is a long way down to the ice, and an ordinary body there.
  [p] = until(p, p => !p.times);
  assert.ok(p.onGround && Math.abs(p.y - CFG.eyeHeight) < 1e-9);
});

test('a wrong answer costs the run its floor; flown alone, the body falls off the tower to the ice', () => {
  let p = body(11), calls = 0;
  [p] = until(p, said('go', calls), to(() => padAt(0, 1)));
  for (let id = 1; id < 9; id++) { calls = p.times.calls; [p] = until(p, p => p.times.calls > calls, to(rightPad)); }
  assert.equal(p.times.n, 9);
  calls = p.times.calls;
  const asked = p.times.ask.line;
  [p] = until(p, p => p.times.calls > calls, to(wrongPad));
  assert.deepEqual({ kind: p.times.said.kind, lost: p.times.said.lost, line: p.times.said.line }, { kind: 'miss', lost: 8, line: asked });
  assert.equal(p.times.n, 7, 'the second floor begins at the seventh tramp');
  assert.equal(p.times.streak, 0);
  assert.ok(p.times.free, 'the first landing back there is free');
  assert.notEqual(p.times.ask.line, asked);
  // (In a room the body ends on the pad and comes back over that tramp: the room's own test, below.)
  [p] = until(p, p => p.times.fall != null);
  [p] = until(p, p => !p.times);
  assert.ok(p.onGround && p.alive);
});

test('the net between the pads asks the same sum again, and a stick steers as a touch does', () => {
  let p = body(5), calls = 0;
  [p] = until(p, said('go', calls), to(() => padAt(0, 1)));
  calls = p.times.calls;
  const asked = p.times.ask.line;
  [p] = until(p, p => p.times.calls > calls);
  assert.equal(p.times.said.kind, 'again');
  assert.equal(p.times.ask.line, asked);
  // With the stick alone: push toward the right pad from wherever the body is.
  calls = p.times.calls;
  [p] = until(p, p => p.times.calls > calls, p => {
    const at = rightPad(p), spot = landing(p), dx = at.x - spot.x, dz = at.z - spot.z, far = Math.hypot(dx, dz);
    return far < 0.4 ? still : { right: dx / far, fwd: -dz / far };
  });
  assert.equal(p.times.said.kind, 'right');
});

test('a body walking the ice is in the tower from the start tramp, and out of it when it falls to the ice', () => {
  const c = centre(0), walker = { ...spawn(0), x: c.x + COURT.net + 1, z: c.z, y: CFG.eyeHeight, onGround: true };
  assert.ok(!onStart(walker), 'beside it');
  assert.ok(onStart({ ...walker, x: c.x + COURT.net - 0.2 }), 'at its rim');
  assert.ok(!onStart({ ...walker, x: c.x, y: level(0) + CFG.eyeHeight + 3 }), 'high over it is not on it');
  let p = enter({ ...walker, x: c.x + 2 }, 9);
  assert.ok(p.times && p.times.n === 0 && Math.abs(p.x - c.x - 2) < 1e-9, 'where it stood');
  [p] = until(p, p => p.times.press, undefined, 30);
  assert.equal(p.times.said.kind, 'count');
  // Up the tower a way, then off the edge: all the way down, steering still, and an ordinary body on the ice.
  let calls = p.times.calls;
  [p] = until(p, said('go', calls), to(() => padAt(0, 1)));
  for (let id = 1; id < 4; id++) { calls = p.times.calls; [p] = until(p, p => p.times.calls > calls, to(rightPad)); }
  calls = p.times.calls;
  [p] = until(p, p => p.times.calls > calls, () => ({ fwd: 0, right: 0, to: [0, 0] })); // at the maypole there is no tramp
  assert.equal(p.times.said.kind, 'fell');
  assert.ok(p.times.fall != null && p.y > level(2));
  let ticks;
  [p, ticks] = until(p, p => !p.times, () => ({ fwd: 0, right: 1 }));
  assert.ok(ticks > HZ / 4, 'a fall, not a cut');
  assert.ok(p.alive && p.onGround && Math.abs(p.y - CFG.eyeHeight) < 1e-9 && !('times' in p));
  assert.deepEqual(leave({ ...walker, times: fresh(1), y: 40, vy: -9 }), { ...walker, vx: 0, vy: 0, vz: 0 });
  // Off the start's own edge it is the ice at once.
  let q = body(9);
  [q] = until(q, p => !p.times, () => ({ fwd: 1, right: 0 }));
  assert.ok(q.onGround && !onStart(q));
});

test('the room and the page fly the same run from the same seed and commands', () => {
  const cmds = Array.from({ length: 40 * HZ }, (_, i) => ({ fwd: Math.sin(i / 37), right: Math.cos(i / 53), ...(i % 400 > 200 && { to: [centre(1).x + Math.sin(i / 90) * 3, centre(1).z] }) }));
  const run = () => cmds.reduce((p, c) => fly(p, c), body(21));
  assert.deepEqual(run(), run());
  assert.notDeepEqual(body(21).times.seed, body(22).times.seed);
  // And through the wire's own form.
  let p = body(21), q = body(21);
  for (const c of cmds.slice(0, 20 * HZ)) { p = fly(p, c); q = fly(JSON.parse(JSON.stringify(q)), c); }
  assert.deepEqual(JSON.parse(JSON.stringify(p)), JSON.parse(JSON.stringify(q)));
});

test('the landing shadow says where the body comes down, and a touch past the rim means the rim', () => {
  let p = body(2), calls = 0;
  [p] = until(p, said('count', calls));
  [p] = until(p, off);
  const pad = padAt(0, 1), spot = landing(p, [pad.x, pad.z]);
  assert.ok(spot.good);
  assert.equal(spot.pad, 1);
  assert.ok(Math.hypot(spot.x - pad.x, spot.z - pad.z) < 0.01);
  [p] = until(p, said('go', calls + 1), to(() => pad));
  assert.ok(Math.hypot(p.x - pad.x, p.z - pad.z) < COURT.pad);
  const c = centre(0), [x, z] = settle(0, c.x + COURT.net + 1, c.z);
  assert.ok(Math.hypot(x - c.x, z - c.z) < COURT.net);
  assert.deepEqual(settle(0, c.x + 1, c.z), [c.x + 1, c.z]);
  assert.ok(Math.abs(flight(FLIGHT.first) - 2 * FLIGHT.first / FLIGHT.gravity) < 1e-9);
});

test('a stick let go when the shadow is on a pad lands the body where the shadow was', () => {
  let p = body(7), calls = 0;
  [p] = until(p, said('go', calls), to(() => padAt(0, 1)));
  for (let n = 1; n <= 9; n++) {
    calls = p.times.calls;
    const at = rightPad(p);
    let was = null;
    // Eight ways, as keys push, until the shadow's middle is all but on the pad's. Then hands off.
    [p] = until(p, p => p.times.calls > calls, p => {
      if (p.times.press) return still;
      const spot = landing(p), dx = at.x - spot.x, dz = at.z - spot.z;
      if (was || Math.hypot(dx, dz) < 0.25) return (was ||= spot, still);
      return { right: Math.abs(dx) > 0.2 ? Math.sign(dx) : 0, fwd: Math.abs(dz) > 0.2 ? -Math.sign(dz) : 0 };
    });
    assert.ok(was && was.left > 1, 'the stick was let go well before the landing');
    assert.ok(Math.hypot(p.x - was.x, p.z - was.z) < 0.15, `tramp ${n}: landed ${Math.hypot(p.x - was.x, p.z - was.z).toFixed(2)} m from the shadow`);
    assert.equal(p.times.said.kind, 'right');
  }
});

test('the camera hangs over the body, looks down the screen, and closes in for the hit', () => {
  const camera = operator();
  let p = body(4), shot, high = 0, low = Infinity;
  for (let i = 0; i < 12 * HZ; i++) {
    p = fly(p, still);
    shot = camera.shot(p, null, 1 / HZ);
    assert.equal(shot.yaw, 180);
    assert.equal(shot.pitch, -82);
    assert.ok(Number.isFinite(shot.focalLength) && Number.isFinite(shot.focusDistance) && shot.focusDistance > 0);
    if (i > 2 * HZ) { high = Math.max(high, shot.y - p.y); low = Math.min(low, shot.y - p.y); }
  }
  assert.ok(high > 11 && low < 7.5, `it keeps back for the choice (${high.toFixed(1)}) and closes for the hit (${low.toFixed(1)})`);
  assert.ok(Math.hypot(shot.x - p.x, shot.z - p.z) < 6);
});

test('the picture is carried from the eye up over the tower, and back down into the eye on the ice', () => {
  const camera = operator(), look = { yaw: 40, pitch: -5 };
  let p = body(0), shot = camera.shot(p, null, 1 / HZ, look), last = shot;
  assert.ok(Math.hypot(shot.x - p.x, shot.y - p.y, shot.z - p.z) < 0.2 && Math.abs(shot.yaw - 40) < 1 && Math.abs(shot.pitch + 5) < 1, 'it begins in the head, looking where the body looked');
  for (let i = 0; i < 2 * HZ; i++) {
    p = fly(p, still); shot = camera.shot(p, null, 1 / HZ, look);
    assert.ok(Math.hypot(shot.x - last.x, shot.y - last.y - (p.vy || 0) / HZ, shot.z - last.z) < 1.2 && Math.abs(shot.pitch - last.pitch) < 4, 'no cut on the way up');
    last = shot;
  }
  assert.equal(shot.yaw, 180); assert.equal(shot.pitch, -82);
  assert.ok(shot.y - p.y > 4, 'overhead');
  // Down on the ice: from where the camera was, into the eye.
  const down = { ...p, y: 1.7, times: undefined };
  assert.equal(camera.leaving(), 0);
  let out = camera.handover(down, look, 1 / HZ), frames = 0;
  assert.ok(Math.hypot(out.x - shot.x, out.y - shot.y, out.z - shot.z) < 1, 'it starts from the camera it was');
  for (; out; frames++) { last = out; out = camera.handover(down, look, 1 / HZ); }
  assert.ok(frames > HZ / 2 && frames < 2 * HZ, 'under two seconds');
  assert.ok(Math.hypot(last.x - down.x, last.y - down.y, last.z - down.z) < 0.5 && Math.abs(last.yaw - 40) < 3 && Math.abs(last.pitch + 5) < 4, 'and ends in the head');
  assert.equal(camera.leaving(), 1);
  assert.equal(operator(true).shot(body(0), null, 1 / HZ, look).pitch, -82, 'with reduced motion it is a cut');
});

test('digits typed close together are one number', () => {
  assert.equal(joined('', '4', 9, [42, 48, 36]), '4');
  assert.equal(joined('4', '2', 0.2, [42, 48, 36]), '42');
  assert.equal(joined('4', '2', 3, [42, 48, 36]), '42', 'a slow typist is waited for while an answer still begins that way');
  assert.equal(joined('42', '3', 0.2, [42, 48, 36]), '3');
  assert.equal(joined('9', '3', 2, [42, 48, 36]), '3');
  assert.equal(fresh(1).n, 0);
  assert.equal(land(fresh(1), 0, 0).count, 1);
  assert.equal(CFG.eyeHeight, 1.7);
});

// 🏟️ In the room: the origin's match with the tower on its ice.
import { Match } from '../match.mjs';
import { STAGE, STAGE_HALF, ICE_BOWL, TIMES_BOWL, bowlFocused, placeFor, roofBoxes } from '../world.mjs';
import { command, bowlMovement, reconcile } from '../net.mjs';
const seeded = n => () => (n = (n * 16807) % 2147483647) / 2147483647;
function room(count = 1, tower = true) {
  const m = new Match();
  m.half = STAGE_HALF;
  m.random = seeded(5);
  m.setStageScheme?.('practice', null, true);
  m.setFocusedBowl(bowlFocused(TIMES_BOWL));
  m.setTimes(tower);
  m.setWalls(roofBoxes(STAGE_HALF, STAGE, ICE_BOWL));
  for (let k = 0; k < count; k++) m.join(true);
  return m;
}

// A seat walks on to the start tramp: the room takes it into the tower.
function onto(m, seat = 0) {
  const c = centre(0), p = m.seats[seat].player;
  Object.assign(p, { x: c.x + 1.5 + seat, z: c.z + 1, y: CFG.eyeHeight, vx: 0, vy: 0, vz: 0, onGround: true });
  delete p.skyEntry; delete p.sitting;
  for (let k = 0; k < 3 && !m.seats[seat].player.times; k++) { m.input(seat, [command({ seq: 9000 + k, fwd: 0, right: 0, yaw: 0, pitch: 0 })]); m.step(); }
  assert.ok(m.seats[seat].player.times, 'on the start, in the tower');
  return m.seats[seat].player;
}

test('times is a mode of the origin: the ice, with the tower on it, and nobody starts in it', () => {
  assert.equal(bowlFocused(TIMES_BOWL), ICE_BOWL);
  assert.equal(placeFor('times'), STAGE);
  const m = room(2);
  assert.equal(m.snapshot().bowlMode, TIMES_BOWL);
  assert.equal(m.focusedBowl, ICE_BOWL);
  for (let k = 0; k < 20; k++) m.step();
  for (const s of m.seats.slice(0, 2)) assert.ok(s.player.alive && !s.player.times, 'whoever joins walks the ice');
  onto(m, 0); onto(m, 1);
  assert.notEqual(m.seats[0].player.times.seed, m.seats[1].player.times.seed, 'each run has its own sums');
});

test('the room flies a seat by its commands, and a touch carries it to the pad and up the tower', () => {
  const m = room();
  let seq = 0, p;
  const play = (make, done, most = 40 * HZ) => {
    for (let k = 0; k < most; k++) {
      p = m.seats[0].player;
      m.input(0, [command({ seq: ++seq, fwd: 0, right: 0, yaw: 180, pitch: 0, ...make(p) })]);
      m.step();
      if (done(m.seats[0].player)) return m.seats[0].player;
    }
    assert.fail('never got there: ' + JSON.stringify(m.seats[0].player.times));
  };
  onto(m);
  p = play(() => ({}), p => p.times.said?.kind === 'count');
  assert.equal(p.health, 100);
  p = play(() => ({ to: [padAt(0, 1).x, padAt(0, 1).z] }), p => p.times.said?.kind === 'go');
  for (let id = 1; id <= 8; id++) {
    const calls = p.times.calls;
    p = play(p => ({ to: (({ x, z }) => [x, z])(padAt(p.times.n, p.times.ask.right)) }), p => p.times.calls > calls);
    assert.equal(p.times.said.kind, 'right');
  }
  assert.equal(p.times.n, 9);
  assert.ok(p.alive && p.y > level(8), 'high over the ice, and unhurt');
  assert.equal(m.snapshot().players[0].times.streak, 8);
});

test('in the room a wrong pad is a gib pad: the body is watched, goes to the Gib Shop, and comes back at the bottom of its floor', () => {
  const m = room();
  let seq = 0, p;
  const play = (make, done, most = 40 * HZ) => {
    for (let k = 0; k < most; k++) {
      p = m.seats[0].player;
      m.input(0, [command({ seq: ++seq, fwd: 0, right: 0, yaw: 180, pitch: 0, ...make(p) })]);
      m.step();
      if (done(m.seats[0].player)) return m.seats[0].player;
    }
    assert.fail('never got there: ' + JSON.stringify(m.seats[0].player.times));
  };
  const pad = (p, n) => (({ x, z }) => [x, z])(padAt(p.times.n, n));
  onto(m);
  p = play(() => ({ to: [padAt(0, 1).x, padAt(0, 1).z] }), p => p.times.said?.kind === 'go');
  for (let id = 1; id <= 3; id++) { const calls = p.times.calls; p = play(p => ({ to: pad(p, p.times.ask.right) }), p => p.times.calls > calls); }
  assert.equal(p.times.n, 4);
  const seed = p.times.seed, asked = p.times.ask, life = p.life, calls = p.times.calls, since = m.events.length;
  p = play(p => ({ to: pad(p, p.times.ask.right % 3 + 1) }), p => p.times.calls > calls);
  const at = m.tick;
  assert.ok(!p.alive && p.gibbed && !p.midlife, 'it comes apart on the pad, with no passage through the air');
  assert.equal(p.respawnAt, at + FLIGHT.out * HZ);
  assert.ok(Math.abs(p.y - CFG.eyeHeight - level(4)) < FLIGHT.dip + 0.01, 'where it landed');
  assert.deepEqual([p.times.said.kind, p.times.said.line, p.times.said.sum], ['miss', asked.line, asked.n], 'the sum it missed is kept, to be shown');
  const gib = m.events.slice(since).find(e => e.type === 'gib' && e.seat === 0);
  assert.ok(gib && Math.hypot(gib.at.x - p.x, gib.at.z - p.z) < 0.01);
  // Watched, it does not move, whatever is pushed. Then it is at the shop's door: the server takes it in from there.
  p = play(() => ({ fwd: 1, right: 1, to: [0, 0] }), q => q.midlife, FLIGHT.out * HZ + 5);
  assert.equal(m.tick, at + FLIGHT.out * HZ);
  assert.ok(!p.alive && p.midlife.phase === 'hall' && p.midlife.kind === 'air' && p.times.seed === seed);
  assert.ok(Math.hypot(p.x - gib.at.x, p.z - gib.at.z) < 0.01);
  // (server.mjs crossShop carries the run through the shop as `visit.run` and hands it back as `timesRun`.)
  // Back out of the shop: the body it left there falls through the shop's floor, and stands in the tower again.
  const s = m.seats[0], run = p.times;
  s.player = { ...m.fresh(0, life), alive: false, health: 0, gibbed: true, life, midlife: { ...p.midlife, phase: 'return' }, respawnAt: m.tick + 2, timesRun: run };
  p = play(() => ({}), p => p.alive, 10);
  assert.equal(p.life, life + 1);
  assert.equal(p.health, 100);
  assert.deepEqual([p.times.seed, p.times.n, p.times.free, p.times.streak, p.times.right], [seed, 1, true, 0, 3], 'the same run, at the bottom of its floor');
  assert.ok(!p.times.press && p.times.fall == null && !p.skyEntry && !p.sitting && !p.timesRun);
  assert.ok(Math.hypot(p.x - centre(1).x, p.z - centre(1).z) < 2 && p.y > level(1), 'set down over it');
  const then = p.times.calls;
  p = play(() => ({}), p => p.times.calls > then);
  assert.equal(p.times.said.kind, 'again', 'the first landing back is free');
  assert.ok(p.alive);
});

test('a full shop sends the body straight back to the bottom of its floor', () => {
  const m = room();
  let seq = 0;
  const step = make => { m.input(0, [command({ seq: ++seq, fwd: 0, right: 0, yaw: 180, pitch: 0, ...make(m.seats[0].player) })]); m.step(); return m.seats[0].player; };
  let p = onto(m);
  while (p.times.said?.kind !== 'go') p = step(() => ({ to: [padAt(0, 1).x, padAt(0, 1).z] }));
  while (p.alive) p = step(q => q.times.press ? {} : { to: (({ x, z }) => [x, z])(padAt(q.times.n, q.times.ask.right % pads(q.times.n) + 1)) });
  while (!p.midlife) p = step(() => ({}));
  p.midlife.phase = 'return'; p.respawnAt = m.tick + 1; // (what server.mjs does when the shop has no room)
  for (let k = 0; k < 5 && !p.alive; k++) p = step(() => ({}));
  assert.ok(p.alive && p.times.n === 1 && p.times.free && !p.midlife);
});

test('a place to land survives the wire and the bowl\'s own filter, and nothing else does', () => {
  const c = command({ seq: 1, fwd: 0, right: 0, yaw: 0, pitch: 0, to: [3.5, -19] });
  assert.deepEqual(c.to, [3.5, -19]);
  assert.deepEqual(bowlMovement(c, true).to, [3.5, -19]);
  for (const to of [[1], [1, NaN], 'x', [1, 2, 3], [1e9, 0]]) assert.equal(command({ seq: 1, fwd: 0, right: 0, yaw: 0, pitch: 0, to }).to, undefined);
});

test('the tower comes down off the ice and leaves bodies standing on it, and goes up again', () => {
  const m = room(1);
  onto(m);
  for (let k = 0; k < 30; k++) m.step();
  assert.ok(m.seats[0].player.times);
  m.setTimes(false);
  const p = m.seats[0].player;
  assert.equal(p.times, undefined);
  assert.ok(p.onGround && Math.abs(p.y - CFG.eyeHeight) < 1e-9);
  assert.equal(m.snapshot().bowlMode, ICE_BOWL);
  for (let k = 0; k < 30; k++) m.step();
  assert.ok(Math.abs(m.seats[0].player.y - CFG.eyeHeight) < .05, 'ordinary movement again');
  m.setTimes(true);
  assert.ok(!m.seats[0].player.times, 'the tower is back, and the body still walks the ice');
  assert.equal(m.snapshot().bowlMode, TIMES_BOWL);
  onto(m);
});
