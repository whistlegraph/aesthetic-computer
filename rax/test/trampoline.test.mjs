import test from 'node:test';
import assert from 'node:assert/strict';
import {
  Trampoline,
  TRAMPOLINE as mat,
  TRAMPOLINE_STEPS,
  TRAMPOLINE_POSTS,
  TRAMPOLINE_TIMING,
  sampleTrampoline,
  trampolineHeight,
  clothSample,
  clothHeights,
  sampledHeight,
  BOWL_TRAMPOLINE,
  TOWER_TRAMPOLINE,
} from '../trampoline.mjs';
import { rackFor, nadesFor, wingsFor, chalkFor } from '../armory.mjs';
import { PICKUP } from '../hitboxes.mjs';
import { stageFurnitureBoxes } from '../stage-furniture.mjs';
import { WHEEL_BAYS } from '../monowheel.mjs';
import { bowlHeight } from '../skate-bowl.mjs';
import { DT, move, spawn, eyeHeightOf, STAGE, STAGE_HALF, CFG } from '../world.mjs';
import { command, reconcile } from '../net.mjs';
import { Match } from '../match.mjs';

const body = (seat = 0, offset = 0, drop = 0) => ({
  ...spawn(seat),
  x: mat.x + offset,
  y: mat.height + 1.7 + drop,
  z: mat.z,
  onGround: drop === 0,
});
const cmd = (seq, buttons = 0) => command({ seq, buttons, fwd: 0, right: 0, yaw: 0, pitch: 0 });
const advance = (bed, p, c) => move(p, c, [], c.seq*DT, [], false, null, 16, null, bed);
function runDrop(offset, drop) {
  let p = body(0, offset, drop),
    min = mat.height,
    inContact = false;
  const bed = new Trampoline();
  for (let i = 0; i < 160; i++) {
    p = advance(bed, p, cmd(i + 1));
    bed.step([p], DT);
    min = Math.min(min, trampolineHeight(bed, p.x, p.z));
    if (inContact && !p.trampoline && p.vy > 0) return { launch: p.vy, dip: mat.height - min };
    inContact = !!p.trampoline;
  }
  assert.fail('no rebound');
}

test('incoming fall speed loads the cloth, the pinned edges absorb more than the centre', () => {
  const hard = runDrop(0, 5),
    soft = runDrop(0, 1),
    edge = runDrop(mat.half - 0.17, 5);
  assert.ok(hard.launch > soft.launch + 5 && hard.launch > edge.launch + 4);
  assert.ok(hard.dip > soft.dip + 0.12 && hard.dip > edge.dip + 0.26);
  // 🎯 (Landed in the middle the mat gives back more than it took, so a run climbs; at the rim it gives back less.)
  assert.ok(hard.launch > Math.sqrt(2 * 28 * 5), 'a bounce in the middle climbs');
  assert.ok(edge.launch < Math.sqrt(2 * 28 * 5), 'a bounce at the rim loses energy');
});

test('feet follow loaded cloth, a central crouch charges a 10 m launch and a held tuck lands a triple', () => {
  const bed = new Trampoline();
  let p = body(),
    seq = 0;
  function step(buttons, fwd=0) {
    p = advance(bed, p, {...cmd(++seq, buttons), fwd});
    bed.step([p], DT);
  }
  for (let i = 0; i < 130; i++) step(0);
  const loaded = trampolineHeight(bed, mat.x, mat.z);
  assert.ok(loaded < mat.height - 0.08 && p.trampoline);
  for (let i = 0; i < 90; i++) step(2);
  assert.equal(p.trampoline.charge, 1);
  assert.ok(trampolineHeight(bed, mat.x, mat.z) < loaded - 0.05);
  for (let i=0; i<TRAMPOLINE_TIMING.release; i++) step(3);
  assert.equal(p.onGround, false);
  assert.ok(p.vy >= 23.8 && p.vy <= 26);
  let peak = 0,
    flight = 0;
  while (!p.onGround && flight < 145) {
    step(2,-.35);
    peak = Math.max(peak, p.y - eyeHeightOf(p));
    flight++;
  }
  assert.ok(peak > 10 && flight > 99, { peak, flight });
  assert.equal(p.footAward.name, 'triple backflip');
});

test('a second player landing disturbs the first, border is pinned and unloaded mesh settles', () => {
  const bed = new Trampoline();
  let a = body(0, 0.24),
    b,
    passengerSpeed = 0;
  for (let i = 0; i < 200; i++) {
    if (i === 130) b = { ...body(1, -0.22, 1.7), vy: -18 };
    a = advance(bed, a, cmd(i + 1));
    if (b) b = advance(bed, b, cmd(i + 1));
    bed.step([a, b], DT);
    assert.equal(trampolineHeight(bed, mat.x + mat.half, mat.z), mat.height);
    if (b) passengerSpeed = Math.max(passengerSpeed, a.vy);
  }
  assert.ok(passengerSpeed > 1.65, 'the common net returns some energy to the other rider');
  for (let i = 0; i < 600; i++) bed.step([], DT);
  assert.deepEqual(bed.snapshot(), []);
});

test('an acknowledged state replays pending trampoline inputs with shared loads; wave switch clears it', () => {
  const m = new Match();
  m.setStageScheme('practice');
  m.half = 16;
  const s = m.join(),
    r = m.join();
  m.phase = 'playing';
  m.seats[s].player = body(s, -0.22);
  m.seats[r].player = body(r, 0.4);
  for (let i = 1; i <= 75; i++) {
    for (const id of [s, r]) m.input(id, [cmd(i)]);
    m.step();
  }
  const snap = m.snapshot(),
    pending = [cmd(76, 2), cmd(77, 2), cmd(78, 2)];
  const restored = new Trampoline(snap.trampoline);
  const local = reconcile(
    snap.players[s],
    pending,
    75,
    [],
    snap.tick,
    [],
    false,
    null,
    16,
    undefined,
    restored,
    snap.players,
  );
  for (const c of pending) {
    m.input(s, [c]);
    m.input(r, [cmd(c.seq)]);
    m.step();
  }
  assert.ok(Math.abs(local.player.y - m.seats[s].player.y) < 0.0015);
  assert.ok(
    Math.abs(trampolineHeight(restored, mat.x, mat.z) - trampolineHeight(m.trampoline, mat.x, mat.z)) < 0.0015,
  );
  m.setStageScheme('flying-heads');
  assert.equal(m.snapshot().trampoline, undefined);
  assert.ok(!m.seats[s].player.trampoline);
  m.setStageScheme('practice');
  assert.deepEqual(m.snapshot().trampoline, []);
});

test('a spectator samples the same pair of ticks as the remote body', () => {
  const bed = new Trampoline();
  bed.press(mat.x, mat.z, -320);
  bed.step([], DT);
  const low = bed.snapshot();
  const history = [{ tick: 4, trampoline: [] }, { tick: 7, trampoline: low }, { tick: 10 }];
  const halfway = sampleTrampoline(history, 5.5);
  assert.equal(trampolineHeight(halfway, mat.x, mat.z), (mat.height + trampolineHeight(low, mat.x, mat.z)) / 2);
  assert.equal(sampleTrampoline(history, 8), low);
  assert.equal(sampleTrampoline(history, 10), undefined);
});

test('the entire trampoline frame has flat ground, room to walk, and no pickup or vehicle underneath', () => {
  const rim = mat.half + 0.3; // padded rails and corner feet, including their width
  const dx = (x) => Math.max(0, Math.abs(x - mat.x) - rim);
  const dz = (z) => Math.max(0, Math.abs(z - mat.z) - rim);
  for (const item of [
    ...rackFor(STAGE),
    ...nadesFor(STAGE),
    ...wingsFor(STAGE),
    ...chalkFor(STAGE),
    ...WHEEL_BAYS,
  ]) {
    assert.ok(Math.hypot(dx(item.x), dz(item.z)) > PICKUP.reach + CFG.playerRadius, item.id);
  }
  for (const box of stageFurnitureBoxes().filter((b) => !b.fixture.startsWith('trampoline'))) {
    const gapX = Math.max(0, box.xMin - (mat.x + rim), mat.x - rim - box.xMax);
    const gapZ = Math.max(0, box.zMin - (mat.z + rim), mat.z - rim - box.zMax);
    assert.ok(Math.hypot(gapX, gapZ) > CFG.playerRadius, box.fixture);
  }
  for (const x of [mat.x - rim, mat.x + rim])
    for (const z of [mat.z - rim, mat.z + rim]) assert.equal(bowlHeight(x, z, STAGE_HALF), 0);
});

test('the wings bag equips its visitor and leaves the trampoline player unequipped in either seat order', () => {
  const [bag] = wingsFor(STAGE);
  for (const riderSeat of [0, 1]) {
    const m = new Match();
    m.half = STAGE_HALF;
    m.setStageScheme('practice');
    m.setObjects([...rackFor(STAGE), ...nadesFor(STAGE), bag]);
    m.join();
    m.join();
    m.phase = 'playing';
    const wingSeat = 1 - riderSeat;
    Object.assign(m.seats[wingSeat].player, { x: bag.x, z: bag.z });
    m.seats[riderSeat].player = body(riderSeat);
    for (let i = 0; i < 100; i++) m.step();
    assert.equal(m.worn(wingSeat)?.id, bag.id);
    assert.equal(m.worn(riderSeat), null);
    assert.equal(m.seats[riderSeat].player.wings, undefined);
    assert.ok(m.seats[riderSeat].player.trampoline);
  }
});

test('a body walks beneath the bed; a head lifts its underside, never becoming a rider', () => {
  const fixed = stageFurnitureBoxes(),
    bed = new Trampoline();
  let p = { ...spawn(0), x: mat.x, z: mat.z - mat.half - 0.5, y: CFG.eyeHeight, onGround: true };
  const step = (buttons = 0, fwd = 0) => {
    p = move(p, { yaw: 0, pitch: 0, buttons, fwd, right: 0 }, [], 0, fixed, false, null, 16, null, bed);
    bed.step([p], DT);
  };
  for (let i = 0; i < 25; i++) {
    step(0, 1);
    assert.equal(p.trampoline, undefined);
    assert.ok(Math.abs(p.y - CFG.eyeHeight) < 0.01);
  }
  assert.ok(Math.abs(p.z - mat.z) < 1);
  let peak = 0,
    raised = 0;
  for (let i = 0; i < 38; i++) {
    step(i === 0 ? 1 : 0);
    peak = Math.max(peak, p.y);
    raised = Math.max(raised, trampolineHeight(bed, p.x, p.z) - mat.height);
    assert.equal(p.trampoline, undefined);
    assert.equal(p.trampolineBeat, undefined);
  }
  assert.ok(peak > CFG.eyeHeight + 0.4 && peak < mat.height);
  assert.ok(raised > 0.015);
  assert.ok(p.onGround);
});
test('the west treads reach the full mat from the flat court and walking off returns to the roof', () => {
  const fixed = stageFurnitureBoxes(),
    bed = new Trampoline();
  const bottom = TRAMPOLINE_STEPS[0];
  let p = { ...spawn(0), x: bottom.xMin - 0.5, z: mat.z, y: CFG.eyeHeight, onGround: true };
  for (let i = 0; i < 40; i++) {
    p = move(p, { yaw: 90, pitch: 0, buttons: 0, fwd: 1, right: 0 }, [], 0, fixed, false, null, 16, null, bed);
    bed.step([p], DT);
  }
  assert.ok(p.trampoline && p.y - eyeHeightOf(p) > mat.height - 0.25);
  for (let i = 0; i < 90; i++) {
    p = move(
      p,
      { yaw: 90, pitch: 0, buttons: 0, fwd: i < 28 ? 1 : 0, right: 0 },
      [],
      0,
      fixed,
      false,
      null,
      16,
      null,
      bed,
    );
    bed.step([p], DT);
  }
  assert.equal(p.trampoline, undefined);
  assert.equal(p.trampolineBeat, undefined);
  assert.ok(p.onGround && Math.abs(p.y - CFG.eyeHeight) < 0.01);
  for (const support of [...TRAMPOLINE_STEPS, ...TRAMPOLINE_POSTS]) {
    assert.ok(fixed.includes(support));
    assert.ok(!stageFurnitureBoxes(false).includes(support));
  }
});
function bounceChain(offset = 0) {
  const bed = new Trampoline();
  let p = body(0, offset, 3), seq = 0;
  return (startAt) => {
    for (let i = 0; i < 400; i++) {
      const prior = p.trampoline;
      const held = startAt != null && (prior ? prior.ticks + 1 >= startAt : startAt === 0);
      p = advance(bed, p, cmd(++seq, Number(held)));
      bed.step([p], DT);
      if (prior && !p.trampoline && p.vy > 0) return p.trampolineBeat;
    }
    assert.fail('expected rebound');
  };
}
test('the mat releases on its own; landing nearer the middle lifts higher, with no button held', () => {
  const chain = bounceChain();
  const first = chain(0), second = chain(null), third = chain(null);
  assert.equal(first.load,1);
  assert.equal(second.result,'good');
  assert.equal(third.streak,3);
  assert(third.launch > second.launch);
  // (Held or not, a bounce in the middle gives the same: the button plays no part once bouncing.)
  const held = bounceChain(), idle = bounceChain();
  held(0); idle(0);
  assert.equal(held(0).launch, idle(null).launch);
  // (Off to one side gives less, and near the rim least.)
  const near = bounceChain(mat.half * 0.4), edge = bounceChain(mat.half - .2);
  near(0); edge(0);
  const n = near(null), e = edge(null);
  assert.equal(n.result,'partial');
  assert.equal(e.result,'miss');
  assert(second.launch > n.launch && n.launch > e.launch);
});

test('prediction from a mid-compression snapshot agrees on automatic takeoff and streak', () => {
  const m = new Match();
  m.half = 16;
  m.setStageScheme('practice');
  const seat = m.join();
  m.phase = 'playing';
  m.seats[seat].player = body(seat);
  let seq = 0;
  while (m.seats[seat].player.trampolineBeat?.phase !== 'compress' && seq < 180) {
    m.input(seat, [cmd(++seq,1)]);
    m.step();
  }
  const snap = m.snapshot();
  assert.equal(snap.players[seat].trampolineBeat.phase, 'compress');
  const pending = Array.from({length:24},()=>cmd(++seq,1));
  const bed = new Trampoline(snap.trampoline);
  const predicted = reconcile(
    snap.players[seat],
    pending,
    snap.acks[seat],
    [],
    snap.tick,
    [],
    false,
    null,
    16,
    undefined,
    bed,
    snap.players,
  ).player;
  for (const c of pending) {
    m.input(seat, [c]);
    m.step();
  }
  const actual = m.seats[seat].player;
  assert.deepEqual(predicted.trampolineBeat, actual.trampolineBeat);
  assert.equal(actual.trampolineBeat.result, 'good');
  assert.equal(actual.trampolineBeat.streak, 1);
  assert.ok(Math.abs(predicted.y - actual.y) < 0.002);
});

test('the full roof has a round pinned rim and shares its contacts and samples across the wire', async () => {
  const { TOWER_TRAMPOLINE: g } = await import('../trampoline.mjs');
  const bed = new Trampoline([],g);
  const at = (x,z) => ({...body(0), x,z,y:g.height+CFG.eyeHeight});
  const rider = at(8,6), outside = at(10,10);
  let p = rider;
  for (let i=0;i<35;i++) {
    p = advance(bed,p,cmd(i+1));
    bed.step([p],DT);
  }
  assert(p.trampoline);
  assert(trampolineHeight(bed,8,6) < g.height-.02);
  for (const angle of [0,.7,2.9,4.3]) {
    assert(Math.abs(trampolineHeight(bed,g.half*Math.cos(angle),g.half*Math.sin(angle))-g.height)<1e-8);
  }
  assert.equal(advance(bed,outside,cmd(1)).trampoline,undefined);
  const packed = bed.snapshot(), peer = new Trampoline(packed,g);
  assert.equal(trampolineHeight(peer,8,6),trampolineHeight(packed,8,6,g));
  const before = {tick:1,stageScheme:'practice',trampoline:[200]};
  const after = {tick:3,stageScheme:'tower-trampoline',trampoline:packed};
  assert.equal(sampleTrampoline([before,after],2),before.trampoline);
});

test('a place on the cloth worked out once reads the height the long way gives', () => {
  for (const g of [BOWL_TRAMPOLINE, TOWER_TRAMPOLINE, mat]) {
    const bed = new Trampoline([], g);
    for (let k = 0; k < bed.heights.length; k++) bed.heights[k] = Math.sin(k * 1.7) * .3;
    // (The edge is pinned: only the inner nodes move, as on the wire.)
    for (let j = 0; j < 7; j++) for (let i = 0; i < 7; i++) if (!i || !j || i === 6 || j === 6) bed.heights[j * 7 + i] = 0;
    for (const state of [bed, bed.snapshot()]) {
      const heights = clothHeights(state);
      for (let n = 0; n < 400; n++) {
        const x = g.x + Math.sin(n * 12.9898) * g.half * 1.1, z = g.z + Math.cos(n * 78.233) * g.half * 1.1;
        const long = trampolineHeight(state, x, z, g), short = sampledHeight(heights, clothSample(g, x, z));
        assert.ok(Math.abs(long - short) < 1e-12, `${g.half} ${x},${z}: ${long} ${short}`);
      }
    }
  }
});
