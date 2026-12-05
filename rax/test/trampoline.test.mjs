import test from 'node:test';
import assert from 'node:assert/strict';
import { Trampoline, TRAMPOLINE as mat, sampleTrampoline, trampolineHeight } from '../trampoline.mjs';
import { rackFor, nadesFor, wingsFor } from '../armory.mjs';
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
const advance = (bed, p, c) => move(p, c, [], 0, [], false, null, 16, null, bed);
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
  assert.ok(hard.launch < Math.sqrt(2 * 28 * 5), 'a passive bounce loses energy');
});

test('feet follow loaded cloth, a central crouch charges a 10 m launch and a held tuck lands a triple', () => {
  const bed = new Trampoline();
  let p = body(),
    seq = 0;
  function step(buttons) {
    p = advance(bed, p, cmd(++seq, buttons));
    bed.step([p], DT);
  }
  for (let i = 0; i < 130; i++) step(0);
  const loaded = trampolineHeight(bed, mat.x, mat.z);
  assert.ok(loaded < mat.height - 0.08 && p.trampoline);
  for (let i = 0; i < 90; i++) step(2);
  assert.equal(p.trampoline.charge, 1);
  assert.ok(trampolineHeight(bed, mat.x, mat.z) < loaded - 0.05);
  step(3); // jump from a fully loaded bed; keep the same crouch through takeoff
  assert.equal(p.onGround, false);
  assert.ok(p.vy >= 23.8 && p.vy <= 26);
  let peak = 0,
    flight = 0;
  while (!p.onGround && flight < 145) {
    step(2);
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
  for (const item of [...rackFor(STAGE), ...nadesFor(STAGE), ...wingsFor(STAGE), ...WHEEL_BAYS]) {
    assert.ok(Math.hypot(dx(item.x), dz(item.z)) > PICKUP.reach + CFG.playerRadius, item.id);
  }
  for (const box of stageFurnitureBoxes()) {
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
