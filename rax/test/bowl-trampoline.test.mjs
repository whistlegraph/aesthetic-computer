// 🤸 The mat sunk in the bowl's court (2026-12-06, @jeffrey: "lets put a trampoline in center of bowl right now … it should be built into the bowl so you can skate over it").
import test from 'node:test';
import assert from 'node:assert/strict';
// The generic test world is the full stage. This needs the shipped bare roof.
const runner = process.env.NODE_TEST_CONTEXT;
delete process.env.NODE_TEST_CONTEXT;
const { Match } = await import('../match.mjs');
const { BARE_STAGE, STAGE, STAGE_HALF, CFG, HZ, move, spawn, spawnPoint, skyEntry, roofBoxes } = await import('../world.mjs');
const { Trampoline, BOWL_TRAMPOLINE: mat, trampolineGeometry, trampolineHeight } = await import('../trampoline.mjs');
const { BOWL_COURT } = await import('../skate-bowl.mjs');
const { reconcile } = await import('../net.mjs');
const { flagstones, holed } = await import('../flagstones.mjs');
if (runner !== undefined) process.env.NODE_TEST_CONTEXT = runner;

const H = STAGE_HALF, roof = roofBoxes(H, STAGE), feet = (p) => p.y - CFG.eyeHeight;
const body = (x, z) => ({ ...spawn(0), x, z, y: CFG.eyeHeight, yaw: 0, pitch: 0, onGround: true });
// A body and the bed under it, a tick at a time, as the match does it.
function walker(p, bed = new Trampoline([], mat)) {
  const w = { p, bed, tick: 0, inputs: [], low: 0 };
  w.step = (c = {}) => {
    const cmd = { seq: ++w.tick, yaw: 0, pitch: 0, fwd: 0, right: 0, buttons: 0, ...c };
    w.inputs.push(cmd);
    w.p = move(w.p, cmd, [], w.tick / HZ, roof, false, null, H, undefined, bed);
    bed.step([w.p], 1 / HZ);
    w.low = Math.min(w.low, ...bed.heights);
    return w.p;
  };
  // The top of each flight until the body next stands still on the cloth.
  w.flights = (ticks, cmd) => {
    const peaks = [];
    let peak = 0, up = false;
    for (let i = 0; i < ticks; i++) {
      w.step(cmd?.(i));
      if (!w.p.onGround) { up = true; peak = Math.max(peak, feet(w.p)); }
      else if (up) { peaks.push(peak); peak = 0; up = false; }
    }
    return peaks;
  };
  return w;
}

test('the numbers: a round mat in the middle of the court, its rest surface the floor, the pit inside the roof', () => {
  assert.ok(BARE_STAGE);
  assert.equal(trampolineGeometry('practice', true), mat);
  assert.deepEqual([mat.x, mat.z, mat.height], [0, 0, 0]);
  assert.ok(2 * mat.half >= 3 && 2 * mat.half <= 4 && mat.half + mat.ring < BOWL_COURT / 2);
  assert.ok(mat.dip < mat.pit && mat.pit < 0.46, 'the pit does not come out under the disc');
  assert.equal(trampolineHeight([], 0, 0, mat), 0);
});

test('a walker steps on to the mat off the court with no step, and the cloth gives under the feet', () => {
  const w = walker(body(0, -4));
  let on = null;
  for (let i = 0; i < 200 && Math.hypot(w.p.x, w.p.z) > 0.2; i++) {
    const was = w.p;
    w.step({ fwd: 0.4 });
    assert.ok(w.p.onGround && Math.abs(feet(w.p) - feet(was)) < 0.03, `no step at z=${w.p.z.toFixed(2)}`);
    if (w.p.trampoline && on === null) on = Math.hypot(w.p.x, w.p.z);
    if (!w.p.trampoline) assert.equal(feet(w.p), 0);
  }
  assert.ok(on < mat.half && on > mat.half - 0.3, 'the mat takes the feet at its rim');
  for (let i = 0; i < 40; i++) w.step();
  assert.ok(feet(w.p) < -0.02 && feet(w.p) > -0.2 && w.p.trampolineBeat.phase === 'ready', 'standing sinks it a little and launches nothing');
  // Off the far side, back on the stone.
  for (let i = 0; i < 200 && w.p.z < 3; i++) w.step({ fwd: 0.4 });
  assert.ok(w.p.onGround && !w.p.trampoline && feet(w.p) === 0);
});

test('a jump in the middle gains height bounce after bounce, and the page replays the same flight', () => {
  const start = body(0, 0), w = walker(start);
  const peaks = w.flights(600, (i) => ({ buttons: i < 20 ? 1 : 0 }));
  assert.ok(peaks.length >= 4);
  for (let i = 1; i < 4; i++) assert.ok(peaks[i] > peaks[i - 1] + 1, `bounce ${i + 1}: ${peaks[i].toFixed(2)} m over ${peaks[i - 1].toFixed(2)}`);
  assert.ok(peaks[0] > 2.5, 'the first is already more than a jump off the stone');
  assert.ok(w.low >= -mat.dip - 1e-9 && w.low < -0.2, 'the cloth goes down under a landing, and not through the pit');
  assert.equal(Math.hypot(w.p.x, w.p.z), 0, 'and it stays where it bounced');
  const replay = reconcile(start, w.inputs, 0, [], 0, roof, false, null, H, undefined, new Trampoline([], mat), []);
  assert.deepEqual(replay.player, w.p);
});

test('a jump off the stone lands on the mat as a bounce, at any state of the cloth', () => {
  const w = walker(body(0, -2.6));
  const peaks = w.flights(400, (i) => ({ fwd: i < 12 ? 0.5 : 0, buttons: i > 3 && i < 8 ? 1 : 0 }));
  assert.ok(Math.hypot(w.p.x, w.p.z) < mat.half && peaks.length >= 2 && peaks[1] > 0.5, 'it came down on the mat and went up again');
  assert.ok(feet(w.p) > -mat.pit, 'never left on the floor of the pit');
});

test('arriving in the middle is harmless: a sky drop lands as on stone, and getting up from sitting launches nothing', () => {
  assert.equal(Math.hypot(spawnPoint(0, H).x, spawnPoint(0, H).z), 0, 'bodies still arrive in the middle, on the mat');
  const drop = walker(skyEntry(body(0, 0)));
  let high = 0, landed = 0;
  for (let i = 0; i < 400; i++) {
    drop.step();
    if (drop.p.onGround && !landed) landed = i;
    if (landed) high = Math.max(high, feet(drop.p));
  }
  assert.ok(landed && high < 0.01 && drop.p.onGround && drop.p.trampoline, 'down from the sky and standing on the cloth, no bounce');
  const sat = walker({ ...body(0, 0), sitting: true });
  for (let i = 0; i < 90; i++) sat.step();
  assert.ok(sat.p.sitting && !sat.p.trampoline.charge);
  let up = 0;
  for (let i = 0; i < 90; i++) { sat.step({ fwd: i < 30 ? 0.4 : 0 }); up = Math.max(up, feet(sat.p)); }
  assert.ok(up < 0.05, 'walking off from a sit is a walk');
});

test('a skateboard crosses the middle as if the mat were plain court', () => {
  let seq = 0;
  const roll = (p, bed) => move(p, { seq: ++seq, yaw: 0, pitch: 0, fwd: 0, right: 0, buttons: 0 }, [], seq / HZ, roof, false, null, H, undefined, bed);
  for (const speed of [5, 15, 30]) {
    const on = move(body(0, -6), { seq: ++seq, yaw: 0, pitch: 0, fwd: 0, right: 0, buttons: 0, bike: true }, [], 0, roof, false, null, H,
      ['skateboard-1', 0, CFG.eyeHeight, -6, 0, -1, -1]);
    assert.equal(on.monowheel.type, 'skateboard');
    let over = { ...on, vz: speed, monowheel: { ...on.monowheel, speed } }, plain = structuredClone(over), crossed = 0;
    const bed = new Trampoline([], mat);
    for (let i = 0; i < 600 && over.z < 6; i++) {
      over = roll(over, bed); plain = roll(plain, null);
      bed.step([over], 1 / HZ);
      if (Math.hypot(over.x, over.z) < mat.half) crossed++;
      assert.ok(Math.abs(feet(over)) < 0.01 && over.onGround && !over.trampoline, `${speed} m/s: wheels on the court's level at z=${over.z.toFixed(2)}`);
      assert.equal(over.z, plain.z);
      assert.equal(over.monowheel.speed, plain.monowheel.speed, `${speed} m/s: no speed lost to the mat`);
    }
    assert.ok(crossed > 0 && over.z >= 6 && !bed.active, `${speed} m/s went across, the cloth unmoved`);
  }
});

test('the match has the mat on the bare roof, tells it in every snapshot, and keeps it over a restart', () => {
  const stage = () => {
    const m = new Match();
    m.half = H;
    m.setStageScheme('practice');
    m.setWalls(roof);
    m.join(); m.join();
    m.phase = 'playing';
    return m;
  };
  const m = stage(), p = m.seats[0].player;
  assert.equal(m.trampoline.geometry, mat);
  assert.deepEqual(m.snapshot().trampoline, []);
  Object.assign(p, { x: 0.5, z: 0.3, y: CFG.eyeHeight, sitting: false });
  for (let i = 1; i <= 14; i++) { m.input(0, [{ seq: i, yaw: 0, pitch: 0, fwd: 0, right: 0, buttons: 1 }]); m.step(); }
  const told = m.snapshot().trampoline;
  assert.ok(told.length === 50 && Math.min(...told.filter((_, i) => !(i % 2))) < -40, 'the cloth is down under the feet, in the snapshot');
  // The page makes its own from that, with the same numbers.
  const page = new Trampoline(told, trampolineGeometry(m.snapshot().stageScheme, BARE_STAGE));
  assert.equal(trampolineHeight(page, 0.5, 0.3), trampolineHeight(told, 0.5, 0.3, mat));
  const kept = JSON.parse(JSON.stringify(m.flight()));
  assert.deepEqual(kept.trampoline, told);
  const again = stage();
  again.resume(kept);
  assert.equal(again.trampoline.geometry, mat);
  assert.deepEqual(again.trampoline.snapshot(), told);
  // At rest there is nothing to keep, and a room made again has the mat all the same.
  const still = stage();
  assert.equal(still.flight()?.trampoline, undefined);
  still.resume(still.flight());
  assert.equal(still.trampoline.geometry, mat);
});

test('the court is open where the mat is: no stone inside the pad, none lost outside it', () => {
  const r = mat.half + mat.ring, stones = flagstones(H, () => 0, { court: BOWL_COURT }), cut = holed(stones, mat.x, mat.z, r);
  const area = (list) => list.reduce((s, [a, b, c]) => s + Math.abs((b[0] - a[0]) * (c[2] - a[2]) - (c[0] - a[0]) * (b[2] - a[2])) / 2, 0);
  const near = (list) => list.filter((t) => t.slice(0, 3).every((p) => Math.hypot(p[0], p[2]) < 8));
  const inner = Math.min(...cut.flatMap((t) => t.slice(0, 3).map((p) => Math.hypot(p[0], p[2]))));
  assert.ok(inner > r * Math.cos(Math.PI / 40) - 1e-6);
  assert.ok(Math.abs(area(near(stones)) - area(near(cut)) - 20 * r * r * Math.sin(Math.PI / 20)) < 1e-6);
});
