// 🤸 The mat sunk in the bowl's court (2026-12-06, @jeffrey: "lets put a trampoline in center of bowl right now … it should be built into the bowl so you can skate over it").
import test from 'node:test';
import assert from 'node:assert/strict';
// The generic test world is the full stage. This needs the shipped bare roof.
const runner = process.env.NODE_TEST_CONTEXT;
delete process.env.NODE_TEST_CONTEXT;
const { Match } = await import('../match.mjs');
const { ObjectStore } = await import('../object-store.mjs');
const { BARE_STAGE, STAGE, STAGE_HALF, CFG, HZ, MAX_PLAYERS, direction, move, spawn, spawnPoint, skyEntry, roofBoxes } = await import('../world.mjs');
const { Trampoline, BOWL_TRAMPOLINE: mat, trampolineGeometry, trampolineHeight } = await import('../trampoline.mjs');
const { bowlTrampolineMat, bowlMatLight, RUBBER_REPEAT, videotramp, VIDEOTRAMP } = await import('../trampoline-props.mjs');
const { parseName } = await import('../textures.mjs');
const { skinOf, SKIN_FLOATS } = await import('../skin.mjs');
const { WASH_AT, DRAIN_AT, WASH_END, SEA_PERIOD, DRAIN_RADIUS, arrival, matOpening, bowlSurface } = await import('../bowl-ship.mjs');
const { WALK, walkTop } = await import('../bowl-walk.mjs');
const dry = WASH_END-WASH_AT;
const { BOWL_COURT } = await import('../skate-bowl.mjs');
const { reconcile } = await import('../net.mjs');
const { seatWatch } = await import('../trick-calls.mjs');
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

test('the round mat fits inside the court', () => {
  assert.deepEqual([mat.x, mat.z, mat.height], [0, 0, 0]);
  assert.ok(2 * mat.half >= 7 && 2 * mat.half <= 8 && mat.half + mat.ring < BOWL_COURT / 2);
  assert.ok(mat.dip < mat.pit && mat.pit < 0.46, 'the pit does not come out under the disc');
  assert.equal(trampolineHeight([], 0, 0, mat), 0);
});

test('the open mat is one solid colour across the entire sheet of Raxball rubber', () => {
  const rubber=12, rest=bowlTrampolineMat([],rubber), skin=skinOf(rest);
  assert.equal(bowlTrampolineMat([],rubber),rest);
  const colors=new Set();
  for (let n=0,s=0;n<rest.length;n+=18,s+=SKIN_FLOATS) {
    for (let j=0;j<3;j++) {
      const i=n+6*j, x=rest[i], z=rest[i+2];
      if (Math.hypot(x,z)<mat.half-.1) {
        assert.equal(rest[i+1],0,'nothing printed above the bed');
        assert.equal(skin[s],rubber);
      }
      if (skin[s]!==rubber) continue;
      const u=skin[s+1+2*j],v=skin[s+2+2*j];
      assert.ok(u>-65 && u<-62 && v>-65 && v<-62,'outside the rubber shader range');
      // (slid into the shader's window by whole repeats of the studs: the sheet has no seam)
      for (const off of [u+63.5-x*.8, v+63.5-z*.8]) assert.ok(Math.abs(off/RUBBER_REPEAT-Math.round(off/RUBBER_REPEAT))<1e-3);
      colors.add(rest.slice(i+3,i+6).join(','));
    }
  }
  assert.equal(colors.size,1);
  const preview=bowlTrampolineMat();
  assert.equal(skinOf(preview),null,'untextured preview');
  assert.deepEqual(preview,rest,'preview uses the same colour');
  assert.deepEqual(bowlTrampolineMat([],rubber),rest,'same bed upon rejoining');
});

test('a bounce shades the rubber and carries its studs down while both rails stay in place', () => {
  const bed=new Trampoline([],mat);
  bed.press(.03,-.05,-400);
  for (let i=0;i<5;i++) bed.step([],1/HZ);
  const rest=bowlTrampolineMat([],12), dip=bowlTrampolineMat(bed,12);
  assert.equal(skinOf(dip),skinOf(rest));
  assert.ok(dip[1]<-.2);
  for (let i=0;i<dip.length;i+=6) {
    const x=rest[i],z=rest[i+2];
    assert.equal(dip[i],x);
    assert.equal(dip[i+2],z);
    const y=Math.hypot(x,z)<mat.half-.01 ? trampolineHeight(bed,x,z) : rest[i+1];
    assert.ok(Math.abs(dip[i+1]-y)<1e-6);
    const shade=Math.hypot(x,z)<mat.half-.01 ? bowlMatLight(bed,x,z) : 1;
    for (let k=i+3;k<i+6;k++) assert.ok(Math.abs(dip[k]-rest[k]*shade)<1e-6);
  }
  // Smooth: the light turns with the slope of the dent, bright on the side that faces it, and no face shows.
  const lit=[-1,1].map(s=>bowlMatLight(bed,.03+s*1.1,-.05));
  assert.ok(bowlMatLight([],1,1)===1 && Math.abs(lit[0]-lit[1])>.15, `the two sides of the dent ${lit}`);
  const tones=new Map();
  for (let i=0;i<dip.length;i+=6) if (Math.hypot(dip[i],dip[i+2])<mat.half-.1) {
    const at=dip[i]+','+dip[i+2], tone=dip[i+3]/rest[i+3];
    assert.ok(Math.abs((tones.get(at)??tone)-tone)<1e-6, 'every corner at a point of the cloth takes the one light');
    tones.set(at,tone);
  }
  assert.equal(bowlTrampolineMat([],12),rest);
});

test('the videotramp is the cloth alone, wearing a running piece centred on the mat, inside a frame made without a cloth', () => {
  assert.deepEqual(parseName(VIDEOTRAMP), {kind:'kidlisp', ref:'bop', still:false, size:128});
  const piece=77, cloth=mat.half-.09, rest=videotramp([],piece), skin=skinOf(rest);
  assert.equal(videotramp([],piece),rest);
  let middle=false;
  for (let n=0,s=0;n<rest.length;n+=18,s+=SKIN_FLOATS) {
    assert.equal(skin[s],piece);
    for (let j=0;j<3;j++) {
      const i=n+6*j, x=rest[i], z=rest[i+2], u=skin[s+1+2*j], v=skin[s+2+2*j];
      assert.ok(Math.hypot(x,z)<=cloth+1e-6 && rest[i+1]===0);
      assert.ok(u>=0 && u<=1 && v>=0 && v<=1, 'the picture is not repeated');
      assert.ok(Math.abs(u-.5-x/(2*cloth))<1e-6 && Math.abs(v-.5+z/(2*cloth))<1e-6, 'north is the top of the picture');
      if (!x && !z) middle = Math.abs(u-.5)<1e-9 && Math.abs(v-.5)<1e-9;
    }
  }
  assert.ok(middle, 'the middle of the picture is the middle of the mat');
  const frame=bowlTrampolineMat([],12,true), whole=bowlTrampolineMat([],12);
  assert.equal(frame.length+rest.length, whole.length);
  for (let i=0;i<frame.length;i+=6) assert.ok(Math.hypot(frame[i],frame[i+2])>cloth-1e-3, 'no cloth in the frame');
  const bed=new Trampoline([],mat);
  bed.press(.03,-.05,-400);
  for (let i=0;i<5;i++) bed.step([],1/HZ);
  const dip=videotramp(bed,piece), rim=bowlTrampolineMat(bed,12,true);
  assert.equal(skinOf(dip),skin);
  assert.ok(dip[1]<-.2);
  for (let i=0;i<dip.length;i+=6) {
    assert.ok(Math.abs(dip[i+1]-trampolineHeight(bed,dip[i],dip[i+2]))<1e-6);
    for (let k=i+3;k<i+6;k++) assert.ok(dip[k]<=1.45 && Math.abs(dip[k]-Math.min(1.45,rest[k]*bowlMatLight(bed,dip[i],dip[i+2])))<1e-6);
  }
  // Where the springs meet the cloth, the frame goes down with it.
  const edge=[]; for (let i=0;i<rim.length;i+=6) if (Math.abs(Math.hypot(rim[i],rim[i+2])-cloth)<1e-3) edge.push(rim[i+1]-trampolineHeight(bed,rim[i],rim[i+2]));
  assert.ok(edge.length && edge.every(d=>Math.abs(d)<1e-6));
  assert.equal(videotramp([],piece),rest);
  assert.deepEqual(bowlTrampolineMat([],12),whole);
});

test('a walker steps on to the mat off the court with no step, and the cloth gives under the feet', () => {
  const w = walker(body(0, -mat.half - 2.2));
  let on = null;
  for (let i = 0; i < 400 && Math.hypot(w.p.x, w.p.z) > 0.2; i++) {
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
  for (let i = 0; i < 400 && w.p.z < mat.half + 1.2; i++) w.step({ fwd: 0.4 });
  assert.ok(w.p.onGround && !w.p.trampoline && feet(w.p) === 0);
});

test('a jump in the middle gains height bounce after bounce, and the page replays the same flight', () => {
  const start = body(0, 0), w = walker(start);
  const peaks = w.flights(15 * HZ, (i) => ({ buttons: i < 20 ? 1 : 0 }));
  assert.ok(peaks.length >= 5);
  for (let i = 1; i < 4; i++) assert.ok(peaks[i] > peaks[i - 1] + 1, `bounce ${i + 1}: ${peaks[i].toFixed(2)} m over ${peaks[i - 1].toFixed(2)}`);
  assert.ok(peaks[0] > 7 && peaks[3] > 30, 'the first jump clears the rim and three centred returns build to full height');
  assert.ok(Math.abs(peaks[4] - peaks[3]) < .1 && peaks[4] < 32, 'further landings stay at the cap');
  assert.ok(w.low >= -mat.dip - 1e-9 && w.low < -0.2, 'the cloth goes down under a landing, and not through the pit');
  assert.equal(Math.hypot(w.p.x, w.p.z), 0, 'and it stays where it bounced');
  const replay = reconcile(start, w.inputs, 0, [], 0, roof, false, null, H, undefined, new Trampoline([], mat), []);
  assert.deepEqual(replay.player, w.p);
});

test('the bowl counts each clean rebound once, keeps it through flight and clears it on a miss', () => {
  const w = walker({ ...body(0, 0), onGround: false, vy: -12, y: CFG.eyeHeight + .1 });
  const releases = [];
  for (let tick = 0; tick < HZ * 35 && releases.length < 8; tick++) {
    const before = w.p.trampolineBeat;
    const beat = w.step().trampolineBeat;
    if (before?.phase === 'compress' && beat.phase === 'rise') releases.push(beat.streak);
    else assert.equal(beat.streak, before?.streak ?? 0);
  }
  // Lift caps its bonus at six, but the combo keeps counting.
  assert.deepEqual(releases, [1, 2, 3, 4, 5, 6, 7, 8]);
  // Move sideways once the feet have cleared the moving cloth.
  w.step();
  w.p.x = mat.half * .5;
  for (let i = 0; i < HZ * 5 && w.p.trampolineBeat.streak; i++) w.step();
  assert.equal(w.p.trampolineBeat.result, 'partial');
  assert.equal(w.p.trampolineBeat.streak, 0);
  w.step();
  w.p.x = 0;
  for (let i = 0; i < HZ * 5 && !w.p.trampolineBeat.streak; i++) w.step();
  assert.equal(w.p.trampolineBeat.streak, 1);
  w.p.x = mat.half + mat.ring + .5;
  assert.equal(w.step().trampolineBeat, undefined);
});

test('a mat rising between input batches cannot erase a takeoff or restart the count', () => {
  // Release on the last command of a packet, first on jump one, then on jump two.
  for (const rest of [5, 4]) {
    const m = new Match();
    m.now = () => Date.UTC(2026, 11, 13, 0, 1, 30);
    m.half = H;
    m.setStageScheme('practice');
    m.setWalls(roof);
    const seat = m.join(), watch = seatWatch(), calls = [];
    m.seats[seat].player = body(0, 0);
    m.phase = 'playing';
    let seq = 0;
    for (let tick = 1; tick <= 6 * HZ && calls.length < 3; tick++) {
      if (tick % 4 === 1) {
        const batch = [];
        while (seq < tick) {
          seq++;
          batch.push({ seq, yaw: 0, pitch: 0, fwd: 0, right: 0, buttons: seq > rest && seq <= rest + 20 ? 1 : 0 });
        }
        m.input(seat, batch);
      }
      m.step();
      calls.push(...watch(m.seats[seat].player));
    }
    assert.deepEqual(calls, [1, 2, 3].map(count => ({ kind: 'count', game: 'bounce', count })));
  }
});

test('one tap starts a strong run through the inner half of the mat but the rail absorbs it', () => {
  const tap = (r) => walker(body(r * mat.half, 0)).flights(5 * HZ, i => ({ buttons: i === 0 ? 1 : 0 }));
  const centre = tap(0), halfway = tap(.5), rim = tap(.96);
  assert.ok(centre[0] > 4 && centre[1] > 8);
  assert.ok(halfway[0] > 1.5 && halfway[1] > halfway[0] && halfway[1] < centre[1]);
  assert.ok(rim[0] < 1 && rim[1] < rim[0] && rim.length === 2);
});

test('the mat carries a landing for three tenths of a second and springs back without a press', () => {
  const w = walker({ ...body(0, 0), onGround: false, vy: -12, y: CFG.eyeHeight + .1 });
  assert.equal(w.step().trampolineBeat.phase, 'compress');
  const contact = w.tick;
  while (w.tick - contact < HZ && w.p.trampoline) w.step();
  assert.equal(w.tick - contact + 1, HZ * .3);
  assert.equal(w.p.trampolineBeat.phase, 'rise');
  assert.ok(w.p.vy > 18);
});

test('a jump off the stone lands on the mat as a bounce, at any state of the cloth', () => {
  const w = walker(body(0, -2.6));
  const peaks = w.flights(400, (i) => ({ fwd: i < 12 ? 0.5 : 0, buttons: i > 3 && i < 8 ? 1 : 0 }));
  assert.ok(Math.hypot(w.p.x, w.p.z) < mat.half && peaks.length >= 2 && peaks[1] > 0.5, 'it came down on the mat and went up again');
  assert.ok(feet(w.p) > -mat.pit, 'never left on the floor of the pit');
});

// (2026-12-06, @jeffrey: "yeah go ahead": bodies arrived in the middle, on the cloth, and two on one screen inside each other.)
test('a seat arrives on the stone round the mat: no two in one place, each facing in, well inside the court, with one skateboard per player clear of all landings', () => {
  const m = new Match();
  m.half = H;
  m.setStageScheme('practice');
  m.setWalls(roof);
  const spots = Array.from({ length: MAX_PLAYERS }, () => m.seats[m.join()].player);
  assert.equal(m.bikes.length, MAX_PLAYERS);
  assert.equal(new Set(m.bikes.map(b => b.id)).size, MAX_PLAYERS);
  assert.ok(m.snapshot().players.every(p => p.wrist));
  for (const [i, b] of m.bikes.entries()) {
    assert.ok(b.id.startsWith('skateboard-'));
    for (const p of spots) assert.ok(Math.hypot(b.x - p.x, b.z - p.z) > .95);
    for (const q of m.bikes.slice(0, i)) assert.ok(Math.hypot(b.x - q.x, b.z - q.z) > 1);
  }
  assert.ok(!new ObjectStore().objects(STAGE).some(o=>o.item==='spraypaint'));
  assert.equal(spots.length, 16);
  for (const [i, p] of spots.entries()) {
    const r = Math.hypot(p.x, p.z), f = direction(p.yaw);
    assert.deepEqual([p.x, p.z, p.yaw], Object.values(spawnPoint(i, H)), 'the match and the page ask the one function');
    assert.ok(r >= 2.6 && r > mat.half + mat.ring + CFG.playerRadius && r < BOWL_COURT - 3, `seat ${i} at ${r.toFixed(2)} m`);
    assert.ok(Math.abs(f.x * p.x + f.z * p.z + r) < 1e-3, `seat ${i} looks at the middle`);
    for (const q of spots.slice(0, i)) assert.ok(Math.hypot(p.x - q.x, p.z - q.z) >= 1, `seats ${i} and ${q.seat} apart`);
  }
});

test('a fresh body\'s first jump is a jump off stone, and a sky drop comes down on its own spot, on stone', () => {
  const jump = (i) => ({ buttons: i < 6 ? 1 : 0 }), [stone] = walker(body(0, -8)).flights(120, jump);
  for (const seat of [0, 1, 5, 9]) {
    const at = spawnPoint(seat, H), w = walker({ ...spawn(seat, 1, H), sitting: false });
    const peaks = w.flights(120, jump);
    assert.ok(peaks.length === 1 && Math.abs(peaks[0] - stone) < 1e-9 && stone < 2, `seat ${seat}: one jump, the height of any off the court (${stone.toFixed(2)} m), not the mat's`);
    assert.ok(!w.p.trampoline && !w.bed.active && feet(w.p) === 0, 'the cloth had no part in it');
    const drop = walker(skyEntry(spawn(seat, 2, H)));
    assert.ok(feet(drop.p) > 25);
    for (let i = 0; i < 400 && !drop.p.onGround; i++) drop.step();
    for (let i = 0; i < 30; i++) drop.step();
    assert.ok(drop.p.onGround && !drop.p.skyEntry && !drop.p.trampoline && feet(drop.p) === 0 && !drop.bed.active, `seat ${seat}: down on the stone`);
    assert.deepEqual([drop.p.x, drop.p.z], [at.x, at.z]);
  }
});

test('walked on to the middle, the mat is still harmless: a sky drop lands as on stone, and getting up from sitting launches nothing', () => {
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

test('the practice court resumes with the centre mat on the shared wave clock', () => {
  assert.ok(BARE_STAGE);
  assert.equal(trampolineGeometry('practice', BARE_STAGE), mat);
  assert.equal(trampolineGeometry('flying-heads', BARE_STAGE),null);
  const m = new Match();
  const epoch = Date.UTC(2026,11,13) + (DRAIN_AT+2)*1000;
  m.now = () => epoch + m.tick*1000/HZ;
  m.half = H;
  m.setStageScheme('practice');
  m.setWalls(roof);
  m.resume({trampoline:new Trampoline([],mat).snapshot()});
  assert.equal(m.trampoline.geometry,mat);
  const seat = m.join();
  const initial = body(0,0);
  Object.assign(m.seats[seat].player,initial);
  m.phase = 'playing';
  const commands = [];
  for (let seq=1;seq<=HZ;seq++) {
    const cmd={seq,yaw:0,pitch:0,fwd:0,right:0,buttons:0};
    commands.push(cmd);
    m.input(seat,[cmd]);
    m.step();
  }
  const actual = m.seats[seat].player;
  assert.ok(actual.onGround && actual.trampoline && !actual.swimming);
  assert.ok(feet(actual)<0 && m.snapshot().trampoline.length);
  const predicted=reconcile(initial,commands,0,[],0,roof,false,null,H,null,new Trampoline([],mat),[],epoch).player;
  assert.ok(Math.abs(predicted.y-actual.y)<.001);
  assert.ok(predicted.trampoline);
});

test('the court is open where the mat is: no stone inside the pad, none lost outside it', () => {
  const r = mat.half + mat.ring, stones = flagstones(H, () => 0, { court: BOWL_COURT }), cut = holed(stones, mat.x, mat.z, r);
  const area = (list) => list.reduce((s, [a, b, c]) => s + Math.abs((b[0] - a[0]) * (c[2] - a[2]) - (c[0] - a[0]) * (b[2] - a[2])) / 2, 0);
  const near = (list) => list.filter((t) => t.slice(0, 3).every((p) => Math.hypot(p[0], p[2]) < 8));
  const inner = Math.min(...cut.flatMap((t) => t.slice(0, 3).map((p) => Math.hypot(p[0], p[2]))));
  assert.ok(inner > r * Math.cos(Math.PI / 40) - 1e-6);
  assert.ok(Math.abs(area(near(stones)) - area(near(cut)) - 20 * r * r * Math.sin(Math.PI / 20)) < 1e-6);
});

test('Origin leaves the walkway clear of wings, SMG and pickup pads', () => {
  const store = new ObjectStore();
  store.stageScheme = 'practice';
  const ids = store.objects(STAGE).map(o => o.id);
  assert.ok(!ids.includes('house-wings-stage'));
  assert.ok(!ids.includes('house-smg-stage'));
  assert.ok(!roof.some(box => box.walk === 'pad'));
});

// Count just the wave cargo.
const cargo = items => Array.from(items).filter(o => o.id.startsWith('spray-wave-'));

async function waveMatch() {
  const {BowlPaint} = await import('../bowl-paint.mjs');
  const m = new Match(), store = new ObjectStore();
  m.waveDeliveries = true;
  m.half = H;
  m.bowlPaint = new BowlPaint();
  m.setStageScheme('practice');
  m.setWalls(roof);
  store.stageScheme = m.stageScheme;
  let broadcasts = 0;
  m.onWaveItems = items => {
    store.waveItems = items;
    m.setObjects(store.objects(STAGE));
    broadcasts++;
  };
  const advance = (cycle, age) => {
    m.now = () => Date.UTC(2026,11,13) + (cycle*SEA_PERIOD + WASH_AT + age)*1000;
    m.step();
  };
  return {m,store,advance,get broadcasts() { return broadcasts; }};
}

test('a handover adds no board and leaving keeps another player on a borrowed board', async () => {
  const {m,advance} = await waveMatch();
  const a = m.join(), b = m.join(), borrowed = m.bikes[1];
  Object.assign(m.seats[a].player,body(borrowed.x,borrowed.z),{vz:2});
  m.input(a,[{seq:1, yaw:0, pitch:0, buttons:0, fwd:1, right:0, bike:true}]);
  advance(0,dry+1);
  assert.equal(borrowed.rider,a);
  m.handover(a);
  assert.equal(m.bikes.length,2);
  m.leave(b);
  advance(0,dry+2);
  assert.deepEqual(m.bikes,[borrowed]);
  assert.equal(borrowed.rider,a);
  assert.equal(m.join(),b);
  assert.equal(m.bikes.length,2);
  m.leave(a);
  assert.equal(m.bikes.length,1);
  assert.equal(m.bikes[0].rider,-1);
  m.setStageScheme('flying-heads');
  assert.equal(m.bikes.length,0);
  m.setStageScheme('practice');
  assert.equal(m.bikes.length,1);
  m.leave(b);
  assert.equal(m.bikes.length,0);
});

test('chalk arrives on the rim, draws, and stays out of Flying Heads', async () => {
  const {m,store,advance} = await waveMatch();
  const {sampleWaveItems} = await import('../net.mjs');
  const {CHALK_COLORS} = await import('../bowl-chalk.mjs');
  const sticks = () => [...m.items.values()].filter(o=>o.kind==='chalk');
  const seat = m.join();
  advance(0,-.1);
  assert.equal(sticks().length,0);
  advance(0,3);
  const [stick,second,third] = sticks();
  assert.equal(sticks().length,3);
  assert.equal(new Set(sticks().map(o=>o.chalkColor)).size,3);
  assert.ok(sticks().every(o=>CHALK_COLORS.includes(o.chalkColor) && o.drifting && o.y>2.49));
  const a = m.snapshot(), x = stick.x;
  advance(0,3+1/HZ);
  const b = m.snapshot();
  const shown = sampleWaveItems([a,b],a.tick+.5).find(o=>o.id===stick.id);
  assert.ok(Math.abs(shown.x-(x+stick.x)/2)<1e-6);
  Object.assign(m.seats[seat].player,body(stick.x,stick.z),{y:WALK.y+CFG.eyeHeight});
  advance(0,3+2/HZ);
  assert.equal(stick.holder,seat);
  advance(0,10);
  for (let i=10*HZ+1;i<=dry*HZ;i++) advance(0,i/HZ);
  assert.ok(second.y===walkTop(second.x,second.z) && second.y>=WALK.y);
  Object.assign(m.seats[seat].player,body(3,0));
  m.addChalk(seat,{x:3,y:0,z:0},stick);
  assert.equal(m.chalk[seat].at(-1).at(-1).color,stick.chalkColor);
  const left = stick.chalkLeft;
  assert.ok(left>0 && left<1);
  advance(1,9);
  assert.equal(cargo(m.snapshot().items).length,3);
  assert.equal(sticks().length,3);
  advance(2,9);
  assert.equal(sticks().length,4);
  assert.equal(m.items.get(stick.id),stick);
  assert.equal(stick.chalkLeft,left);
  assert.equal(stick.holder,seat);
  assert.ok(!m.items.has(second.id) && !m.items.has(third.id));
  const firstColors = [stick,second,third].map(o=>o.chalkColor);
  assert.ok(sticks().filter(o=>o!==stick).every(o=>!firstColors.includes(o.chalkColor)));
  stick.chalkLeft = .0001;
  m.addChalk(seat,{x:3.5,y:0,z:0},stick);
  assert.equal(stick.holder,-1);
  for (let i=1;i<=4*HZ;i++) advance(2,9+i/HZ);
  assert.equal(stick.chalkLeft,0);
  assert.ok(stick.awayUntil>m.tick);
  advance(4,9);
  assert.ok(!m.items.has(stick.id));
  store.stageScheme = 'flying-heads';
  assert.ok(!store.objects(STAGE).some(o=>o.item==='chalk'));
});

test('breakers deliver cans without duplicating or taking player skateboards', async () => {
  const wave = await waveMatch(), {m,store,advance} = wave;
  advance(0,-.1);
  assert.equal(m.bikes.length,0);
  advance(0,.1);
  const drift = m.bikes[0];
  assert.ok(drift.id.startsWith('skateboard-') && drift.y > CFG.eyeHeight + 2);
  advance(0,4);
  assert.ok(drift.y > CFG.eyeHeight && Math.hypot(drift.x,drift.z)>WALK.inner);
  advance(0,9);
  assert.ok(drift.y > CFG.eyeHeight + 2);
  assert.equal(wave.broadcasts,1);
  const seat = m.join();
  assert.equal(m.bikes.filter(b=>b.bowlSeat!=null).length,1);
  assert.ok(!m.bikes.includes(drift));
  const board = m.bikes.find(b=>b.bowlSeat===seat);
  Object.assign(m.seats[seat].player,body(board.x,board.z),{vz:2});
  m.input(seat,[{seq:1, yaw:0, pitch:0, buttons:0, fwd:1, right:0, bike:true}]);
  advance(0,dry+1); // mount on the dry court
  assert.equal(board.rider,seat);
  m.input(seat,[{seq:2,yaw:0,pitch:0,buttons:0,fwd:1,right:0}]);
  advance(1,.1);
  assert.equal(board.rider,-1);
  assert.ok(!m.seats[seat].player.bike);
  assert.equal(cargo(m.items.values()).length,3);
  assert.ok(cargo(store.objects(STAGE)).every(o=>o.item==='spraypaint' && o.geometry));
  advance(1,10);
  const can = cargo(m.items.values())[0], painter = m.join();
  Object.assign(m.seats[painter].player,body(can.x,can.z),{seat:painter,y:can.y+CFG.eyeHeight});
  advance(1,11);
  assert.equal(can.holder,painter);
  m.setObjects(store.objects(STAGE));
  assert.equal(m.items.get(can.id),can);
  advance(2,9);
  assert.equal(m.bikes.filter(b=>b.bowlSeat!=null).length,2);
  assert.equal(cargo(m.items.values()).length,3);
  assert.equal(can.holder,painter);
  advance(3,9);
  assert.equal(m.bikes.filter(b=>b.bowlSeat!=null).length,2);
  assert.equal(board.rider,-1);
  assert.equal(m.bikes[0],board);
  assert.equal(cargo(m.items.values()).length,4);
  assert.equal(wave.broadcasts,4);
  assert.equal(cargo(store.objects(STAGE)).length,4);
  assert.equal(cargo(m.snapshot().items).length,4);
});

test('wave gear settles smoothly on the rim', async () => {
  for (const cycle of [0,1]) {
    const {m,advance} = await waveMatch();
    advance(cycle,-.1);
    let previous;
    for (let i=0;i<HZ;i++) {
      advance(cycle,i/HZ);
      const heights = (cycle ? cargo(m.items.values()) : m.bikes).map(o=>o.y);
      assert.equal(heights.length,cycle ? 3 : 2);
      if (i>HZ*.35) heights.forEach((y,j)=>{
        assert.ok(Math.abs(y-previous[j])<.13, 'vertical step '+(y-previous[j]));
      });
      previous = heights;
    }
  }
});

test('loose decks preserve millimetre motion as the drain slows', async () => {
  const {m,advance} = await waveMatch();
  advance(0,-.1);
  advance(0,0);
  for (let i=0;i<HZ;i++) {
    advance(0,20+i/HZ);
    const b = m.bikes[0], [,x,y,z,yaw] = m.snapshot().bikes[0];
    assert.ok(Math.hypot(b.x-x,b.y-y,b.z-z)<.001);
    assert.ok(Math.abs(b.yaw-yaw)<=.051);
  }
});

test('wave cans glide between batches of four snapshots and pickups stay immediate', async () => {
  const {sampleWaveItems} = await import('../net.mjs');
  const {SnapshotClock} = await import('../presentation.mjs');
  const {m,advance} = await waveMatch();
  advance(1,-.1);
  const clock = new SnapshotClock(), history = [], shown = [];
  for (let frame=0;frame<120;frame++) {
    const now = frame*1000/(2*HZ);
    if (frame%8===0) for (let i=0;i<4;i++) {
      advance(1,2+history.length/HZ);
      const snap = m.snapshot();
      history.push(snap);
      clock.receive(snap.tick,now);
    }
    const tick = clock.sample(now);
    if (tick>=history[0].tick) shown.push(cargo(sampleWaveItems(history,tick))[0]);
  }
  assert.ok(shown.length>100);
  for (let i=1;i<shown.length;i++) {
    const a=shown[i-1], b=shown[i];
    const step=Math.hypot(a.x-b.x,a.y-b.y,a.z-b.z);
    assert.ok(step>0 && step<.04,'step '+step);
  }
  const can = shown.at(-1), held = {...can,holder:1}, released = {...can,x:can.x+.1};
  const tick = history.at(-1).tick;
  history.push({tick:tick+1,items:[held]});
  assert.equal(sampleWaveItems(history,tick-1)[0],held);
  history.push({tick:tick+2,items:[released]});
  assert.equal(sampleWaveItems(history,tick-1)[0],released);
  history.push({tick:tick+3,items:[]});
  assert.deepEqual(sampleWaveItems(history,tick-1),[]);
});

test('the mat closes under the next crest, then springs while the outer pool is still deep', () => {
  const bed = new Trampoline([],mat);
  let p = body(0,0), tick = 0;
  function step(seconds, buttons=0) {
    const cmd = {seq:++tick, yaw:0, pitch:0, fwd:0, right:0, buttons};
    p = move(p,cmd,[],tick/HZ,roof,false,null,H,undefined,bed,Date.UTC(2026,11,13)/1000+seconds);
    bed.step([p],1/HZ);
  }
  for (let i=0;i<HZ;i++) step(4+i/HZ);
  assert.ok(p.trampoline);
  for (let i=5*HZ;i<23*HZ;i++) {
    step(i/HZ);
    if (i/HZ >= arrival(0)) assert.ok(!p.trampoline && !p.trampolineBeat);
  }
  for (let i=0;i<HZ;i++) {
    step(23+i/HZ);
    assert.ok(!p.trampoline && !p.trampolineBeat);
  }
  assert.ok(p.swimming);
  for (let i=24*HZ;i<(DRAIN_AT+3)*HZ;i++) step(i/HZ);
  assert.equal(matOpening(DRAIN_AT),0);
  assert.equal(matOpening(DRAIN_AT+1.25),1);
  assert.equal(bowlSurface(DRAIN_AT+3,mat.half,0),-Infinity);
  assert.ok(bowlSurface(DRAIN_AT+3,mat.half+3.2,0)>2);
  assert.ok(!p.swimming && p.trampoline);
  let peak = 0;
  for (let i=0;i<2*HZ;i++) {
    step(DRAIN_AT+3+i/HZ, i<20 ? 1 : 0);
    peak = Math.max(peak,feet(p));
  }
  assert.ok(peak>2.5);
  for (const age of [WASH_END,SEA_PERIOD-.01,0,arrival(0)-1]) assert.equal(matOpening(age),1);
});

test('the drain gathers gear dropped in the water around the grate and leaves it on the dry court', async () => {
  const {m,store,advance} = await waveMatch();
  const radius = o => Math.hypot(o.x,o.z);
  const drain = (cycle,from,to) => {
    for (let i=from*HZ+1;i<=to*HZ;i++) advance(cycle,i/HZ-WASH_AT);
  };
  advance(0,-.1);
  advance(0,.1);
  advance(0,DRAIN_AT-WASH_AT);
  const board = m.bikes[0];
  Object.assign(board,{x:mat.half+3.2,z:0,y:2.47+CFG.eyeHeight});
  const start = {...board};
  drain(0,DRAIN_AT,DRAIN_AT+5);
  assert.ok(board.y>CFG.eyeHeight+1 && board.yaw!==start.yaw && radius(board)<radius(start));
  drain(0,DRAIN_AT+5,WASH_END);
  assert.ok(Math.abs(radius(board)-DRAIN_RADIUS-.65)<.1 && board.y===CFG.eyeHeight);
  assert.equal(m.snapshot().bikes[0][0],board.id);

  advance(1,.1);
  advance(1,DRAIN_AT-WASH_AT);
  const [can,...loose] = cargo(m.items.values());
  for (const [i,o] of [can,...loose].entries()) Object.assign(o,{x:mat.half+3.2,z:(i-1)*3,y:2.34});
  drain(1,DRAIN_AT,DRAIN_AT+3);
  assert.ok(can.y>1 && radius(can)<radius(can.home));
  const seat = m.join();
  Object.assign(m.seats[seat].player,body(can.x,can.z),{y:can.y+.9,swimming:true,onGround:false});
  drain(1,DRAIN_AT+3,DRAIN_AT+4);
  assert.equal(can.holder,seat);
  assert.ok(loose.every(o=>!o.spin), 'settling cans do not start spinning');
  drain(1,DRAIN_AT+4,WASH_END);
  drain(1,WASH_END,SEA_PERIOD+4); // The next burning front reaches the rim after 4.7 s.
  assert.ok(loose.every(o=>Math.abs(radius(o)-DRAIN_RADIUS-.08)<.1 && o.y>=0 && o.y<.05));
  assert.equal(can.holder,seat);
  const ids = [can,...loose].map(o=>o.id);
  assert.deepEqual(cargo(store.objects(STAGE)).map(o=>o.id),ids);
  assert.deepEqual(cargo(m.snapshot().items).map(o=>o.id),ids);
  drain(1,SEA_PERIOD+4,SEA_PERIOD+WASH_AT-1);
  assert.equal(can.holder,-1, 'the burning front makes the carrier drop the can');
});

test('a player can take a can still settling on the rim', async () => {
  const {m,advance} = await waveMatch();
  const seat = m.join();
  advance(1,-.1);
  advance(1,4);
  const can = cargo(m.items.values())[0];
  assert.ok(can.drifting && can.y>2);
  Object.assign(m.seats[seat].player,body(can.x,can.z),{y:WALK.y+CFG.eyeHeight});
  advance(1,4+1/HZ);
  assert.equal(can.holder,seat);
  advance(1,5);
  assert.equal(can.drifting,false);
});

test('B brings out a skimboard without taking a floating skateboard', async () => {
  const {mountTarget} = await import('../bike.mjs');
  const {m,advance} = await waveMatch();
  const seat = m.join(), board = m.bikes[0];
  Object.assign(board,{x:3,z:0});
  advance(0,9);
  assert.ok(board.y > CFG.eyeHeight+2);
  const swimmer = Object.assign(m.seats[seat].player,body(3,0),{y:3.03,swimming:true,onGround:false,vz:1});
  assert.equal(mountTarget(m.snapshot().bikes,swimmer),null);
  assert.equal(mountTarget(m.bikes,swimmer,null,m.tick),null);
  m.input(seat,[{seq:1,yaw:0,pitch:0,buttons:0,fwd:1,right:0,bike:true}]);
  advance(0,9+1/HZ);
  assert.equal(board.rider,-1);
  assert.ok(m.seats[seat].player.boat && !m.seats[seat].player.bike);
  m.input(seat,[{seq:2,yaw:0,pitch:0,buttons:0,fwd:1,right:0,bike:true}]);
  advance(0,9+2/HZ);
  assert.equal(board.rider,-1);
  assert.ok(m.seats[seat].player.swimming && !m.seats[seat].player.bike);
});

test('a wave unseats the rider, floats the board and leaves it rideable after draining', async () => {
  const {m,advance} = await waveMatch();
  const seat = m.join(), board = m.bikes[0];
  const mount = (seq,age) => {
    Object.assign(m.seats[seat].player,body(board.x,board.z),{swimming:false,vz:1});
    m.input(seat,[{seq,yaw:0,pitch:0,buttons:0,fwd:1,right:0,bike:true}]);
    advance(0,age);
  };
  mount(1,-2);
  assert.equal(board.rider,seat);
  m.input(seat,[{seq:2,yaw:0,pitch:0,buttons:0,fwd:1,right:0}]);
  advance(0,5);
  assert.equal(board.rider,-1);
  assert.ok(m.seats[seat].player.swimming && !m.seats[seat].player.monowheel);
  assert.ok(board.y > CFG.eyeHeight+2);
  for (let i=5*HZ+1;i<=(dry+1)*HZ;i++) advance(0,i/HZ);
  mount(3,dry+2);
  assert.equal(board.rider,seat);
});

test('prediction rejects a floating deck in the shallows and allows jumping over water', async () => {
  const {boardWaterline, voyage} = await import('../bowl-ship.mjs');
  const epoch = Date.UTC(2026,11,13)/1000;
  const board = ['skateboard-1',3,CFG.eyeHeight,0,0,-1,-1];
  const cmd = {yaw:0,pitch:0,buttons:0,fwd:1,right:0};
  const step = (p,age,bike=false) => move(p,{...cmd,bike},[],0,roof,false,null,H,board,null,epoch+age);
  const rider = step(body(3,0),5,true);
  assert.ok(rider.bike);
  board[2] += boardWaterline(voyage(epoch+10).wash,3,0);
  assert.ok(!step(body(3,0),10,true).bike);
  assert.ok(!step(rider,10).bike);
  const airborne = step({...rider,y:CFG.eyeHeight+4,onGround:false,vy:-1},15);
  assert.ok(airborne.bike);
  const landing = step({...airborne,y:CFG.eyeHeight+boardWaterline(voyage(epoch+15).wash,airborne.x,airborne.z)-.02},15);
  assert.ok(!landing.bike && !landing.monowheel);
});

test('the current collects a loose player deck without losing it or its seat', async () => {
  const {m,advance} = await waveMatch();
  const seat = m.join(), deck = m.bikes[0];
  Object.assign(deck,{x:9,z:0});
  for (let i=9*HZ;i<=dry*HZ;i++) advance(0,i/HZ);
  assert.equal(m.bikes.length,1);
  assert.equal(m.bikes[0].bowlSeat,seat);
  assert.ok(Math.abs(Math.hypot(deck.x,deck.z)-DRAIN_RADIUS-.65)<.1 && deck.y===CFG.eyeHeight);
});

test('the empty walkway ignores old button presses and shared waves still run', async () => {
  const { WAVE_BUTTON: panel } = await import('../stage-furniture.mjs');
  const m = new Match(), store = new ObjectStore();
  m.half = H;
  m.refreshWaveWalls = () => m.setWalls(roofBoxes(H, STAGE, m.stageScheme, m.wave, m.tick - m.waveChangedAt));
  m.stageChanged = () => {
    m.refreshWaveWalls();
    store.stageScheme = m.stageScheme;
    store.combatSlots = m.waves ? [0, 1] : null;
    m.setObjects(store.objects(STAGE));
  };
  m.setStageScheme('practice');
  const a = m.join(), b = m.join(), s = m.seats[a];
  const pose = { x: panel.x, y: panel.y, z: panel.z + 1.42, yaw: 180, pitch: 0, alive: true, bike: false, onGround: true };
  const press = { use: true, stageScheme: 'flying-heads' };
  assert.ok(!roof.some(w => w.fixture === 'schemeSwitch'));
  Object.assign(s.player, pose);
  m.useItem(s, press);
  assert.equal(m.stageScheme, 'practice');
  m.setStageScheme('flying-heads');
  assert.equal(m.stageScheme, 'flying-heads');
  assert.equal(m.openingWaveAt, m.tick + 3 * HZ);
  assert.ok(!m.walls.some(w => w.wavePlatform));
  for (const i of [a, b]) assert.equal(m.seats[i].player.y, CFG.eyeHeight);
  for (const wave of [1, 2, 7]) assert.strictEqual(roofBoxes(H, STAGE, 'flying-heads', wave, 25), roof);
  for (let i = 0; i < 3 * HZ; i++) m.step();
  assert.equal(m.wave, 1);
  assert.ok(m.heads.length);
  assert.ok(m.heads.every(head => head.y > 8 && head.vy < 0));
  m.damage(a, 150, -1);
  m.step();
  assert.equal(m.stageScheme, 'flying-heads');
  m.damage(b, 150, -1);
  m.step();
  assert.equal(m.stageScheme, 'practice');
  assert.ok(!m.walls.some(w => w.wavePlatform));
  assert.equal(m.bikes.length, 2);
});
