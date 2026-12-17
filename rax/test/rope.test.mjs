import test from 'node:test';
import assert from 'node:assert/strict';
import { CFG, HZ, move, slabOf, spawn, STAGE_HALF, SWIM_TICKS, SINK_TICKS, sinkPhase, skyEntry } from '../world.mjs';
import { WALK, walkBoxes } from '../bowl-walk.mjs';
import { shipBoxes } from '../bowl-ship.mjs';
import { command, reconcile } from '../net.mjs';
import { Match } from '../match.mjs';
import { DROWNING_BPM, seaPulse, stepVitals } from '../gait.mjs';
import { fallDepth } from '../sfx.mjs';

const walls = [{ ...slabOf(STAGE_HALF), round: STAGE_HALF, ship: true }, ...shipBoxes, ...walkBoxes()];
const swimmer = () => ({ ...spawn(0), x:WALK.outer+5, z:0, y:-1, onGround:false });
const input = (seq, extra) => ({seq, yaw:0, pitch:15, fwd:0, right:0, buttons:0, ...extra});
const step = (p, cmd) => move(p, cmd, [], cmd.seq/HZ, walls, false, null, STAGE_HALF);

test('the first kick lands on the rising jump beyond the rail, with no reset at splashdown', () => {
  const r = {dt:1/HZ,vf:0,vs:0};
  let p = {...spawn(0), x:0, z:WALK.inner+.8, y:WALK.y+CFG.eyeHeight, vz:7, onGround:true};
  let first;
  for (let n=0; n<2*HZ; n++) {
    p = step(p,input(n,{fwd:1,buttons:+!n,jumpPressed:!n}));
    const at = n*1000/HZ;
    const depth = fallDepth(p,100,true);
    const phase = r.heartPhase;
    stepVitals(r,0,false,false,100,at,p,depth);
    if (p.swimming) {
      assert.ok(r.bpm >= 184 && r.panic > 0);
      assert.ok(Math.abs(r.heartPhase - (phase + r.bpm/60/HZ)%1)<1e-6);
      return;
    }
    if (depth == null) {
      assert.equal(seaPulse(r,at,false),null);
    } else if (!first) {
      first = p;
      assert.ok(p.vy>0 && r.beat && r.bpm>=150);
      assert.equal(depth,0);
      const edge = ms => seaPulse(r,at+ms,false)[0];
      assert.ok(edge(0)>.5 && edge(169)>edge(150)*3);
    } else assert.ok(r.bpm>=150);
  }
  assert.fail('did not reach the sea');
});

test('a skipped death frame cracks once, then the return kicks resume', () => {
  const r = {dt:1/HZ,vf:0,vs:0};
  const dive = {...swimmer(),life:1,seaTicks:SWIM_TICKS+SINK_TICKS-1};
  const back = skyEntry(spawn(0,2,STAGE_HALF),true);
  stepVitals(r,0,false,false,100,0,dive);
  stepVitals(r,0,false,false,100,300,back);
  assert.equal(r.monitor,'flatline');
  assert.ok(!r.beat);
  assert.deepEqual(seaPulse(r,300,true),[0,1]);
  stepVitals(r,0,false,false,100,400,back);
  assert.ok(!r.monitor && !r.beat);
  stepVitals(r,0,false,false,100,500,back);
  assert.ok(r.beat && !r.monitor);
  assert.deepEqual(seaPulse(r,500,true),[-.8,0]);
});

test('a fast fall flows through splashdown and the last surface stroke', () => {
  let p = {...swimmer(), y:8, vy:0, pitch:15};
  for (let n=1; n<=2*HZ; n++) {
    const before = p;
    p = step(p, input(n));
    if (!p.swimming) continue;
    if (p.seaTicks === 1) {
      assert.ok(before.vy < -18 && p.vy < .85 * before.vy);
      assert.ok(Math.abs((p.y-before.y)*HZ - before.vy) < 1.5);
    }
    assert.ok(p.vy <= -18 && p.y < before.y, 'keep dive speed through the surface');
    if (p.seaTicks > SWIM_TICKS/2) {
      assert.ok(p.pitch < before.pitch && before.pitch - p.pitch < 6);
      assert.ok(Math.abs(p.vy - before.vy) < .6);
    }
    if (p.seaTicks === SWIM_TICKS + .3*HZ) break;
  }
  assert.equal(p.pitch, -87);
  assert.equal(p.seaTicks, SWIM_TICKS + .3*HZ);
});

test('jumping out releases the camera and reentry starts turning gently', () => {
  let p = {...swimmer(), y:0, vy:0, pitch:15};
  for (let n=1; n<=16; n++) p = step(p, input(n));
  assert.ok(p.pitch < 15);
  p = step(p, input(17, {buttons:1, jumpPressed:true}));
  assert.ok(p.leapt && p.sinkPitch == null && p.sinkLookTick == null);
  for (let n=18; !p.swimming && n<2*HZ; n++) p = step(p, input(n));
  assert.ok(p.swimming && p.seaTicks === SWIM_TICKS);
  assert.ok(p.pitch > 13 && p.pitch <= 15);
});

test('the sea pulls an idle player straight under without crouching', () => {
  assert.equal(command(input(1, {climb:true})).climb, undefined);
  let p = swimmer();
  for (let n=1; n<=SWIM_TICKS; n++) {
    const y = p.y;
    p = step(p, input(n));
    assert.ok(p.y < y && p.swimming);
    assert.ok(!p.rope && !p.climb && p.alive && !sinkPhase(p));
    assert.equal(fallDepth(p, 100, true), null);
  }
  assert.ok(p.y < swimmer().y - 1);
  assert.equal(SWIM_TICKS, .4*HZ);
  assert.equal(SINK_TICKS, 1.25*HZ);
  const cmds = Array.from({length:SINK_TICKS}, (_,i)=>input(i+1, {pitch:52, buttons:1, fwd:1}));
  let q = p;
  for (const c of cmds) {
    q = step(q, c);
    if (c.seq === HZ/2) {
      assert.equal(q.pitch, -87);
      assert.ok(q.y < p.y - 4);
    }
    assert.equal(fallDepth(q, 100, true), c.seq/SINK_TICKS);
  }
  assert.equal(q.pitch,-87);
  assert.ok(q.y < p.y-18 && q.swimming);
  assert.deepEqual(reconcile(p, cmds, 0, [], 0, walls, false, null, STAGE_HALF).player,q);
});

test('a held stroke moves through the dissolve, flatline and the ring without a neutral packet', () => {
  const match = new Match({now:()=>Date.UTC(2026,11,13)});
  match.half = STAGE_HALF;
  match.setWalls(walls);
  const seat = match.join(), s = match.seats[seat];
  s.player = {...swimmer(), swimming:true, seaTicks:SWIM_TICKS};
  let z=0;
  for (let i=0;i<3*HZ;i++) {
    const c=input(i+1,{fwd:1,pitch:0});
    const prediction = reconcile(s.player,[c],i,[],i,walls,false,null,STAGE_HALF).player;
    match.input(seat,[c]);
    match.step();
    const p=s.player;
    assert.deepEqual(p.midlife,prediction.midlife);
    assert.ok(p.midlife.z>z);
    z=p.midlife.z;
    if (i===SINK_TICKS-1) {
      assert.ok(p.drowned && Math.abs(p.midlife.elapsed)<1e-6);
      assert.ok(z>6);
    }
  }
  assert.equal(s.player.midlife.phase,'hall');
  assert.equal(s.deaths,1);
});

test('one drowning, a short hold in the light, then a new life above the bowl', () => {
  const match = new Match();
  // Keep an overtopping wave from turning the landing into a swim.
  match.now = () => Date.UTC(2026, 11, 13);
  match.half = STAGE_HALF;
  match.setWalls(walls);
  const seat = match.join(), s = match.seats[seat];
  s.player = {...swimmer(), score:13};
  const rig = {dt:1/HZ, vf:0, vs:0};
  let peak = 0, beatsUnderwater = 0, cracks = 0;
  const tick = () => {
    match.input(seat,[input(match.tick+1)]);
    match.step();
    const p = s.player;
    stepVitals(rig, seat, false, false, p.health, match.tick*1000/HZ, p);
    if (p.seaTicks <= SWIM_TICKS) assert.ok(rig.bpm >= 184 && rig.bpm <= 204);
    if (rig.monitor === 'flatline') {
      cracks++;
      assert.deepEqual(seaPulse(rig,rig.vitalsAt,false),[0,1]);
    }
    if (p.alive && sinkPhase(p)) {
      peak = Math.max(peak, rig.bpm);
      if (rig.beat) { assert.equal(rig.monitor,'beep'); beatsUnderwater++; }
    }
    if (p.drowned) assert.deepEqual([rig.bpm, rig.beat, rig.inhale], [0, false, false]);
  };
  for (let i=0; i<15*HZ && s.player.alive; i++) tick();
  const p = s.player;
  assert.ok(!p.alive && p.drowned && p.fell && !p.gibbed);
  assert.equal(p.seaTicks, SWIM_TICKS + SINK_TICKS);
  assert.equal(s.deaths,1);
  assert.equal(fallDepth(p, 100, true), null);
  assert.ok(Math.round(peak) === DROWNING_BPM && beatsUnderwater >= 4);
  while (match.tick < p.respawnAt) tick();
  assert.equal(cracks,1);
  assert.ok(rig.beat && rig.bpm > 185 && seaPulse(rig,rig.vitalsAt,true)[0] < -.7);
  assert.ok(s.player.alive && s.player.skyEntry && s.player.reborn && !s.player.seaTicks);
  assert.equal(s.player.life,p.life+1);
  assert.equal(s.player.score,13);
  assert.ok(s.player.y > skyEntry(match.fresh(seat)).y - 1);
  assert.equal(skyEntry(match.fresh(seat)).vy, -3, 'ordinary arrivals still start gently');
  assert.ok(s.player.vy <= -22, 'return at the speed of the dive');
  const start = match.tick;
  for (let i=0; i<3*HZ && !s.player.onGround; i++) {
    const before = s.player;
    tick();
    if (!s.player.onGround) assert.ok(s.player.vy <= before.vy, 'no braking above the deck');
    else assert.ok(before.vy < -25 && before.vy > -32, 'land at cruising speed');
  }
  assert.ok(match.tick-start < 1.4*HZ);
  assert.ok(s.player.onGround && !s.player.reborn && !s.player.skyEntry);
  assert.ok(rig.bpm < 115 && !rig.panic);
  assert.equal(seaPulse(rig,rig.vitalsAt,false),null);
  assert.equal(s.deaths,1);
});

test('the plunge stays on time with stalled and batched input', () => {
  const match = new Match();
  match.now = () => Date.UTC(2026, 11, 13);
  match.half = STAGE_HALF;
  match.setWalls(walls);
  const seat = match.join(), s = match.seats[seat];
  s.player = {...swimmer(), swimming:true, seaTicks:1};
  let seq = 0;
  for (let n=2; n<=SWIM_TICKS+SINK_TICKS; n++) {
    if (n===2 || n%12===0) match.input(seat, Array.from({length:6}, () => input(++seq)));
    match.step();
    assert.equal(s.player.seaTicks,n);
    if (n <= SWIM_TICKS/2) assert.equal(s.player.sinkPitch, undefined);
    if (n > SWIM_TICKS) assert.ok(s.player.sinkPitch != null);
  }
  assert.ok(s.player.drowned && s.deaths===1);
});
