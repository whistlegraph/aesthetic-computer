import test from 'node:test';
import assert from 'node:assert/strict';
import { HZ, move, slabOf, spawn, STAGE_HALF, SWIM_TICKS, SINK_TICKS, sinkPhase, skyEntry } from '../world.mjs';
import { WALK, walkBoxes } from '../bowl-walk.mjs';
import { shipBoxes } from '../bowl-ship.mjs';
import { command, reconcile } from '../net.mjs';
import { Match } from '../match.mjs';
import { fallDepth } from '../sfx.mjs';

const walls = [{ ...slabOf(STAGE_HALF), round: STAGE_HALF, ship: true }, ...shipBoxes, ...walkBoxes()];
const swimmer = () => ({ ...spawn(0), x:WALK.outer+5, z:0, y:-1, onGround:false });
const input = (seq, extra) => ({seq, yaw:0, pitch:15, fwd:0, right:0, buttons:0, ...extra});
const step = (p, cmd) => move(p, cmd, [], cmd.seq/HZ, walls, false, null, STAGE_HALF);

test('the sea allows two seconds of swimming, including surface jumps and no rescue line', () => {
  assert.equal(command(input(1, {climb:true})).climb, undefined);
  let p = swimmer(), jumped = false;
  for (let n=1; n<=2*HZ; n++) {
    p = step(p, input(n,{climb:true, buttons:+(n===HZ/2), right:.2}));
    jumped ||= !!p.leapt;
    assert.ok(!p.rope && !p.climb && p.alive && !sinkPhase(p));
    assert.equal(fallDepth(p, 100, true), null);
  }
  assert.ok(jumped && p.x !== swimmer().x && p.swimming);
  assert.equal(SWIM_TICKS, 2*HZ);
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
  assert.ok(q.y < p.y-12 && q.swimming);
  assert.deepEqual(reconcile(p, cmds, 0, [], 0, walls, false, null, STAGE_HALF).player,q);
});

test('one drowning, a short hold in the light, then a new life above the bowl', () => {
  const match = new Match();
  match.half = STAGE_HALF;
  match.setWalls(walls);
  const seat = match.join(), s = match.seats[seat];
  s.player = {...swimmer(), score:13};
  const tick = () => { match.input(seat,[input(match.tick+1)]); match.step(); };
  for (let i=0; i<15*HZ && s.player.alive; i++) tick();
  const p = s.player;
  assert.ok(!p.alive && p.drowned && p.fell && !p.gibbed);
  assert.equal(p.seaTicks, SWIM_TICKS + SINK_TICKS);
  assert.equal(s.deaths,1);
  assert.equal(fallDepth(p, 100, true), null);
  while (match.tick < p.respawnAt) tick();
  assert.ok(s.player.alive && s.player.skyEntry && s.player.reborn && !s.player.seaTicks);
  assert.equal(s.player.life,p.life+1);
  assert.equal(s.player.score,13);
  assert.ok(s.player.y > skyEntry(match.fresh(seat)).y - 1);
  for (let i=0; i<3*HZ; i++) tick();
  assert.ok(s.player.onGround && !s.player.reborn && !s.player.skyEntry);
  assert.equal(s.deaths,1);
});

test('breath lasts two seconds even with stalled and batched input', () => {
  const match = new Match();
  match.half = STAGE_HALF;
  match.setWalls(walls);
  const seat = match.join(), s = match.seats[seat];
  s.player = {...swimmer(), swimming:true, seaTicks:1};
  let seq = 0;
  for (let n=2; n<=SWIM_TICKS+SINK_TICKS; n++) {
    if (n===2 || n%12===0) match.input(seat, Array.from({length:6}, () => input(++seq)));
    match.step();
    assert.equal(s.player.seaTicks,n);
    assert.equal(s.player.sinkPitch != null,n>SWIM_TICKS);
  }
  assert.ok(s.player.drowned && s.deaths===1);
});
