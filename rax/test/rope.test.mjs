import test from 'node:test';
import assert from 'node:assert/strict';
import { CFG, HZ, move, slabOf, spawn, STAGE_HALF } from '../world.mjs';
import { WALK, walkBoxes } from '../bowl-walk.mjs';
import { shipBoxes } from '../bowl-ship.mjs';
import { ROPE, fallen, ropeAnchor, ropePoints } from '../rope.mjs';
import { command } from '../net.mjs';

// (A test's own roof is square and furnished: the raft's solids are put together here as roofBoxes does on the bare stage.)
const walls = [{ ...slabOf(STAGE_HALF), round: STAGE_HALF, ship: true }, ...shipBoxes, ...walkBoxes()];
let seq = 0;
const step = (p, cmd = {}) => move(p, { seq: ++seq, yaw: 0, pitch: 0, fwd: 0, right: 0, buttons: 0, ...cmd }, [], seq / HZ, walls, false, null, STAGE_HALF);
const swimmer = () => { let p = { ...spawn(0), x: WALK.outer + 3, z: 0, y: 0, onGround: false }; for (let k = 0; k < HZ * 3; k++) p = step(p); return p; };

test('off the raft the drone keeps over the rim on the body\'s bearing, its string down', () => {
  const p = swimmer();
  assert.ok(p.swimming && fallen(p, p.y - CFG.eyeHeight));
  assert.deepEqual(p.rope, ropeAnchor(p.x, p.z));
  assert.ok(Math.hypot(p.rope.x, p.rope.z) > WALK.inner && Math.hypot(p.rope.x, p.rope.z) < WALK.railAt && p.rope.y === +(WALK.y + ROPE.over).toFixed(3));
  const on = step({ ...spawn(0), x: 0, z: 0, y: CFG.eyeHeight, onGround: true });
  assert.equal(on.rope, undefined, 'none for a body in the bowl');
  assert.equal(command({ seq: 1, yaw: 0, pitch: 0, fwd: 0, right: 0, buttons: 0, climb: true }).climb, true);
});

test('without a wrist the rail line pulls a swimmer aboard and releases even with X held', () => {
  let p = step({...swimmer(),wrist:false,rope:null});
  assert.equal(p.rope.y,WALK.y+WALK.rail);
  for (let k=0;k<HZ*10;k++) p = step(p,{climb:true});
  assert.ok(!p.climb && !p.rope && !p.swimming && p.onGround);
  assert.ok(Math.abs(p.y-CFG.eyeHeight-WALK.y)<.01);
});

test('holding drop climbs the string out of the sea to hang under the drone; jump is faster; letting go drops the body on the deck', () => {
  const climb = (fast) => {
    let p = swimmer(), ticks = 0;
    const target = p.rope.y - ROPE.hang;
    while (ticks < HZ * 20 && Math.hypot(p.x - p.rope.x, p.y - target, p.z - p.rope.z) > 0.05) { p = step(p, { climb: true, buttons: fast ? 1 : 0 }); ticks++; assert.ok(p.climb && !p.swimming); }
    return { p, ticks };
  };
  const slow = climb(false), fast = climb(true);
  assert.ok(slow.ticks < HZ * 8, `up in ${slow.ticks / HZ} s`);
  assert.ok(fast.ticks < slow.ticks * 0.65, `jump hastens it: ${fast.ticks} against ${slow.ticks}`);
  let p = slow.p;
  for (let k = 0; k < HZ; k++) p = step(p, { climb: true });
  assert.ok(Math.abs(p.y - (p.rope.y - ROPE.hang)) < 0.05 && !p.onGround, 'it hangs there');
  p = step(p);
  assert.ok(!p.climb && p.vy >= ROPE.hop - 1, 'a hop on letting go');
  for (let k = 0; k < HZ * 3; k++) p = step(p);
  assert.ok(p.onGround && Math.abs(p.y - CFG.eyeHeight - WALK.y) < 0.3, `on the deck: ${p.y}`);
  assert.equal(p.rope, undefined, 'and the string is taken up');
});

test('letting go half way falls back to the sea, the string still down; the drawn string is taut on a climb and sags otherwise', () => {
  let p = swimmer();
  for (let k = 0; k < HZ; k++) p = step(p, { climb: true });
  const high = p.y;
  for (let k = 0; k < HZ * 4; k++) p = step(p);
  assert.ok(p.y < high - 1 && p.swimming && p.rope);
  const taut = ropePoints({ x: 0, y: 8, z: 0 }, [4, 0, 0], true), slack = ropePoints({ x: 0, y: 8, z: 0 }, [4, 0, 0], false);
  assert.deepEqual(taut[5], [2, 4, 0]);
  assert.ok(slack[5][1] < 4 && slack[0][1] === 8 && slack.at(-1)[1] === 0);
});
