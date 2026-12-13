import test from 'node:test';
import assert from 'node:assert/strict';
import {spawn, move} from '../world.mjs';
import {command, reconcile} from '../net.mjs';

const step = (p, raw = {}) => move(p, {yaw:0, pitch:0, right:0, fwd:0, ...raw}, [], 0, []);
const hold = (p, raw, ticks) => { for (let i = 0; i < ticks; i++) p = step(p, raw); return p; };
const flick = (p, right) => hold(hold(p, {right}, 4), {}, 2);
const start = () => ({...spawn(0), x:0, z:0, onGround:true});
const winds = (p, n, side = -1) => { for (let k = 0; k < n; k++) p = flick(p, side); return p; };

test('two or more taps strafe without rotating the body or aim', () => {
  for (const side of [-1,1]) for (const taps of [2,6]) {
    const p = winds(start(), taps, side);
    assert.ok(Math.abs(p.x) > .1 && Math.abs(p.z) < .0001);
    assert.equal(p.yaw,0);
    assert.equal(p.spinRate,undefined);
    assert.equal(p.spinGesture,undefined);
    assert.equal(p.spinTurn,undefined);
  }
});

test('a saved spin clears on the next step', () => {
  const p = step({...start(),spinRate:504,spinTurn:125,spinSide:1,spinGesture:{frame:125}}, {fwd:1});
  assert.ok(p.z>0 && Math.abs(p.x)<.0001 && !p.spinTurn && !p.spinGesture && !p.spinRate);
});

test('pending inputs replay the same strafe', () => {
  const seqs = Array.from({length:40}, (_, i) => command({seq:i+1, yaw:0, pitch:0, fwd:0, right: i % 6 < 4 ? -1 : 0}));
  let p = start();
  for (const c of seqs) p = step(p, c);
  assert.equal(p.spinRate, undefined);
  assert.deepEqual(reconcile(start(), seqs, 0).player, p);
});
