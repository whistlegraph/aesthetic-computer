import test from 'node:test';
import assert from 'node:assert/strict';
import {descent,swim,drop,warning,gate,lift} from '../midlife.mjs';
const dt=1/60;
function run(s,cmd,seconds) {
  for (let i=0;i<Math.round(seconds/dt);i++) s=swim(s,cmd,dt);
  return s;
}
const forward={fwd:1}, idle={fwd:0};
test('idle, held movement from the fall, and stale input cannot enter',()=>{
  for (const input of [idle,forward,null]) {
    const s=run(descent(),input,drop+.05);
    assert.equal(s.phase,'return');
    assert.equal(s.z,0);
  }
  const s=run(swim(descent(),idle,dt),forward,1);
  assert.equal(run(s,null,drop+.2).phase,'return');
});
test('a late stroke can still reach the entrance, missing it cannot',()=>{
  const late=run(descent(),idle,warning+.6);
  const near=run(late,forward,2);
  assert.ok(near.y>late.y && near.z<gate.z);
  assert.equal(run(near,forward,.25).phase,'lock');
  const miss=run(late,{fwd:1,right:-1},4);
  assert.ok(miss.x<0 && miss.z<gate.z);
  assert.equal(run(miss,idle,drop+.1).phase,'return');
});
test('the lock opens into a hall, with a separate return lift',()=>{
  const s=run(swim(descent(),idle,dt),forward,4);
  assert.equal(s.phase,'hall');
  const rest=run(s,idle,30);
  assert.equal(rest.phase,'hall');
  const left=run(rest,{right:-1},(gate.x-lift.x)/4);
  assert.equal(run(left,forward,2.25).phase,'return');
});
