import test from 'node:test';
import assert from 'node:assert/strict';
import {descent,swim,drop,warning,gate,lift} from '../midlife.mjs';
import {drawMidlife} from '../midlife-view.mjs';
const dt=1/60;
const close=(actual,expected)=>assert.ok(Math.abs(actual-expected)<1e-6,actual+' vs '+expected);
function run(s,cmd,seconds) {
  for (let i=0;i<Math.round(seconds/dt);i++) s=swim(s,cmd,dt);
  return s;
}
const forward={fwd:1}, idle={fwd:0};
test('idle, held movement from the fall, and stale input cannot enter',()=>{
  for (const input of [idle,forward,{buttons:1},{buttons:2},null]) {
    const s=run(descent(),input,drop+.05);
    assert.equal(s.phase,'return');
    assert.equal(s.z,0);
  }
  const s=run(swim(descent(),idle,dt),forward,1);
  const gap=run(s,null,.3);
  close(gap.y,s.y);
  close(gap.z,run(s,null,.15).z);
  assert.equal(run(s,null,drop+.4).phase,'return');
});
test('a late stroke can still reach the entrance, missing it cannot',()=>{
  const late=run(descent(),idle,warning+.6);
  const level=run(late,forward,3);
  assert.equal(level.y,late.y);
  assert.ok(level.z<gate.z);
  const towardGate={fwd:1,pitch:17};
  const near=run(late,towardGate,2);
  assert.ok(near.y>late.y && near.z<gate.z);
  assert.equal(run(near,towardGate,.4).phase,'lock');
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

test('each axis moves independently from entry, diagonals share one speed',()=>{
  const start=swim(descent(),idle,dt);
  for(const sign of [-1,1]) {
    const side=run(start,{right:sign},.5);
    close(side.x,sign*2.5); close(side.y,start.y); close(side.z,0);
    const along=run(start,{fwd:sign},.5);
    close(along.z,sign*2.5); close(along.y,start.y); close(along.x,0);
    const vertical=run(start,{buttons:sign>0?1:2},.5);
    close(vertical.y-start.y,sign*2.5); close(vertical.z,0); close(vertical.x,0);
  }
  const diagonal=run(start,{fwd:-1,right:1,buttons:1},.5);
  assert.ok(diagonal.x>0 && diagonal.y>0 && diagonal.z<0);
  close(Math.hypot(diagonal.x,diagonal.y-start.y,diagonal.z),2.5);
  const analog=run(start,{right:.1,fwd:.4},.5);
  close(analog.x,.25); close(analog.z,1);
  assert.equal(run(start,{buttons:2},1).phase,'return');
  const raised=run(start,{buttons:1},.5);
  assert.ok(run(raised,null,1).y<raised.y);
});
test('the camera, stroke and strafe agree when looking away from the gate',()=>{
  const start=swim(descent(),idle,dt);
  const right=run(start,{yaw:270,fwd:1},.5);
  close(right.x,2.5); close(right.z,0);
  const strafe=run(start,{yaw:270,right:1},.5);
  close(strafe.x,0); close(strafe.z,-2.5);
  const turn={yaw:155,pitch:-30};
  const moved=run(start,{...turn,fwd:1},.5);
  close(moved.y-start.y,-1.25);
  assert.ok(moved.x<0 && moved.z<0);
  const camera=(eye,aim)=>{
    close(aim.x-eye.x,-moved.x/2.5);
    close(aim.y-eye.y,(moved.y-start.y)/2.5);
    close(aim.z-eye.z,moved.z/2.5);
  };
  drawMidlife({look(){},camera,draw(){}},start,1,0,true,turn);
  const back=run(moved,{...turn,fwd:-1},.5);
  close(back.x,0); close(back.y,start.y); close(back.z,0);
});
