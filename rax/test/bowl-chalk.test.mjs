import test from 'node:test';
import assert from 'node:assert/strict';
import { drawBowlStroke } from '../bowl-chalk.mjs';
import { BOWL_SIDES, bowlHeight } from '../skate-bowl.mjs';
const half=14;
function stroke(points) {
  const triangles=[];
  drawBowlStroke(points,half,(...corners)=>triangles.push(corners));
  return triangles;
}
function roof(x,z) {
  const sector=2*Math.PI/BOWL_SIDES;
  const normal=(Math.floor(Math.atan2(x,z)/sector)+.5)*sector;
  return bowlHeight(Math.min(half,(x*Math.sin(normal)+z*Math.cos(normal))/Math.cos(sector/2)),0,half);
}
test('chalk drapes over the court, each bank face and the coping with bounded depth separation',()=>{
  const triangles=stroke([{x:8,z:.3},{x:13.96,z:.6}]);
  assert.ok(triangles.length>50);
  for(const corners of triangles) {
    const [a,b,c]=corners;
    for(const [x,y,z] of [...corners,a.map((n,k)=>(n+b[k]+c[k])/3)]) {
      const gap=y-roof(x,z);
      assert.ok(gap>.013 && gap<.029, 'visible surface clearance '+gap);
    }
  }
});
test('single taps have pigment, duplicate samples are stable, and leaving the roof breaks a stroke',()=>{
  const start={x:1,z:0},end={x:3,z:0};
  assert.deepEqual(stroke([start,start]),stroke([start]));
  assert.equal(stroke([start]).length,8);
  for(const face of stroke([start,{x:20,z:0},end])) {
    assert.ok(face.every(p=>p[0]<1.1) || face.every(p=>p[0]>2.9));
  }
  for(const face of stroke([{x:13.98,z:0},{x:14,z:0}])) for(const [x,,z] of face)
    assert.ok(Math.hypot(x,z)<=half+.00001);
});
