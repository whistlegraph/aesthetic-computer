import test from 'node:test';
import assert from 'node:assert/strict';
import { bowlHeight, bowlRings, bowlRay } from '../skate-bowl.mjs';
import { spawn, move, droneSolidHit, surfaceHit, CFG } from '../world.mjs';
import { reconcile } from '../net.mjs';

const slab = { slab:true, round:14, shaftInset:.6, xMin:-14,xMax:14,zMin:-14,zMax:14,yMin:-.4,yMax:0 };
const terrain = x => bowlHeight(x, 0, 14);
test('rays and drone contact meet the drawn banks, rim and open air', () => {
  for (const x of [...bowlRings(14), 12.35, 13.29]) {
    const hit = surfaceHit({x,y:5,z:0}, {x:0,y:-1,z:0}, 10, [], 0, 14, null, slab);
    assert.ok(Math.abs(hit.t - (5-terrain(x))) < 1e-6);
  }
  assert.equal(bowlRay({x:14.01,y:4,z:0},{x:0,y:-1,z:0},10,14),null);
  const hit = bowlRay({x:0,y:1,z:0},{x:1,y:0,z:0},20,14);
  assert.ok(Math.abs(terrain(hit.t)-1) < 1e-6 && hit.normal.x < 0);
  assert.equal(bowlRay({x:18,y:1,z:0},{x:-1,y:0,z:0},10,14).t,4);
  assert.ok(Math.abs(droneSolidHit({x:13,y:5,z:0},{x:13,y:-1,z:0},[slab]).y-(.12+terrain(13)))<1e-6);
});

test('feet track both sides of a bank, replay the same path and drop from the coping', () => {
  const start={...spawn(0),x:9,y:CFG.eyeHeight,z:0};
  let p=start;
  const inputs=[];
  const step=(right, jump=false) => {
    const c={seq:inputs.length+1,yaw:0,pitch:0,right,fwd:0,buttons:jump?1:0};
    inputs.push(c); p=move(p,c,[],inputs.length/60,[slab],false,null,14);
  };
  while (p.x<13.5 && inputs.length<200) {
    step(-.6);
    assert.ok(p.onGround && Math.abs(p.y-CFG.eyeHeight-terrain(p.x))<1e-6);
  }
  assert.ok(p.y>CFG.eyeHeight+1.5);
  while (p.x>10 && inputs.length<400) step(.6);
  assert.ok(p.x<10 && p.onGround);
  const replay=reconcile(start,inputs,0,[],0,[slab],false,null,14).player;
  assert.deepEqual(replay,p);
  step(-1,true);
  assert.ok(!p.onGround && p.vy>0);
  p={...start,x:13.8,y:CFG.eyeHeight+terrain(13.8),vx:9};
  for(let i=0;i<12;i++) step(-1);
  assert.ok(p.x>14 && !p.onGround && p.y<CFG.eyeHeight+terrain(13.8));
});
