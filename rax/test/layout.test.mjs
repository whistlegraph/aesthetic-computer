import test from 'node:test';
import assert from 'node:assert/strict';
import {spawn, move, eyeHeightOf} from '../world.mjs';
import {command, reconcile} from '../net.mjs';
import {headUp} from '../trick-hud.mjs';

const step = (p, raw = {}, walls = []) => move(p, {yaw:0, pitch:0, right:0, fwd:0, ...raw}, [], 0, walls);
const tap = {posturePress:true, buttons:2};
function twice(p) { return step(step(step(p,tap)),tap); }

test('grounded double B goes flat, crawls at a low eye height and respects an overhead shelf', () => {
  let p = twice({...spawn(0),x:0,z:0,onGround:true});
  for(let i=0;i<20;i++) p=step(p);
  assert.equal(p.prone,true);
  assert.ok(eyeHeightOf(p)<.45 && Math.abs(p.y-eyeHeightOf(p))<.01);
  assert.ok(Math.abs(headUp(p))<.01);
  const shelf=[{type:'box',ceiling:true,xMin:-2,xMax:2,zMin:-2,zMax:2,yMin:.7,yMax:1.0}];
  p=step(p,tap,shelf);
  assert.equal(p.prone,true);
  p=step(p);
  p=step(p,tap);
  for(let i=0;i<12;i++) p=step(p);
  assert.equal(p.prone,undefined);
  assert.ok(p.y>1.65);
});
test('airborne double B lays out, one tap straightens, and pending inputs replay the same pose', () => {
  const start={...spawn(0),y:15,vy:4,onGround:false};
  const seqs=Array.from({length:15},(_,i)=>command({seq:i+1,yaw:0,pitch:0,right:0,fwd:0,buttons: i===0||i===3?2:0,posturePress:i===0||i===3}));
  let p=start;
  for(const c of seqs) p=step(p,c);
  assert.equal(p.prone,undefined);
  assert.equal(p.layoutT,1);
  assert.deepEqual(reconcile(start,seqs,0).player,p);
  for(let i=0;i<8;i++) p=step(p);
  p=step(p,tap);
  for(let i=0;i<10;i++) p=step(p);
  assert.equal(headUp(p),1);
  assert.equal(p.layout,undefined);
  let late=step(start,tap);
  for(let i=0;i<20;i++) late=step(late);
  assert.equal(step(late,tap).layout,undefined);
});

test('three quick taps of crouch duck, lay and then go limp, and a fourth stands', () => {
  for (const start of [{...spawn(0),x:0,z:0,onGround:true}, {...spawn(0),y:40,vy:4,onGround:false}]) {
    let p = step(step(twice(start)), tap);
    assert.equal(p.limp, true);
    p = step(p);
    assert.equal(p.rag, true);
    for (let i = 0; i < 30; i++) p = step(p);
    assert.ok(p.rag && p.ragAmount === 1);
    p = step(p, tap);
    assert.equal(p.limp, undefined);
    p = step(p);
    assert.equal(p.rag, undefined);
    assert.equal(p.layout, undefined);
    assert.equal(p.prone, undefined);
  }
});

test('three duck presses enter rag immediately from sitting, standing or midair and replay identically', () => {
  const ground={...spawn(0),x:0,z:0,onGround:true};
  for (const start of [ground,{...ground,sitting:true},{...ground,y:40,onGround:false}]) {
    const inputs=Array.from({length:33},(_,i)=>command({
      seq:i+1, yaw:0, pitch:0, right:0, fwd:i===32?1:0, buttons:0, posturePress:i%16===0,
    }));
    const p=inputs.reduce((p,c)=>step(p,c),start);
    assert.ok(p.rag && p.limp && !p.sitting && p.ragAmount>0);
    assert.equal(p.vz,0);
    assert.deepEqual(reconcile(start,inputs,0).player,p);
    const up=step(p,tap);
    assert.ok(!up.limp && !up.rag && !up.layout && !up.prone);
  }
});

test('holding duck is one press, and a late third press straightens', () => {
  let p=step({...spawn(0),x:0,z:0,onGround:true},tap);
  for(let i=0;i<30;i++) p=step(p,{buttons:2});
  assert.ok(!p.layout && !p.rag);
  p=twice(step(p));
  for(let i=0;i<30;i++) p=step(p);
  p=step(p,tap);
  assert.ok(!p.layout && !p.rag);
});
