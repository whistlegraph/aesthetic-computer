import assert from 'node:assert/strict';
import test from 'node:test';
import { CFG } from '../world.mjs';
import { breathe, newSpine } from '../spine.mjs';
import { swingMedallion } from '../jungle-medallion.mjs';
import { wornMedallion } from '../jungle-art.mjs';

const body=()=>({...newSpine(),ox:0,oy:0,oz:0,cy:1,sy:0,cr:1,sr:0,cp:1,sp:0});

test('the jewel trails the wearer, swings through a stop and settles at different frame rates',()=>{
  for (const fps of [24,60,120]) {
    const fl=body(), s={};
    let lag=0, returnArc=0, brake=0, lift=0;
    for (let i=0;i<=fps*6;i++) {
      const t=i/fps, air=Math.max(t-3,0);
      fl.ox=7*Math.min(.5,t);
      fl.oz=6*Math.min(.75,Math.max(t-1,0));
      fl.oy=Math.max(0,CFG.jumpVelocity*air-CFG.gravity*air*air/2);
      swingMedallion(s,fl,t*1000,1,false);
      if (t<.5) lag=Math.min(lag,s.roll);
      if (t>=.5 && t<1) returnArc=Math.max(returnArc,s.roll);
      if (t>1.75 && t<2.5) brake=Math.max(brake,s.out);
      if (t>3) lift=Math.max(lift,s.out);
      assert.ok(s.out>=0 && s.out<=.68 && Math.abs(s.roll)<=.51);
    }
    assert.ok(lag<-.4 && returnArc>.4 && brake>.35 && lift>.25);
    assert.ok(Math.abs(s.roll)<.001 && s.out===0);
  }
});

test('gravity keeps the jewel below a tilted collar and a new life clears old momentum',()=>{
  const fl=body(), s={};
  fl.cr=Math.cos(.3); fl.sr=Math.sin(.3);
  for (let i=0;i<240;i++) swingMedallion(s,fl,1000*i/60,1,false);
  assert.ok(Math.abs(s.roll+.3)<.002);
  const prior={...s};
  swingMedallion(s,fl,s.time,1,false);
  assert.deepEqual(s,prior,'a second eye does not advance the simulation');
  swingMedallion(s,fl,4000,2,false);
  assert.deepEqual([s.roll,s.out,s.vr,s.vo],[0,0,0,0]);
  fl.ox+=.12;
  swingMedallion(s,fl,4017,2,false);
  assert.ok(s.roll<0);
  fl.ox+=40;
  swingMedallion(s,fl,4034,2,false);
  assert.equal(s.roll,0,'a portal crossing is not a giant impulse');
  fl.ox+=.15;
  swingMedallion(s,fl,4051,2,true);
  assert.equal(s.roll,0,'reduced motion');
});

test('each breathing body has a separate, reusable chain mesh',()=>{
  const a=body(), b=body(), wear=wornMedallion();
  const first=wear(a,0,1,false), other=wear(b,0,1,false);
  assert.ok(first.posed && first!==other);
  const rest=other.slice();
  for (let i=1;i<=30;i++) {
    a.ox=i/10;
    breathe(a,{lean:.25,tilt:.18,breathPhase:i/60},0,i*16);
    assert.equal(wear(a,i*16,1,false),first);
  }
  assert.ok(first.every(Number.isFinite));
  assert.ok(first.some((v,i)=>v!==rest[i]));
  assert.ok(other.every((v,i)=>v===rest[i]));
});
