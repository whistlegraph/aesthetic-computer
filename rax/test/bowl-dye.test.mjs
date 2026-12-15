import test from 'node:test';
import assert from 'node:assert/strict';
import { cssColors } from '../../system/public/aesthetic.computer/lib/num.mjs';
import { FULL_AT, DYE_AT, DRAIN_AT, WASH_END, SEA_PERIOD, DYE_SIZE, bowlLevel, drainStrength, voyage } from '../bowl-ship.mjs';
import { BowlDye, poolInk, poolInks, secondsLeft, paintPoolClock, paintJet, paintDyePipe } from '../bowl-wash.mjs';
import { model } from '../paint.mjs';
import { drainBell } from '../water-sfx.mjs';
import { Sfx } from '../sfx.mjs';

test('a minute brings one new CSS ink and thirty seconds of full depth', () => {
  assert.equal(SEA_PERIOD,60);
  assert.equal(DRAIN_AT-FULL_AT,30);
  assert.equal(new Set(poolInks.map(([name])=>name)).size,12);
  const t = Date.UTC(2026,11,13)/1000;
  for(let i=0;i<poolInks.length;i++) {
    const {age,cycle}=voyage(t+SEA_PERIOD*i+FULL_AT).wash;
    assert.equal(age,FULL_AT);
    const [name,rgb]=poolInk(cycle);
    assert.deepEqual(cssColors[name.toLowerCase()],[rgb>>16,(rgb>>8)&255,rgb&255]);
    assert.notEqual(poolInk(cycle+1)[1],rgb);
    assert.equal(poolInk(cycle-12)[1],rgb);
  }
  for(let age=FULL_AT; age<DRAIN_AT; age+=.25) {
    assert.equal(bowlLevel(age),2.55);
    assert.equal(secondsLeft(age),Math.ceil(DRAIN_AT-age));
    assert.equal(drainStrength(age),0);
  }
  for(let age=DRAIN_AT;age<WASH_END;age+=.25) assert.ok(bowlLevel(age+.25)<bowlLevel(age));
  assert.equal(bowlLevel(WASH_END),0);
  assert.equal(secondsLeft(WASH_END),0);
});

test('the ink and subsecond clock leave player spray intact', () => {
  const dye=new BowlDye(), cycle=3, age=DYE_AT+3.47;
  dye.spray([0,4,0],{x:0,y:0,z:0},0xff1100,age,2);
  const base=4*(DYE_SIZE/2)*(DYE_SIZE+1);
  const center=dye.picture().pixels.slice(base,base+4);
  assert.ok(center[3]>0);
  const {pixels}=dye.picture({age,cycle});
  assert.deepEqual([...pixels.slice(0,4)],[138,43,226,255]);
  assert.ok(Math.abs(pixels[4]+pixels[5]/256-age)<1/256);
  assert.deepEqual(pixels.slice(base,base+4),center);
  dye.advance(1000,WASH_END);
  assert.equal(dye.picture().pixels.some(Boolean),false);
});

test('stream leaves the rim at full depth and the clock clears after zero', () => {
  const ink=poolInk(0)[1], pipe=model(m=>paintDyePipe(m,ink));
  const mesh=(fn,t)=>model(m=>fn(m,t,ink));
  assert.ok(pipe.length && pipe.every(Number.isFinite));
  assert.equal(mesh(paintJet,FULL_AT-.1).length,0);
  const jet=mesh(paintJet,DYE_AT+.1);
  assert.ok(jet.length && jet.every(Number.isFinite));
  assert.equal(mesh(paintJet,DYE_AT+5.1).length,0);
  assert.equal(mesh(paintPoolClock,FULL_AT-.1).length,0);
  assert.ok(mesh(paintPoolClock,DRAIN_AT).length);
  assert.equal(mesh(paintPoolClock,DRAIN_AT+1.1).length,0);
});

test('one bell at the start of each drain with a decaying tail', () => {
  const bell=drainBell(), peak=s=>s.reduce((v,x)=>Math.max(v,Math.abs(x)),0);
  assert.ok(peak(bell)>.4 && peak(bell)<1 && peak(bell.slice(-2400))<.005);
  let strikes=0;
  const audio={
    createBufferSource:()=>({connect:v=>v,start:()=>strikes++}),
    createGain:()=>({gain:{},connect:v=>v}),
    createBuffer:(_,size)=>({getChannelData:()=>new Float32Array(size)}),
  };
  const sfx={audio,ready:true,environmentOutput:()=>null,positionedOutput:()=>null};
  for (const cycle of [0,0,1,1]) Sfx.prototype.drain.call(sfx,{age:DRAIN_AT,cycle});
  assert.equal(strikes,2);
});
