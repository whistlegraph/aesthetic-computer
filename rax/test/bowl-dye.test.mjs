import test from 'node:test';
import assert from 'node:assert/strict';
import { cssColors } from '../../system/public/aesthetic.computer/lib/num.mjs';
import { FULL_AT, DYE_AT, DRAIN_AT, WASH_END, SEA_PERIOD, DYE_SIZE, bowlLevel, drainStrength, voyage, poolBeat } from '../bowl-ship.mjs';
import { BowlDye, poolInk, poolInks, secondsLeft, paintPoolClock, clockFlash, poolCover, paintDyePipe, poolShade, dyePort } from '../bowl-wash.mjs';
import { paintJet } from '../bowl-jet.mjs';
import { WALK } from '../bowl-walk.mjs';
import { WaterMotion } from '../water-motion.mjs';
import { model } from '../paint.mjs';
import { drainBell, clockBeep } from '../water-sfx.mjs';
import { Sfx } from '../sfx.mjs';

test('each wave brings one new CSS ink and thirty seconds of full depth', () => {
  assert.equal(bowlLevel(WASH_END),0);
  assert.equal(bowlLevel(WASH_END+150-SEA_PERIOD),0);
  assert.ok(bowlLevel(WASH_END+150.01-SEA_PERIOD)>0);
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

test('side nozzle sprays at full depth and the clock clears after zero', () => {
  const ink=poolInk(0)[1], pipe=model(m=>paintDyePipe(m,ink));
  const mesh=(fn,t)=>model(m=>fn(m,t,ink));
  assert.ok(pipe.length && pipe.every(Number.isFinite));
  assert.equal(mesh(paintJet,FULL_AT-.1).length,0);
  const jet=mesh(paintJet,DYE_AT+.1);
  assert.ok(jet.length && jet.every(Number.isFinite));
  for (let i=0;i<pipe.length;i+=6) {
    assert.ok(Math.hypot(pipe[i],pipe[i+2])<WALK.inner);
    assert.ok(pipe[i+1]<WALK.y-.4 && pipe[i+1]>bowlLevel(FULL_AT));
  }
  assert.deepEqual(mesh(paintJet,DYE_AT+.1),jet);
  assert.ok(mesh(paintJet,DYE_AT+5.1).length,'the last grains rebound');
  assert.equal(mesh(paintJet,FULL_AT+5.61).length,0);
  assert.equal(mesh(paintPoolClock,4).length,0);
  assert.ok(mesh(paintPoolClock,FULL_AT-.1).length);
  assert.ok(mesh(paintPoolClock,DRAIN_AT).length);
  assert.equal(mesh(paintPoolClock,DRAIN_AT+1.1).length,0);
});

test('the pipe, water jet, CPU splashes and GPU plume visit the same eight ports',()=>{
  const seen=new Set(), age=DYE_AT+.48, dye=new BowlDye();
  for (let cycle=0;cycle<8;cycle++) {
    const port=dyePort(cycle), ink=poolInk(cycle)[1];
    seen.add(port);
    assert.equal(port,dyePort(cycle-8));
    const pipe=model(m=>paintDyePipe(m,ink,cycle));
    for(let i=0;i<pipe.length;i+=6) {
      assert.ok(pipe[i]*port.x+pipe[i+2]*port.z>13.17);
      assert.ok(Math.abs(pipe[i]*port.z-pipe[i+2]*port.x)<.16);
    }
    const grains=[];
    paintJet({box:(x,y,z)=>grains.push([x,z])},age,ink,cycle);
    assert.ok(grains.length>20 && grains.every(([x,z])=>x*port.x+z*port.z>9));
    const wash={age,cycle}, {pixels}=dye.picture(wash);
    assert.ok(Math.abs((pixels[24]-128)/127-port.x)<.004);
    assert.ok(Math.abs((pixels[25]-128)/127-port.z)<.004);
    assert.ok(dye.pigment(wash,10.3*port.x,2,10.3*port.z));
    assert.equal(dye.pigment(wash,-10.3*port.x,2,-10.3*port.z),0);
  }
  assert.equal(seen.size,8);
});

test('the last color stays across the dry interval and fades into the next wash',()=>{
  for(let cycle=-3;cycle<12;cycle++) {
    const dry=poolShade({cycle,age:WASH_END});
    assert.deepEqual(dry,poolShade({cycle:cycle+1,age:DYE_AT}));
    assert.equal(dry.ink,poolInk(cycle)[1]);
    const full=poolShade({cycle,age:DRAIN_AT});
    assert.equal(full.ink,dry.ink);
    assert.ok(full.opacity>dry.opacity && dry.opacity>0);
  }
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

test('splash droplets keep the pigment at their origin as they fly', () => {
  const water=new WaterMotion(()=>.44), wash={cycle:0,age:15};
  const dye=water.dye=new BowlDye();
  water.wash=wash;
  const splash=x=>{
    water.particles.length=0;
    water.splash('jump',x,2.55,0,{vx:0,vz:0},1);
    return water.particles.find(p=>!p.air);
  };
  const pink=splash(10.3);
  assert.ok((pink.ink>>16)>180);
  assert.equal(splash(-9).ink,0);
  assert.equal(dye.pigment(wash,15,-1,0),0);
  dye.spray([0,4,0],{x:0,y:0,z:0},0x00ff00,15,5);
  assert.ok((splash(0).ink&0xff00)>0xe000);
  wash.cycle++;
  assert.notEqual(splash(10.3).ink,pink.ink);
  assert.ok((pink.ink>>16)>180);
});

test('waterlines retain the last pool across a new cycle and joiners see the same tints',()=>{
  const pixels=(cycle,age)=>new BowlDye().picture({cycle,age}).pixels.slice(0,24);
  const dry=pixels(7,WASH_END), next=pixels(8,0);
  assert.equal(dry[6],255);
  assert.equal(next[6],0);
  assert.deepEqual(dry.slice(8,20),next.slice(12,24));
  assert.deepEqual(dry.slice(6),pixels(7,120).slice(6));
  assert.notDeepEqual(dry.slice(8),pixels(19,WASH_END).slice(8));
});

test('the pool clock beats once a second and its face flashes on the beat', () => {
  assert.equal(poolBeat(FULL_AT-.01), null);
  assert.equal(poolBeat(DRAIN_AT), null);
  assert.deepEqual(poolBeat(FULL_AT), {left:30, beat:0});
  for (let age=FULL_AT; age<DRAIN_AT; age+=.05) {
    const {left, beat} = poolBeat(age);
    assert.equal(left, secondsLeft(age));
    assert.ok(beat >= 0 && beat < 1);
  }
  // Bright on the beat, then three dimmer steps. Steady before the count and at its end.
  assert.deepEqual([0,.1,.2,.5,.9].map(beat => clockFlash(FULL_AT+7+beat)), [4,4,3,2,1]);
  assert.equal(clockFlash(FULL_AT-.2), 3);
  assert.equal(clockFlash(DRAIN_AT), 3);
  // Each step is another cover, and all of one second's steps show the same count.
  const colors = age => {
    const cover = poolCover(age, 0x66ffff), seen = new Set();
    for (let i=0; i<cover.length; i+=6) seen.add(cover.slice(i+3, i+6).join());
    return seen;
  };
  const steps = [0,.2,.5,.9].map(beat => colors(FULL_AT+7+beat));
  assert.ok(steps[0].has('1,1,1'), 'white on the beat');
  for (let i=1; i<steps.length; i++) {
    assert.notDeepEqual(steps[i], steps[i-1]);
    assert.ok(!steps[i].has('1,1,1'));
  }
  assert.equal(poolCover(FULL_AT+7.5, 0x66ffff), poolCover(FULL_AT+7.6, 0x66ffff), 'one mesh a step');
  // The speaker is in the face on the reader's side, inside the ring of sectors.
  let grille = 0;
  paintPoolClock({tri(){}, quad(a, b, c) { if ([a,b,c].every(([x,,z]) => Math.hypot(x, z+.385) < .08)) grille++; }}, FULL_AT+3, 0x66ffff);
  assert.equal(grille, 7);
});

test('its speaker beeps each second, doubles the last five and is silent for a late ear', () => {
  const peak = s => s.reduce((v, x) => Math.max(v, Math.abs(x)), 0);
  const bursts = s => { let n = 0, on = false; for (let i=0; i<s.length; i+=24) { const loud = peak(s.subarray(i, i+24)) > .05; if (loud && !on) n++; on = loud; } return n; };
  assert.deepEqual([30,17,5,2,1].map(left => bursts(clockBeep(left))), [1,1,2,2,3]);
  for (const left of [30,29,5,1]) {
    const beep = clockBeep(left);
    assert.ok(peak(beep) > .4 && peak(beep) < 1 && beep.length < 24000*.35);
    assert.ok(peak(beep.slice(-48)) < .02, 'it ends quietly');
  }
  let beeps = 0;
  const audio = {
    createBufferSource:()=>({connect:v=>v,start:()=>beeps++}),
    createGain:()=>({gain:{},connect:v=>v}),
    createBuffer:(_,size)=>({getChannelData:()=>new Float32Array(size)}),
  };
  const sfx = {audio,ready:true,environmentOutput:()=>null,positionedOutput:()=>null};
  for (let frame=0; frame<=60*60; frame++) Sfx.prototype.poolClock.call(sfx,{age:FULL_AT-10+frame/60,cycle:4});
  assert.equal(beeps, 30);
  // The next wave counts again. A tab that comes back half way through a second waits for the next.
  Sfx.prototype.poolClock.call(sfx,{age:FULL_AT+.01,cycle:5});
  assert.equal(beeps, 31);
  Sfx.prototype.poolClock.call(sfx,{age:FULL_AT+9.5,cycle:6});
  assert.equal(beeps, 31);
  Sfx.prototype.poolClock.call(sfx,{age:FULL_AT+10.02,cycle:6});
  assert.equal(beeps, 32);
  Sfx.prototype.poolClock.call({...sfx,ready:false},{age:FULL_AT+12,cycle:7});
  assert.equal(beeps, 32);
});
