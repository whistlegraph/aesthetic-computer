import test from 'node:test';
import assert from 'node:assert/strict';
import { SpatialMixer, SPATIAL as limits } from '../spatial-audio.mjs';
import { Sfx } from '../sfx.mjs';

const point = (x, y = 0, z = 0) => ({x,y,z});
const xyz = () => ({positionX:{value:0}, positionY:{value:0}, positionZ:{value:0}});
function graph() {
  const audio = {
    currentTime:0, listener:xyz(), created:0,
    createPanner() {
      this.created++;
      return { ...xyz(), panningModel:'equalpower',
        connect(output) { assert.equal(this.output, undefined); this.output = output; },
        disconnect() { delete this.output; },
      };
    },
  };
  const mix = new SpatialMixer(audio), out = {};
  return { audio, mix, out, cue:(x, end = 1) => mix.effect(point(x), out, end) };
}

test('a layered hit shares one panner until its last scheduled tail, on its own bus', () => {
  const {audio,mix,out,cue} = graph();
  const left = cue(-2, .12);
  assert.equal(left.panningModel,'HRTF');
  assert.equal(cue(-2, 2),left);
  assert.equal(cue(-2, .21),left);
  const alt = {};
  for (const pan of [mix.effect(point(-2),alt,1), mix.effect(point(-2),out,1,4),
    mix.effect(point(-2),out,1,2,1),mix.effect(point(-2),out,1,2,1.4,true)])
    assert.notEqual(pan,left);
  assert.equal(mix.snapshot().shared,2);
  audio.currentTime = 2 + limits.tail / 2;
  assert.notEqual(cue(3,3),left);
  assert.equal(left.positionX.value,-2);
  assert.equal(left.output,out);
  audio.currentTime = 2 + limits.tail + .01;
  const reused = mix.effect(point(5),alt,4,3,1.1);
  assert.equal(reused,left);
  assert.equal(reused.output,alt);
  assert.equal(reused.positionX.value,5);
  assert.equal(reused.rolloffFactor,1.1);
  audio.currentTime=6;
  mix.sweep();
  assert.equal(left.output,undefined);
  assert.equal(mix.snapshot().layers,0);
});

test('distant effects leave near filters free, and a crowd cannot move a ringing sound', () => {
  const {audio,mix,out,cue} = graph();
  const far = Array.from({length:100},(_,i)=>cue(8 + i*.1));
  assert.equal(far.filter(p=>p?.panningModel==='HRTF').length,limits.effects-limits.near);
  assert.equal(far[limits.effects].panningModel,'equalpower');
  for (let i=0;i<limits.near;i++) assert.equal(cue(-1-i).panningModel,'HRTF');
  const limit = limits.effects+limits.stereo;
  assert.equal(audio.created,limit);
  for(let i=0;i<500;i++) assert.equal(cue(300+i),null);
  assert.equal(far[0].positionX.value,8);
  assert.equal(far[0].output,out);
  assert.equal(mix.snapshot().hrtf,limits.effects);
  for(let round=1;round<=100;round++){
    audio.currentTime=2*round;
    for(let i=0;i<limit;i++) cue(-2+i/limit,2*round+.2);
    assert.ok(mix.snapshot().hrtf<=limits.effects);
    assert.equal(mix.snapshot().active,limit);
  }
  assert.equal(audio.created,limit);
});

test('even coincident layers are bounded, including sounds inside the listener', () => {
  const {mix,audio,cue,out} = graph();
  for(let i=0;i<limits.layers;i++) assert.equal(cue(0),out);
  assert.equal(cue(0),null);
  assert.equal(audio.created,0);
  audio.currentTime=1.1;
  const pan=cue(4,3);
  audio.listener.positionX.value=4;
  mix.sweep();
  assert.equal(pan.panningModel,'equalpower');
  for (const x of [NaN,Infinity,-Infinity,1e100]) assert.equal(cue(x,3),null);
  assert.equal(cue(3,NaN),null);
  assert.equal(cue(5,3).panningModel,'HRTF');
});

test('moving voices retain direction with hysteresis and reserve room for speech', () => {
  const {audio,mix,cue}=graph();
  for(let i=0;i<limits.effects;i++) cue(1+i*.2);
  const pans=Array.from({length:limits.moving+3},()=>audio.createPanner());
  for(const pan of pans) mix.focus(pan,2);
  assert.equal(mix.snapshot().moving,limits.moving-limits.speech);
  for(const pan of pans) mix.focus(pan,2,true);
  assert.equal(mix.snapshot().moving,limits.moving);
  assert.equal(pans.at(-1).panningModel,'equalpower');
  const first=pans[0];
  mix.focus(first,.07);
  assert.equal(first.panningModel,'HRTF');
  mix.focus(first,.01);
  mix.focus(first,.07);
  assert.equal(first.panningModel,'equalpower');
  mix.focus(first,.2,true);
  assert.equal(first.panningModel,'HRTF');
  audio.currentTime=4;
  mix.focus(first,2,true);
  mix.focus(pans.at(-1),2,true);
  assert.equal(pans.at(-1).panningModel,'HRTF');
  assert.equal(first.panningModel,'HRTF');
  assert.equal(pans.filter(p=>p.panningModel==='HRTF').length,limits.moving);
});

test('speech already playing uses the reserved slots and only one stale owner yields', () => {
  const {audio,mix}=graph();
  const voices=Array.from({length:limits.moving},()=>audio.createPanner());
  for (let i=0;i<voices.length;i++) mix.focus(voices[i],3,i<limits.speech);
  assert.equal(mix.snapshot().moving,limits.moving);
  audio.currentTime=4;
  const next=audio.createPanner();
  mix.focus(next,2);
  assert.equal(next.panningModel,'HRTF');
  assert.equal(voices.filter(p=>p.panningModel==='equalpower').length,1);
  assert.ok(voices.slice(0,limits.speech).every(p=>p.panningModel==='HRTF'));
  mix.release(next);
  assert.equal(mix.snapshot().moving,limits.moving-1);
});

test('unsupported HRTF preserves the signal and retries after the cooldown', () => {
  const {audio,mix,cue,out}=graph();
  const original=audio.createPanner;
  let available=false;
  audio.createPanner=function(){
    const pan=original.call(this);
    let model='equalpower';
    Object.defineProperty(pan,'panningModel',{get:()=>model,set:v=>{
      if(!available && v==='HRTF') throw Error('no kernel');
      model=v;
    }});
    return pan;
  };
  const pan=cue(-2,1);
  assert.equal(pan.output,out);
  assert.equal(pan.panningModel,'equalpower');
  assert.equal(mix.snapshot().stereoOnly,true);
  assert.equal(mix.snapshot().busy,false);
  available=true;
  audio.currentTime=2;
  assert.equal(cue(2,3).panningModel,'equalpower');
  audio.currentTime=limits.cooldown+.1;
  assert.equal(cue(2,10),pan);
  assert.equal(pan.panningModel,'HRTF');
  assert.equal(mix.snapshot().stereoOnly,false);
  audio.createPanner=original;
  // A broken native panner cannot prevent the next context from starting.
  const sfx=new Sfx();
  sfx.audio=audio;
  assert.equal(sfx.spatial.effect(point(1),out,10).panningModel,'HRTF');
  const old=sfx.spatial;
  sfx.audio=graph().audio;
  assert.notEqual(sfx.spatial,old);
});

test('reading the local diagnostics never changes the audio graph', () => {
  const {mix,audio,cue,out}=graph();
  const pan=cue(2);
  audio.currentTime=3;
  assert.equal(mix.snapshot().layers,0);
  assert.equal(mix.snapshot().active,0);
  assert.equal(pan.output,out);
  mix.sweep();
  assert.equal(pan.output,undefined);
});

test('counter resets, parking, and a delayed main thread do not simulate a device failure', () => {
  const {audio,mix,cue}=graph();
  const poll=(ms,events,live=true)=>{audio.currentTime=ms/1000;mix.observe(live,ms,{underrunEvents:events});};
  poll(0,3);
  poll(850,3);
  poll(1100,0);
  poll(1300,5,false);
  poll(1700,9);
  assert.equal(mix.snapshot().fallbacks,0);
  const voice=audio.createPanner();
  mix.focus(voice,3,true);
  const pan=cue(-1,7);
  poll(1950,11);
  assert.equal(pan.panningModel,'equalpower');
  assert.equal(voice.panningModel,'equalpower');
  assert.equal(mix.snapshot().stereoOnly,true);
  assert.equal(mix.snapshot().busy,false);
  poll(2200,12);
  assert.equal(mix.snapshot().busy,true);
  for(let i=0;i<100;i++) cue(.2+i*.02,7);
  assert.equal(mix.snapshot().active,limits.busyPoints);
  audio.currentTime=8;
  mix.focus(voice,3,true);
  assert.equal(voice.panningModel,'HRTF');
  assert.equal(cue(-5,9).panningModel,'HRTF');
  assert.equal(mix.snapshot().busy,false);
});

test('a short underrun switches to stereo without losing any layers', () => {
  const {audio,mix,cue}=graph();
  mix.observe(true,0,{underrunEvents:0});
  audio.currentTime=.25;
  mix.observe(true,250,{underrunEvents:4});
  for(let i=0;i<limits.busyLayers+10;i++) assert.equal(cue(1+i/20,1).panningModel,'equalpower');
  assert.equal(mix.snapshot().skipped,0);
  audio.currentTime=6;
  mix.observe(true,6000,{underrunEvents:4});
  assert.equal(cue(1,7).panningModel,'HRTF');
});

test('the desktop app can detect sustained clock starvation without device counters',()=>{
  const {audio,mix}=graph();
  mix.observe(true,0);
  audio.currentTime=.1;
  mix.observe(true,250);
  assert.equal(mix.snapshot().busy,false);
  audio.currentTime=.2;
  mix.observe(true,500);
  assert.equal(mix.snapshot().busy,true);
  assert.equal(mix.snapshot().fallbacks,1);
});
