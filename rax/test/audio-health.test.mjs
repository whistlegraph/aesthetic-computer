import test from 'node:test';
import assert from 'node:assert/strict';
import { AudioHealth, audioRow } from '../audio-health.mjs';
import { Stalls, framePaceRow } from '../stalls.mjs';
import { createDiagnostics } from '../diagnostics.mjs';

const run = (health, now, extra) => health.poll({now, time:now/1000, state:'running',
  path:'worklet', input:true, output:true, ...extra});

test('a silent output needs sustained game signal, a stopped clock has its own cause', () => {
  const h = new AudioHealth();
  run(h,0);
  for (let t=250;t<2500;t+=250) run(h,t,{input:false,output:false});
  assert.equal(h.summary().fault,undefined);
  for (let t=2500;t<3250;t+=250) assert.equal(run(h,t,{output:false}),undefined);
  assert.equal(run(h,3250,{output:false}),'silent-output');
  assert.equal(run(h,3500,{output:false}),undefined);
  run(h,3750);
  assert.deepEqual(h.summary(true),{state:'running',path:'worklet',fault:'silent-output',gapMaxMs:1250,recoveries:1,checks:16,mixChecks:7,outputChecks:2});
  assert.equal(h.summary().fault,undefined);
  for (let t=4000;t<5250;t+=250) assert.equal(run(h,t,{time:3.75}),undefined);
  assert.equal(run(h,5250,{time:3.75}),'clock');
  assert.equal(h.summary().gapMaxMs,1500);
  run(h,5500);
  for (let t=5750;t<=6500;t+=250) run(h,t,{input:false,output:false,bed:true});
  assert.equal(h.summary().fault,'silent-mix');
});

test('muted, parked and startup windows do not report a dropout or an old device counter', () => {
  for (const state of ['starting','parked','muted']) {
    const h = new AudioHealth();
    h.lease(1);
    run(h,1000,{stats:{underrunEvents:1,underrunDuration:.2}});
    for(let now=1250;now<10000;now+=250) run(h,now,{time:1,state,output:false});
    h.lease(11);
    run(h,11000,{stats:{underrunEvents:23,underrunDuration:5}});
    assert.equal(h.summary().fault,undefined);
    run(h,11250,{stats:{underrunEvents:25,underrunDuration:5.123}});
    assert.deepEqual(h.summary(true),{state:'running',path:'worklet',fault:'underrun',checks:3,mixChecks:3,outputChecks:3,underruns:2,underrunMs:123});
    run(h,11500,{stats:{underrunEvents:25,underrunDuration:5.123}});
    assert.equal(h.summary().underruns,0);
    assert.equal(h.summary().fault,undefined);
  }
});

test('a late frame explains the safety fade and an interrupted context is separate', () => {
  const h = new AudioHealth();
  h.lease(2); h.lease(2.12); h.lease(3);
  run(h,3000);
  assert.deepEqual(h.summary(true),{state:'running',path:'worklet',fault:'lease',checks:1,mixChecks:1,outputChecks:1,leaseGaps:1,leaseMaxMs:880});
  run(h,3250,{state:'interrupted'});
  assert.equal(run(h,4000,{state:'interrupted'}),'interrupted');
  assert.equal(run(h,4250,{state:'interrupted'}),undefined);
  run(h,4500);
  assert.equal(h.summary().recoveries,1);
});

test('an expired fade is visible before the next successful frame and counted only once', () => {
  const h = new AudioHealth();
  h.lease(1);
  const check = t => run(h,t,{input:undefined,output:undefined});
  check(1519);
  assert.equal(h.summary().fault,undefined);
  check(1520);
  check(3000);
  assert.deepEqual(h.summary(true),{state:'running',path:'worklet',fault:'lease',leaseGaps:1,leaseMaxMs:2000});
  check(7000);
  h.lease(7.5);
  assert.deepEqual(h.summary(true),{state:'running',path:'worklet',fault:'lease',leaseMaxMs:6500});
  check(8100);
  assert.equal(h.summary().leaseGaps,1);
});

test('only bounded audio fields ride the five-second frame sample and private journal', () => {
  const h = new AudioHealth(), sent=[], journal=[];
  const stalls=new Stalls({send:r=>sent.push(r),audio:()=>h});
  run(h,100);
  h.count('invalidSamples',10); h.fault('invalid');
  for(let t=0;t<=5050;t+=20) stalls.begin(t,true,{qualityLevel:0,agent:'safari'});
  assert.equal(sent.length,1);
  const dirty = {...sent[0].audio, samples:[1,2], text:'private', recoveries:Infinity, panners:1e15};
  const row = framePaceRow({...sent[0],audio:dirty});
  assert.deepEqual(row.audio,{state:'running',path:'worklet',fault:'invalid',agent:'safari',checks:1,mixChecks:1,outputChecks:1,invalidSamples:10,panners:600000});
  assert.equal(audioRow({...dirty,agent:'private'}).agent,undefined);
  assert.equal(audioRow({...dirty,state:'private'}),undefined);
  assert.equal(audioRow({...dirty,fault:'private'}).fault,undefined);
  assert.equal(h.summary().invalidSamples,undefined);
  const d = createDiagnostics({enabled:true,write:r=>journal.push(r)});
  d.emit('audio.sample',{audio:dirty,raw:'private'});
  assert.deepEqual(journal[0].audio,row.audio);
  assert.doesNotMatch(JSON.stringify(journal),/private|samples/);
});

test('local reports survive a busy socket and keep the most specific cause', () => {
  const h = new AudioHealth(), sent=[];
  let writable = false;
  const stalls = new Stalls({send:message=>writable && sent.push(message),audio:()=>h});
  h.report();
  assert.deepEqual(h.summary(),{state:'starting',path:'pending',reports:1,fault:'reported'});
  for(let t=0;t<=5100;t+=20) stalls.begin(t,true,{qualityLevel:0});
  assert.equal(sent.length,0);
  h.fault('processor');
  h.report();
  writable = true;
  for(let t=5120;t<=6100;t+=20) stalls.begin(t,true,{qualityLevel:0});
  assert.equal(sent.length,1);
  assert.equal(sent[0].audio.reports,1);
  assert.equal(sent[0].audio.fault,'processor');
  assert.equal(h.summary().reports,undefined);
  assert.equal(h.summary().fault,undefined);
});
