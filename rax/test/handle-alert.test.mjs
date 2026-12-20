import test from 'node:test';
import assert from 'node:assert/strict';
import { createPack } from '../hud-pack.mjs';
import { handleAlert } from '../handle-alert.mjs';
import { makeHandleHint } from '../handle-hint.mjs';

function fixture() {
  const notes = [], calls = [], loads = [];
  const sfx = {
    ready:true, masterVolume:{gain:{value:1}}, scheduledSpeech:new Set(),
    audio:{currentTime:0,createGain:()=>({context:sfx.audio,connect(){},gain:{setTargetAtTime(){}}})},
    voice(hz, duration, {at,type}) { if (type !== 'sine') notes.push([hz, at]); },
    speech(buffer, point, options) {
      const call = {buffer, point, ...options, stop(){ this.stopped = true; }};
      calls.push(call);
      return call;
    },
  };
  const cue = handleAlert(sfx, () => new Promise(resolve => loads.push(resolve)));
  const frame = (now, visible=true, reduced=false, available=true) => {
    sfx.audio.currentTime = now/1000;
    cue.read(now);
    return cue.painted(visible,now,reduced,available);
  };
  return {cue, frame, sfx, notes, calls, loads};
}

test('only a visible guest warms the voice, and one alarm survives held input and server echoes',async()=>{
  const {cue,frame,notes,calls,loads} = fixture();
  frame(0,false);
  assert.equal(loads.length,0);
  frame(10);
  loads[0]('PruttiVox');
  await Promise.resolve();
  assert.deepEqual(notes,[]);
  assert.deepEqual(calls,[]);
  cue.remind('games',50);
  frame(50);
  cue.remind('games',120);
  cue.remind('paint',140);
  frame(500);
  assert.equal(cue.read(500).reason,'paint');
  assert.equal(notes.length,4);
  assert.equal(calls.length,1);
  assert.equal(calls[0].buffer,'PruttiVox');
  assert.equal(calls[0].spatial,false);
  assert.ok(calls[0].when > .3 && calls[0].when < .45);
  assert.equal(cue.read(3049,true).reason,'paint');
  assert.equal(cue.read(3050,true),null,'no idle invitation over the radio');
  assert.deepEqual(cue.read(3050),{});
  cue.remind('items',3150);
  frame(3150);
  assert.equal(calls.length,2);
  assert.equal(loads.length,1);
});

test('H takes over the tune once, and hidden, cancelled or expired prompts cannot open signup',async()=>{
  const {cue,frame,notes,calls,loads}=fixture();
  frame(0);
  loads[0]('PruttiVox');
  await Promise.resolve();
  cue.remind('bops',10);
  frame(10);
  cue.open();
  assert.ok(calls[0].stopped);
  assert.equal(frame(100),false);
  cue.open();
  cue.remind('items',250);
  assert.equal(frame(610),false);
  assert.equal(frame(650),true);
  assert.equal(frame(750),false);
  assert.equal(notes.length,9);
  assert.equal(calls.length,1);
  cue.open();
  frame(1050,false);
  assert.equal(frame(1800),false);
  cue.open();
  cue.clear();
  assert.equal(frame(3000),false);
  cue.open();
  assert.equal(frame(3200,true,true),false);
  assert.equal(frame(3300,true,true),true);
  cue.open();
  assert.equal(frame(5000),false,'a stalled frame still starts on the first note');
  assert.equal(frame(5539),false);
  assert.equal(frame(5540),true);
});

test('a mute, another voice, or a late download never produces a delayed announcement',async()=>{
  const {cue,frame,notes,calls,loads,sfx}=fixture();
  sfx.masterVolume.gain.value=0;
  cue.remind('chat',0);
  frame(20);
  sfx.masterVolume.gain.value=1;
  frame(120);
  assert.equal(notes.length,0);
  frame(3000);
  cue.remind('radio',3100);
  frame(3120);
  assert.equal(notes.length,4);
  loads[0]('PruttiVox');
  await Promise.resolve();
  frame(5000);
  assert.equal(calls.length,0);
  cue.remind('piano',6200);
  frame(6210,true,false,false);
  sfx.scheduledSpeech.add('chat');
  frame(6500);
  assert.equal(calls.length,0);
  cue.clear();
  sfx.scheduledSpeech.clear();
  frame(6600);
  assert.equal(calls.length,0);
});

test('an alarm has a fixed centred button and a still reduced-motion version',()=>{
  const place = makeHandleHint();
  for (const [w,h,input,u] of [[540,338,'keys',1],[195,422,'touch',1],[320,180,'pad',2],[120,96,'touch',1]]) {
    const draw = (hint,now,reduced=false) => {
      const pack=createPack(w,h);
      pack.claim('clock',{x:0,y:0,w:w*.8,h:16});
      return place(hint,input,pack,w,h,u,2,now,reduced);
    };
    const idle=draw({},0);
    assert.equal(idle.label,'Get a handle');
    if (input==='touch') assert.ok(idle.at.h*2>=44);
    for (const state of [{reason:'bops',at:0},{reason:'radio',at:0},{opening:true,at:0}]) {
      const first=draw(state,0), second=draw(state,350);
      assert.ok(first.at.x>=0 && first.at.y>=0);
      assert.equal(first.at.x*2+first.at.w,w);
      assert.equal(first.at.y*2+first.at.h,h);
      assert.deepEqual(first.at,second.at);
      assert.notDeepEqual(first.mesh,second.mesh);
      assert.equal(draw(state,0,true).mesh,draw(state,400,true).mesh);
    }
  }
});
