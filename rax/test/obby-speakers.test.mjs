import test from 'node:test';
import assert from 'node:assert/strict';
import { ObbySpeakers, coneLevels } from '../obby-speakers.mjs';
import { STONES, stoneAt } from '../obby.mjs';
import { Sfx, obbyTones } from '../sfx.mjs';

const run={startedAt:0}, n=18;
const place=stoneAt(STONES[n-1],run,400);

function bank() {
  const sampleRate=6000, duration=STONES.length;
  const pcm=new Float32Array(duration*sampleRate);
  for (let i=0;i<duration;i++) pcm.fill(.25,i*sampleRate,(i+1)*sampleRate-100);
  return {duration,sampleRate,numberOfChannels:1,getChannelData:()=>pcm};
}

function instrument() {
  const param=()=>({
    value:0,
    cancelScheduledValues(t){this.cleared=t;},
    setTargetAtTime(v,t,tau){this.target=[v,t,tau];},
  });
  const node=()=>({
    connect(dest){this.dest=dest;return dest;},
    disconnect(){this.dest=null;},
  });
  const audio={
    currentTime:11,createGain:()=>({...node(),gain:param()}),
    createBuffer(channels,length,sampleRate) {
      const pcm=new Float32Array(length);
      return {sampleRate,duration:length/sampleRate,getChannelData:()=>pcm};
    },
    createBufferSource:()=>({...node(),start(...when){this.began=when;},stop(at){this.stopped=at;}}),
    decodeAudioData:async()=>bank(),
  };
  const sfx={audio,ready:true,speakerTime:()=>audio.currentTime-.05,
    positionedOutput:()=>({...node(),positionX:param(),positionZ:param()})};
  const speakers=new ObbySpeakers(sfx,.5);
  speakers.bank=bank();
  speakers.levels=coneLevels(speakers.bank);
  return speakers;
}

test('the level meter decays smoothly but never bleeds between syllables',()=>{
  const b=bank();
  b.getChannelData().fill(0,b.sampleRate,2*b.sampleRate);
  const levels=coneLevels(b);
  assert.equal(levels.length,60*STONES.length);
  assert.equal(levels[58],1);
  assert.ok(Math.abs(levels[59]-.74)<.001);
  assert.equal(levels[60],0);
  assert.equal(levels[120],1);
});

test('the moving sound and visible excursion follow the first landing and the audible sample clock',()=>{
  const s=instrument(), a=s.sfx.audio;
  assert.ok(s.strike(n,place,.38));
  const v=s.voices.get(n);
  assert.deepEqual(v.src.began,[11.003,0]);
  assert.equal(v.src.buffer.duration,1);
  assert.ok(v.src.loop && v.src.loopStart>0 && v.src.loopEnd>v.src.loopStart && v.src.loopEnd<1);
  assert.equal(v.gain.gain.value,.19);
  assert.equal(s.frame(run,400).get(n).level,0);
  a.currentTime+=.25;
  const showing=s.frame(run,415).get(n), at=stoneAt(STONES[n-1],run,415);
  assert.equal(showing.level,.38);
  assert.ok(Math.abs(showing.age-.197)<.0001);
  assert.equal(v.pan.positionX.target[0],at.x);
  assert.equal(v.pan.positionZ.target[0],at.z);
  assert.equal(v.pan.positionX.cleared,a.currentTime);
  s.frame(null,416);
  assert.equal(s.voices.size,0);
  assert.equal(v.gain.gain.target[0],0);
  assert.ok(v.src.stopped-a.currentTime<.025);
});

test('a steady vowel does not flicker between two meter readings',()=>{
  const s=instrument(), a=s.sfx.audio;
  s.strike(n,place,.5);
  const {start,src}=s.voices.get(n);
  // The raw note's meter can change inside the held section.
  s.levels.fill(.3);
  s.levels[(n-1)*60+Math.floor(src.loopStart*60)]=.6;
  const span=src.loopEnd-src.loopStart;
  for (let i=0;i<20;i++) {
    a.currentTime=start+.05+src.loopStart+span*(50+i/20);
    assert.equal(s.frame(run,400).get(n).level,.5);
  }
  s.sync({...run,steps:[]});
  a.currentTime+=.15;
  assert.ok(Math.abs(s.frame(run,410).get(n).level-.15)<1e-6);
});

test('one vowel follows the strongest foot until the last one leaves, then finishes once',()=>{
  const s=instrument(), a=s.sfx.audio;
  const chord={...run,steps:[[0,n,400,.38],[1,n,408,1],[2,1,408,.5]]};
  s.strike(n,place,.38);
  const v=s.voices.get(n);
  a.currentTime+=3;
  s.sync(chord,580);
  assert.equal(v.gain.gain.target[0],.5);
  assert.deepEqual(obbyTones(chord,580,s),[]);
  const joining=s.voices.get(1);
  assert.equal(joining.src.began[1],joining.src.loopStart);
  assert.equal(joining.gain.gain.value,0);
  assert.equal(joining.gain.gain.target[0],.25);
  assert.equal(s.frame(chord,580).get(n).level,1);
  chord.steps[1][2]=null;
  s.sync(chord,580);
  assert.equal(v.gain.gain.target[0],.19);
  assert.equal(s.frame(chord,581).get(n).level,.38);
  assert.ok(s.holding(n));
  chord.steps=[];
  s.sync(chord,580);
  assert.equal(v.src.loop,false);
  assert.equal(v.src.stopped,undefined);
  assert.equal(s.frame(chord,582).get(n).level,.38);
  a.currentTime+=.1;
  s.sync(chord,580);
  assert.equal(s.frame(chord,588).get(n).level,.38);
  a.currentTime+=1;
  assert.equal(s.frame(chord,648).size,0);
  v.src.onended();
  joining.src.onended();
  assert.equal(s.voices.size,0);
});

test('a brief tap plays the original ending and a reset silences all looping voices',()=>{
  const s=instrument(), a=s.sfx.audio;
  s.strike(11,place,1);
  const tap=s.voices.get(11);
  s.sync({...run,steps:[]});
  assert.equal(tap.src.loop,false);
  assert.equal(tap.released,0);
  a.currentTime+=.3;
  assert.equal(s.frame(run,412).get(11).level,1);
  s.strike(11,place,1);
  const again=s.voices.get(11);
  assert.equal(tap.src.buffer,again.src.buffer);
  assert.equal(again.src.loop,true);
  s.sync(null);
  assert.equal(s.voices.size,0);
  assert.ok(again.src.stopped);
  s.sync(false,420); // No active course while watching a replay.
  assert.equal(s.voices.size,0);
});

test('re-striking a plate fades the old voice and its cleanup cannot cut the new one',()=>{
  const s=instrument();
  s.strike(n,place,.6);
  const old=s.voices.get(n);
  s.strike(n,place,1);
  const latest=s.voices.get(n);
  old.src.onended();
  assert.equal(s.voices.get(n),latest);
  assert.equal(old.src.dest,null);
  assert.equal(old.gain.dest,null);
  assert.equal(old.pan.dest,null);
  for (let i=0;i<9;i++) s.strike(i+1,STONES[i],1);
  assert.equal(s.voices.size,8);
  assert.ok(latest.src.stopped);
  s.sfx.ready=false;
  assert.equal(s.frame(run,417),null);
  assert.equal(s.voices.size,0);
});

test('a cached bank from the longer climb cannot shift the syllables',async t=>{
  const s=instrument();
  s.bank=null;
  t.mock.method(globalThis,'fetch',async()=>({ok:true,arrayBuffer:async()=>new ArrayBuffer(1)}));
  s.sfx.audio.decodeAudioData=async()=>({...bank(),duration:25});
  await s.prepare();
  assert.equal(s.bank,null);
  assert.equal(s.strike(n,place,1),false);
});

test('loading is shared, a missed attack is never replayed, and failed requests back off',async t=>{
  const s=instrument();
  s.bank=null;
  const fetch=t.mock.method(globalThis,'fetch',async()=>({ok:true,arrayBuffer:async()=>new ArrayBuffer(1)}));
  const loading=s.prepare();
  assert.equal(s.prepare(),loading);
  assert.equal(s.strike(n,place,1),false);
  const down={...run,steps:[[0,n,400,.5]]};
  s.sync(down,404);
  assert.deepEqual(obbyTones(down,404,s).map(t=>t.key),['pad:'+n]);
  await loading;
  assert.ok(s.bank);
  assert.equal(s.voices.size,0);
  assert.equal(fetch.mock.callCount(),1);
  s.sync(down,410);
  const resumed=s.voices.get(n);
  assert.equal(resumed.src.began[1],resumed.src.loopStart);
  assert.deepEqual(obbyTones(down,410,s),[]);
  s.clear();
  s.bank=null;
  fetch.mock.mockImplementation(async()=>({ok:false}));
  await s.prepare();
  await s.prepare();
  assert.equal(fetch.mock.callCount(),2);
  assert.equal(s.strike(n,place,1),false);
});

test('an AesthetiVox syllable plays without a second synthetic attack',()=>{
  const synth={voice:assert.fail,noise:assert.fail,obbySpeakers:{strike:()=>true}};
  Sfx.prototype.obby.call(synth,'land',place,n);
});

test('the fallback plays a pitched attack at the landing gain and rising stones never sing',()=>{
  const voices=[],strikes=[];
  const synth={voice:(hz,len,{volume})=>voices.push(volume),noise(){},
    obbySpeakers:{strike:(...args)=>{strikes.push(args);return false;}}};
  Sfx.prototype.obby.call(synth,'rise',place,n);
  assert.deepEqual(strikes,[]);
  Sfx.prototype.obby.call(synth,'land',place,n,.28);
  Sfx.prototype.obby.call(synth,'land',place,n,1);
  assert.equal(voices[1],.28*voices[3]);
  assert.equal(voices[2],.28*voices[4]);
  assert.equal(strikes[0][2],.28);
});
